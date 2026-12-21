"""Stream selected remote BAMs through local modkit into bounded Parquet CH3 shards.

Usage: python3 stream-bam-to-ch3.py --manifest inventory.json --output DIRECTORY
       --host user@server --socket ~/.ssh/shared.sock --groups blood cfDNA HEK neurons

Requires local modkit and pyarrow. The server needs Python 3, read access only.
Restart skips verified completed samples. An interrupted BAM restarts from its
beginning; partial samples are never published. No full BAM or TSV is staged.
"""
import argparse
import concurrent.futures
import hashlib
import json
import os
from pathlib import Path
import re
import shlex
import shutil
import subprocess
import threading
import time

import pyarrow as pa
import pyarrow.compute as pc
import pyarrow.csv as csv
import pyarrow.parquet as pq

VERSION = 1
LIMIT_FILE_WRITES = '''
import os,resource,sys
limit=int(sys.argv[1])
resource.setrlimit(resource.RLIMIT_FSIZE,(limit,limit))
os.execvp(sys.argv[2],sys.argv[2:])
'''
REMOTE_READER = r'''
import sys,os,json,hashlib
path=sys.argv[1];size=int(sys.argv[2]);mtime=int(sys.argv[3])
with open(path,'rb') as f:
    before=os.fstat(f.fileno())
    if before.st_size!=size or before.st_mtime_ns!=mtime:
        raise RuntimeError('Source changed since inventory')
    digest=hashlib.sha256();sent=0
    while True:
        block=f.read(1024*1024)
        if not block:break
        sys.stdout.buffer.write(block);digest.update(block);sent+=len(block)
    sys.stdout.buffer.flush()
    after=os.fstat(f.fileno());current=os.stat(path)
    for s in (after,current):
        if (s.st_size,s.st_mtime_ns,s.st_ino)!=(before.st_size,before.st_mtime_ns,before.st_ino):
            raise RuntimeError('Source changed during streaming')
    if sent!=size:raise RuntimeError('Incomplete source stream')
    print('MODSEQR_SOURCE '+json.dumps(dict(bytes=sent,sha256=digest.hexdigest())),file=sys.stderr)
'''

TYPES = {
    'read_id': pa.string(), 'chrom': pa.string(),
    'forward_read_position': pa.int64(), 'ref_position': pa.int64(),
    'ref_mod_strand': pa.string(), 'read_length': pa.int64(),
    'query_kmer': pa.string(), 'call_prob': pa.float64(),
    'call_code': pa.string(), 'base_qual': pa.int64(), 'flag': pa.int64(),
    'alignment_start': pa.int64(), 'alignment_end': pa.int64(),
    'canonical_base': pa.string(), 'inferred': pa.bool_(),
}


def atomic_json(path, value):
    tmp = path.with_name(path.name + '.tmp')
    with tmp.open('w') as f:
        json.dump(value, f, indent=2); f.write('\n'); f.flush(); os.fsync(f.fileno())
    os.replace(tmp, path)


def sha256(path):
    digest = hashlib.sha256()
    with path.open('rb') as f:
        for block in iter(lambda: f.read(8 * 1024**2), b''):
            digest.update(block)
    return digest.hexdigest()


def transform(batch, sample):
    """Match make_mod_archive coordinates, retaining extra fragment information."""
    table = pa.Table.from_batches([batch])
    if any(table[k].null_count for k in TYPES):
        raise ValueError('Missing required values in extracted calls')
    minus = pc.equal(table['ref_mod_strand'], '-')
    # A reverse-strand CpG at zero cannot be shifted to a valid reference dyad.
    table = table.filter(pc.invert(pc.and_(minus, pc.equal(table['ref_position'], 0))))
    minus = pc.equal(table['ref_mod_strand'], '-')
    plus = pc.equal(table['ref_mod_strand'], '+')
    cpg = pc.equal(table['query_kmer'], 'CG')
    start = pc.subtract(table['ref_position'], pc.cast(pc.and_(minus, cpg), pa.int64()))
    end = pc.add(table['ref_position'], pc.if_else(pc.and_(plus, cpg), 2, 1))
    valid = pc.and_(pc.or_(plus, minus), pc.and_(pc.greater_equal(start, 0), pc.greater(end, start)))
    valid = pc.and_(valid, pc.and_(pc.greater_equal(table['forward_read_position'], 0),
                                 pc.less(table['forward_read_position'], table['read_length'])))
    valid = pc.and_(valid, pc.and_(pc.greater_equal(table['call_prob'], 0), pc.less_equal(table['call_prob'], 1)))
    valid = pc.and_(valid, pc.and_(pc.not_equal(table['chrom'], '.'), pc.not_equal(table['read_id'], '')))
    if len(table) and not pc.all(valid).as_py():
        raise ValueError('Invalid mapped coordinates, read offsets, identities or probabilities')
    return pa.table({
        'sample_name': pa.repeat(pa.scalar(sample), len(table)),
        'read_id': table['read_id'], 'chrom': table['chrom'], 'start': start, 'end': end,
        'read_position': table['forward_read_position'], 'read_length': table['read_length'],
        'query_kmer': table['query_kmer'], 'call_prob': table['call_prob'],
        'call_code': table['call_code'], 'base_qual': table['base_qual'], 'flag': table['flag'],
        'read_start': table['alignment_start'], 'read_end': table['alignment_end'],
        'ref_position': table['ref_position'], 'ref_mod_strand': table['ref_mod_strand'],
        'canonical_base': table['canonical_base'], 'inferred': table['inferred'],
    })


def convert_tsv(stream, directory, sample, row_group=131072, shard_rows=8388608,
                min_free=50 * 1024**3, progress=None):
    reader = csv.open_csv(stream, read_options=csv.ReadOptions(block_size=4 * 1024**2, use_threads=False),
                          parse_options=csv.ParseOptions(delimiter='\t'),
                          convert_options=csv.ConvertOptions(column_types=TYPES, include_columns=list(TYPES),
                                                             strings_can_be_null=False))
    rows = extracted = discarded = 0
    pending = []
    buffered = shard_count = 0
    writer = None
    files = []
    path = None

    def close_shard():
        nonlocal writer, shard_count
        if writer is None:
            return
        writer.close(); writer = None
        with path.open('rb') as f:
            os.fsync(f.fileno())
        metadata = pq.read_metadata(path)
        if metadata.num_rows != shard_count:
            raise ValueError('Written CH3 row count mismatch')
        files.append(dict(file=path.name, rows=shard_count, bytes=path.stat().st_size, sha256=sha256(path)))
        shard_count = 0

    def write_group(table):
        nonlocal writer, path, shard_count, rows
        if shutil.disk_usage(directory).free < min_free:
            raise RuntimeError('Stopped at the configured free-space reserve')
        if writer is None:
            path = directory / f'{sample}-{len(files):05d}.ch3'
            if path.exists():
                raise FileExistsError(path)
            writer = pq.ParquetWriter(path, table.schema, compression='zstd', compression_level=3,
                                     write_statistics=True, use_dictionary=True)
        writer.write_table(table, row_group_size=row_group)
        shard_count += len(table); rows += len(table)
        if shard_count >= shard_rows:
            close_shard()
        if progress:
            progress(rows)

    try:
        for batch in reader:
            extracted += len(batch)
            table = transform(batch, sample)
            discarded += len(batch) - len(table)
            if not len(table):
                continue
            pending.append(table); buffered += len(table)
            if buffered >= row_group:
                joined = pa.concat_tables(pending)
                while len(joined) >= row_group:
                    write_group(joined.slice(0, row_group)); joined = joined.slice(row_group)
                pending = [joined] if len(joined) else []; buffered = len(joined)
        if buffered:
            write_group(pa.concat_tables(pending))
        close_shard()
    finally:
        if writer is not None:
            writer.close()
    if not rows:
        raise ValueError('No valid mapped modification calls; sample was not published')
    return dict(rows=rows, extracted_rows=extracted, invalid_reverse_zero_rows=discarded, files=files)


def sample_key(item):
    stem = Path(item['path']).stem
    safe = re.sub(r'[^A-Za-z0-9_.-]', '_', stem)[:100]
    suffix = hashlib.sha256(item['path'].encode()).hexdigest()[:10]
    return f"{item['group']}__{safe}__{suffix}"


def remove_incomplete(directory):
    def onerror(function, path, exception):
        # macOS may remove an AppleDouble sidecar alongside its data file,
        # after rmtree has already enumerated both directory entries.
        if not isinstance(exception[1], FileNotFoundError):
            raise exception[1]
    shutil.rmtree(directory, onerror=onerror)


def supervise_stream(stop, source, extract, feeder, progress, expected_bytes,
                     directory, min_free, max_log_bytes, stall_seconds, failure,
                     report, interval=1, report_interval=20):
    """Check failures independently of the potentially blocked Arrow reader."""
    previous = (progress['bytes'], progress['rows'])
    changed = reported = time.monotonic()
    try:
        while not stop.wait(interval):
            now = time.monotonic()
            current = (progress['bytes'], progress['rows'])
            if current != previous:
                previous, changed = current, now
            for name, process in [('source', source), ('modkit', extract)]:
                code = process.poll()
                if code is not None and code != 0:
                    raise RuntimeError(f'{name} exited with status {code}; see sample logs')
            if feeder.done():
                error = feeder.exception()
                if error is not None:
                    raise RuntimeError(f'BAM stream feeder failed: {error}') from error
                if progress['bytes'] != expected_bytes:
                    raise RuntimeError(f'Truncated BAM stream: received {progress["bytes"]} of {expected_bytes} bytes')
            if shutil.disk_usage(directory).free < min_free:
                raise RuntimeError('Stopped at the configured free-space reserve (watchdog)')
            for name in ('modkit-debug.log', 'modkit.log', 'source.log'):
                path = directory / name
                if path.exists() and path.stat().st_size >= max_log_bytes:
                    raise RuntimeError(f'Diagnostic log reached its size limit: {name}')
            if now - changed >= stall_seconds:
                raise RuntimeError(f'No BAM or CH3 progress for {stall_seconds:g} seconds')
            if now - reported >= report_interval:
                report()
                reported = now
    except Exception as error:
        failure.append(error)
        # Closing both child processes releases blocked pipe reads/writes.
        # Do not wait for the Arrow reader to return before stopping log growth.
        for process in (source, extract):
            if process.poll() is None:
                try:
                    process.kill()
                except ProcessLookupError:
                    pass


def run_sample(item, args, modkit_version):
    sample = sample_key(item)
    root = Path(args.output)
    final = root / 'samples' / sample
    work = root / 'incomplete' / sample
    settings = dict(version=VERSION, source=item, sample=sample, modkit=modkit_version,
                    row_group=args.row_group, shard_rows=args.shard_rows,
                    extraction=['--no-filtering', '--mapped-only', '--kmer-size', '2'],
                    primary_alignments_only=True, full_read_ids=True)
    if final.exists():
        done = json.loads((final / 'complete.json').read_text())
        if done['settings'] != settings:
            raise ValueError(f'Completed sample settings differ: {sample}')
        for record in done['files']:
            f = final / record['file']
            if f.stat().st_size != record['bytes'] or sha256(f) != record['sha256']:
                raise ValueError(f'Completed CH3 checksum mismatch: {f}')
        print(f'SKIP verified completed sample {sample}', flush=True)
        return done
    if work.exists():
        # Remove only our own incomplete run with exactly matching provenance.
        if json.loads((work / 'settings.json').read_text()) != settings:
            raise ValueError(f'Incomplete sample settings differ: {sample}')
        remove_incomplete(work)
    work.mkdir(parents=True)
    atomic_json(work / 'settings.json', settings)
    if shutil.disk_usage(root).free < args.min_free_gib * 1024**3:
        raise RuntimeError('Insufficient free space above reserve')
    argv = ['python3', '-c', REMOTE_READER, item['path'], str(item['bytes']), str(item['mtime_ns'])]
    if not args.local_input:
        argv = ['ssh', '-S', str(Path(args.socket).expanduser()), '-o', 'BatchMode=yes',
                '-o', 'ConnectTimeout=10', '-o', 'ServerAliveInterval=30', '-o', 'ServerAliveCountMax=3',
                args.host, shlex.join(argv)]
    command = [args.modkit, 'extract', 'calls', '-', '-', '--no-filtering', '--mapped-only',
               '--kmer-size', '2', '--threads', str(args.threads), '--queue-size', '100',
               '--suppress-progress', '--log-filepath', str(work / 'modkit-debug.log')]
    # A kernel-enforced file-size limit stops runaway diagnostics even between
    # watchdog polls. stdout remains a pipe, so CH3 output is not size-limited.
    import sys
    max_log_bytes = int(args.max_log_mib * 1024**2)
    command = [sys.executable, '-c', LIMIT_FILE_WRITES, str(max_log_bytes)] + command
    started = time.monotonic()
    progress_state = dict(bytes=0, rows=0)
    stop_monitor = threading.Event()

    def report():
        elapsed = time.monotonic() - started
        state = dict(sample=sample, source_bytes=item['bytes'], received_bytes=progress_state['bytes'],
                     output_rows=progress_state['rows'], elapsed_seconds=elapsed,
                     source_MiB_s=progress_state['bytes'] / 1024**2 / elapsed,
                     status='running')
        atomic_json(root / 'progress.json', state)
        print(f"{sample}: {100*state['received_bytes']/item['bytes']:.2f}% streamed, "
              f"{state['output_rows']:,} rows, {state['source_MiB_s']:.1f} MiB/s", flush=True)

    remote_log = (work / 'source.log').open('w')
    extract_log = (work / 'modkit.log').open('w')
    source = subprocess.Popen(argv, stdout=subprocess.PIPE, stderr=remote_log)
    extract = subprocess.Popen(command, stdin=subprocess.PIPE, stdout=subprocess.PIPE, stderr=extract_log)

    def feed():
        digest = hashlib.sha256()
        try:
            while True:
                block = source.stdout.read(1024**2)
                if not block:
                    break
                extract.stdin.write(block); digest.update(block); progress_state['bytes'] += len(block)
        finally:
            try:
                extract.stdin.close()
            finally:
                source.stdout.close()
        return digest.hexdigest()

    executor = concurrent.futures.ThreadPoolExecutor(max_workers=1)
    feeder = executor.submit(feed)
    failure = []
    watcher = threading.Thread(target=supervise_stream, args=(
        stop_monitor, source, extract, feeder, progress_state, item['bytes'], work,
        args.min_free_gib * 1024**3, max_log_bytes, args.stall_seconds, failure, report), daemon=True)
    watcher.start()
    print(f"START {sample}: {item['bytes']/1e9:.2f} GB source", flush=True)
    try:
        result = convert_tsv(extract.stdout, work, sample, args.row_group, args.shard_rows,
                             args.min_free_gib * 1024**3,
                             lambda rows: progress_state.update(rows=rows))
        if failure:
            raise failure[0]
        digest = feeder.result(timeout=120)
        source_code = source.wait(timeout=120); extract_code = extract.wait(timeout=120)
        remote_log.flush(); extract_log.flush()
        if source_code or extract_code:
            raise RuntimeError(f'Upstream failure: source={source_code}, modkit={extract_code}')
        records = [json.loads(s.split(' ', 1)[1]) for s in (work / 'source.log').read_text().splitlines()
                   if s.startswith('MODSEQR_SOURCE ')]
        if len(records) != 1 or records[0] != dict(bytes=progress_state['bytes'], sha256=digest):
            raise ValueError('Source and received stream digests differ')
        if progress_state['bytes'] != item['bytes']:
            raise ValueError('Incomplete BAM byte stream')
        # Streaming mode's final counters are in the file logger in modkit 0.4.5.
        # Read only its tail; diagnostics can be large on poorly tagged BAMs.
        with (work / 'modkit-debug.log').open('rb') as f:
            f.seek(max(0, os.fstat(f.fileno()).st_size - 65536))
            log_text = f.read().decode('utf-8', errors='replace')
        failed = re.findall(r'failed ~?([\d,]+) reads', log_text)
        if not failed or any(int(n.replace(',', '')) for n in failed):
            raise ValueError('Missing modkit failure count or rejected malformed reads; inspect logs')
        stop_monitor.set(); watcher.join()
        if failure:
            raise failure[0]
        result.update(settings=settings, source_sha256=digest, source_bytes=progress_state['bytes'],
                      seconds=time.monotonic()-started, modkit_summary=log_text)
        atomic_json(work / 'complete.json', result)
        final.parent.mkdir(parents=True, exist_ok=True)
        os.rename(work, final)
        print(f"COMPLETE {sample}: {result['rows']:,} rows in {result['seconds']/60:.1f} min", flush=True)
        return result
    except Exception as error:
        stop_monitor.set(); watcher.join()
        reason = failure[0] if failure else error
        diagnostic = dict(status='failed', sample=sample, error=str(reason),
                          received_bytes=progress_state['bytes'], output_rows=progress_state['rows'])
        print('FAILED ' + json.dumps(diagnostic), flush=True)
        try:
            atomic_json(root / 'progress.json', diagnostic)
            atomic_json(work / 'failure.json', diagnostic)
        except OSError:
            pass  # The independent worker log still records a full-disk failure.
        if reason is not error:
            raise RuntimeError(str(reason)) from error
        raise
    finally:
        stop_monitor.set(); watcher.join(timeout=5)
        for process in (source, extract):
            if process.poll() is None:
                process.terminate()
                try:
                    process.wait(timeout=10)
                except subprocess.TimeoutExpired:
                    process.kill(); process.wait()
        executor.shutdown(wait=True, cancel_futures=True)
        remote_log.close(); extract_log.close(); extract.stdout.close()


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument('--manifest', required=True)
    parser.add_argument('--output', required=True)
    parser.add_argument('--host', default='jth54@bb.ls.byu.edu')
    parser.add_argument('--socket', default='~/.ssh/modseqr-bb.sock')
    parser.add_argument('--groups', nargs='+', default=['blood', 'cfDNA', 'HEK', 'neurons', 'sperm'])
    parser.add_argument('--modkit', default='modkit')
    parser.add_argument('--threads', type=int, default=4)
    parser.add_argument('--row-group', type=int, default=131072)
    parser.add_argument('--shard-rows', type=int, default=8388608)
    parser.add_argument('--min-free-gib', type=float, default=50)
    parser.add_argument('--max-log-mib', type=float, default=256,
                        help='Stop a sample before any diagnostic log exceeds this size')
    parser.add_argument('--stall-seconds', type=float, default=300,
                        help='Stop if neither BAM input nor CH3 output advances for this long')
    parser.add_argument('--limit', type=int)
    parser.add_argument('--wait-lock', action='store_true', help='Wait for an active conversion using this output directory')
    parser.add_argument('--local-input', action='store_true', help='For local BAM validation fixtures only')
    args = parser.parse_args()
    if args.row_group < 1 or args.shard_rows < args.row_group or args.shard_rows % args.row_group:
        parser.error('Shard rows must be a positive multiple of row-group rows')
    if args.threads < 1 or args.min_free_gib < 0:
        parser.error('Invalid thread count or disk reserve')
    if not (args.max_log_mib > 0 and args.max_log_mib < float('inf') and
            args.stall_seconds > 0 and args.stall_seconds < float('inf')):
        parser.error('Log limit and stall timeout must be finite and positive')
    root = Path(args.output); root.mkdir(parents=True, exist_ok=True)
    # flock prevents concurrent writers; no permanent lock ownership on a crash.
    import fcntl
    with (root / 'worker.lock').open('a') as lock:
        if args.wait_lock:
            print('Waiting for the active conversion to release the output directory', flush=True)
        fcntl.flock(lock, fcntl.LOCK_EX if args.wait_lock else fcntl.LOCK_EX | fcntl.LOCK_NB)
        items = json.loads(Path(args.manifest).read_text())
        items = [i for i in items if i['group'] in args.groups and i['path'].endswith('.bam')]
        excluded = [i for i in items if i.get('excluded_reason')]
        items = [i for i in items if not i.get('excluded_reason')]
        order = {g: n for n, g in enumerate(args.groups)}
        items.sort(key=lambda i: (order[i['group']], i['bytes'], i['path']))
        if args.limit is not None:
            items = items[:args.limit]
        if not items:
            raise ValueError('No selected BAM inputs')
        version = subprocess.check_output([args.modkit, '--version'], text=True).strip()
        atomic_json(root / 'queue.json', dict(items=items, excluded=excluded, args=vars(args), modkit=version))
        for item in excluded:
            print(f"FLAGGED {item['path']}: {item['excluded_reason']}", flush=True)
        completed = []
        for item in items:
            result = run_sample(item, args, version)
            completed.append(dict(sample=result['settings']['sample'], rows=result['rows']))
            atomic_json(root / 'completed-this-run.json', completed)
        atomic_json(root / 'progress.json', dict(status='complete_with_exclusions' if excluded else 'complete',
                                                samples=len(completed), excluded=excluded))


if __name__ == '__main__':
    main()

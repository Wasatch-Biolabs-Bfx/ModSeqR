"""Coordinate two existing stream-bam-to-ch3 workers with verified publication.

Usage: python3 run-dual-stream.py --config private-job-config.json
The config supplies manifest, output, control, host and socket paths, plus
optional main_handoff and pilot records for adopting already-running work.
"""
import argparse
from collections import deque
import concurrent.futures
import copy
import fcntl
import hashlib
import importlib.util
import json
import os
from pathlib import Path
import signal
import subprocess
import sys
import threading
import time

CONVERTER = Path(__file__).with_name('stream-bam-to-ch3.py')
spec = importlib.util.spec_from_file_location('stream_ch3', CONVERTER)
stream = importlib.util.module_from_spec(spec)
spec.loader.exec_module(stream)


def alive(pid):
    try:
        os.kill(pid, 0)
        return True
    except ProcessLookupError:
        return False


def publish(source, root, item):
    """Read back every shard before publishing; never overwrite a sample."""
    key = stream.sample_key(item)
    done = json.loads((source / 'complete.json').read_text())
    if done['settings']['source'] != item or done['settings']['sample'] != key:
        raise ValueError('Sample provenance differs')
    for record in done['files']:
        path = source / record['file']
        if path.parent != source or path.is_symlink():
            raise ValueError('Unexpected shard path')
        if path.stat().st_size != record['bytes'] or stream.sha256(path) != record['sha256']:
            raise ValueError('Shard checksum differs: ' + str(path))
    destination = root / 'samples' / key
    destination.parent.mkdir(parents=True, exist_ok=True)
    if destination.exists():
        raise FileExistsError(destination)
    os.rename(source, destination)
    return dict(sample=key, rows=done['rows'], source_bytes=item['bytes'])


class Queue:
    def __init__(self, items):
        keys = [stream.sample_key(i) for i in items]
        if len(keys) != len(set(keys)):
            raise ValueError('Duplicate samples in queue')
        self.items = deque(items)
        self.lock = threading.Lock()
        self.failed = False
        self.states = {}
        self.completed = []

    def take(self):
        with self.lock:
            return self.items.popleft() if self.items and not self.failed else None

    def update(self, worker, **state):
        with self.lock:
            self.states[worker] = state
            if state.get('status') == 'failed':
                self.failed = True

    def snapshot(self):
        with self.lock:
            return dict(failed=self.failed, pending=len(self.items),
                        workers=copy.deepcopy(self.states), completed=list(self.completed))


def handoff(config, root, control):
    """Stop the old sequential queue only after its current sample is published."""
    record = config.get('main_handoff')
    marker = control / 'handoff-complete.json'
    if not record or marker.exists():
        return
    pid = record['pid']
    complete = root / 'samples' / record['sample'] / 'complete.json'
    print('WAITING_FOR_CURRENT_SAMPLE', record['sample'], flush=True)
    while not complete.exists():
        if not alive(pid):
            raise RuntimeError('Original worker exited before publishing its sample')
        time.sleep(2)
    if alive(pid):
        command = subprocess.check_output(['ps', '-p', str(pid), '-o', 'command='], text=True)
        if record['command_marker'] not in command or os.getpgid(pid) != pid:
            raise RuntimeError('Original worker identity changed; refusing to stop it')
        # The old worker may already have started its next sample. Its bounded
        # partial output is retained and will be retried by the new queue.
        os.killpg(pid, signal.SIGTERM)
        deadline = time.monotonic() + 10
        while time.monotonic() < deadline:
            try:
                os.killpg(pid, 0)
            except ProcessLookupError:
                break
            time.sleep(.2)
        else:
            try:
                os.killpg(pid, signal.SIGKILL)
            except ProcessLookupError:
                pass
            time.sleep(1)
        states = subprocess.check_output(['ps', '-axo', 'pgid=,stat='], text=True)
        if any(int(row.split()[0]) == pid and not row.split()[1].startswith('Z')
               for row in states.splitlines() if row.strip()):
            raise RuntimeError('Old process group has not stopped; refusing handoff')
    stream.atomic_json(marker, dict(time=time.time(), sample=record['sample']))
    print('HANDOFF_COMPLETE', record['sample'], flush=True)


def worker(number, queue, config, root, control):
    name = f'worker-{number}'
    work = root / 'dual-workers' / name
    work.mkdir(parents=True, exist_ok=True)
    pilot = config.get('pilot') if number == 2 else None
    try:
        if pilot:
            queue.update(name, status='finishing_existing_sample', sample=pilot['sample'],
                         progress_file=pilot['progress_file'])
            marker = Path(pilot['completion_file'])
            while not marker.exists():
                if not alive(pilot['pid']):
                    # Allow a final marker write just before process exit.
                    if not marker.exists():
                        raise RuntimeError('Existing second worker failed; inspect its log')
                if queue.snapshot()['failed']:
                    return  # The independently running pilot can still finish.
                time.sleep(2)
            report = json.loads(marker.read_text())
            if report['sample'] != pilot['sample']:
                raise RuntimeError('Pilot completion identity mismatch')
            completed = root / 'samples' / pilot['sample'] / 'complete.json'
            if not completed.exists():
                raise RuntimeError('Pilot was not published into the main collection')
        while True:
            item = queue.take()
            if item is None:
                queue.update(name, status='idle')
                return
            key = stream.sample_key(item)
            with (root / 'sample-locks' / (key + '.lock')).open('a') as lock:
                fcntl.flock(lock, fcntl.LOCK_EX | fcntl.LOCK_NB)
                destination = root / 'samples' / key
                if destination.exists():
                    raise RuntimeError('Queued sample unexpectedly already published: ' + key)
                # Adopt an interrupted sample left by the sequential worker,
                # so the converter's provenance-aware restart can clean it up.
                old = root / 'incomplete' / key
                target = work / 'incomplete' / key
                if old.exists():
                    settings = json.loads((old / 'settings.json').read_text())
                    if settings['source'] != item or target.exists():
                        raise RuntimeError('Conflicting incomplete sample')
                    target.parent.mkdir(parents=True, exist_ok=True)
                    os.rename(old, target)
                manifest = control / (name + '-current.json')
                stream.atomic_json(manifest, [item])
                queue.update(name, status='converting', sample=key, progress_file=str(work / 'progress.json'))
                command = [sys.executable, '-u', str(CONVERTER), '--manifest', str(manifest),
                           '--output', str(work), '--host', config['host'], '--socket', config['socket'],
                           '--threads', str(config.get('threads_per_worker', 4)),
                           '--min-free-gib', str(config.get('min_free_gib', 50)),
                           '--max-log-mib', str(config.get('max_log_mib', 256)),
                           '--stall-seconds', str(config.get('stall_seconds', 300))]
                with (control / (name + '.log')).open('ab', buffering=0) as log:
                    subprocess.run(command, stdout=log, stderr=subprocess.STDOUT, check=True)
                queue.update(name, status='verifying', sample=key)
                result = publish(work / 'samples' / key, root, item)
                with queue.lock:
                    queue.completed.append(result)
                print('PUBLISHED', name, key, flush=True)
    except Exception as error:
        queue.update(name, status='failed', error=str(error))
        print('WORKER_FAILED', name, repr(error), flush=True)


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument('--config', required=True)
    args = parser.parse_args()
    config = json.loads(Path(args.config).read_text())
    root, control = Path(config['output']), Path(config['control'])
    control.mkdir(parents=True, exist_ok=True)
    # Prevent two coordinators, including during the live-worker handoff.
    with (control / 'coordinator.lock').open('a') as coordinator:
        fcntl.flock(coordinator, fcntl.LOCK_EX | fcntl.LOCK_NB)
        handoff(config, root, control)
        with (root / 'worker.lock').open('a') as lock:
            fcntl.flock(lock, fcntl.LOCK_EX | fcntl.LOCK_NB)
            items = json.loads(Path(config['manifest']).read_text())
            selected = [i for i in items if i['path'].endswith('.bam') and not i.get('excluded_reason')]
            excluded = [i for i in items if i.get('excluded_reason')]
            # Existing completions were checksummed before publication. Check
            # their identity and size here without rereading the entire cohort.
            pending, existing = [], []
            pilot_key = config.get('pilot', {}).get('sample')
            for item in selected:
                key = stream.sample_key(item)
                completed = root / 'samples' / key / 'complete.json'
                if completed.exists():
                    done = json.loads(completed.read_text())
                    if done['settings']['source'] != item:
                        raise RuntimeError('Existing sample provenance differs')
                    for f in done['files']:
                        if (completed.parent / f['file']).stat().st_size != f['bytes']:
                            raise RuntimeError('Existing shard size differs')
                    existing.append(key)
                elif key != pilot_key:
                    pending.append(item)
            pending.sort(key=lambda i: (i['bytes'], i['path']))
            queue = Queue(pending)
            (root / 'sample-locks').mkdir(exist_ok=True)
            stream.atomic_json(control / 'queue.json', dict(items=pending, existing=existing,
                                                          pilot=pilot_key, excluded=excluded, config=config))
            def report(final=False):
                status = queue.snapshot()
                status.update(updated=time.time(), status=('failed' if status['failed'] else
                              'complete' if final else 'running_dual'), existing_samples=len(existing),
                              total_eligible=len(selected), excluded=excluded)
                for state in status['workers'].values():
                    path = state.get('progress_file')
                    if path and Path(path).exists():
                        try:
                            progress = json.loads(Path(path).read_text())
                            if progress.get('sample') == state.get('sample'):
                                state['progress'] = progress
                        except (OSError, ValueError):
                            pass
                stream.atomic_json(control / 'status.json', status)
                try:
                    stream.atomic_json(root / 'progress.json', status)
                except OSError as error:
                    # Workers independently enforce the disk reserve; keep the
                    # local control record available if the external disk fills.
                    print('PROGRESS_WRITE_FAILED', repr(error), flush=True)
            with concurrent.futures.ThreadPoolExecutor(max_workers=2) as executor:
                futures = [executor.submit(worker, n, queue, config, root, control) for n in (1, 2)]
                while not all(f.done() for f in futures):
                    report()
                    concurrent.futures.wait(futures, timeout=5)
                for future in futures:
                    future.result()
            report(final=True)
            if queue.failed:
                raise RuntimeError('A worker failed; remaining queue retained for retry')


if __name__ == '__main__':
    main()

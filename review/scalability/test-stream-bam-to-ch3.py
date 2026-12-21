"""Small correctness and failure tests; no server or real data required."""
import importlib.util
import io
import json
from pathlib import Path
import subprocess
import sys
import tempfile
import threading
from types import SimpleNamespace
import unittest
from concurrent.futures import Future
from unittest import mock

import pyarrow as pa
import pyarrow.parquet as pq

spec = importlib.util.spec_from_file_location('stream_ch3', Path(__file__).with_name('stream-bam-to-ch3.py'))
stream = importlib.util.module_from_spec(spec)
spec.loader.exec_module(stream)


def records():
    values = dict(read_id=['full-uuid-1','full-uuid-2','full-uuid-3','full-uuid-4'],
                  chrom=['chr1']*4, forward_read_position=[1,2,3,4],
                  ref_position=[0,11,20,0], ref_mod_strand=['+','-','+','-'],
                  read_length=[100]*4, query_kmer=['CG','CG','CA','CG'],
                  call_prob=[.4,.9,.99,.5],call_code=['m','h','-','m'],
                  base_qual=[10]*4,flag=[0,16,0,16],alignment_start=[0]*4,
                  alignment_end=[100]*4,canonical_base=['C']*4,inferred=[False]*4)
    return pa.record_batch({k:pa.array(values[k],type=t) for k,t in stream.TYPES.items()})


class StreamTests(unittest.TestCase):
    def test_incomplete_cleanup_tolerates_vanishing_sidecar_only(self):
        def vanished(directory, onerror):
            onerror(None, str(directory / '._source.log'), (FileNotFoundError, FileNotFoundError(), None))
        with mock.patch.object(stream.shutil, 'rmtree', side_effect=vanished):
            stream.remove_incomplete(Path('unused-fixture'))
        def denied(directory, onerror):
            onerror(None, str(directory / 'source.log'), (PermissionError, PermissionError(), None))
        with mock.patch.object(stream.shutil, 'rmtree', side_effect=denied):
            with self.assertRaises(PermissionError): stream.remove_incomplete(Path('unused-fixture'))

    def test_sample_success_and_runaway_log_never_publishes_partial(self):
        batch = records()
        lines = ['\t'.join(batch.schema.names)]
        for row in batch.to_pylist():
            lines.append('\t'.join(str(row[k]).lower() if isinstance(row[k], bool) else str(row[k]) for k in batch.schema.names))
        tsv = '\n'.join(lines) + '\n'
        for runaway in (False, True):
            with self.subTest(runaway=runaway), tempfile.TemporaryDirectory() as tmp:
                root = Path(tmp)
                source = root / 'source.bam'; source.write_bytes(b'fake source bytes')
                fake = root / 'fake-modkit'
                body = ('while True: f.write("error" * 1000); f.flush()' if runaway else
                        'f.write("failed 0 reads\\n"); f.close()')
                fake.write_text(f'#!{sys.executable}\nimport sys\nsys.stdin.buffer.read()\nsys.stdout.write({tsv!r})\nsys.stdout.flush()\nf=open(sys.argv[sys.argv.index("--log-filepath")+1],"w")\n' + body + '\n')
                fake.chmod(0o755)
                args = SimpleNamespace(output=str(root / 'out'), row_group=1, shard_rows=2,
                                       min_free_gib=0, max_log_mib=.01, stall_seconds=2,
                                       local_input=True, modkit=str(fake), threads=1)
                (root / 'out').mkdir()
                s = source.stat()
                item = dict(group='test', path=str(source), bytes=s.st_size, mtime_ns=s.st_mtime_ns)
                if runaway:
                    with self.assertRaises(RuntimeError): stream.run_sample(item, args, 'fixture')
                    self.assertEqual(list((root / 'out').glob('samples/*/complete.json')), [])
                    self.assertEqual(json.loads((root / 'out/progress.json').read_text())['status'], 'failed')
                    log = next((root / 'out/incomplete').glob('*/modkit-debug.log'))
                    self.assertLessEqual(log.stat().st_size, int(.01 * 1024**2))
                else:
                    result = stream.run_sample(item, args, 'fixture')
                    self.assertEqual(result['rows'], 3)
                    self.assertEqual(result['source_sha256'], stream.sha256(source))
                    self.assertEqual(len(list((root / 'out').glob('samples/*/complete.json'))), 1)

    def test_watchdog_unblocks_stalled_children(self):
        cases = ('stall', 'source_failure', 'short_stream', 'feeder_failure', 'low_space', 'log_limit', 'report_failure')
        for case in cases:
            with self.subTest(case=case), tempfile.TemporaryDirectory() as tmp:
                directory = Path(tmp)
                children = [subprocess.Popen([sys.executable, '-c', 'import time; time.sleep(60)']) for _ in range(2)]
                future = Future()
                failure = []
                free = 1000000
                report = lambda: None
                if case == 'source_failure':
                    children[0].kill(); children[0].wait()
                elif case == 'short_stream':
                    future.set_result('digest')
                elif case == 'feeder_failure':
                    future.set_exception(BrokenPipeError('test broken pipe'))
                elif case == 'low_space':
                    free = 0
                elif case == 'log_limit':
                    (directory / 'modkit-debug.log').write_bytes(b'x' * 1024)
                elif case == 'report_failure':
                    def report():
                        raise OSError('test failed progress write')
                stop = threading.Event()
                try:
                    with mock.patch.object(stream.shutil, 'disk_usage', return_value=type('Usage', (), {'free': free})()):
                        watcher = threading.Thread(target=stream.supervise_stream, args=(
                            stop, *children, future, {'bytes': 0, 'rows': 0}, 100, directory,
                            1, 1024, .1, failure, report), kwargs={'interval': .01, 'report_interval': .02})
                        watcher.start(); watcher.join(timeout=3)
                        self.assertFalse(watcher.is_alive())
                        self.assertEqual(len(failure), 1)
                        for child in children:
                            self.assertNotEqual(child.wait(timeout=3), 0)
                finally:
                    stop.set()
                    for child in children:
                        if child.poll() is None: child.kill()
                        child.wait()

    def test_kernel_log_limit_does_not_limit_stdout_pipe(self):
        with tempfile.TemporaryDirectory() as tmp:
            path = Path(tmp) / 'debug.log'
            code = 'import sys; sys.stdout.buffer.write(b"x"*8192); sys.stdout.flush(); open(sys.argv[1],"wb").write(b"y"*8192)'
            p = subprocess.run([sys.executable, '-c', stream.LIMIT_FILE_WRITES, '1024',
                                sys.executable, '-c', code, str(path)], capture_output=True)
            self.assertNotEqual(p.returncode, 0)
            self.assertEqual(len(p.stdout), 8192)
            self.assertLessEqual(path.stat().st_size, 1024)

    def test_coordinates_and_fragment_identity(self):
        table = stream.transform(records(), 'sample')
        self.assertEqual(table['start'].to_pylist(), [0,10,20])
        self.assertEqual(table['end'].to_pylist(), [2,12,21])
        self.assertEqual(table['read_position'].to_pylist(), [1,2,3])
        self.assertEqual(table['read_id'].to_pylist(), ['full-uuid-1','full-uuid-2','full-uuid-3'])
        self.assertEqual(table['call_prob'].to_pylist(), [.4,.9,.99])

    def test_reject_invalid_probability(self):
        batch=records();i=batch.schema.get_field_index('call_prob')
        for bad in (1.1,float('nan'),-0.1):
            changed=batch.set_column(i,'call_prob',pa.array([bad,.9,.99,.5]))
            with self.assertRaises(ValueError):stream.transform(changed,'sample')

    def test_bounded_shards_and_exact_rows(self):
        batch=records();columns=batch.schema.names
        lines=['\t'.join(columns)]
        for row in batch.to_pylist():
            lines.append('\t'.join(str(row[k]).lower() if isinstance(row[k],bool) else str(row[k]) for k in columns))
        data=('\n'.join(lines)+'\n').encode()
        with tempfile.TemporaryDirectory() as tmp:
            result=stream.convert_tsv(io.BytesIO(data),Path(tmp),'sample',row_group=1,shard_rows=2,min_free=0)
            self.assertEqual(result['rows'],3)
            self.assertEqual(result['invalid_reverse_zero_rows'],1)
            self.assertEqual([r['rows'] for r in result['files']],[2,1])
            for record in result['files']:
                self.assertEqual(stream.sha256(Path(tmp)/record['file']),record['sha256'])
                self.assertEqual(pq.read_metadata(Path(tmp)/record['file']).num_rows,record['rows'])
            with tempfile.TemporaryDirectory() as full:
                with self.assertRaisesRegex(RuntimeError,'free-space reserve'):
                    stream.convert_tsv(io.BytesIO(data),Path(full),'sample',row_group=1,shard_rows=2,min_free=10**30)
                self.assertEqual(list(Path(full).glob('*.ch3')),[])

    def test_source_fingerprint_and_digest(self):
        with tempfile.TemporaryDirectory() as tmp:
            path=Path(tmp)/'source';path.write_bytes(b'example source\x00'*1000);s=path.stat()
            command=['python3','-c',stream.REMOTE_READER,str(path),str(s.st_size),str(s.st_mtime_ns)]
            result=subprocess.run(command,capture_output=True,check=True)
            self.assertEqual(result.stdout,path.read_bytes())
            report=json.loads(result.stderr.decode().split('MODSEQR_SOURCE ')[1])
            self.assertEqual(report,dict(bytes=s.st_size,sha256=stream.sha256(path)))
            command[-1]=str(s.st_mtime_ns-1)
            failed=subprocess.run(command,capture_output=True)
            self.assertNotEqual(failed.returncode,0)
            self.assertEqual(failed.stdout,b'')


if __name__=='__main__':unittest.main()

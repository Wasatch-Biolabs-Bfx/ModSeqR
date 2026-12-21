"""Queue ownership and verified-publication tests without SSH or sequencing data."""
import concurrent.futures
import hashlib
import importlib.util
import json
from pathlib import Path
import tempfile
import threading
import time
import unittest
from unittest import mock

spec = importlib.util.spec_from_file_location('dual', Path(__file__).with_name('run-dual-stream.py'))
dual = importlib.util.module_from_spec(spec)
spec.loader.exec_module(dual)


def item(n):
    return dict(path=f'/fixture/sample{n}.bam', group='test', bytes=4, mtime_ns=1)


def fixture(root, value):
    key = dual.stream.sample_key(value)
    source = root / 'samples' / key
    source.mkdir(parents=True)
    (source / 'data.ch3').write_bytes(b'data')
    (source / 'complete.json').write_text(json.dumps(dict(
        settings=dict(source=value, sample=key), rows=1,
        files=[dict(file='data.ch3', bytes=4, sha256=hashlib.sha256(b'data').hexdigest())])))
    return source


class DualTests(unittest.TestCase):
    def test_dual_workers_assign_once_and_publish(self):
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp) / 'output'; root.mkdir()
            (root / 'sample-locks').mkdir()
            control = Path(tmp) / 'control'; control.mkdir()
            queue = dual.Queue([item(n) for n in range(8)])
            mutex = threading.Lock()
            active = peak = 0
            def conversion(command, **kwargs):
                nonlocal active, peak
                value, = json.loads(Path(command[command.index('--manifest') + 1]).read_text())
                destination = Path(command[command.index('--output') + 1])
                with mutex:
                    active += 1; peak = max(peak, active)
                time.sleep(.02)
                fixture(destination, value)
                with mutex: active -= 1
            with mock.patch.object(dual.subprocess, 'run', side_effect=conversion):
                with concurrent.futures.ThreadPoolExecutor(max_workers=2) as pool:
                    futures = [pool.submit(dual.worker, n, queue, {'host':'unused','socket':'unused'}, root, control) for n in (1,2)]
                    for f in futures: f.result()
            self.assertFalse(queue.failed)
            self.assertEqual(peak, 2)
            self.assertEqual(len(queue.completed), 8)
            self.assertEqual(len(list((root / 'samples').glob('*/complete.json'))), 8)
            self.assertEqual(len({r['sample'] for r in queue.completed}), 8)

    def test_failure_stops_new_assignments(self):
        queue = dual.Queue([item(1), item(2)])
        self.assertEqual(queue.take(), item(1))
        queue.update('worker-1', status='failed', error='fixture')
        self.assertIsNone(queue.take())
        self.assertEqual(queue.snapshot()['pending'], 1)
        with self.assertRaises(ValueError): dual.Queue([item(1), item(1)])

    def test_tampered_shard_and_collision_preserve_staging(self):
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            source = fixture(root / 'staging', item(1))
            (source / 'data.ch3').write_bytes(b'evil')
            with self.assertRaises(ValueError): dual.publish(source, root / 'output', item(1))
            self.assertTrue(source.exists())
            (source / 'data.ch3').write_bytes(b'data')
            destination = root / 'output/samples' / dual.stream.sample_key(item(1))
            destination.mkdir(parents=True)
            with self.assertRaises(FileExistsError): dual.publish(source, root / 'output', item(1))
            self.assertTrue(source.exists())


if __name__ == '__main__': unittest.main()

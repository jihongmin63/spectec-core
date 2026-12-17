"""Small failure-mode checks; no measurement jobs or snapshot assembly."""
import importlib.util
import json
import hashlib
from pathlib import Path
import tempfile
import unittest
from unittest.mock import patch

import assemble_builtin_evaluation as assembly

PREPARE = (Path(__file__).resolve().parents[2]
           / 'sweeps/builtin-rules-20261215/code/prepare_measurements.py')
spec = importlib.util.spec_from_file_location('prepare_builtin_measurements', PREPARE)
prepare = importlib.util.module_from_spec(spec)
spec.loader.exec_module(prepare)


def feed(symbol, slice_hash, trs_hash):
    return dict(symbol=symbol, slice_sha256=slice_hash, trs_sha256=trs_hash,
                rules=1, trs_status='OK')


class MeasurementIntegrationTest(unittest.TestCase):
    def test_unique_rows_rejects_collapsed_input(self):
        rows = [dict(symbol='a'), dict(symbol='a')]
        with self.assertRaises(ValueError):
            assembly.unique_rows(rows, 'symbol')
        with self.assertRaises(ValueError):
            prepare.unique_rows(rows, 'symbol')

    def test_plan_rejects_false_change_and_bad_group(self):
        before = [feed('a', 'old-a', 'old-trs-a'), feed('b', 'same-b', 'same-trs-b')]
        after = [feed('a', 'new-a', 'old-trs-a'), feed('b', 'same-b', 'same-trs-b')]
        changes = [dict(symbol='a', ctrs_changed=True, trs_changed=False),
                   dict(symbol='b', ctrs_changed=False, trs_changed=False)]
        expected = prepare.validate_feed_plan(before, after, changes,
                                              {'a': ['a'], 'b': ['b']}, count=2)
        self.assertEqual(expected, {'a'})
        with self.assertRaises(AssertionError):
            prepare.validate_feed_plan(before, after,
                                       [dict(changes[0], ctrs_changed=False), changes[1]],
                                       {'a': ['a'], 'b': ['b']}, count=2)
        with self.assertRaises(AssertionError):
            prepare.validate_feed_plan(before, after, changes,
                                       {'a': ['a', 'b']}, count=2)
        with self.assertRaises(AssertionError):
            prepare.validate_feed_plan(before, after, changes,
                                       {'a': ['a', 'a'], 'b': ['b']}, count=2)

    def test_preparer_preflights_both_destinations(self):
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            stage = root / 'stage'
            stage.mkdir()
            (stage / 'termination').mkdir()
            (stage / 'confluence').mkdir()
            (root / 'confluence').mkdir()
            with self.assertRaises(AssertionError):
                prepare.publish_runs(stage, root)
            self.assertFalse((root / 'termination').exists())
            self.assertTrue((stage / 'termination').exists())

    def test_preparer_publishes_both_staged_runs(self):
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            stage = root / 'stage'
            stage.mkdir()
            for mode in ('termination', 'confluence'):
                (stage / mode).mkdir()
                (stage / mode / 'config.json').write_text('final path')
            prepare.publish_runs(stage, root)
            for mode in ('termination', 'confluence'):
                self.assertEqual((root / mode / 'config.json').read_text(), 'final path')

    def test_external_tool_inventory_has_checker_and_runtime_hashes(self):
        inventory = prepare.external_tool_hashes()
        paths = {row['path'] for row in inventory}
        for path in ('spectec/tools/aprove/aprove.jar', 'spectec/tools/maude/maude',
                     '/usr/bin/python3', '/usr/bin/java', '/bin/sh'):
            self.assertIn(path, paths)
        self.assertTrue(all(len(row['sha256']) == 64 for row in inventory))

    def test_assembler_failure_leaves_no_snapshot(self):
        with tempfile.TemporaryDirectory() as tmp:
            target = Path(tmp) / 'snapshot'
            with patch.object(assembly, 'assemble', side_effect=RuntimeError('bad rows')):
                with self.assertRaisesRegex(RuntimeError, 'bad rows'):
                    assembly.main(target)
            self.assertFalse(target.exists())

    def test_assembler_checks_static_and_external_hashes(self):
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            run = root / 'run'
            (run / 'termination').mkdir(parents=True)
            static = root / 'static.txt'
            external = root / 'tool.bin'
            static.write_text('input')
            external.write_bytes(b'tool')
            digest = lambda p: hashlib.sha256(p.read_bytes()).hexdigest()
            manifest = {'files': [{'path': 'static.txt', 'sha256': digest(static)}],
                        'external_tools': [{'path': str(external), 'sha256': digest(external)}]}
            (run / 'termination/manifest.json').write_text(json.dumps(manifest))
            with patch.object(assembly, 'ROOT', root), patch.object(assembly, 'RUN', run):
                assembly.check_run_manifest('termination')
                external.write_bytes(b'changed')
                with self.assertRaises(AssertionError):
                    assembly.check_run_manifest('termination')


if __name__ == '__main__':
    unittest.main()

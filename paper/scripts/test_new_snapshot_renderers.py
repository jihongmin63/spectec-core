"""Renderer compatibility with a new measurement snapshot and the published one."""
import contextlib
import csv
import hashlib
import io
import json
from pathlib import Path
import shutil
import tempfile
import unittest

import render_confluence_figures as crc
import render_verification_figures as termination
import summarize_evaluation_scope as scope


BASE = Path(__file__).resolve().parents[1] / 'data/evaluation-2026-12-15'


def sha(path):
    return hashlib.sha256(path.read_bytes()).hexdigest()


def replace_rows(path, update):
    with path.open(newline='') as stream:
        reader = csv.DictReader(stream, delimiter='\t')
        fields, rows = reader.fieldnames, list(reader)
    for row in rows:
        update(row)
    with path.open('w', newline='') as stream:
        writer = csv.DictWriter(stream, fieldnames=fields, delimiter='\t', lineterminator='\n')
        writer.writeheader()
        writer.writerows(rows)


class NewSnapshotRenderersTest(unittest.TestCase):
    def setUp(self):
        self.tmp = tempfile.TemporaryDirectory()
        self.addCleanup(self.tmp.cleanup)
        self.root = Path(self.tmp.name)

    def copy(self, kind):
        dest = self.root / kind
        shutil.copytree(BASE / kind, dest)
        return dest

    def silent(self, fn, path):
        with contextlib.redirect_stdout(io.StringIO()):
            fn(path)

    def test_published_snapshot_bytes_remain_identical(self):
        for kind, renderer in [('termination', termination.main), ('confluence', crc.main)]:
            path = self.copy(kind)
            before = {p.name: sha(p) for p in path.iterdir() if p.is_file()}
            self.silent(renderer, path)
            if kind == 'termination':
                self.silent(scope.main, path)
            self.assertEqual(before, {p.name: sha(p) for p in path.iterdir() if p.is_file()})

    def test_new_termination_keeps_no_and_untimed_errors(self):
        path = self.copy('termination')
        candidate = next(r['symbol'] for r in termination.read_tsv(path / 'fastest-proofs.tsv')
                         if r['proved'] == 'False' and int(r['ctrs_rules']) > 0)
        statuses = dict(zip(termination.TOOLS,
                            ('NO', 'ERROR', 'HARNESS_TIMEOUT', 'MEMORY_LIMIT', 'ERROR', 'ERROR')))

        def update(row):
            if row['symbol'] == candidate:
                row.update(verdict=statuses[row['tool']], recorded_verdict=statuses[row['tool']],
                           seconds='', peak_rss_bytes='1')

        replace_rows(path / 'termination.tsv', update)
        meta = json.loads((path / 'metadata.json').read_text())
        meta.update(results_sha256=sha(path / 'termination.tsv'), cutoff='2026-12-16T00:00:00+09:00')
        (path / 'metadata.json').write_text(json.dumps(meta))
        self.silent(termination.main, path)
        self.silent(scope.main, path)
        matrix = {r['symbol']: r for r in termination.read_tsv(path / 'proof-matrix-order.tsv')}
        self.assertEqual(matrix[candidate]['aprove'], 'NO')
        self.assertIn('HARNESS_TIMEOUT', matrix[candidate].values())
        outcome = {r['symbol']: r for r in termination.read_tsv(path / 'size-time-outcomes.tsv')}
        self.assertEqual((outcome[candidate]['selected_outcome'], outcome[candidate]['display_seconds']),
                         ('NO', ''))
        report = json.loads((path / 'verification-figures.json').read_text())
        self.assertGreaterEqual(report['kinds']['function']['omitted_scatter_by_outcome']['NO'], 1)
        stats = json.loads((path / 'scope-statistics.json').read_text())
        self.assertFalse(stats['historical_audit']['covers_current_unproved_maybe'])

    def test_new_crc_keeps_no_and_untimed_harness_errors(self):
        path = self.copy('confluence')
        jobs = crc.read_tsv(path / 'jobs.tsv')
        selected = [r['representative'] for r in jobs
                    if r['verdict'] == 'TIMEOUT' and r['kind'] == 'function'][:3]
        self.assertEqual(len(selected), 3)
        statuses = dict(zip(selected, ('NO', 'ERROR', 'HARNESS_TIMEOUT')))

        def update_job(row):
            if row['representative'] in statuses:
                row['verdict'] = statuses[row['representative']]
                row['seconds'] = ''

        def update_result(row):
            if row['symbol'] in statuses:
                row.update(verdict=statuses[row['symbol']], recorded_verdict=statuses[row['symbol']],
                           seconds='', peak_rss_bytes='1')

        replace_rows(path / 'jobs.tsv', update_job)
        replace_rows(path / 'confluence.tsv', update_result)
        meta = json.loads((path / 'metadata.json').read_text())
        meta.update(jobs_sha256=sha(path / 'jobs.tsv'),
                    results_sha256=sha(path / 'confluence.tsv'),
                    cutoff='2026-12-16T00:00:00+09:00')
        (path / 'metadata.json').write_text(json.dumps(meta))
        self.silent(crc.main, path)
        report = json.loads((path / 'outcome-summary.json').read_text())
        for status in statuses.values():
            self.assertGreaterEqual(report['kinds']['function']['counts'][status], 1)
            self.assertGreaterEqual(
                report['timing']['function']['omitted_scatter_by_outcome'][status], 1)
        outcomes = {r['symbol']: r for r in crc.read_tsv(path / 'crc-size-time-outcomes.tsv')}
        for rep, status in statuses.items():
            self.assertEqual((outcomes[rep]['outcome'], outcomes[rep]['display_seconds']), (status, ''))


if __name__ == '__main__':
    unittest.main()

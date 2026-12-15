"""Check the reporting population against the frozen measurement evidence."""
import contextlib
import hashlib
import io
import json
from pathlib import Path
import shutil
import tempfile
import unittest

import render_confluence_figures as confluence
import render_verification_figures as termination

PAPER = Path(__file__).resolve().parents[1]


class EvaluationScopeTest(unittest.TestCase):
    def render_copy(self, source, renderer):
        with tempfile.TemporaryDirectory() as tmp:
            target = Path(tmp) / 'snapshot'
            shutil.copytree(source, target)
            raw_names = ['definitions.tsv', 'metadata.json']
            raw_names += ['termination.tsv'] if renderer is termination else [
                'confluence.tsv', 'groups.json', 'jobs.tsv']
            before = {n: hashlib.sha256((target / n).read_bytes()).hexdigest()
                      for n in raw_names}
            with contextlib.redirect_stdout(io.StringIO()):
                renderer.main(target)
            for name, digest in before.items():
                self.assertEqual(hashlib.sha256((target / name).read_bytes()).hexdigest(), digest)
            summary = 'verification-figures.json' if renderer is termination else 'outcome-summary.json'
            rows = 'proof-matrix-order.tsv' if renderer is termination else 'definition-outcomes.tsv'
            return json.loads((target / summary).read_text()), termination.read_tsv(target / rows)

    def test_termination_excludes_extern_dependency_closures(self):
        report, rows = self.render_copy(PAPER / 'data/2026-12-06-134552', termination)
        self.assertEqual(len(rows), 868)
        self.assertEqual(report['recorded'], 5208)
        self.assertEqual(report['kinds']['relation']['total'], 73)
        self.assertEqual(report['kinds']['relation']['proved'], 26)
        self.assertEqual(report['kinds']['function']['proved'], 690)
        symbols = {r['symbol'] for r in rows}
        self.assertTrue({'$callable_externMethod', 'ExternMethod_inst'} <= symbols)
        self.assertTrue({'Expr_eval', 'Program_ok', 'ExternFunctionCall_eval'}.isdisjoint(symbols))

    def test_confluence_filters_group_members_and_recorded_counts(self):
        report, rows = self.render_copy(PAPER / 'data/confluence-2026-12-07-204454', confluence)
        self.assertEqual(report['population'], 868)
        self.assertEqual(report['recorded_definitions'], 205)
        self.assertEqual(report['kinds']['relation']['population'], 73)
        self.assertEqual(report['kinds']['relation']['counts']['YES'], 6)
        self.assertEqual(report['kinds']['relation']['counts']['MAYBE'], 1)
        self.assertEqual(report['kinds']['relation']['counts']['TIMEOUT'], 65)
        self.assertEqual(report['kinds']['function']['counts']['YES'], 64)
        symbols = {r['symbol'] for r in rows}
        self.assertIn('$callable_externMethod', symbols)
        self.assertTrue({'ActionBody_eval', 'Expr_eval', 'Program_ok'}.isdisjoint(symbols))


if __name__ == '__main__':
    unittest.main()

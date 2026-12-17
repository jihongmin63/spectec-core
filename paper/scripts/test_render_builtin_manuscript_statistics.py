"""Data-derived paper counts without touching the published snapshot."""
import collections
import csv
import json
from pathlib import Path
import shutil
import tempfile
import unittest

import render_builtin_manuscript_statistics as render


BASE = Path(__file__).resolve().parents[1] / 'data/evaluation-2026-12-15'


def read_rows(path):
    with path.open(newline='') as stream:
        reader = csv.DictReader(stream, delimiter='\t')
        return reader.fieldnames, list(reader)


def write_rows(path, fields, rows):
    with path.open('w', newline='') as stream:
        writer = csv.DictWriter(stream, fieldnames=fields, delimiter='\t', lineterminator='\n')
        writer.writeheader()
        writer.writerows(rows)


class BuiltinManuscriptStatisticsTest(unittest.TestCase):
    def test_baseline_aggregates_to_temporary_output(self):
        with tempfile.TemporaryDirectory() as tmp:
            out = Path(tmp) / 'manuscript-statistics.tex'
            render.main(BASE, out)
            content = out.read_text()
            for macro in (r'\def\builtinTermUnion{716}',
                          r'\def\builtinTermAllSix{443}',
                          r'\def\builtinTermMemory{86}',
                          r'\def\builtinCrcGroups{766}',
                          r'\def\builtinCrcYes{302}',
                          r'\def\builtinCrcMaybeGroups{93}',
                          r'\def\builtinCrcScatterOmitted{5}'):
                self.assertIn(macro, content)

    def test_new_status_counts_are_not_assumed_zero(self):
        with tempfile.TemporaryDirectory() as tmp:
            data = Path(tmp) / 'snapshot'
            shutil.copytree(BASE, data)
            term = data / 'termination'
            crc = data / 'confluence'
            fields, matrix = read_rows(term / 'proof-matrix-order.tsv')
            row = next(r for r in matrix if r['kind'] == 'function' and
                       all(r[tool] != 'YES' for tool, _ in render.TOOLS))
            summary = json.loads((term / 'verification-figures.json').read_text())
            for tool, verdict in [('aprove', 'NO'), ('natt', 'ERROR')]:
                counts = summary['kinds']['function']['tool_counts'][tool]
                counts[row[tool]] -= 1
                counts[verdict] = counts.get(verdict, 0) + 1
                row[tool] = verdict
            write_rows(term / 'proof-matrix-order.tsv', fields, matrix)
            (term / 'verification-figures.json').write_text(json.dumps(summary))

            fields, outcomes = read_rows(crc / 'definition-outcomes.tsv')
            members = collections.Counter(r['representative'] for r in outcomes)
            changed = next(r for r in outcomes if r['kind'] == 'function' and
                           r['verdict'] == 'TIMEOUT' and members[r['representative']] == 1)
            changed['verdict'] = 'NO'
            write_rows(crc / 'definition-outcomes.tsv', fields, outcomes)
            crc_summary = json.loads((crc / 'outcome-summary.json').read_text())
            crc_summary['kinds']['function']['counts']['TIMEOUT'] -= 1
            crc_summary['kinds']['function']['counts']['NO'] += 1
            (crc / 'outcome-summary.json').write_text(json.dumps(crc_summary))
            fields, times = read_rows(crc / 'crc-size-time-outcomes.tsv')
            timed = next(r for r in times if r['symbol'] == changed['symbol'])
            timed.update(outcome='NO', display_seconds='', censored='False')
            write_rows(crc / 'crc-size-time-outcomes.tsv', fields, times)

            content = render.render(data)
            self.assertIn(r'\def\builtinTermNo{1}', content)
            self.assertIn(r'\def\builtinTermError{1}', content)
            self.assertIn(r'\def\builtinCrcNo{1}', content)
            self.assertIn(r'\def\builtinCrcScatterOmitted{6}', content)

    def test_published_snapshot_cannot_be_output_target(self):
        with self.assertRaisesRegex(ValueError, 'Refusing to overwrite'):
            render.main(BASE, BASE / 'termination/manuscript-statistics.tex')


if __name__ == '__main__':
    unittest.main()

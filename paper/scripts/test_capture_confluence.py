"""capture_confluence.py -> render_confluence_figures.py on a fabricated run.

The run is shaped like the direct-CRC sweep: its translator differs from the
termination snapshot's, the specification hashes are equal, and every job
reports the original slice's verdict (normalized=-). The job script is the
repository's eval/sweeps/confluence_job.py, so the mode is read from the real
harness.
"""
import contextlib
import hashlib
import io
import json
from pathlib import Path
import shutil
import sys
import tempfile
import unittest

HERE = Path(__file__).resolve().parent
sys.path.insert(0, str(HERE))
import capture_confluence as capture  # noqa: E402
import render_confluence_figures as render  # noqa: E402

JOB_SCRIPT = HERE.parents[1] / 'eval/sweeps/confluence_job.py'
VERDICTS = capture.VERDICTS


def sha(data):
    return hashlib.sha256(data if isinstance(data, bytes) else data.encode()).hexdigest()


def tsv(columns, rows):
    return '\t'.join(columns) + '\n' + ''.join('\t'.join(str(r[c]) for c in columns) + '\n' for r in rows)


class CaptureConfluenceTest(unittest.TestCase):
    def setUp(self):
        self.tmp = Path(tempfile.mkdtemp())
        self.addCleanup(shutil.rmtree, self.tmp)
        self.term = self.make_termination()
        self.run_dir = self.make_run()

    def make_termination(self):
        term = self.tmp / 'termination'
        term.mkdir()
        definitions = tsv(['symbol', 'kind', 'ctrs_rules'], [
            dict(symbol='$f', kind='function', ctrs_rules=3), dict(symbol='$g', kind='function', ctrs_rules=3),
            dict(symbol='$h', kind='function', ctrs_rules=5), dict(symbol='R_ok', kind='relation', ctrs_rules=7)])
        (term / 'definitions.tsv').write_text(definitions)
        results = tsv(['symbol', 'tool', 'verdict'], [dict(symbol='$f', tool='aprove', verdict='YES'),
                                                      dict(symbol='R_ok', tool='aprove', verdict='MAYBE')])
        (term / 'termination.tsv').write_text(results)
        (term / 'metadata.json').write_text(json.dumps(dict(
            definitions_sha256=sha(definitions), results_sha256=sha(results), spec_sha256='spec-digest',
            spec_files=[dict(path='0-aux/a.spectec', sha256=sha('syntax t = INT\n'))],
            artifacts=dict(translator=dict(path='sweeps/termination/bin/spectec', sha256=sha('pre-AL build'))))))
        return term

    def make_run(self, script=JOB_SCRIPT, extra_flags=()):
        run = self.tmp / 'confluence-direct'
        files = {'bin/spectec': 'AL build', 'spec/0-aux/a.spectec': 'syntax t = INT\n',
                 'tools/maude/maude': 'maude', 'mfe/src/mfe.maude': 'mfe',
                 'mfe/src/FM/full-maude351.maude': 'fm', 'mfe/src/CRChC/crchc3u.maude': 'crc'}
        for name, text in files.items():
            (run / name).parent.mkdir(parents=True, exist_ok=True)
            (run / name).write_text(text)
        (run / 'code').mkdir()
        shutil.copy2(script, run / 'code/confluence_job.py')
        groups = {'$f': ['$f', '$g'], '$h': ['$h'], 'R_ok': ['R_ok']}
        (run / 'groups.json').write_text(json.dumps(groups))
        command = ['python3', '-B', str(run / 'code/confluence_job.py'), '--binary', str(run / 'bin/spectec'),
                   '--groups', str(run / 'groups.json'), '--timeout', '1800', *extra_flags,
                   '--all', str(run / 'spec/0-aux/a.spectec')]
        (run / 'config.json').write_text(json.dumps(dict(
            tools=dict(mfe=dict(command=command)), symbols=list(groups), started_at='2026-12-10T16:27:32+09:00',
            timeout_seconds=1800, job_wall_seconds=2400, max_parallel=6, queue_seed=20261210)))
        (run / 'manifest.json').write_text(json.dumps(dict(git_commit='289174eb', files=[
            dict(path=str(run / name), sha256=sha(text)) for name, text in files.items()])))
        jobs = [('$f', 'YES', 'YES', ['$f', '$g']), ('R_ok', 'TIMEOUT', 'TIMEOUT', ['R_ok'])]
        rows = []
        for symbol, verdict, chc, members in jobs:
            index = list(groups).index(symbol)
            attempt = run / f'tools/mfe/jobs/{index:04d}/attempt-1'
            attempt.mkdir(parents=True)
            cli = [f'{members[0]}\t{verdict}\t{chc}\t12.0'] + [f'{m}\t{verdict}\t{chc}\t12.0\t={members[0]}'
                                                               for m in members[1:]]
            (attempt / 'confluence.tsv').write_text(''.join(line + '\n' for line in cli))
            finished = '2026-12-10T17:00:00+09:00'
            (attempt.parent / 'result.json').write_text(json.dumps(dict(
                symbol=symbol, verdict=verdict, finished_at=finished, attempt=str(attempt.relative_to(run)),
                stats=f'normalized=- chc={chc} members={len(members)}')))
            rows.append(dict(symbol=symbol, tool='mfe', verdict=verdict, seconds=12.0, wall_seconds=13.0,
                             peak_rss_bytes=1, finished_at=finished, slot=0))
        columns = ['symbol', 'tool', 'verdict', 'seconds', 'wall_seconds', 'peak_rss_bytes', 'finished_at', 'slot']
        (run / 'results.tsv').write_text(tsv(columns, rows))
        counts = {v: sum(r['verdict'] == v for r in rows) for v in VERDICTS}
        (run / 'progress.json').write_text(json.dumps(dict(
            state='running', updated_at='2026-12-10T17:00:01+09:00', completed=len(rows), total=len(groups),
            per_tool=dict(mfe=counts), slots={'0': dict(symbol='$h', state='running')})))
        return run

    def capture(self, out):
        with contextlib.redirect_stdout(io.StringIO()):
            return capture.main(['--run', str(self.run_dir), '--termination', str(self.term), '--out', str(out)])

    def test_direct_run_captures_and_renders(self):
        out = self.capture(self.tmp / 'snapshot')
        meta = json.loads((out / 'metadata.json').read_text())
        self.assertEqual(meta['normalization_mode'], 'direct')
        self.assertFalse(meta['translator_matches_termination'])
        self.assertEqual(meta['translator_sha256'], sha('AL build'))
        self.assertEqual(meta['termination_translator_sha256'], sha('pre-AL build'))
        self.assertEqual(meta['run_git_commit'], '289174eb')
        self.assertEqual((meta['recorded_jobs'], meta['planned_jobs'], meta['recorded_definitions']), (2, 3, 3))
        self.assertEqual(meta['running_at_cutoff'], ['$h'])
        self.assertEqual(meta['requeued_after_resource_limit'], [])
        self.assertIn('differs from', (out / 'README.txt').read_text())
        with contextlib.redirect_stdout(io.StringIO()):
            render.main(out)
        summary = json.loads((out / 'outcome-summary.json').read_text())
        self.assertEqual(summary['kinds']['function']['counts']['YES'], 2)
        self.assertEqual(summary['kinds']['function']['counts']['Pending'], 1)
        self.assertEqual(summary['kinds']['relation']['counts']['TIMEOUT'], 1)
        self.assertEqual(summary['kinds']['function']['yes_with_termination_yes'], 1)
        self.assertIn(r'\def\crcfunctiontotal{3}', (out / 'outcome-data.tex').read_text())

    def test_resource_limit_job_has_no_cli_rows(self):
        index = 1  # '$h', running in the fabricated run: record it as stopped by the memory monitor
        attempt = self.run_dir / f'tools/mfe/jobs/{index:04d}/attempt-2'
        attempt.mkdir(parents=True)
        (attempt / 'confluence.tsv').write_text('')
        (attempt / 'resource-limit.json').write_text('{}')
        finished = '2026-12-10T17:00:00+09:00'
        (attempt.parent / 'result.json').write_text(json.dumps(dict(
            symbol='$h', verdict='RESOURCE_LIMIT', finished_at=finished,
            attempt=str(attempt.relative_to(self.run_dir)), stats='-')))
        with (self.run_dir / 'results.tsv').open('a') as stream:
            stream.write(f'$h\tmfe\tRESOURCE_LIMIT\tNone\t13.0\t1\t{finished}\t0\n')
        progress = json.loads((self.run_dir / 'progress.json').read_text())
        progress.update(completed=3, slots={})
        progress['per_tool']['mfe']['RESOURCE_LIMIT'] = 1
        (self.run_dir / 'progress.json').write_text(json.dumps(progress))
        out = self.capture(self.tmp / 'snapshot')
        jobs = {j['representative']: j for j in render.read_tsv(out / 'jobs.tsv')}
        self.assertEqual((jobs['$h']['verdict'], jobs['$h']['normalized'], jobs['$h']['chc']),
                         ('RESOURCE_LIMIT', '-', '-'))
        (attempt / 'resource-limit.json').unlink()
        with self.assertRaises(AssertionError):
            self.capture(self.tmp / 'snapshot-without-monitor-record')

    def test_direct_run_rejects_a_normalized_verdict(self):
        result = self.run_dir / 'tools/mfe/jobs/0000/result.json'
        record = json.loads(result.read_text())
        record['stats'] = record['stats'].replace('normalized=-', 'normalized=unravel')
        result.write_text(json.dumps(record))
        with self.assertRaises(AssertionError):
            self.capture(self.tmp / 'snapshot')

    def test_specification_must_match_the_termination_snapshot(self):
        meta = json.loads((self.term / 'metadata.json').read_text())
        meta['spec_files'][0]['sha256'] = sha('another spec')
        (self.term / 'metadata.json').write_text(json.dumps(meta))
        with self.assertRaises(AssertionError):
            self.capture(self.tmp / 'snapshot')

    def test_mode_comes_from_the_run(self):
        command = ['python3', str(self.run_dir / 'code/confluence_job.py')]
        self.assertEqual(capture.normalization_mode(self.run_dir, command), 'direct')
        self.assertEqual(capture.normalization_mode(self.run_dir, command + ['--normalize']), 'retry')
        self.assertEqual(capture.normalization_mode(self.run_dir, command + ['--no-normalize']), 'direct')
        old = self.tmp / 'old-run/code/confluence_job.py'
        old.parent.mkdir(parents=True)
        old.write_text("parser.add_argument('--no-normalize', action='store_true')\n")
        self.assertEqual(capture.normalization_mode(self.run_dir, ['python3', str(old)]), 'retry')


if __name__ == '__main__':
    unittest.main()

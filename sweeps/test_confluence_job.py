import json
import os
from pathlib import Path
import shutil
import subprocess
import sys
import tempfile
import time
import unittest

SCRIPT = Path(__file__).with_name('confluence_job.py')
sys.path.insert(0, str(SCRIPT.parent))
import confluence_job as job  # noqa: E402
from termination_monitor import read_rows  # noqa: E402

# A stand-in for `spectec confluence`: the first --symbol is measured, the rest
# are copies of it, as the CLI does for symbols whose slices are equal.
FAKE = '''import pathlib,sys
a=sys.argv
syms=[a[i+1] for i,x in enumerate(a) if x=='--symbol']
out=pathlib.Path(a[a.index('--out')+1])
verdict={'ok':'YES','norm':'YES (normalized:unravel)','slow':'TIMEOUT','bad':'ERROR: no  verdict'}[syms[0]]
rows=[f'{syms[0]}\\t{verdict}\\tYES\\t12.5']+[f'{s}\\t{verdict}\\tYES\\t12.5\\t={syms[0]}' for s in syms[1:]]
out.write_text(''.join(r+'\\n' for r in rows))
sys.exit(0 if verdict.startswith('YES') else 1)
'''


class ConfluenceJobTest(unittest.TestCase):
    def test_verdicts_keep_strategy_and_flatten_errors(self):
        self.assertEqual(job.parse_verdict('YES'), ('YES', None, ''))
        self.assertEqual(job.parse_verdict('YES (normalized:unravel-bare)'), ('YES', 'unravel-bare', ''))
        self.assertEqual(job.parse_verdict('ERROR: no\tverdict\nhere'), ('ERROR', None, 'no verdict here'))
        with self.assertRaises(ValueError):
            job.parse_verdict('PERHAPS')

    def test_group_must_be_one_measured_slice(self):
        rep = ['a\tMAYBE\tMAYBE\t3.0']
        self.assertEqual(job.job_row(rep+['b\tMAYBE\tMAYBE\t3.0\t=a'], 'a', ['a', 'b']),
                         'a\tmfe\tMAYBE\tnormalized=- chc=MAYBE members=2\t3\t')
        for lines in (rep, rep+['b\tMAYBE\tMAYBE\t3.0'], rep+['b\tMAYBE\tMAYBE\t3.0\t=c'],
                      rep+['b\tMAYBE\tMAYBE\t3.0\t=a', 'b\tMAYBE\tMAYBE\t3.0\t=a']):
            with self.assertRaises(ValueError):
                job.job_row(lines, 'a', ['a', 'b'])

    def run_job(self, groups, symbol):
        with tempfile.TemporaryDirectory() as tmp:
            tmp = Path(tmp)
            (tmp/'fake.py').write_text(FAKE)
            (tmp/'spectec').write_text(f'#!/bin/sh\nexec {sys.executable} {tmp}/fake.py "$@"\n')
            (tmp/'spectec').chmod(0o755)
            (tmp/'groups.json').write_text(json.dumps(groups))
            done = subprocess.run([sys.executable, str(SCRIPT), '--binary', str(tmp/'spectec'),
                                   '--groups', str(tmp/'groups.json'), '--timeout', '1800',
                                   '--symbol', symbol, 'spec.spectec', '--out', str(tmp/'raw.tsv'),
                                   '--proof-dir', str(tmp/'proofs')], capture_output=True, text=True)
            rows = read_rows(tmp/'raw.tsv') if (tmp/'raw.tsv').exists() else None
            return done.returncode, rows

    def test_driver_reads_the_representative_row(self):
        code, rows = self.run_job({'norm': ['norm', 'x', 'y']}, 'norm')
        self.assertEqual(code, 0)
        self.assertEqual(rows, [dict(symbol='norm', tool='mfe', verdict='YES',
                                     stats='normalized=unravel chc=YES members=3', seconds=12.5, detail='')])
        code, rows = self.run_job({'bad': ['bad']}, 'bad')
        self.assertEqual((code, rows[0]['verdict'], rows[0]['detail']), (1, 'ERROR', 'no verdict'))
        self.assertEqual(self.run_job({'slow': ['slow']}, 'slow')[1][0]['verdict'], 'TIMEOUT')

    def test_follower_is_not_run_as_a_job(self):
        code, rows = self.run_job({'ok': ['ok', 'x']}, 'x')
        self.assertNotEqual(code, 0)
        self.assertIsNone(rows)

    def test_start_fixes_the_deadline_and_supervises_the_plan(self):
        import confluence_launch as launch
        with tempfile.TemporaryDirectory() as tmp:
            tmp = Path(tmp)
            source, run = tmp/'termination', tmp/'confluence'
            source.mkdir()
            (source/'config.json').write_text(json.dumps(dict(deadline_epoch=time.time()+600,
                                                            monitor_cpus=sorted(os.sched_getaffinity(0))[:1])))
            (source/'progress.json').write_text(json.dumps(dict(state='complete', completed=1, total=1)))
            (run/'code').mkdir(parents=True)
            for name in launch.CODE:
                shutil.copy2(SCRIPT.with_name(name), run/'code'/name)
            (tmp/'fake.py').write_text(FAKE)
            (tmp/'spectec').write_text(f'#!/bin/sh\nexec {sys.executable} {tmp}/fake.py "$@"\n')
            (tmp/'spectec').chmod(0o755)
            (run/'groups.json').write_text(json.dumps({'ok': ['ok', 'x'], 'norm': ['norm']}))
            (run/'symbols.tsv').write_text('ok\t1\nnorm\t2\n')
            cpus = sorted(os.sched_getaffinity(0))[:2]
            command = [sys.executable, '-B', str(run/'code/confluence_job.py'), '--binary', str(tmp/'spectec'),
                       '--groups', str(run/'groups.json'), '--timeout', '1800', '--all', 'spec.spectec']
            (run/'plan.json').write_text(json.dumps(dict(
                symbols=['ok', 'norm'], tools=dict(mfe=dict(command=command, environment=dict(os.environ))),
                slots=[[c] for c in cpus], monitor_cpus=cpus[:1], memory_mode='system_watchdog',
                memory_guard=dict(cgroup_reserve_bytes=1, host_reserve_bytes=1),
                memory_estimate=dict(quantile=.5, min_samples=8, default_bytes=1, fallback_cap_bytes=1,
                                     rerun_factor=1.25, size_buckets=[0], resource_retries=1, rerun_slots=1,
                                     refresh_seconds=1, preempt_margin_bytes=1),
                max_job_restarts=1, tool_slots={}, poll_seconds=.05, publish_seconds=.1, timeout_seconds=1800,
                job_wall_seconds=60, queue_seed=1, status_title='MFE TEST', status_limits='limits')))
            started = time.time()
            done = subprocess.run([sys.executable, '-B', str(run/'code/confluence_launch.py'), 'start', str(run),
                                   '--source', str(source)], capture_output=True, text=True, timeout=120)
            self.assertEqual(done.returncode, 0, done.stderr)
            config = json.loads((run/'config.json').read_text())
            self.assertAlmostEqual(config['deadline_epoch']-started, launch.RUN_DAYS*86400, delta=60)
            results = {r['symbol']: r['verdict'] for r in
                       (json.loads(p.read_text()) for p in run.glob('tools/mfe/jobs/*/result.json'))}
            self.assertEqual(results, {'ok': 'YES', 'norm': 'YES'})
            self.assertEqual((run/'STATUS.txt').read_text().splitlines()[0], 'MFE TEST')


if __name__ == '__main__':
    unittest.main()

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

# A stand-in for `spectec verify slice` and `spectec verify confluence`: the
# first --symbol is measured, the rest are copies of it, as the CLI does for
# symbols whose slices are equal. Any other command line is a usage error, so a
# harness still spelling the old CLI fails here. Normalization is opt-in.
FAKE = '''import json,os,pathlib,sys
a=sys.argv
if a[1:3]==['verify','slice']:
 sym=a[a.index('--symbol')+1]
 sys.stdout.write('slice:shared\\n' if sym in ('ok','x') else f'slice:{sym}\\n')
 sys.exit(0)
if a[1:3]!=['verify','confluence'] or '--no-normalize' in a:
 sys.stderr.write('unknown command line\\n')
 sys.exit(2)
syms=[a[i+1] for i,x in enumerate(a) if x=='--symbol']
out=pathlib.Path(a[a.index('--out')+1])
if 'RECORD_INVOCATION' in os.environ:
 pathlib.Path(os.environ['RECORD_INVOCATION']).write_text(json.dumps(dict(
     argv=a[1:], capture_dir=os.environ.get('MFE_CAPTURE_DIR'))))
verdict={'ok':'YES','norm':'YES (normalized:unravel)' if '--normalize' in a else 'MAYBE','slow':'TIMEOUT','bad':'ERROR: no  verdict'}[syms[0]]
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

    def run_job(self, groups, symbol, extra=(), env_extra=None):
        with tempfile.TemporaryDirectory() as tmp:
            tmp = Path(tmp)
            (tmp/'fake.py').write_text(FAKE)
            (tmp/'spectec').write_text(f'#!/bin/sh\nexec {sys.executable} {tmp}/fake.py "$@"\n')
            (tmp/'spectec').chmod(0o755)
            (tmp/'groups.json').write_text(json.dumps(groups))
            env = os.environ.copy()
            if env_extra:
                env.update(env_extra)
            done = subprocess.run([sys.executable, str(SCRIPT), '--binary', str(tmp/'spectec'),
                                   '--groups', str(tmp/'groups.json'), '--timeout', '1800',
                                   *extra, '--symbol', symbol, 'spec.spectec', '--out', str(tmp/'raw.tsv'),
                                   '--proof-dir', str(tmp/'proofs')], env=env, capture_output=True, text=True)
            rows = read_rows(tmp/'raw.tsv') if (tmp/'raw.tsv').exists() else None
            return done.returncode, rows, tmp/'proofs'

    def test_driver_reads_the_representative_row(self):
        code, rows, _ = self.run_job({'norm': ['norm', 'x', 'y']}, 'norm')
        self.assertEqual(code, 1)
        self.assertEqual(rows, [dict(symbol='norm', tool='mfe', verdict='MAYBE',
                                     stats='normalized=- chc=YES members=3', seconds=12.5, detail='')])
        code, rows, _ = self.run_job({'norm': ['norm', 'x', 'y']}, 'norm', extra=('--normalize',))
        self.assertEqual(code, 0)
        self.assertEqual(rows, [dict(symbol='norm', tool='mfe', verdict='YES',
                                     stats='normalized=unravel chc=YES members=3', seconds=12.5, detail='')])
        code, rows, _ = self.run_job({'bad': ['bad']}, 'bad')
        self.assertEqual((code, rows[0]['verdict'], rows[0]['detail']), (1, 'ERROR', 'no verdict'))
        self.assertEqual(self.run_job({'slow': ['slow']}, 'slow')[1][0]['verdict'], 'TIMEOUT')

    def test_direct_default_and_capture_dir_forwarding(self):
        with tempfile.TemporaryDirectory() as rec_dir:
            record = Path(rec_dir)/'inv.json'
            code, rows, proofs = self.run_job(
                {'norm': ['norm']}, 'norm', env_extra={'RECORD_INVOCATION': str(record)})
            self.assertEqual(code, 1)
            self.assertEqual(rows, [dict(symbol='norm', tool='mfe', verdict='MAYBE',
                                         stats='normalized=- chc=YES members=1', seconds=12.5, detail='')])
            recorded = json.loads(record.read_text())
            self.assertEqual(recorded['argv'][:4], ['verify', 'confluence', '--timeout', '1800'])
            self.assertNotIn('--normalize', recorded['argv'])
            self.assertNotIn('--no-normalize', recorded['argv'])
            self.assertEqual(recorded['capture_dir'], str(proofs))

    def test_normalize_is_forwarded_only_when_asked(self):
        with tempfile.TemporaryDirectory() as rec_dir:
            record = Path(rec_dir)/'inv.json'
            code, _, _ = self.run_job({'norm': ['norm']}, 'norm', extra=('--normalize',),
                                      env_extra={'RECORD_INVOCATION': str(record)})
            self.assertEqual(code, 0)
            self.assertIn('--normalize', json.loads(record.read_text())['argv'])

    def test_removed_no_normalize_flag_is_rejected(self):
        done = subprocess.run([sys.executable, str(SCRIPT), '--binary', 'spectec', '--groups', 'g.json',
                               '--timeout', '1', '--no-normalize', '--symbol', 's', '--out', 'o', 'spec'],
                              capture_output=True, text=True)
        self.assertEqual(done.returncode, 2)
        self.assertIn('--no-normalize', done.stderr)

    def test_harness_resolves_the_repository_from_eval_sweeps(self):
        import confluence_launch as launch
        self.assertEqual(launch.HERE, SCRIPT.parent)
        self.assertEqual(launch.HERE.parent.name, 'eval')
        self.assertEqual(launch.REPO, launch.HERE.parents[1])
        self.assertTrue((launch.REPO/'spectec').is_dir())
        self.assertEqual(launch.MFE_DIR, launch.REPO/'spectec/tools/mfe')
        for name in launch.CODE:
            self.assertTrue((launch.HERE/name).is_file(), name)

    def test_capture_mfe_wrapper_saves_raw_io(self):
        wrapper = SCRIPT.with_name('capture_mfe.py')
        with tempfile.TemporaryDirectory() as tmp:
            tmp = Path(tmp)
            maude = tmp/'maude'
            maude.write_text('#!/bin/sh\ncat >/dev/null\nprintf "MFE-OUT\\n"\nprintf "MFE-ERR\\n" >&2\n')
            maude.chmod(0o755)
            cap = tmp/'capture'
            env = os.environ.copy()
            env.update(MFE_CAPTURE_DIR=str(cap), MFE_REAL_MAUDE=str(maude))
            done = subprocess.run([str(wrapper), '-no-banner'], input='(mod SPEC is endm)\n',
                                  env=env, capture_output=True, text=True)
            self.assertEqual(done.returncode, 0, done.stderr)
            self.assertEqual(done.stdout, 'MFE-OUT\n')
            self.assertEqual(done.stderr, 'MFE-ERR\n')
            saved = list(cap.iterdir())
            self.assertEqual(len(saved), 1)
            self.assertEqual((saved[0]/'input.maude').read_text(), '(mod SPEC is endm)\n')
            self.assertEqual((saved[0]/'stdout.log').read_text(), 'MFE-OUT\n')
            self.assertEqual((saved[0]/'stderr.log').read_text(), 'MFE-ERR\n')
            meta = json.loads((saved[0]/'run.json').read_text())
            self.assertEqual(meta['argv'], [str(maude), '-no-banner'])

    def test_follower_is_not_run_as_a_job(self):
        code, rows, _ = self.run_job({'ok': ['ok', 'x']}, 'x')
        self.assertNotEqual(code, 0)
        self.assertIsNone(rows)

    def test_prepare_defaults_to_direct_capture_and_supports_normalize(self):
        import confluence_launch as launch
        with tempfile.TemporaryDirectory() as tmp:
            tmp = Path(tmp)
            source = tmp/'termination'
            (source/'bin').mkdir(parents=True)
            (source/'spec').mkdir()
            (source/'spec/a.spectec').write_text('syntax t = INT\n')
            (source/'bin/fake.py').write_text(FAKE)
            (source/'bin/spectec').write_text(f'#!/bin/sh\nexec {sys.executable} {source}/bin/fake.py "$@"\n')
            (source/'bin/spectec').chmod(0o755)
            cpus = sorted(os.sched_getaffinity(0))[:1]
            (source/'symbols.tsv').write_text('ok\t1\nx\t1\nnorm\t2\n')
            (source/'manifest.json').write_text(json.dumps(dict(git_commit='abc123')))
            (source/'config.json').write_text(json.dumps(dict(
                symbols=['ok', 'x', 'norm'],
                tools=dict(aprove=dict(command=[str(source/'bin/spectec'), 'verify', 'termination', '--all',
                                                str(source/'spec/a.spectec')])),
                memory_mode='system_watchdog', memory_max_bytes=None,
                memory_guard=dict(cgroup_reserve_bytes=1, host_reserve_bytes=1),
                memory_estimate=dict(quantile=.5), max_parallel=1,
                monitor_cpus=cpus, poll_seconds=.1, publish_seconds=.1,
                slots=[cpus], max_job_restarts=1, topology={})))
            maude_dir, mfe_dir = tmp/'maude', tmp/'mfe'
            maude_dir.mkdir()
            (maude_dir/'maude').write_text('#!/bin/sh\nexit 0\n')
            (mfe_dir/'src').mkdir(parents=True)
            (mfe_dir/'src/mfe.maude').write_text('')

            direct = tmp/'confluence-direct'
            groups = launch.prepare(source, direct, cpus, maude_bin=maude_dir/'maude', mfe_dir=mfe_dir)
            self.assertEqual(groups, {'ok': ['ok', 'x'], 'norm': ['norm']})
            plan = json.loads((direct/'plan.json').read_text())
            self.assertEqual(plan['job_wall_seconds'], launch.DIRECT_JOB_WALL)
            self.assertNotIn('--normalize', plan['tools']['mfe']['command'])
            self.assertNotIn('--no-normalize', plan['tools']['mfe']['command'])
            self.assertIn('verify slice --symbol', (direct/'README.txt').read_text())
            env = plan['tools']['mfe']['environment']
            self.assertEqual(env['SPECTEC_MAUDE_BIN'], str(direct/'code/capture_mfe.py'))
            self.assertEqual(env['MFE_REAL_MAUDE'], str((maude_dir/'maude').resolve()))
            self.assertTrue(os.access(direct/'code/capture_mfe.py', os.X_OK))

            normalized = tmp/'confluence-norm'
            launch.prepare(source, normalized, cpus, normalize=True,
                           maude_bin=maude_dir/'maude', mfe_dir=mfe_dir)
            norm_plan = json.loads((normalized/'plan.json').read_text())
            self.assertEqual(norm_plan['job_wall_seconds'], launch.NORMALIZE_JOB_WALL)
            self.assertIn('--normalize', norm_plan['tools']['mfe']['command'])

            override_bin = tmp/'override-spectec'
            override_bin.write_text(f'#!/bin/sh\n# override\nexec {sys.executable} {source}/bin/fake.py "$@"\n')
            override_bin.chmod(0o755)
            overridden = tmp/'confluence-override-bin'
            launch.prepare(source, overridden, cpus, binary=override_bin,
                           maude_bin=maude_dir/'maude', mfe_dir=mfe_dir)
            self.assertIn('# override', (overridden/'bin/spectec').read_text())
            manifest = json.loads((overridden/'manifest.json').read_text())
            self.assertEqual(manifest['binary_source'], str(override_bin.resolve()))

            # prepare must still copy bin/ and spec/ if run directory already exists (e.g. from start).
            precreated = tmp/'confluence-precreated'
            precreated.mkdir()
            (precreated/'STATUS.txt').write_text('preparing\n')
            launch.prepare(source, precreated, cpus, binary=override_bin,
                           maude_bin=maude_dir/'maude', mfe_dir=mfe_dir)
            self.assertTrue((precreated/'bin/spectec').exists())
            self.assertTrue((precreated/'spec/a.spectec').exists())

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
            self.assertEqual(results, {'ok': 'YES', 'norm': 'MAYBE'})
            self.assertEqual((run/'STATUS.txt').read_text().splitlines()[0], 'MFE TEST')


if __name__ == '__main__':
    unittest.main()

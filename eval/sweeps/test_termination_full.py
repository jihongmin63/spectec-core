import collections
import json
import os
from pathlib import Path
import subprocess
import sys
import tempfile
import time
import unittest

SCRIPT = Path(__file__).with_name('termination_full.py')
sys.path.insert(0, str(SCRIPT.parent))
import termination_full as full  # noqa: E402

FAKE = '''import pathlib,sys,time,subprocess
a=sys.argv
s=a[a.index('--symbol')+1]
t=a[a.index('--tool')+1]
p=pathlib.Path(a[a.index('--out')+1])
if s == 'hang':
 c=subprocess.Popen([sys.executable,'-c','import time;time.sleep(100)'])
 (p.parent/'child.pid').write_text(str(c.pid))
 time.sleep(100)
if s == 'crash': sys.exit(7)
if s == 'once':
 seen=p.parent.parent/'seen'
 if not seen.exists():
  seen.touch()
  c=subprocess.Popen([sys.executable,'-c','import time;time.sleep(100)'])
  (p.parent/'child.pid').write_text(str(c.pid))
  time.sleep(100)
v='ERROR' if s == 'bad' else 'YES'
d='fake error' if s == 'bad' else ''
p.write_text('# spectec-termination-v1\\ttest\\n'+f'{s}\\t{t}\\t{v}\\t-\\t0.01\\t{d}\\n')
sys.exit(1 if s == 'bad' else 0)
'''

POLICY = dict(quantile=.9, min_samples=2, default_bytes=4, fallback_cap_bytes=20,
              rerun_factor=1.25, size_buckets=[0, 100, 1000], resource_retries=1,
              rerun_slots=1, refresh_seconds=.2, preempt_margin_bytes=1)


class FullSweepTests(unittest.TestCase):
    def setUp(self):
        self.temp = tempfile.TemporaryDirectory()
        self.root = Path(self.temp.name)
        self.fake = self.root/'fake.py'
        self.fake.write_text(FAKE)
        cpus = sorted(os.sched_getaffinity(0))
        self.config = dict(symbols=['bad', 'crash', 'good'], timeout_seconds=1800,
                           job_wall_seconds=30, deadline_epoch=time.time()+40,
                           poll_seconds=.05, publish_seconds=.05,
                           memory_guard={'cgroup_reserve_bytes': 1, 'host_reserve_bytes': 1},
                           memory_estimate=dict(POLICY, default_bytes=1, fallback_cap_bytes=1),
                           queue_seed=0, max_job_restarts=3, monitor_cpus=cpus, slots=[cpus, cpus],
                           tool_slots={},
                           tools={name: self.tool(name) for name in ['a', 'b']})
        self.children = []

    def tool(self, name, command=None):
        return dict(environment=dict(os.environ),
                    command=command or [sys.executable, str(self.fake), 'verify', 'termination', '--tool', name,
                                        '--timeout', '1800', '--all'])

    def tearDown(self):
        for p in self.children:
            if p.poll() is None:
                p.terminate()
                try:
                    p.wait(timeout=8)
                except subprocess.TimeoutExpired:
                    p.kill()
                    p.wait()
        self.temp.cleanup()

    def start(self):
        (self.root/'config.json').write_text(json.dumps(self.config))
        (self.root/'symbols.tsv').write_text(''.join(f'{s}\t1\n' for s in self.config['symbols']))
        p = subprocess.Popen([sys.executable, '-B', str(SCRIPT), str(self.root)],
                             stdout=subprocess.DEVNULL, stderr=subprocess.PIPE, text=True)
        self.children.append(p)
        return p

    def finish(self, p, code=0):
        _, err = p.communicate(timeout=30)
        self.assertEqual(p.returncode, code, err)

    def wait_slot(self, predicate):
        end = time.monotonic()+10
        while time.monotonic() < end:
            for f in self.root.glob('slots/*/state.json'):
                try:
                    s = json.loads(f.read_text())
                except (json.JSONDecodeError, FileNotFoundError):
                    continue
                if predicate(s):
                    return int(f.parent.name), s
            time.sleep(.05)
        self.fail('slot state not reached')

    def cancel(self, slot, s, **fields):
        (self.root/'slots'/str(slot)/'cancel-current.json').write_text(
            json.dumps(dict(job_id=s['job_id'], reason='test pressure', **fields)))

    def rows(self, tool):
        return [json.loads(f.read_text()) for f in sorted((self.root/'tools'/tool/'jobs').glob('*/result.json'))]

    def events(self):
        return [json.loads(l) for l in (self.root/'worker-events.jsonl').read_text().splitlines()]

    def progress(self):
        return json.loads((self.root/'progress.json').read_text())

    def test_errors_do_not_stop_other_jobs_or_tools(self):
        self.finish(self.start())
        for t in ['a', 'b']:
            self.assertEqual([r['verdict'] for r in self.rows(t)], ['ERROR', 'ERROR', 'YES'])
            self.assertEqual({r['slot'] for r in self.rows(t)} <= {0, 1}, True)
        s = self.progress()
        self.assertEqual((s['state'], s['completed'], s['total']), ('complete', 6, 6))

    def test_resource_cancel_requeues_once(self):
        self.config.update(symbols=['once'], tools={'a': self.tool('a')})
        p = self.start()
        slot, s = self.wait_slot(lambda s: s.get('state') == 'running' and s.get('rss_bytes', 0) > 0)
        self.cancel(slot, s)
        self.finish(p)
        self.assertEqual([r['verdict'] for r in self.rows('a')], ['YES'])
        self.assertEqual(len(list(self.root.glob('tools/a/jobs/0000/attempt-*/resource-limit.json'))), 1)
        self.assertEqual([e['action'] for e in self.events()], ['requeue_after_resource_limit'])
        pid = int(next(self.root.glob('tools/a/jobs/*/attempt-*/child.pid')).read_text())
        self.assertFalse(Path(f'/proc/{pid}').exists())

    def test_resource_cancel_is_recorded_after_retries(self):
        self.config.update(symbols=['hang'], tools={'a': self.tool('a')})
        self.config['memory_estimate']['resource_retries'] = 0
        p = self.start()
        slot, s = self.wait_slot(lambda s: s.get('state') == 'running' and s.get('rss_bytes', 0) > 0)
        self.cancel(slot, s)
        self.finish(p)
        self.assertEqual([r['verdict'] for r in self.rows('a')], ['RESOURCE_LIMIT'])
        pid = int(next(self.root.glob('tools/a/jobs/*/attempt-*/child.pid')).read_text())
        self.assertFalse(Path(f'/proc/{pid}').exists())

    def test_preemption_is_requeued_without_counting(self):
        self.config.update(symbols=['once'], tools={'a': self.tool('a')})
        self.config['memory_estimate']['resource_retries'] = 0
        p = self.start()
        slot, s = self.wait_slot(lambda s: s.get('state') == 'running' and s.get('rss_bytes', 0) > 0)
        self.cancel(slot, s, preempted=True)
        self.finish(p)
        self.assertEqual([r['verdict'] for r in self.rows('a')], ['YES'])
        self.assertEqual([e['action'] for e in self.events()], ['requeue_after_preemption'])

    def test_tool_slot_cap_keeps_one_job_of_that_tool(self):
        self.config.update(symbols=['hang', 'good'], tools={'a': self.tool('a')}, tool_slots={'a': 1})
        p = self.start()
        self.wait_slot(lambda s: s.get('symbol') == 'hang' and s.get('state') == 'running')
        time.sleep(1)
        self.assertEqual(self.rows('a'), [])
        (self.root/'stop.request').touch()
        self.finish(p, 1)

    def test_stale_cancel_does_not_cancel_next_job(self):
        self.config.update(symbols=['good'], tools={'a': self.tool('a')})
        for slot in (0, 1):
            d = self.root/'slots'/str(slot)
            d.mkdir(parents=True)
            (d/'cancel-current.json').write_text(json.dumps(dict(job_id='obsolete', reason='old')))
        self.finish(self.start())
        self.assertEqual(self.rows('a')[0]['verdict'], 'YES')

    def test_external_wall_limit_records_then_continues(self):
        self.config.update(symbols=['hang', 'good'], job_wall_seconds=.3)
        self.finish(self.start())
        self.assertEqual([r['verdict'] for r in self.rows('a')], ['HARNESS_TIMEOUT', 'YES'])

    def test_global_stop_leaves_current_unmeasured(self):
        self.config['symbols'] = ['hang', 'good']
        p = self.start()
        self.wait_slot(lambda s: s.get('symbol') == 'hang' and s.get('state') == 'running')
        (self.root/'stop.request').touch()
        self.finish(p, 1)
        self.assertEqual(self.rows('a'), [])
        self.assertEqual(self.progress()['state'], 'stopped')

    def test_deadline_launches_nothing(self):
        self.config['deadline_epoch'] = time.time()-1
        self.finish(self.start(), 1)
        self.assertFalse(any(self.root.glob('tools/*/jobs/*/result.json')))
        self.assertEqual(self.progress()['state'], 'deadline_reached')

    def test_resume_skips_complete_and_rejects_config_change(self):
        self.finish(self.start())
        f = next(self.root.glob('tools/a/jobs/*/result.json'))
        before = f.stat().st_mtime_ns
        self.finish(self.start())
        self.assertEqual(f.stat().st_mtime_ns, before)
        self.config['timeout_seconds'] = 12
        self.finish(self.start(), 1)

    def test_superseded_result_is_measured_again(self):
        self.config['symbols'] = ['good']
        self.finish(self.start())
        job = self.root/'tools/a/jobs/0000'
        (job/'result.json').rename(job/'superseded-test.json')
        self.finish(self.start())
        self.assertEqual([r['verdict'] for r in self.rows('a')], ['YES'])
        s = self.progress()
        self.assertEqual((s['groups']['reruns'], s['groups']['remaining']['completed']),
                         ({'total': 1, 'completed': 1}, 1))

    def test_job_stopped_by_operator_is_held_and_others_continue(self):
        self.config['symbols'] = ['hang']
        p = self.start()
        _, a = self.wait_slot(lambda s: s.get('tool') == 'a' and s.get('state') == 'running')
        _, b = self.wait_slot(lambda s: s.get('tool') == 'b' and s.get('state') == 'running')
        os.kill(a['pid'], 15)
        self.wait_slot(lambda s: s.get('tool') == 'a' and s.get('state') == 'stopped')
        time.sleep(1)
        self.assertIsNone(p.poll())
        self.assertEqual(self.wait_slot(lambda s: s.get('tool') == 'a')[1]['job_id'], a['job_id'])
        os.kill(b['pid'], 15)
        self.finish(p, 1)
        s = self.progress()
        self.assertEqual((s['state'], len(s['set_aside'])), ('interrupted', 2))
        self.assertEqual([e['action'] for e in self.events()], ['hold', 'hold'])

    def test_crashed_job_is_retried_without_stopping_others(self):
        self.config['symbols'] = ['once', 'good']
        seen = self.root/'tools/b/jobs/0000'
        seen.mkdir(parents=True)
        (seen/'seen').touch()
        p = self.start()
        _, s = self.wait_slot(lambda s: s.get('tool') == 'a' and s.get('symbol') == 'once'
                              and s.get('state') == 'running')
        child = self.wait_child('a')
        os.kill(s['pid'], 9)
        self.finish(p)
        for t in ['a', 'b']:
            self.assertEqual([r['verdict'] for r in self.rows(t)], ['YES', 'YES'])
        self.assertFalse(Path(f'/proc/{child}').exists())
        self.assertEqual([(e['tool'], e['action']) for e in self.events()], [('a', 'restart')])
        self.assertEqual(self.progress()['state'], 'complete')

    def test_repeatedly_crashing_job_is_set_aside_alone(self):
        self.config.update(symbols=['good'], tools={'a': self.tool('a'),
                                                    'c': self.tool('c', ['/nonexistent/solver'])})
        self.finish(self.start(), 1)
        self.assertEqual([r['verdict'] for r in self.rows('a')], ['YES'])
        self.assertEqual([e['action'] for e in self.events()], ['restart']*3+['abandon'])
        s = self.progress()
        self.assertEqual((s['state'], s['set_aside'][0]['tool']), ('interrupted', 'c'))

    def wait_child(self, tool):
        end = time.monotonic()+10
        while time.monotonic() < end:
            found = list((self.root/'tools'/tool/'jobs').glob('*/attempt-*/child.pid'))
            if found and found[0].read_text():
                return int(found[0].read_text())
            time.sleep(.05)
        self.fail('child not started')

    def test_supervisor_sigkill_stops_jobs_without_results(self):
        self.config['symbols'] = ['hang']
        p = self.start()
        states = [self.wait_slot(lambda s, t=t: s.get('tool') == t and s.get('state') == 'running')[1]
                  for t in ['a', 'b']]
        try:
            p.kill()
            p.wait()
            for tool in ['a', 'b']:
                self.wait_slot(lambda s, t=tool: s.get('tool') == t and s.get('state') == 'supervisor_lost')
                self.assertEqual(self.rows(tool), [])
        finally:
            for s in states:
                try:
                    os.kill(s['pid'], 15)
                except ProcessLookupError:
                    pass
            time.sleep(2.5)


class SchedulingTests(unittest.TestCase):
    def test_choose_takes_first_fitting_job_within_caps_and_starts_one_when_idle(self):
        need = {('t', 'big'): 30, ('t', 'small'): 2, ('u', 'mid'): 10, ('u', 'tiny'): 1}.get
        idle, busy = collections.Counter(), collections.Counter(u=1)
        jobs = [('t', 'big'), ('u', 'tiny'), ('t', 'small'), ('u', 'mid')]
        self.assertEqual(full.choose(jobs, need, 12, False, idle, {}), ('u', 'tiny'))
        self.assertEqual(full.choose(jobs, need, 12, False, busy, {'u': 1}), ('t', 'small'))
        self.assertIsNone(full.choose([('t', 'big')], need, 12, False, idle, {}))
        self.assertEqual(full.choose(jobs, need, 0, True, busy, {'u': 1}), ('t', 'big'))
        self.assertIsNone(full.choose([('u', 'mid')], need, 99, True, busy, {'u': 1}))

    def test_victim_is_youngest_job_covering_the_deficit_else_largest(self):
        states = {0: dict(state='running', rss_bytes=20, elapsed_seconds=900),
                  1: dict(state='running', rss_bytes=5, elapsed_seconds=30),
                  2: dict(state='running', rss_bytes=6, elapsed_seconds=10),
                  3: dict(state='finished', rss_bytes=50, elapsed_seconds=1)}
        self.assertEqual(full.choose_victim(states, 4)[0::2], (2, True))
        self.assertEqual(full.choose_victim(states, 6)[0::2], (2, True))
        self.assertEqual(full.choose_victim(states, 7)[0::2], (0, False))
        self.assertEqual(full.choose_victim(states, 30)[0::2], (0, False))
        self.assertIsNone(full.choose_victim({3: states[3]}, 1))

    def test_estimate_prefers_own_group_caps_borrowed_and_scales_prior_peak(self):
        samples = {('t', 'relation', 100): [5, 30], ('t', 'function', 0): [1, 2]}
        self.assertEqual(full.estimate(POLICY, samples, ('t', 'relation', 100), 0), 30)
        self.assertEqual(full.estimate(POLICY, samples, ('t', 'function', 100), 0), 20)
        self.assertEqual(full.estimate(POLICY, samples, ('t', 'function', 1000), 0), 20)
        self.assertEqual(full.estimate(POLICY, samples, ('u', 'function', 0), 0), 4)
        self.assertEqual(full.estimate(POLICY, samples, ('t', 'function', 0), 40), 50)

    def test_queues_put_reruns_apart_and_relations_first_largest_first(self):
        with tempfile.TemporaryDirectory() as temp:
            root = Path(temp)
            symbols = ['R1', 'R2', '$f1', '$f2', '$f3']
            sizes = dict(R1=10, R2=20, **{'$f1': 1, '$f2': 2, '$f3': 3})
            config = dict(symbols=symbols, tools={'a': {}, 'b': {}}, queue_seed=0)
            done = full.job_dir(root, 'a', 2)
            done.mkdir(parents=True)
            (done/'result.json').write_text('{}')
            for index, peak in ((0, 9), (3, 1)):
                job = full.job_dir(root, 'b', index)
                job.mkdir(parents=True)
                (job/'superseded-x.json').write_text(json.dumps(dict(peak_rss_bytes=peak)))
            reruns, remaining = full.build_queues(root, config, sizes)
            self.assertEqual(reruns, [('b', 3), ('b', 0)])
            self.assertEqual(remaining[:3], [('a', 1), ('b', 1), ('a', 0)])
            self.assertEqual(sorted(remaining[3:]), [('a', 3), ('a', 4), ('b', 2), ('b', 4)])
            self.assertEqual(remaining, full.build_queues(root, config, sizes)[1])


if __name__ == '__main__':
    unittest.main()

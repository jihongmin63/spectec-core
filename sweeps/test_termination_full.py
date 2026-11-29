import json
import os
from pathlib import Path
import subprocess
import sys
import tempfile
import time
import unittest

SCRIPT = Path(__file__).with_name('termination_full.py')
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


class FullSweepTests(unittest.TestCase):
    def setUp(self):
        self.temp = tempfile.TemporaryDirectory()
        self.root = Path(self.temp.name)
        fake = self.root/'fake.py'
        fake.write_text(FAKE)
        cpus = sorted(os.sched_getaffinity(0))
        self.config = dict(symbols=['bad', 'crash', 'good'], timeout_seconds=1800,
                          job_wall_seconds=30, deadline_epoch=time.time()+40,
                          poll_seconds=.05, publish_seconds=.05,
                          memory_guard={'cgroup_reserve_bytes': 1, 'host_reserve_bytes': 1},
                          restart_delay_seconds=.1,
                          monitor_cpus=cpus, tools={name:dict(cpus=cpus,environment=dict(os.environ),
                          command=[sys.executable,str(fake),'termination','--tool',name,'--timeout','1800','--all'])
                          for name in ['a','b']})
        self.children=[]

    def tearDown(self):
        for p in self.children:
            if p.poll() is None:
                p.terminate()
                try:p.wait(timeout=8)
                except subprocess.TimeoutExpired:p.kill();p.wait()
        self.temp.cleanup()

    def start(self, worker=None):
        self.assertTrue(SCRIPT.exists(), 'per-job supervisor has not been implemented')
        (self.root/'config.json').write_text(json.dumps(self.config))
        args=[sys.executable,'-B',str(SCRIPT),str(self.root)]
        if worker:args+=['--worker',worker]
        p=subprocess.Popen(args,stdout=subprocess.DEVNULL,stderr=subprocess.PIPE,text=True)
        self.children.append(p)
        return p

    def finish(self,p,code=0):
        _,err=p.communicate(timeout=20)
        self.assertEqual(p.returncode,code,err)

    def wait_state(self,tool,predicate):
        f=self.root/'tools'/tool/'state.json'
        end=time.monotonic()+10
        while time.monotonic()<end:
            if f.exists():
                s=json.loads(f.read_text())
                if predicate(s):return s
            time.sleep(.05)
        self.fail('state not reached')

    def rows(self,tool):
        return [json.loads(f.read_text()) for f in sorted((self.root/'tools'/tool/'jobs').glob('*/result.json'))]

    def test_errors_do_not_stop_other_jobs_or_tools(self):
        self.finish(self.start())
        for t in ['a','b']:
            self.assertEqual([r['verdict'] for r in self.rows(t)],['ERROR','ERROR','YES'])
        s=json.loads((self.root/'progress.json').read_text())
        self.assertEqual((s['state'],s['completed'],s['total']),('complete',6,6))

    def test_resource_cancel_is_one_job_and_cleans_descendants(self):
        self.config['symbols']=['hang','good']
        p=self.start(worker='a')
        s=self.wait_state('a',lambda s:s.get('symbol')=='hang' and s.get('rss_bytes',0)>0)
        request=self.root/'tools/a/cancel-current.json'
        request.write_text(json.dumps(dict(job_id=s['job_id'],reason='test pressure')))
        self.finish(p)
        self.assertEqual([r['verdict'] for r in self.rows('a')],['RESOURCE_LIMIT','YES'])
        pid=int(next((self.root/'tools/a/jobs').glob('*/attempt-*/child.pid')).read_text())
        self.assertFalse(Path(f'/proc/{pid}').exists())

    def test_stale_cancel_does_not_cancel_next_job(self):
        self.config['symbols']=['good']
        d=self.root/'tools/a';d.mkdir(parents=True)
        (d/'cancel-current.json').write_text(json.dumps(dict(job_id='obsolete',reason='old')))
        self.finish(self.start(worker='a'))
        self.assertEqual(self.rows('a')[0]['verdict'],'YES')

    def test_external_wall_limit_records_then_continues(self):
        self.config['symbols']=['hang','good'];self.config['job_wall_seconds']=.3
        self.finish(self.start(worker='a'))
        self.assertEqual([r['verdict'] for r in self.rows('a')],['HARNESS_TIMEOUT','YES'])

    def test_global_stop_leaves_current_unmeasured(self):
        self.config['symbols']=['hang','good']
        p=self.start()
        self.wait_state('a',lambda s:s.get('symbol')=='hang')
        (self.root/'stop.request').touch()
        self.finish(p,1)
        self.assertEqual(self.rows('a'),[])
        self.assertEqual(json.loads((self.root/'progress.json').read_text())['state'],'stopped')

    def test_deadline_launches_nothing(self):
        self.config['deadline_epoch']=time.time()-1
        self.finish(self.start(),1)
        self.assertFalse(any(self.root.glob('tools/*/jobs/*/result.json')))
        self.assertEqual(json.loads((self.root/'progress.json').read_text())['state'],'deadline_reached')

    def test_resume_skips_complete_and_rejects_config_change(self):
        p=self.start();self.finish(p)
        f=next(self.root.glob('tools/a/jobs/*/result.json'));before=f.stat().st_mtime_ns
        self.finish(self.start())
        self.assertEqual(f.stat().st_mtime_ns,before)
        self.config['timeout_seconds']=12
        p=self.start();self.finish(p,1)

    def test_worker_stopped_by_operator_is_not_restarted_and_others_continue(self):
        self.config['symbols']=['hang']
        p=self.start()
        s=self.wait_state('a',lambda s:s.get('symbol')=='hang')
        os.kill(s['pid'],15)
        self.wait_state('a',lambda s:s.get('state')=='stopped')
        b=self.wait_state('b',lambda s:s.get('state')=='running')
        time.sleep(3)
        self.assertEqual(p.poll(),None)
        self.assertEqual(json.loads((self.root/'tools/b/state.json').read_text())['state'],'running')
        self.assertEqual(json.loads((self.root/'tools/a/state.json').read_text())['pid'],s['pid'])
        os.kill(b['pid'],15)
        self.finish(p,1)
        self.assertEqual(json.loads((self.root/'progress.json').read_text())['state'],'interrupted')

    def test_crashed_worker_restarts_without_stopping_others(self):
        self.config['symbols']=['once','good']
        seen=self.root/'tools/b/jobs/0000';seen.mkdir(parents=True);(seen/'seen').touch()
        p=self.start()
        s=self.wait_state('a',lambda s:s.get('symbol')=='once' and s.get('state')=='running')
        child=self.wait_child('a')
        os.kill(s['pid'],9)
        self.finish(p)
        for t in ['a','b']:
            self.assertEqual([r['verdict'] for r in self.rows(t)],['YES','YES'])
        self.assertFalse(Path(f'/proc/{child}').exists())
        events=[json.loads(l) for l in (self.root/'worker-events.jsonl').read_text().splitlines()]
        self.assertEqual([(e['tool'],e['action']) for e in events],[('a','restart')])
        self.assertEqual(json.loads((self.root/'progress.json').read_text())['state'],'complete')

    def test_repeatedly_crashing_worker_is_abandoned_alone(self):
        self.config['symbols']=['good','good2']
        job=self.root/'tools/a/jobs/0000';job.mkdir(parents=True)
        (job/'result.json').write_text(json.dumps(dict(symbol='good2',tool='a',verdict='YES',
                                                       seconds=0,wall_seconds=0,finished_at='x')))
        p=self.start()
        self.finish(p,1)
        self.assertEqual([r['verdict'] for r in self.rows('b')],['YES','YES'])
        events=[json.loads(l) for l in (self.root/'worker-events.jsonl').read_text().splitlines()]
        self.assertEqual([e['action'] for e in events],['restart']*3+['abandon'])
        s=json.loads((self.root/'progress.json').read_text())
        self.assertEqual(s['state'],'interrupted')
        self.assertIn('a',s['reason'])

    def wait_child(self,tool):
        end=time.monotonic()+10
        while time.monotonic()<end:
            found=list((self.root/'tools'/tool/'jobs').glob('*/attempt-*/child.pid'))
            if found and found[0].read_text():return int(found[0].read_text())
            time.sleep(.05)
        self.fail('child not started')

    def test_supervisor_sigkill_stops_workers_without_results(self):
        self.config['symbols']=['hang']
        p=self.start()
        states=[self.wait_state(t,lambda s:s.get('state')=='running') for t in ['a','b']]
        try:
            p.kill();p.wait()
            for tool in ['a','b']:
                self.wait_state(tool,lambda s:s.get('state')=='supervisor_lost')
                self.assertEqual(self.rows(tool),[])
        finally:
            for s in states:
                try:os.kill(s['pid'],15)
                except ProcessLookupError:pass
            time.sleep(2.5)


if __name__=='__main__': unittest.main()

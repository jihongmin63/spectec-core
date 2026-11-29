"""Behavior tests for isolated, deadline-bound parallel benchmark workers."""
import copy
import fcntl
import importlib
import json
import os
from pathlib import Path
import signal
import subprocess
import sys
import tempfile
import time
import unittest

HERE = Path(__file__).resolve().parent


def module(name):
    if not (HERE / (name + '.py')).exists():
        raise AssertionError(name + ' must be implemented')
    return importlib.import_module(name)


class ResourceTest(unittest.TestCase):
    def setUp(self):
        self.topology = {str(i): {'siblings': [i % 4, i % 4 + 4],
                                 'l3': str(i % 4 // 2)} for i in range(8)}
        self.config = dict(tools={'a': {'cpus': [0, 1, 4, 5]},
                                  'b': {'cpus': [2, 3, 6, 7]}},
                           topology=self.topology, memory_mode='cgroup',
                           memory_max_bytes=8 * 2**30, deadline_epoch=2000)
        self.caps = dict(allowed_cpus=list(range(8)), cgroup_writable=True,
                         memory_available=True, parent_memory_max_bytes=80*2**30)

    def test_valid_resources_preserve_budget_and_deadline(self):
        m = module('termination_parallel_resources')
        result = m.validate_resources(self.config, self.topology, self.caps, now=1000)
        self.assertEqual(result['memory_max_bytes'], 8589934592)
        self.assertEqual(result['deadline_epoch'], 2000)
        self.assertEqual(result['cpu_sets']['b'], [2, 3, 6, 7])

    def test_overlapping_or_split_smt_or_missing_cpu_is_rejected(self):
        m = module('termination_parallel_resources')
        for cpus in ([0, 3, 6, 7], [2, 3, 5, 7], [2, 3, 6, 9]):
            with self.subTest(cpus=cpus):
                config = copy.deepcopy(self.config)
                config['tools']['b']['cpus'] = cpus
                with self.assertRaises(ValueError):
                    m.validate_resources(config, self.topology, self.caps, now=1000)

    def test_topology_changes_and_expired_deadline_are_rejected(self):
        m = module('termination_parallel_resources')
        changed = copy.deepcopy(self.topology)
        changed['0']['l3'] = 'other'
        with self.assertRaises(ValueError):
            m.validate_resources(self.config, changed, self.caps, now=1000)
        with self.assertRaises(ValueError):
            m.validate_resources(self.config, self.topology, self.caps, now=2000)

    def test_read_only_cgroup_never_silently_falls_back(self):
        m = module('termination_parallel_resources')
        self.caps['cgroup_writable'] = False
        with self.assertRaises(PermissionError):
            m.validate_resources(self.config, self.topology, self.caps, now=1000)
        self.config['memory_mode'] = 'sampled_watchdog'
        result = m.validate_resources(self.config, self.topology, self.caps, now=1000)
        self.assertEqual(result['memory_mode'], 'sampled_watchdog')

    def test_process_tree_memory_is_aggregated_not_just_the_cli(self):
        m = module('termination_parallel_resources')
        child = subprocess.Popen([sys.executable, '-c',
            'import time; data=bytearray(32*1024*1024); time.sleep(10)'])
        try:
            time.sleep(.2)
            snapshot = m.sample_processes({child.pid: m.live_identity(child.pid)})
            self.assertGreater(snapshot['rss_bytes'], 32*2**20)
            self.assertEqual(snapshot['pids'], [child.pid])
        finally:
            child.kill(); child.wait()

    def test_system_watchdog_ignores_reclaimable_cache_but_stops_for_low_headroom(self):
        m=module('termination_parallel_resources')
        policy=dict(cgroup_reserve_bytes=12*2**30, host_reserve_bytes=8*2**30)
        memory=dict(cgroup_max_bytes=80*2**30, cgroup_current_bytes=76*2**30,
                    inactive_file_bytes=40*2**30, slab_reclaimable_bytes=0,
                    host_available_bytes=30*2**30)
        self.assertIsNone(m.memory_guard_reason(memory,policy))
        memory['inactive_file_bytes']=0
        self.assertIn('cgroup',m.memory_guard_reason(memory,policy))
        memory['cgroup_current_bytes']=20*2**30
        memory['host_available_bytes']=7*2**30
        self.assertIn('host',m.memory_guard_reason(memory,policy))

    def test_system_watchdog_has_no_per_tool_memory_cap(self):
        m=module('termination_parallel_resources')
        self.config.update(memory_mode='system_watchdog',memory_max_bytes=None,
                           memory_guard=dict(cgroup_reserve_bytes=12*2**30,host_reserve_bytes=8*2**30))
        self.caps['cgroup_writable']=False
        result=m.validate_resources(self.config,self.topology,self.caps,now=1000)
        self.assertIsNone(result['memory_max_bytes'])


class ReportTest(unittest.TestCase):
    def test_common_sets_do_not_compare_different_prefixes_as_equal_samples(self):
        m=module('termination_parallel_report')
        row=lambda s,t,v: dict(symbol=s,tool=t,verdict=v,seconds=2.,detail='')
        rows={'a':[row('R','a','YES'),row('S','a','YES')], 'b':[row('R','b','TIMEOUT')]}
        states={'a':{'state':'complete'},'b':{'state':'running'}}
        resources=dict(symbols=['R','S'],timeout_seconds=1800,memory_mode='system_watchdog',tools=['a','b'])
        result=m.summarize_parallel(rows,states,resources,time.time()+100)
        self.assertEqual(result['common_completed'],1)
        self.assertEqual(result['common_yes'],0)
        self.assertEqual(result['completed'],3)
        self.assertEqual(result['max_remaining_budget_seconds'],1800)
        self.assertEqual(result['state'],'running')
        self.assertEqual(result['per_tool']['b']['remaining'],1)

    def test_resource_failure_is_not_completion_and_foreign_rows_are_rejected(self):
        m=module('termination_parallel_report')
        config=dict(symbols=['R'],timeout_seconds=1800,memory_mode='system_watchdog',tools=['a','b'])
        result=m.summarize_parallel({'a':[],'b':[]},{'a':{'state':'resource_limited'},'b':{'state':'stopped'}},config,time.time()+10)
        self.assertEqual(result['state'],'resource_limited')
        with self.assertRaises(ValueError):
            m.summarize_parallel({'a':[dict(symbol='foreign',tool='a',verdict='YES',seconds=1,detail='')],'b':[]},{},config,time.time()+10)


class WorkerTest(unittest.TestCase):
    def fixture(self, directory, code, *, deadline=10, memory=256*2**20):
        resources = module('termination_parallel_resources')
        run = Path(directory)
        tool = run/'tools/a'
        (tool/'logs').mkdir(parents=True)
        script = tool/'fake.py'
        script.write_text(code)
        topology = resources.topology_snapshot()
        first = min(map(int, topology))
        cpus = topology[str(first)]['siblings']
        config = dict(tools={'a': dict(cpus=cpus, command=[sys.executable, str(script)],
                                      cwd=str(tool), environment=dict(os.environ))},
                      symbols=['R'], timeout_seconds=1800, topology=topology,
                      memory_mode='sampled_watchdog', memory_max_bytes=memory,
                      deadline_epoch=time.time()+deadline, poll_seconds=.05,
                      publish_seconds=.1, monitor_cpus=sorted(os.sched_getaffinity(0)))
        (run/'config.json').write_text(json.dumps(config))
        (run/'manifest.json').write_text('{"files": []}')
        return run, tool, config, [sys.executable, str(HERE/'termination_parallel_worker.py'), str(run), 'a']

    def launch(self, command):
        self.assertTrue((HERE/'termination_parallel_worker.py').exists(), 'Worker must be implemented')
        return subprocess.run(command, capture_output=True, text=True, timeout=12)

    def test_complete_non_yes_result_and_affinity_survive_exec(self):
        with tempfile.TemporaryDirectory() as d:
            run, tool, config, cmd = self.fixture(d,
                "import os,json,subprocess,sys\nfrom pathlib import Path\n"
                "p=subprocess.run([sys.executable,'-c','import os,json;print(json.dumps(sorted(os.sched_getaffinity(0))))'],capture_output=True,text=True)\n"
                "Path('affinity.json').write_text(p.stdout)\n"
                "Path('results.tsv').write_text('# spectec-termination-v1\\ttest\\nR\\ta\\tTIMEOUT\\t-\\t1800.000\\t\\n')\n"
                "raise SystemExit(1)\n")
            result = self.launch(cmd)
            self.assertEqual(result.returncode, 0, result.stderr)
            self.assertEqual(json.loads((tool/'affinity.json').read_text()),config['tools']['a']['cpus'])
            state = json.loads((tool/'worker-state.json').read_text())
            self.assertEqual(state['state'],'complete')

    def test_memory_limit_stops_own_tree_and_preserves_completed_results(self):
        with tempfile.TemporaryDirectory() as d:
            original = '# spectec-termination-v1\ttest\n'
            run, tool, config, cmd = self.fixture(d,
                "import time,subprocess,sys\nfrom pathlib import Path\n"
                "p=subprocess.Popen([sys.executable,'-c','import time; x=bytearray(48*1024*1024); time.sleep(30)'],start_new_session=True)\n"
                "Path('solver.pid').write_text(str(p.pid))\n"
                "time.sleep(30)\n", memory=40*2**20)
            (tool/'results.tsv').write_text(original)
            innocent = subprocess.Popen([sys.executable,'-c','import time;time.sleep(20)'])
            try:
                result = self.launch(cmd)
                self.assertNotEqual(result.returncode,0)
                state = json.loads((tool/'worker-state.json').read_text())
                self.assertEqual(state['state'],'resource_limited')
                self.assertEqual((tool/'results.tsv').read_text(),original)
                pid=int((tool/'solver.pid').read_text())
                self.assertIsNone(module('termination_parallel_resources').live_identity(pid))
                self.assertIsNone(innocent.poll())
            finally:
                innocent.kill(); innocent.wait()

    def test_deadline_catches_children_created_during_shutdown(self):
        with tempfile.TemporaryDirectory() as d:
            run, tool, config, cmd = self.fixture(d,
                "import signal,subprocess,sys,time\nfrom pathlib import Path\n"
                "def stop(*args):\n"
                " p=subprocess.Popen([sys.executable,'-c','import time;time.sleep(30)'],start_new_session=True)\n"
                " Path('late.pid').write_text(str(p.pid))\n"
                " raise SystemExit(0)\n"
                "signal.signal(signal.SIGTERM,stop)\nPath('started').write_text('yes')\ntime.sleep(30)\n",
                deadline=.5)
            result=self.launch(cmd)
            self.assertNotEqual(result.returncode,0)
            self.assertEqual(json.loads((tool/'worker-state.json').read_text())['state'],'deadline_reached')
            self.assertIsNone(module('termination_parallel_resources').live_identity(int((tool/'late.pid').read_text())))
            (tool/'started').unlink()
            self.launch(cmd)
            self.assertFalse((tool/'started').exists())

    def test_preexisting_stop_request_does_not_start_solver(self):
        with tempfile.TemporaryDirectory() as d:
            run, tool, config, cmd=self.fixture(d,"from pathlib import Path\nPath('started').touch()\n")
            (run/'stop.request').touch()
            self.launch(cmd)
            self.assertFalse((tool/'started').exists())
            self.assertEqual(json.loads((tool/'worker-state.json').read_text())['state'],'stopped')

    def test_readonly_cgroup_writes_blocked_state_without_starting(self):
        with tempfile.TemporaryDirectory() as d:
            run, tool, config, cmd=self.fixture(d,"from pathlib import Path\nPath('started').touch()\n")
            config['memory_mode']='cgroup'
            config['cgroup_root']=str(run/'missing-cgroup')
            (run/'config.json').write_text(json.dumps(config))
            self.launch(cmd)
            self.assertFalse((tool/'started').exists())
            self.assertEqual(json.loads((tool/'worker-state.json').read_text())['state'],'blocked_resource_setup')

    def test_configuration_change_refuses_resume(self):
        with tempfile.TemporaryDirectory() as d:
            run, tool, config, cmd=self.fixture(d,
                "from pathlib import Path\nPath('started').touch()\n"
                "Path('results.tsv').write_text('# spectec-termination-v1\\ttest\\nR\\ta\\tYES\\t-\\t1.000\\t\\n')\n")
            self.assertEqual(self.launch(cmd).returncode,0)
            (tool/'started').unlink()
            config['timeout_seconds']=600
            (run/'config.json').write_text(json.dumps(config))
            self.assertNotEqual(self.launch(cmd).returncode,0)
            self.assertFalse((tool/'started').exists())

    def test_cli_crash_reaps_orphans_and_is_not_complete(self):
        with tempfile.TemporaryDirectory() as d:
            run, tool, config, cmd=self.fixture(d,
                "import os,signal,subprocess,sys\nfrom pathlib import Path\n"
                "p=subprocess.Popen([sys.executable,'-c','import time;time.sleep(30)'],start_new_session=True)\n"
                "Path('orphan.pid').write_text(str(p.pid))\n"
                "os.kill(os.getpid(),signal.SIGKILL)\n")
            self.assertNotEqual(self.launch(cmd).returncode,0)
            self.assertIsNone(module('termination_parallel_resources').live_identity(int((tool/'orphan.pid').read_text())))
            self.assertEqual(json.loads((tool/'worker-state.json').read_text())['state'],'interrupted')

    def test_worker_deadline_survives_parent_sigkill(self):
        with tempfile.TemporaryDirectory() as d:
            run,tool,config,cmd=self.fixture(d,'import time\ntime.sleep(30)\n',deadline=1.5)
            parent_code=('import subprocess,sys,time\nfrom pathlib import Path\n'
                         'p=subprocess.Popen(sys.argv[2:],start_new_session=True,stdout=subprocess.DEVNULL,stderr=subprocess.DEVNULL)\n'
                         "Path(sys.argv[1]).write_text(str(p.pid))\ntime.sleep(30)\n")
            parent=subprocess.Popen([sys.executable,'-c',parent_code,str(run/'worker.pid'),*cmd])
            worker_pid=None
            try:
                until=time.monotonic()+3
                state={}
                while time.monotonic()<until:
                    path=tool/'worker-state.json'
                    if path.exists(): state=json.loads(path.read_text())
                    if state.get('state')=='running': break
                    time.sleep(.02)
                self.assertEqual(state.get('state'),'running')
                worker_pid=int((run/'worker.pid').read_text())
                parent.kill(); parent.wait()
                until=time.monotonic()+6
                while time.monotonic()<until:
                    state=json.loads((tool/'worker-state.json').read_text())
                    if state['state']=='deadline_reached': break
                    time.sleep(.05)
                self.assertEqual(state['state'],'deadline_reached')
                self.assertEqual(state['deadline_epoch'],config['deadline_epoch'])
                self.assertIsNone(module('termination_parallel_resources').live_identity(state['cli_pid']))
            finally:
                if parent.poll() is None: parent.kill();parent.wait()
                if worker_pid and module('termination_parallel_resources').live_identity(worker_pid):
                    os.kill(worker_pid,signal.SIGTERM)


class ParallelTest(WorkerTest):
    # Only the tests below belong to the parent supervisor; inherited worker
    # tests are omitted from collection via load_tests below.
    def test_two_workers_run_concurrently_and_keep_distinct_results(self):
        with tempfile.TemporaryDirectory() as d:
            run, tool, config, _=self.fixture(d,'',deadline=8)
            b=run/'tools/b'; (b/'logs').mkdir(parents=True)
            topology=config['topology']
            second=next(int(k) for k,v in topology.items() if not set(v['siblings']) & set(config['tools']['a']['cpus']))
            config['tools']['b']=copy.deepcopy(config['tools']['a'])
            config['tools']['b']['cpus']=topology[str(second)]['siblings']
            config['tools']['b']['cwd']=str(b)
            config['max_parallel']=2
            for name in ('a','b'):
                directory=run/'tools'/name
                script=directory/'fake.py'
                script.write_text("from pathlib import Path\nimport time\n"
                    f"p=Path('results.tsv'); p.write_text('# spectec-termination-v1\\ttest\\n')\n"
                    "Path('started').touch()\n"
                    f"while not Path('../{'b' if name=='a' else 'a'}/started').exists(): time.sleep(.02)\n"
                    f"with p.open('a') as f: f.write('R\\t{name}\\tYES\\t-\\t0.1\\t\\n')\n")
                config['tools'][name]['command']=[sys.executable,str(script)]
            (run/'config.json').write_text(json.dumps(config))
            self.assertTrue((HERE/'termination_parallel.py').exists(),'Parallel supervisor must be implemented')
            result=subprocess.run([sys.executable,str(HERE/'termination_parallel.py'),str(run)],capture_output=True,text=True,timeout=12)
            self.assertEqual(result.returncode,0,result.stderr)
            state=json.loads((run/'progress.json').read_text())
            self.assertEqual(state['state'],'complete')
            self.assertEqual(state['completed'],2)
            self.assertEqual(state['common_yes'],1)

    def test_global_memory_guard_prevents_any_worker_start(self):
        with tempfile.TemporaryDirectory() as d:
            run, tool, config, _=self.fixture(d,"from pathlib import Path\nPath('started').touch()\n")
            config.update(memory_mode='system_watchdog',memory_max_bytes=None,
                          memory_guard=dict(cgroup_reserve_bytes=12*2**30,host_reserve_bytes=2**60))
            (run/'config.json').write_text(json.dumps(config))
            self.assertTrue((HERE/'termination_parallel.py').exists(),'Parallel supervisor must be implemented')
            subprocess.run([sys.executable,str(HERE/'termination_parallel.py'),str(run)],capture_output=True,text=True,timeout=8)
            self.assertFalse((tool/'started').exists())
            self.assertEqual(json.loads((run/'progress.json').read_text())['state'],'resource_limited')

    def test_live_previous_worker_is_not_replaced_or_its_state_overwritten(self):
        with tempfile.TemporaryDirectory() as d:
            run,tool,config,_=self.fixture(d,"from pathlib import Path\nPath('started').touch()\n")
            state=dict(tool='a',state='running',pid=os.getpid(),
                       start_ticks=module('termination_parallel_resources').live_identity(os.getpid()),
                       boot_id=Path('/proc/sys/kernel/random/boot_id').read_text().strip())
            original=json.dumps(state)
            (tool/'worker-state.json').write_text(original)
            result=subprocess.run([sys.executable,str(HERE/'termination_parallel.py'),str(run)],capture_output=True,text=True,timeout=8)
            self.assertNotEqual(result.returncode,0)
            self.assertEqual((tool/'worker-state.json').read_text(),original)
            self.assertFalse((tool/'started').exists())

    def test_new_worker_failure_cannot_reuse_previous_complete_state(self):
        with tempfile.TemporaryDirectory() as d:
            run,tool,config,_=self.fixture(d,"from pathlib import Path\nPath('started').touch()\n")
            (tool/'worker-state.json').write_text(json.dumps(dict(tool='a',state='complete')))
            (tool/'results.tsv').write_text('# spectec-termination-v1\ttest\nR\ta\tYES\t-\t1.000\t\n')
            with (tool/'worker.lock').open('a') as lock:
                fcntl.flock(lock,fcntl.LOCK_EX|fcntl.LOCK_NB)
                result=subprocess.run([sys.executable,str(HERE/'termination_parallel.py'),str(run)],capture_output=True,text=True,timeout=8)
            self.assertNotEqual(result.returncode,0)
            self.assertEqual(json.loads((run/'progress.json').read_text())['state'],'interrupted')
            self.assertFalse((tool/'started').exists())


class WorkflowTest(unittest.TestCase):
    def test_failed_preflight_cannot_launch_next_phase(self):
        self.assertTrue((HERE/'termination_parallel_workflow.py').exists(),'Workflow must be implemented')
        with tempfile.TemporaryDirectory() as d:
            root=Path(d); phase=root/'preflight'; phase.mkdir()
            config=dict(phases=['preflight','full'],deadline_epoch=time.time()+10)
            (root/'workflow.json').write_text(json.dumps(config))
            fixture=WorkerTest()
            _,tool,phase_config,_=fixture.fixture(str(phase),
                "from pathlib import Path\nPath('results.tsv').write_text('# spectec-termination-v1\\ttest\\nR\\ta\\tERROR\\t-\\t0.0\\tfailed\\n')\nraise SystemExit(1)\n")
            phase_config['deadline_epoch']=config['deadline_epoch']
            (phase/'config.json').write_text(json.dumps(phase_config))
            result=subprocess.run([sys.executable,str(HERE/'termination_parallel_workflow.py'),str(root)],capture_output=True,text=True,timeout=12)
            self.assertNotEqual(result.returncode,0)
            state=json.loads((root/'progress.json').read_text())
            self.assertEqual(state['phase'],'preflight')
            self.assertEqual(state['state'],'preflight_failed')
            self.assertFalse((root/'full').exists())

    def test_slowdown_gate_excludes_timeouts_and_subsecond_noise(self):
        m=module('termination_parallel_workflow')
        row=lambda s,v,t:dict(symbol=s,tool='a',verdict=v,seconds=t,detail='')
        serial={'a':[row('fast','YES',.1),row('slow','YES',10),row('open','TIMEOUT',120)]}
        parallel={'a':[row('fast','YES',1),row('slow','YES',11),row('open','YES',100)]}
        result=m.compare_pilots(serial,parallel)
        self.assertEqual(result['eligible_pairs'],1)
        self.assertFalse(result['requires_review'])
        parallel['a'][1]['seconds']=16
        self.assertTrue(m.compare_pilots(serial,parallel)['requires_review'])


def load_tests(loader, tests, pattern):
    suite=unittest.TestSuite()
    for cls in (ResourceTest,ReportTest,WorkerTest,WorkflowTest):
        suite.addTests(loader.loadTestsFromTestCase(cls))
    for name in ('test_two_workers_run_concurrently_and_keep_distinct_results',
                 'test_global_memory_guard_prevents_any_worker_start',
                 'test_live_previous_worker_is_not_replaced_or_its_state_overwritten',
                 'test_new_worker_failure_cannot_reuse_previous_complete_state'):
        suite.addTest(ParallelTest(name))
    return suite


if __name__ == '__main__':
    unittest.main()

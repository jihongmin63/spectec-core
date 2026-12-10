import importlib.util
import pathlib
import json
import os
import subprocess
import sys
import time
import signal
import tempfile
import unittest


class MonitorTest(unittest.TestCase):
    def fixture(self, run, code, jobs=None, max_wall_seconds=604800):
        (run/'logs').mkdir()
        child=run/'child.py'
        child.write_text(code)
        config=dict(jobs=jobs or [['R','a']],timeout_seconds=600,max_wall_seconds=max_wall_seconds,
                    command=[sys.executable,str(child)],cwd=str(run),environment=dict(os.environ))
        (run/'config.json').write_text(json.dumps(config))
        return [sys.executable,str(pathlib.Path(__file__).with_name('termination_monitor.py')),str(run)]

    def load_monitor(self):
        path = pathlib.Path(__file__).with_name('termination_monitor.py')
        self.assertTrue(path.exists(), '진행 집계기 구현이 필요합니다')
        spec = importlib.util.spec_from_file_location('monitor', path)
        module = importlib.util.module_from_spec(spec)
        spec.loader.exec_module(module)
        return module

    def test_partial_row_is_not_a_completed_measurement(self):
        m = self.load_monitor()
        with tempfile.TemporaryDirectory() as d:
            p = pathlib.Path(d) / 'results.tsv'
            p.write_text('# spectec-termination-v1\ttest\n$f\ta\tYES\trules=1\t2.000\t\nR\ta\tTIMEOUT')
            rows = m.read_rows(p)
            self.assertEqual(len(rows), 1)
            self.assertEqual(rows[0]['symbol'], '$f')
            self.assertEqual(rows[0]['seconds'], 2.0)

    def test_duplicate_and_invalid_times_are_rejected(self):
        m = self.load_monitor()
        with tempfile.TemporaryDirectory() as d:
            p = pathlib.Path(d) / 'results.tsv'
            row = '$f\ta\tYES\t-\t2.000\t\n'
            p.write_text('# spectec-termination-v1\ttest\n' + row + row)
            with self.assertRaises(ValueError):
                m.read_rows(p)
            p.write_text('# spectec-termination-v1\ttest\n$f\ta\tYES\t-\tnan\t\n')
            with self.assertRaises(ValueError):
                m.read_rows(p)

    def test_summary_distinguishes_running_interrupted_and_complete(self):
        m = self.load_monitor()
        jobs = [('$f', 'a'), ('$f', 'b'), ('R', 'a'), ('R', 'b')]
        rows = [dict(symbol='$f', tool='a', verdict='YES', seconds=2., detail=''),
                dict(symbol='$f', tool='b', verdict='TIMEOUT', seconds=600., detail='')]
        s = m.summarize(rows, jobs, 600, running=True, exit_code=None)
        self.assertEqual(s['completed'], 2)
        self.assertEqual(s['next_job'], ['R', 'a'])
        self.assertEqual(s['remaining_budget_seconds'], 1200)
        self.assertEqual(s['per_tool']['a']['YES'], 1)
        self.assertEqual(s['per_tool']['b']['TIMEOUT'], 1)
        self.assertEqual(s['state'], 'running')
        self.assertEqual(m.summarize(rows, jobs, 600, running=False, exit_code=1)['state'], 'interrupted')
        all_rows = rows + [dict(symbol='R', tool=t, verdict='MAYBE', seconds=1., detail='') for t in ['a','b']]
        s = m.summarize(all_rows, jobs, 600, running=False, exit_code=1)
        self.assertEqual(s['state'], 'complete')
        self.assertIsNone(s['next_job'])

    def test_unknown_job_is_not_counted_as_successful_progress(self):
        m = self.load_monitor()
        with self.assertRaises(ValueError):
            m.summarize([dict(symbol='other', tool='a', verdict='YES', seconds=1., detail='')],
                        [('R', 'a')], 600, running=False, exit_code=0)

    def test_supervisor_preserves_results_and_accepts_non_yes_exit(self):
        self.load_monitor()
        with tempfile.TemporaryDirectory() as d:
            run = pathlib.Path(d)
            (run / 'logs').mkdir()
            original = '# spectec-termination-v1\ttest\n$f\ta\tYES\t-\t2.000\t\n'
            (run / 'results.tsv').write_text(original)
            child = run / 'child.py'
            child.write_text("from pathlib import Path\np=Path('results.tsv')\n"
                             "with p.open('a') as f: f.write('R\\ta\\tTIMEOUT\\t-\\t600.000\\t\\n')\n"
                             "raise SystemExit(1)\n")
            config = dict(jobs=[['$f','a'],['R','a']], timeout_seconds=600,
                          command=[sys.executable,str(child)],cwd=d,environment=dict(os.environ))
            (run / 'config.json').write_text(json.dumps(config))
            monitor = pathlib.Path(__file__).with_name('termination_monitor.py')
            result = subprocess.run([sys.executable,str(monitor),d],capture_output=True,text=True,timeout=10)
            self.assertEqual(result.returncode,0,result.stderr)
            self.assertEqual((run/'results.tsv').read_text(),original+'R\ta\tTIMEOUT\t-\t600.000\t\n')
            status=json.loads((run/'progress.json').read_text())
            self.assertEqual(status['state'],'complete')
            self.assertEqual(status['completed'],2)
            self.assertIn('TIMEOUT',(run/'summary.tsv').read_text())

    def test_cli_validation_error_is_not_complete(self):
        with tempfile.TemporaryDirectory() as d:
            run=pathlib.Path(d)
            command=self.fixture(run,"print('ERROR: termination TSV configuration mismatch')\nraise SystemExit(1)\n")
            (run/'results.tsv').write_text('# spectec-termination-v1\ttest\nR\ta\tTIMEOUT\t-\t600.000\t\n')
            result=subprocess.run(command,capture_output=True,text=True,timeout=10)
            self.assertNotEqual(result.returncode,0)
            self.assertEqual(json.loads((run/'progress.json').read_text())['state'],'interrupted')

    def test_orphan_solver_is_cleaned_when_cli_dies(self):
        with tempfile.TemporaryDirectory() as d:
            run=pathlib.Path(d)
            command=self.fixture(run,"import subprocess,sys,os,signal,time\nfrom pathlib import Path\n"
                "p=subprocess.Popen([sys.executable,'-c','import time;time.sleep(60)'],start_new_session=True)\n"
                "Path('solver.pid').write_text(str(p.pid))\n"
                "os.kill(os.getpid(),signal.SIGKILL)\n")
            pid=None
            try:
                result=subprocess.run(command,capture_output=True,text=True,timeout=10)
                pid=int((run/'solver.pid').read_text())
                self.assertNotEqual(result.returncode,0)
                self.assertIsNone(self.load_monitor().live_identity(pid),'orphan solver survived')
            finally:
                if pid and self.load_monitor().live_identity(pid):
                    os.kill(pid,signal.SIGKILL)

    def test_deadline_is_preserved_and_cleanup_catches_new_children(self):
        with tempfile.TemporaryDirectory() as d:
            run=pathlib.Path(d)
            code=("import subprocess,sys,signal,time\nfrom pathlib import Path\n"
                  "def stop(*args):\n"
                  " p=subprocess.Popen([sys.executable,'-c','import time;time.sleep(60)'],start_new_session=True)\n"
                  " Path('late.pid').write_text(str(p.pid))\n"
                  " raise SystemExit(0)\n"
                  "signal.signal(signal.SIGTERM,stop)\n"
                  "Path('started').write_text('yes')\n"
                  "time.sleep(60)\n")
            command=self.fixture(run,code,max_wall_seconds=1)
            original='# spectec-termination-v1\ttest\n'
            (run/'results.tsv').write_text(original)
            pid=None
            try:
                result=subprocess.run(command,capture_output=True,text=True,timeout=8)
                self.assertNotEqual(result.returncode,0)
                status=json.loads((run/'progress.json').read_text())
                self.assertEqual(status['state'],'deadline_reached')
                pid=int((run/'late.pid').read_text())
                self.assertIsNone(self.load_monitor().live_identity(pid),'child created during shutdown survived')
                clock=(run/'run-clock.json').read_bytes()
                (run/'started').unlink()
                subprocess.run(command,capture_output=True,text=True,timeout=4)
                self.assertFalse((run/'started').exists(),'resume restarted after deadline')
                self.assertEqual((run/'run-clock.json').read_bytes(),clock)
                self.assertEqual((run/'results.tsv').read_text(),original)
            finally:
                if pid and self.load_monitor().live_identity(pid):os.kill(pid,signal.SIGKILL)
                state=run/'process.json'
                if state.exists():
                    process=json.loads(state.read_text())
                    if self.load_monitor().live_identity(process['child_pid']) == process['child_start']:
                        os.kill(process['child_pid'],signal.SIGKILL)


if __name__ == '__main__':
    unittest.main()

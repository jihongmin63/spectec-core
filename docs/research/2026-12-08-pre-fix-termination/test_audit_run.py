"""Artifact-only regression fixtures; no solver runs and no existing run mutations."""
import contextlib
import csv
import hashlib
import importlib.util
import io
import json
import os
from pathlib import Path
import shutil
import sys
import tempfile
import unittest

HERE = Path(__file__).resolve().parent
SPEC = importlib.util.spec_from_file_location('auditor_under_test', HERE/'audit_run.py')
audit_module = importlib.util.module_from_spec(SPEC)
SPEC.loader.exec_module(audit_module)
TOOLS = ('aprove', 'natt', 'nattpp', 'muterm', 'nti', 'mint')
BASE = HERE.parents[2]/'sweeps/termination-pre-fix-20261208'
CYCLES = BASE/'witnesses/full-input-cycle-embeddings.json'
ORDERS = ('Linear LPO MaxPlus StdMat(2) SPO(Model(Finite)) '
          'RPLex(WPO(MaxPlus),StdMat(2)) SPO(RTLex(Mark(MaxPlus),Mark(Linear))) '
          'LexMat(3) SPO(Model(LexMat(3))) SPO(RTLex(Mark(MaxPlus),Mark(MaxPlus)))')


def read(path):
    return json.loads(path.read_text())


def write(path, value):
    path.write_text(json.dumps(value, indent=2)+'\n')


def sha(path):
    return hashlib.sha256(path.read_bytes()).hexdigest()


def json_sha(value):
    return hashlib.sha256(json.dumps(value, sort_keys=True).encode()).hexdigest()


class AuditTests(unittest.TestCase):
    def setUp(self):
        if not CYCLES.exists():
            self.skipTest('current audit requires the archived whole-input cycle index')
        self.temp = tempfile.TemporaryDirectory(prefix='termination-audit-test-')
        self.addCleanup(self.temp.cleanup)
        self.root = Path(self.temp.name)/'run'
        self.root.mkdir()
        self.symbol = 'FixtureRoot'
        self.build()

    def job(self, tool='aprove'):
        return self.root/'tools'/tool/'jobs'/'0000'

    def attempt(self, tool='aprove'):
        return self.job(tool)/'attempt-one'

    def repin(self):
        (self.root/'config.sha256').write_text(json_sha(read(self.root/'config.json'))+'\n')
        (self.root/'manifest.sha256').write_text(sha(self.root/'manifest.json')+'\n')

    def table(self):
        with (self.root/'results.tsv').open('w') as stream:
            writer = csv.writer(stream, delimiter='\t')
            writer.writerow(['symbol','tool','verdict','seconds','wall_seconds','peak_rss_bytes','finished_at','slot'])
            for path in sorted(self.root.glob('tools/*/jobs/*/result.json')):
                r = read(path)
                writer.writerow([r[k] if k != 'seconds' else str(r[k]) for k in
                    ['symbol','tool','verdict','seconds','wall_seconds','peak_rss_bytes','finished_at','slot']])

    def build(self):
        r = self.root
        environment = dict(PATH='/usr/bin:/bin', TZ='Asia/Seoul')
        fake = r/'unused-solver'; fake.write_text('#!/bin/sh\nexit 99\n'); fake.chmod(0o755)
        tool_config = dict(tools={t:dict(executable=str(fake),cwd=str(r),sha256=sha(fake)) for t in TOOLS}, environment=environment)
        write(r/'tool-config.json', tool_config)
        slots = [[0,1,16,17],[2,3,18,19],[4,5,20,21],[8,9,24,25],[10,11,26,27],[12,13,28,29]]
        self.config = dict(symbols=[self.symbol], timeout_seconds=1800,job_wall_seconds=2400,deadline_epoch=None,
            slots=slots,monitor_cpus=[14,15,30,31],tool_slots={'aprove':1},max_infra_retries=3,
            tools={t:dict(command=[sys.executable,'-B',str(BASE/'driver/job_adapter.py'),'--run-root',str(r),
                '--tool',t,'--timeout','1800','--all'],cwd=str(r),environment=environment) for t in TOOLS})
        write(r/'config.json', self.config)
        (r/'symbols.tsv').write_text(self.symbol+'\t1\n')
        files = {}
        contents = {'trs':'(VAR x)\n(RULES f(x) -> x)\n',
            'renamed.trs':'(VAR v_x)\n(RULES f_1_f(v_x) -> v_x)\n',
            'xml':'<problem><trs><rules><rule><lhs><funapp><name>f</name><arg><var>x</var></arg></funapp></lhs><rhs><var>x</var></rhs></rule></rules></trs></problem>\n',
            'ari':'(format TRS)\n(fun f 1)\n(rule (f x) x)\n'}
        for suffix,content in contents.items():
            p = r/('input.'+suffix);p.write_text(content)
        for t in TOOLS:
            suffix = {'aprove':'trs','natt':'xml','nattpp':'ari','mint':'ari','muterm':'renamed.trs','nti':'renamed.trs'}[t]
            p=r/('input.'+suffix);files[t]=dict(path=str(p),sha256=sha(p),bytes=p.stat().st_size)
        self.input_record = dict(files=files,stats='rules=1',empty=False,export_error=None,ctrs_rules=1,trs_rules=1)
        write(r/'inputs.json',{self.symbol:self.input_record})
        immutable=[r/'config.json',r/'inputs.json',r/'tool-config.json',r/'symbols.tsv',fake,*r.glob('input.*'),CYCLES]
        # Include the real template bindings used by the archived cycle index.
        immutable += sorted({Path(row['template']) for row in read(CYCLES)['results']})
        write(r/'manifest.json',dict(role='pilot-separate-from-main',definitions=1,jobs=6,budget_seconds=1800,
            files=[dict(path=str(p),sha256=sha(p)) for p in immutable]))
        self.repin()
        write(r/'progress.json',dict(state='complete',completed=6,total=6))
        for slot,tool in enumerate(TOOLS):
            self.make_attempt(tool, self.attempt(tool))
            adapter=read(self.attempt(tool)/'solver-result.json')
            write(self.job(tool)/'result.json',dict(symbol=self.symbol,tool=tool,verdict='YES',stats='rules=1',
                seconds=1.0,wall_seconds=1.2,peak_rss_bytes=1024,started_at='2026-12-08T18:00:00+09:00',
                finished_at='2026-12-08T18:00:02+09:00',exit_code=0,attempt=str(self.attempt(tool).relative_to(r)),
                slot=slot,cpus=slots[slot],first_global_verdict_seconds=.1,input=adapter['input']))
        self.table()

    def make_attempt(self, tool, attempt):
        logs=attempt/'proofs'/tool;logs.mkdir(parents=True);(attempt/'tmp').mkdir()
        out=logs/'solver.stdout';err=logs/'solver.stderr';out.write_text('YES\n');err.write_text('')
        source=self.input_record['files'][tool];configuration=read(self.root/'tool-config.json')
        executable=configuration['tools'][tool]['executable'];input_path=source['path']
        args={'aprove':[input_path,'1800'],'natt':[input_path,'-V'],'nattpp':['-q',input_path],
              'mint':['-o',ORDERS,input_path],'muterm':['-i',input_path],'nti':[input_path,'-v']}[tool]
        env=dict(configuration['environment'],TMPDIR=str(attempt/'tmp'),TMP=str(attempt/'tmp'),TEMP=str(attempt/'tmp'),TZ='Asia/Seoul')
        metadata=dict(symbol=self.symbol,tool=tool,started_at='2026-12-08T18:00:00+09:00',timeout_seconds=1800.0,
            config_sha256=(self.root/'config.sha256').read_text().strip(),manifest_sha256=(self.root/'manifest.sha256').read_text().strip(),
            input=source,command=[executable]+args,cwd=str(self.root),environment_sha256=json_sha(env),
            tmpdir=str(attempt/'tmp'),solver_invoked=True,solver_pid=99999999,solver_start_ticks='100')
        write(attempt/'invocation.json',metadata)
        metadata.update(verdict='YES',detail='',seconds=1.0,decision_seconds=1.0,wall_seconds=1.1,
            finished_at='2026-12-08T18:00:02+09:00',exit_code=0,natural_exit_code=0,timed_out=False,
            proof_complete=False,stopped_for_proof=False,first_global_verdict='YES',first_global_verdict_seconds=.1,
            stdout=dict(path=str(out),sha256=sha(out)),stderr=dict(path=str(err),sha256=sha(err)))
        write(attempt/'solver-result.json',metadata)
        self.raw(attempt,metadata)

    def raw(self, attempt, adapter):
        tool=adapter['tool'];fingerprint=json_sha(dict(symbol=adapter['symbol'],tool=tool,timeout=1800.0,input=self.input_record['files'][tool]))
        row=[adapter['symbol'],tool,adapter['verdict'],'rules=1',format(adapter['seconds'],'.9f'),adapter.get('detail','')]
        (attempt/'raw.tsv').write_text('# spectec-termination-v1\t'+fingerprint+'\n'+'\t'.join(row)+'\n')

    def invoke(self):
        out=Path(self.temp.name)/'audit'
        with contextlib.redirect_stdout(io.StringIO()):
            audit_module.audit(self.root,out)
        return read(out/'summary.json')

    def rejected(self):
        with self.assertRaises((AssertionError,ValueError,RuntimeError)):
            self.invoke()

    def test_complete_pilot_matrix_is_accepted(self):
        self.assertEqual(self.invoke()['final_rows'],6)

    def test_missing_final_row_is_rejected(self):
        (self.job()/'result.json').unlink();self.rejected()

    def test_duplicate_final_key_is_rejected(self):
        extra=self.root/'tools/aprove/jobs/00000';extra.mkdir();shutil.copyfile(self.job()/'result.json',extra/'result.json');self.rejected()

    def test_duplicate_tsv_key_is_rejected(self):
        p=self.root/'results.tsv';lines=p.read_text().splitlines();lines[-1]=lines[1];p.write_text('\n'.join(lines)+'\n');self.rejected()

    def test_missing_tsv_row_is_rejected(self):
        p=self.root/'results.tsv';p.write_text('\n'.join(p.read_text().splitlines()[:-1])+'\n');self.rejected()

    def test_manifest_claiming_3900_rows_cannot_certify_six(self):
        p=self.root/'manifest.json';d=read(p);d.update(role='main',definitions=650,jobs=3900);write(p,d);self.repin();self.rejected()

    def test_yes_cannot_disagree_with_first_global_no_and_nonzero_exit(self):
        p=self.attempt()/'solver-result.json';d=read(p);log=Path(d['stdout']['path']);log.write_text('NO\n')
        d['stdout']['sha256']=sha(log);d.update(first_global_verdict='NO',natural_exit_code=7,exit_code=7);write(p,d);self.rejected()

    def test_stdout_first_verdict_cannot_disagree_with_recorded_first_verdict(self):
        p=self.attempt()/'solver-result.json';d=read(p);log=Path(d['stdout']['path']);log.write_text('NO\n');d['stdout']['sha256']=sha(log);write(p,d);self.rejected()

    def test_missing_selected_invocation_is_rejected(self):
        (self.attempt()/'invocation.json').unlink()
        with self.assertRaises((AssertionError, ValueError, RuntimeError, FileNotFoundError)):
            self.invoke()

    def test_selected_logs_cannot_be_borrowed_from_another_job(self):
        p=self.attempt()/'solver-result.json';d=read(p);other=read(self.attempt('natt')/'solver-result.json')
        for key in ('stdout','stderr'):
            Path(d[key]['path']).unlink();d[key]=other[key]
        write(p,d);self.rejected()

    def test_malformed_infrastructure_sidecar_is_rejected(self):
        p=self.job()/'result.json';d=read(p);d.update(verdict='INFRA_ERROR',seconds=None);write(p,d)
        (self.attempt()/'infrastructure.json').write_text('not JSON')
        (self.attempt()/'solver-result.json').unlink();(self.attempt()/'raw.tsv').unlink();self.table();self.rejected()

    def test_unselected_solver_attempt_with_foreign_identity_is_rejected(self):
        older=self.job()/'attempt-older';self.make_attempt('aprove',older)
        p=older/'solver-result.json';d=read(p);d.update(symbol='FOREIGN',tool='foreign',verdict='IMPOSSIBLE',seconds=-1);write(p,d);self.rejected()

    def test_unselected_malformed_stop_evidence_is_rejected(self):
        older=self.job()/'attempt-older';older.mkdir();(older/'interrupted.json').write_text('not JSON');self.rejected()

    def test_inputs_metadata_must_be_covered_by_manifest(self):
        p=self.root/'manifest.json';d=read(p);d['files']=[f for f in d['files'] if f['path']!=str(self.root/'inputs.json')];write(p,d);self.repin()
        # Keep every run pin internally consistent: only manifest coverage is wrong.
        for path in self.root.glob('tools/*/jobs/*/attempt-*/*.json'):
            record=read(path)
            if 'manifest_sha256' in record:
                record['manifest_sha256']=(self.root/'manifest.sha256').read_text().strip();write(path,record)
        self.rejected()

    def test_unselected_deadline_reached_attempt_is_valid_interruption(self):
        older=self.job()/'attempt-deadline';older.mkdir()
        write(older/'interrupted.json',dict(reason='deadline_reached',finished_at='2026-12-08T18:00:00+09:00'))
        self.assertEqual(self.invoke()['attempts'],7)

    def test_unselected_worker_freeze_failure_has_index_without_symbol(self):
        older=self.job()/'attempt-freeze';older.mkdir()
        write(older/'infra-error.json',dict(kind='frozen_contract',tool='aprove',index=0,
            detail='Frozen metadata changed',finished_at='2026-12-08T18:00:00+09:00'))
        write(older/'infrastructure.json',dict(symbol=self.symbol,tool='aprove',verdict='INFRA_ERROR',seconds=None,
            wall_seconds=0,peak_rss_bytes=0,finished_at='2026-12-08T18:00:00+09:00',exit_code=75,
            attempt=str(older.relative_to(self.root)),slot=0,cpus=self.config['slots'][0],
            detail=dict(kind='frozen_contract',detail='Frozen metadata changed')))
        self.assertEqual(self.invoke()['attempts'],7)

    def test_harness_timeout_requires_finite_wall_time(self):
        p=self.job()/'result.json';r=read(p);r.update(verdict='HARNESS_TIMEOUT',seconds=None,wall_seconds=float('inf'),
            detail='CLI wall limit including preprocessing',exit_code=75);write(p,r)
        (self.attempt()/'solver-result.json').unlink();(self.attempt()/'raw.tsv').unlink();self.table();self.rejected()

    def test_known_cycle_for_different_input_is_not_joined_by_symbol_alone(self):
        shutil.rmtree(self.root);self.root.mkdir();self.symbol='$strip_prefix_rec';self.build()
        self.assertEqual(self.invoke()['selections']['known_cycle_with_yes'],0)

    def test_normal_timeout_with_no_verdict_is_accepted(self):
        p=self.attempt()/'solver-result.json';d=read(p);log=Path(d['stdout']['path']);log.write_text('')
        d['stdout']['sha256']=sha(log);d.update(verdict='TIMEOUT',first_global_verdict=None,first_global_verdict_seconds=None,
            natural_exit_code=None,exit_code=-15,timed_out=True,decision_seconds=1800.01,seconds=1800.12,wall_seconds=1800.15)
        write(p,d);self.raw(self.attempt(),d)
        p=self.job()/'result.json';r=read(p);r.update(verdict='TIMEOUT',seconds=d['seconds'],wall_seconds=1800.3,exit_code=1,first_global_verdict_seconds=None);write(p,r);self.table()
        self.assertEqual(self.invoke()['per_tool']['aprove']['TIMEOUT'],1)

    def test_nonzero_exit_after_yes_is_solver_error(self):
        p=self.attempt()/'solver-result.json';d=read(p);d.update(verdict='ERROR',natural_exit_code=7,exit_code=7,detail='solver exited with code 7')
        write(p,d);self.raw(self.attempt(),d)
        p=self.job()/'result.json';r=read(p);r.update(verdict='ERROR',exit_code=1);write(p,r);self.table()
        self.assertEqual(self.invoke()['per_tool']['aprove']['ERROR'],1)

    def test_harness_timeout_uses_final_record_without_dedicated_sidecar(self):
        p=self.job()/'result.json';r=read(p);r.update(verdict='HARNESS_TIMEOUT',seconds=None,wall_seconds=2401.0,
            detail='CLI wall limit including preprocessing',exit_code=75);write(p,r)
        (self.attempt()/'solver-result.json').unlink();(self.attempt()/'raw.tsv').unlink()
        interrupted=read(self.attempt()/'invocation.json');interrupted.update(kind='interrupted',detail='adapter received a stop signal',wall_seconds=2400.5,finished_at='2026-12-08T18:40:01+09:00')
        write(self.attempt()/'infra-error.json',interrupted);self.table()
        self.assertEqual(self.invoke()['per_tool']['aprove']['HARNESS_TIMEOUT'],1)


if __name__ == '__main__':
    unittest.main()

import contextlib,csv,hashlib,importlib.util,io,json,shutil
from pathlib import Path
BASE=Path('/tmp/termination-audit-review-op_yfzdc')
SOURCE=Path('/root/spectec-core/docs/research/2026-12-08-pre-fix-termination/audit_run.py')
spec=importlib.util.spec_from_file_location('reviewed_audit',SOURCE)
a=importlib.util.module_from_spec(spec);spec.loader.exec_module(a)
def write(p,d):p.write_text(json.dumps(d,indent=2)+'\n')
def sha(p):return hashlib.sha256(p.read_bytes()).hexdigest()
def read(p):return json.loads(p.read_text())
def pins(r):
 c=read(r/'config.json')
 (r/'config.sha256').write_text(hashlib.sha256(json.dumps(c,sort_keys=True).encode()).hexdigest())
 (r/'manifest.sha256').write_text(sha(r/'manifest.json'))
def table(r):
 rows=[read(p) for p in sorted((r/'tools').glob('*/jobs/*/result.json'))]
 with (r/'results.tsv').open('w') as f:
  w=csv.writer(f,delimiter='\t');w.writerow(['symbol','tool','verdict','seconds'])
  for d in rows:w.writerow([d['symbol'],d['tool'],d['verdict'],str(d['seconds'])])
def build(name,symbol='FixtureRoot'):
 r=BASE/name;r.mkdir()
 cfg=dict(symbols=[symbol],tools={t:{} for t in a.TOOLS},timeout_seconds=1800,tool_slots={'aprove':1},slots=[[0,1,16,17],[2,3,18,19],[4,5,20,21],[8,9,24,25],[10,11,26,27],[12,13,28,29]])
 write(r/'config.json',cfg);write(r/'progress.json',dict(state='complete',completed=6,total=6))
 inp=r/'input.trs';inp.write_text('(VAR x)\n(RULES f(x) -> x)\n')
 input_record=dict(path=str(inp),sha256=sha(inp))
 write(r/'inputs.json',{symbol:dict(files={t:input_record for t in a.TOOLS},stats='rules=1',empty=False,export_error=None,ctrs_rules=1,trs_rules=1)})
 write(r/'manifest.json',dict(role='main',definitions=1,jobs=6,files=[dict(path=str(p),sha256=sha(p)) for p in [r/'config.json',r/'inputs.json',inp]]));pins(r)
 for i,t in enumerate(a.TOOLS):
  job=r/'tools'/t/'jobs'/'0000';attempt=job/'attempt-one';logs=attempt/'proofs'/t;logs.mkdir(parents=True)
  out=logs/'solver.stdout';err=logs/'solver.stderr';out.write_text('YES\n');err.write_text('')
  adapter=dict(symbol=symbol,tool=t,verdict='YES',seconds=1.0,solver_invoked=True,input=input_record,timeout_seconds=1800,first_global_verdict='YES',first_global_verdict_seconds=.9,stdout=dict(path=str(out),sha256=sha(out)),stderr=dict(path=str(err),sha256=sha(err)),natural_exit_code=0,exit_code=0,timed_out=False,config_sha256=(r/'config.sha256').read_text(),manifest_sha256=(r/'manifest.sha256').read_text())
  write(attempt/'solver-result.json',adapter);write(attempt/'invocation.json',adapter)
  (attempt/'raw.tsv').write_text('# spectec-termination-v1\tfixture\n'+f'{symbol}\t{t}\tYES\trules=1\t1.0\t\n')
  write(job/'result.json',dict(symbol=symbol,tool=t,verdict='YES',seconds=1.0,cpus=cfg['slots'][i],slot=i,attempt=str(attempt.relative_to(r))))
 table(r);return r

def job(r,t='aprove'):return r/'tools'/t/'jobs'/'0000'
def attempt(r,t='aprove'):return job(r,t)/'attempt-one'

def false_global(r):
 p=attempt(r)/'solver-result.json';d=read(p);log=Path(d['stdout']['path']);log.write_text('NO\n');d['stdout']['sha256']=sha(log);d['first_global_verdict']='NO';d['natural_exit_code']=7;d['exit_code']=7;write(p,d)
def bad_manifest_counts(r):
 p=r/'manifest.json';d=read(p);d.update(definitions=650,jobs=3900);write(p,d);pins(r)
def bad_infra(r):
 p=job(r)/'result.json';d=read(p);d.update(verdict='INFRA_ERROR',seconds=None);write(p,d)
 (attempt(r)/'infrastructure.json').write_text('not even JSON')
 (attempt(r)/'solver-result.json').unlink();(attempt(r)/'raw.tsv').unlink();(attempt(r)/'proofs/aprove/solver.stdout').write_text('changed raw evidence')
 table(r)
def old_bad_attempt(r):
 p=job(r)/'attempt-older';p.mkdir();d=read(attempt(r)/'solver-result.json');d.update(symbol='FOREIGN',tool='foreign',verdict='IMPOSSIBLE',seconds=-1,timeout_seconds=1);d.pop('input');write(p/'solver-result.json',d)
def unhashed_stopped(r):
 p=job(r)/'attempt-stopped';p.mkdir();(p/'infra-error.json').write_text('malformed JSON');(p/'solver.stdout').write_text('unhashed raw output');(p/'solver.stderr').write_text('unhashed error')
def missing_invocation(r):(attempt(r)/'invocation.json').unlink()
def wrong_log_binding(r):
 p=attempt(r)/'solver-result.json';d=read(p);other=read(attempt(r,'natt')/'solver-result.json')
 for k in ('stdout','stderr'):Path(d[k]['path']).unlink();d[k]=other[k]
 write(p,d)
def harness_timeout(r):
 p=job(r)/'result.json';d=read(p);d.update(verdict='HARNESS_TIMEOUT',seconds=None);write(p,d)
 (attempt(r)/'solver-result.json').unlink();(attempt(r)/'raw.tsv').unlink();write(attempt(r)/'infra-error.json',dict(kind='interrupted',detail='adapter received a stop signal'));table(r)
def duplicate_result(r):
 p=r/'tools/aprove/jobs/00000';p.mkdir();shutil.copyfile(job(r)/'result.json',p/'result.json')
def missing_result(r):(job(r)/'result.json').unlink()
def duplicate_tsv(r):
 p=r/'results.tsv';lines=p.read_text().splitlines();lines[-1]=lines[1];p.write_text('\n'.join(lines)+'\n')
def missing_tsv(r):
 p=r/'results.tsv';lines=p.read_text().splitlines();p.write_text('\n'.join(lines[:-1])+'\n')
def omitted_manifest_metadata(r):
 p=r/'manifest.json';d=read(p);d['files']=[x for x in d['files'] if not x['path'].endswith('inputs.json')];write(p,d);pins(r)
def missing_retry_evidence(r):
 (r/'worker-events.jsonl').write_text(json.dumps(dict(action='retry_infrastructure',tool='aprove',symbol='FixtureRoot',attempts=1,detail=dict(kind='startup')))+'\n')

cases=[('baseline',lambda r:None),('manifest_3900_but_only_6_rows',bad_manifest_counts),('wrong_first_global_and_exit',false_global),('malformed_infra_sidecar_unhashed_logs',bad_infra),('unselected_foreign_invalid_result',old_bad_attempt),('unhashed_stopped_attempt',unhashed_stopped),('missing_selected_invocation',missing_invocation),('logs_point_to_other_job',wrong_log_binding),('valid_harness_timeout_shape',harness_timeout),('missing_recorded_retry_attempt',missing_retry_evidence),('inputs_not_in_manifest',omitted_manifest_metadata),('duplicate_final_result',duplicate_result),('missing_final_result',missing_result),('duplicate_results_tsv',duplicate_tsv),('missing_results_tsv',missing_tsv),('known_cycle_different_input',lambda r:None)]
summary=[]
for name,mutate in cases:
 r=build(name,'$strip_prefix_rec' if name=='known_cycle_different_input' else 'FixtureRoot');mutate(r)
 try:
  with contextlib.redirect_stdout(io.StringIO()):a.audit(r,r/'audit-output')
  outcome='ACCEPTED';details=read(r/'audit-output/summary.json');extra=dict(final_rows=details['final_rows'],attempts=details['attempts'],selections=details['selections'])
 except Exception as e:outcome='REJECTED';extra=dict(error=type(e).__name__+': '+str(e))
 summary.append(dict(case=name,outcome=outcome,**extra));print(name,outcome,extra)
write(BASE/'reproduction-results.json',summary)
print('audit_source_sha256',sha(SOURCE))

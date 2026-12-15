import pathlib,subprocess,json,time,hashlib
out=pathlib.Path(__file__).resolve().parent
base=out.parent
root=base.parents[3]
rows=[]
for mode in ['IL','SL']:
 for wrapper,selection,det in [('Audit_overlap','all','false'),('Audit_overlap','all','true'),('Audit_overlap','1','false'),('Audit_overlap','2','false'),('Audit_default','all','true'),('Audit_optional','all','true'),('Audit_given','all','true')]:
  label=f'{wrapper}-{mode}-{selection}-{det}'
  log=out/'logs'/(label+'.log')
  cmd=[str(base/'harness/run.exe'),str(root/'spectec/specs/p4'),str(base/'partition.spectec'),wrapper,mode,selection,det]
  start=time.monotonic()
  with log.open('w') as f:
   try: code=subprocess.run(cmd,cwd=root,stdout=f,stderr=subprocess.STDOUT,timeout=60).returncode
   except subprocess.TimeoutExpired: code='TIMEOUT'
  text=log.read_text()
  row={'label':label,'mode':mode,'wrapper':wrapper,'selection':selection,'determinism_check':det=='true','command':cmd,'exit_code':code,'seconds':time.monotonic()-start,'log':str(log.relative_to(out)),'log_sha256':hashlib.sha256(log.read_bytes()).hexdigest(),'result_lines':[x for x in text.splitlines() if x.startswith(('RESULT','FUNCTION_RESULT','INPUT_CHECKS','HARNESS_ERROR'))]}
  rows.append(row)
  (out/'partition-results.json').write_text(json.dumps(rows,indent=2)+'\n')
  print(json.dumps(row),flush=True)

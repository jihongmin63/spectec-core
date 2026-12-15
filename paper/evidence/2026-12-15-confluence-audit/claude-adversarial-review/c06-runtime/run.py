import pathlib,subprocess,json,time,hashlib
out=pathlib.Path(__file__).resolve().parent
root=out.parents[4]
rows=[]
for mode in ['IL','SL']:
 for case in ['distinct','duplicate']:
  cmd=['./spectecx','p4','typecheck','-p',str(out/(case+'.p4'))]+(['--sl'] if mode=='SL' else [])
  start=time.monotonic()
  try:
   r=subprocess.run(cmd,cwd=root,capture_output=True,text=True,timeout=40);code=r.returncode;stdout=r.stdout;stderr=r.stderr
  except subprocess.TimeoutExpired as e:
   code='TIMEOUT';stdout=(e.stdout or b'').decode();stderr=(e.stderr or b'').decode()
  stem=case+'-'+mode
  (out/(stem+'.stdout.log')).write_text(stdout);(out/(stem+'.stderr.log')).write_text(stderr)
  row={'case':case,'mode':mode,'command':cmd,'exit_code':code,'seconds':time.monotonic()-start,'stdout':stem+'.stdout.log','stderr':stem+'.stderr.log','program_sha256':hashlib.sha256((out/(case+'.p4')).read_bytes()).hexdigest(),'stdout_sha256':hashlib.sha256(stdout.encode()).hexdigest(),'stderr_sha256':hashlib.sha256(stderr.encode()).hexdigest()}
  rows.append(row);print(json.dumps(row),flush=True)
  (out/'results.json').write_text(json.dumps(rows,indent=2)+'\n')

import datetime,hashlib,json,pathlib,subprocess,time
out=pathlib.Path(__file__).resolve().parent
c=json.loads((out/'launch-config.json').read_text())
m=json.loads((out/'payload-manifest.json').read_text())
for e in m['entries']:
 p=out/'payload'/e['path'];assert hashlib.sha256(p.read_bytes()).hexdigest()==e['sha256']
s=json.loads((out/'status.json').read_text());s.update(state='running',executed=True,approval='approval.json',reason='User explicitly approved external transfer of the prepared payload.',started_at=datetime.datetime.now(datetime.timezone.utc).isoformat(),tmux_session=c['tmux_session'],session_id=c['session_id'])
(out/'status.json').write_text(json.dumps(s,indent=2)+'\n')
with (out/c['stdin']).open('rb') as inp,(out/c['stdout']).open('wb') as stdout,(out/c['stderr']).open('wb') as stderr:
 p=subprocess.Popen(c['command'],cwd=c['cwd'],stdin=inp,stdout=stdout,stderr=stderr)
 s['pid']=p.pid;(out/'status.json').write_text(json.dumps(s,indent=2)+'\n')
 code=p.wait()
s.update(exit_code=code,finished_at=datetime.datetime.now(datetime.timezone.utc).isoformat(),state='process_finished_pending_adjudication' if code==0 else 'execution_failed')
texts=[];result=None
for line in (out/c['stdout']).read_text().splitlines():
 try:r=json.loads(line)
 except ValueError:continue
 if r.get('type')=='assistant':
  for block in r.get('message',{}).get('content',[]):
   if block.get('type')=='text':texts.append(block['text'])
 if r.get('type')=='result':result=r
(out/'review-text.md').write_text('\n\n'.join(texts)+'\n')
if result:
 (out/'result.json').write_text(json.dumps(result,indent=2)+'\n')
 if result.get('is_error'):s['state']='review_error'
s['result_received']=result is not None
(out/'status.json').write_text(json.dumps(s,indent=2)+'\n')
print(json.dumps(s,indent=2))

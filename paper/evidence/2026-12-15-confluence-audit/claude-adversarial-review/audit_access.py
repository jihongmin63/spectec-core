import hashlib,json,pathlib,collections
OUT=pathlib.Path(__file__).resolve().parent
PAYLOAD=(OUT/'payload').resolve()
records=[];initial=[];denied=[];results={}
stream=[]
for line in (OUT/'review-stream.jsonl').read_text().splitlines():
 try:r=json.loads(line)
 except ValueError:continue
 stream.append(r)
 if r.get('type')=='user':
  for b in r.get('message',{}).get('content',[]):
   if b.get('type')=='tool_result':results[b['tool_use_id']]=b
for line in (OUT/'review-stream.jsonl').read_text().splitlines():
 try:r=json.loads(line)
 except ValueError:continue
 if r.get('type')=='system' and r.get('subtype')=='init':initial.append({'model':r.get('model'),'tools':r.get('tools'),'session_id':r.get('session_id')})
 if r.get('type')=='assistant':
  for b in r.get('message',{}).get('content',[]):
   if b.get('type')!='tool_use':continue
   name=b['name'];args=b.get('input',{});assert name in ['Read','Grep','Glob'],name
   requested=args.get('file_path',args.get('path','.'))
   p=pathlib.Path(requested);p=p if p.is_absolute() else PAYLOAD/p
   if not p.resolve().is_relative_to(PAYLOAD):
    result=results.get(b['id'],{})
    assert result.get('is_error') and '--restricted confines the file tools' in result.get('content',''),(name,requested,result)
    denied.append({'tool':name,'path':requested,'tool_use_id':b['id'],'denial':result['content']})
    continue
   records.append({'tool':name,'path':str(p.resolve().relative_to(PAYLOAD)),'offset':args.get('offset'),'limit':args.get('limit')})
m=json.loads((OUT/'payload-manifest.json').read_text())
for e in m['entries']:
 p=PAYLOAD/e['path'];assert hashlib.sha256(p.read_bytes()).hexdigest()==e['sha256'],e['path']
report={'all_tools_read_only':True,'all_successful_explicit_paths_inside_approved_payload':True,'outside_requests_denied':denied,'payload_hashes_unchanged':len(m['entries']),'tool_calls':len(records)+len(denied),'inside_payload_requests':len(records),'tool_counts':dict(collections.Counter(r['tool'] for r in records)),'initialization':initial,'accesses':records}
(OUT/'access-audit.json').write_text(json.dumps(report,indent=2)+'\n')
print(json.dumps({k:v for k,v in report.items() if k not in ['accesses','initialization']},indent=2))

import datetime,json,pathlib,time
out=pathlib.Path(__file__).resolve().parent
while not (out/'LOCAL_REVIEW_FINISHED').exists():
 counts={}
 for batch in sorted((out/'batches').glob('batch-*')):
  p=batch/'results.jsonl'
  count=0
  if p.exists():
   for line in p.read_text().splitlines():
    try: json.loads(line);count+=1
    except json.JSONDecodeError: pass
  counts[batch.name]=count
 row={'timestamp':datetime.datetime.now(datetime.timezone.utc).isoformat(),'written_groups':counts,'total':sum(counts.values()),'claude':'awaiting_external_transfer_approval'}
 print(json.dumps(row),flush=True)
 (out/'monitor-status.json').write_text(json.dumps(row,indent=2)+'\n')
 time.sleep(20)

#!/usr/bin/env python3
from pathlib import Path
import subprocess,time,datetime,json,os
OUT=Path(__file__).resolve().parent
contract=json.loads((OUT/'build-contract.json').read_text())
def now():return datetime.datetime.now(datetime.timezone(datetime.timedelta(hours=9))).isoformat()
def sample(pid):
 rows=[]
 def visit(n):
  try:
   stat=Path(f'/proc/{n}/stat').read_text();fields=stat[stat.rindex(')')+2:].split()
   rss=int(fields[21])*os.sysconf('SC_PAGE_SIZE')
   affinity=sorted(os.sched_getaffinity(n));rows.append({'pid':n,'rss_bytes':rss,'affinity':affinity})
   for child in Path(f'/proc/{n}/task/{n}/children').read_text().split():visit(int(child))
  except (FileNotFoundError,ProcessLookupError,PermissionError):pass
 visit(pid)
 mem={}
 for line in Path('/proc/meminfo').read_text().splitlines():
  key,value=line.split(':',1)
  if key in ['MemAvailable','MemFree','SwapFree']:mem[key+'_kib']=int(value.split()[0])
 return {'at_kst':now(),'tree_rss_bytes':sum(x['rss_bytes'] for x in rows),'processes':rows,**mem}
started=now();begin=time.monotonic()
argv=['/usr/bin/time','-v','-o',str(OUT/'build-time.txt'),*contract['build_argv']]
with (OUT/'build.stdout').open('wb') as stdout,(OUT/'build.stderr').open('wb') as stderr,(OUT/'build-memory.jsonl').open('w') as observations:
 p=subprocess.Popen(argv,stdout=stdout,stderr=stderr)
 records=[]
 while p.poll() is None:
  s=sample(p.pid);records.append(s);observations.write(json.dumps(s)+'\n');observations.flush();time.sleep(.25)
 code=p.wait()
result={'argv':argv,'started_kst':started,'finished_kst':now(),'elapsed_seconds':time.monotonic()-begin,'exit_code':code,'monitor_affinity':sorted(os.sched_getaffinity(0)),'samples':len(records),'sample_interval_seconds':.25,'peak_sampled_process_tree_rss_bytes':max((x['tree_rss_bytes'] for x in records),default=0),'minimum_system_MemAvailable_kib':min((x['MemAvailable_kib'] for x in records),default=0),'max_child_affinity_is_within_requested':all(set(y['affinity'])<=set(contract['cpu_affinity']) for x in records for y in x['processes']),'memory_scope':'sampled aggregate build process tree RSS; shared pages may be double-counted. time -v separately gives maximum RSS.'}
(OUT/'build-result.json').write_text(json.dumps(result,indent=2)+'\n');print(json.dumps(result,indent=2));raise SystemExit(code)

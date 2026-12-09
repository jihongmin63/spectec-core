"""Audit immutable research evidence and preexisting worktree contents; no semantic evaluator."""
import argparse,datetime,hashlib,html,json,re,subprocess
from pathlib import Path
from syntax_audit import verify
BASE=Path(__file__).resolve().parent
WORKTREE=BASE.parents[2]
def sha(path):return hashlib.sha256(path.read_bytes()).hexdigest()
def git(*args):return subprocess.check_output(['git',*args],cwd=WORKTREE)
def run():
 initial=json.loads((BASE/'baseline.json').read_text());changed=[]
 for name,meta in initial['files'].items():
  p=WORKTREE/name
  if 'sha256' in meta:
   if not p.is_file() or sha(p)!=meta['sha256']:changed.append(name)
  elif p.is_file():changed.append(name)
 rows=[];inputs=[]
 for path in sorted((BASE/'web').glob('*/result.json')):
  d=path.parent;m=json.loads(path.read_text());start=json.loads((d/'started.json').read_text());q=json.loads((d/'request.json').read_text())
  assert m['start_kst']==start['start_kst'];assert q['txtTimeout']==str(m['budget_s'])
  assert q['txtTrs'].encode()==(d/'input.cops').read_bytes()
  assert sha(d/'input.cops')==m['cops_sha256'];assert sha(d/'input.ari')==m['ari_sha256']
  assert sha(BASE/m['source_path'])==m['cops_sha256']
  assert sha((BASE/m['source_path']).with_suffix('.ari'))==m['ari_sha256']
  inputs.append(verify(d/'input.ari',d/'input.cops'))
  raw=d/'response.html'
  if raw.exists():
   assert sha(raw)==m['raw_sha256']
   txt=html.unescape(re.sub('<[^>]+>','',raw.read_bytes().decode(errors='replace')))
   assert txt==(d/'response.txt').read_text()
   first=next((x.strip() for x in txt.splitlines() if x.strip()),'')
   match=re.match(r'^(YES|NO|MAYBE|TIMEOUT|UNKNOWN|Unknown)(?:\s|$)',first)
   verdict=match.group(1) if match else 'UNPARSED';assert verdict==m['verdict']
   m['audited_explicit_timeout']=verdict=='TIMEOUT'
   m['timeout_field_correction']=m.get('explicit_timeout')!=m['audited_explicit_timeout']
  rows.append(m)
 rows.sort(key=lambda m:m['start_kst'])
 for a,b in zip(rows,rows[1:]):assert a['end_kst']<=b['start_kst'],(a['label'],b['label'])
 pending=[p.parent.name for p in (BASE/'web').glob('*/started.json') if not (p.parent/'result.json').exists()]
 statuses=set()
 for args in [('diff','--name-only','-z'),('diff','--cached','--name-only','-z'),('ls-files','--others','--exclude-standard','-z')]:statuses.update(x.decode() for x in git(*args).split(b'\0') if x)
 added=sorted(statuses-set(initial['files']));prefix=str(BASE.relative_to(WORKTREE))+'/'
 outside=[p for p in added if not p.startswith(prefix)]
 counts={v:sum(m['verdict']==v for m in rows) for v in sorted(set(m['verdict'] for m in rows))}
 return {'audit_kst':datetime.datetime.now(datetime.timezone(datetime.timedelta(hours=9))).isoformat(),'head':git('rev-parse','HEAD').decode().strip(),'head_unchanged':git('rev-parse','HEAD').decode().strip()==initial['head'],'branch':git('branch','--show-current').decode().strip(),'preserved_existing_file_count':len(initial['files'])-len(changed),'initial_existing_file_count':len(initial['files']),'changed_existing_files':changed,'tracked_diff_unchanged':hashlib.sha256(git('diff','--binary')).hexdigest()==initial['diff_sha256'],'cached_diff_unchanged':hashlib.sha256(git('diff','--cached','--binary')).hexdigest()==initial['cached_diff_sha256'],'new_paths_outside_research':outside,'serial':True,'pending_requests':pending,'submitted_input_pairs':inputs,'runs':rows,'verdict_counts':counts,'timeout_correction_note':'First two raw result metadata fields matched body Timeout headings; only top-level TIMEOUT counts. No raw/result overwrite.'}
if __name__=='__main__':
 ap=argparse.ArgumentParser();ap.add_argument('--out',type=Path);a=ap.parse_args();result=run()
 if a.out:
  with a.out.open('x') as f:json.dump(result,f,ensure_ascii=False,indent=2);f.write('\n')
 print(json.dumps({k:v for k,v in result.items() if k not in ['runs','submitted_input_pairs']},ensure_ascii=False,indent=2))

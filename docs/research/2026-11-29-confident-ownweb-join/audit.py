"""Evidence audit, not a semantic evaluator or confluence checker."""
import hashlib,html,json,re
from pathlib import Path
from probe import OUT,parse_ari
ROOT=OUT.parents[2]
def digest(p):return hashlib.sha256(p.read_bytes()).hexdigest()
def parse_term(s):
 ts=iter(re.findall(r'[A-Za-z0-9_]+|[(),]',s)); cur=next(ts,None)
 def term():
  nonlocal cur
  name=cur;assert name and name not in '(),'
  cur=next(ts,None)
  if cur!='(':return name
  cur=next(ts,None);args=[]
  while cur!=')':
   args.append(term())
   if cur==',':cur=next(ts,None)
   else:assert cur==')'
  cur=next(ts,None)
  return [name]+args
 ans=term();assert cur is None;return ans
rows=[]; inputs=[]
for ari in sorted(OUT.glob('*.ari')):
 forms=parse_ari(ari.read_text()); source=[x for x in forms if x[0]=='rule']
 cops=ari.with_suffix('.cops').read_text();assert cops.startswith('(CONDITIONTYPE JOIN)\n')
 target=[]
 for line in cops.splitlines():
  if ' -> ' not in line:continue
  lhs,tail=line.strip().split(' -> ',1);parts=tail.split(' | ',1)
  r=['rule',parse_term(lhs),parse_term(parts[0])]
  if len(parts)==2:
   # Commas separating conditions have spaces; function commas have none.
   for cond in parts[1].split(', '):
    l,h=cond.split(' == ');r.append(['=',parse_term(l),parse_term(h)])
  target.append(r)
 assert source==target,ari.name
 sig={f[1]:int(f[2]) for f in forms if f[0]=='fun'};used={}
 def check(t):
  if isinstance(t,str):
   if t in sig:used[t]=0
  else:
   used[t[0]]=len(t)-1
   for x in t[1:]:check(x)
 for r in target:
  check(r[1]);check(r[2])
  for c in r[3:]:check(c[1]);check(c[2])
 assert used==sig,(ari.name,used,sig)
 inputs.append({'name':ari.stem,'rules':len(source),'ari_sha256':digest(ari),'cops_sha256':digest(ari.with_suffix('.cops'))})
for result in sorted(OUT.glob('*.result.json')):
 m=json.loads(result.read_text());stem=result.name.removesuffix('.result.json');rp=OUT/(stem+'.request.json')
 req=json.loads(rp.read_text());assert req['txtTimeout']==str(m['budget_s'])
 assert hashlib.sha256(req['txtTrs'].encode()).hexdigest()==m['input_sha256']
 assert req['txtTrs']==(OUT/(m['case']+'.cops')).read_text()
 raw=OUT/(stem+'.html')
 if raw.exists():
  assert digest(raw)==m['raw_sha256']
  text=html.unescape(re.sub('<[^>]+>','',raw.read_text()))
  assert text==(OUT/(stem+'.txt')).read_text()
  first=next((x.strip() for x in text.splitlines() if x.strip()),'')
  verdict=first if first in ['YES','NO','MAYBE','TIMEOUT','UNKNOWN','Unknown'] else 'UNPARSED'
  assert m['verdict'] in ['UNPARSED',verdict]
  m.update(audited_verdict=verdict,first_line=first,join_echo='->*<-' in text,raw_bytes=raw.stat().st_size,timeout_explicit=bool(re.search(r'\bTIMEOUT\b|^Timeout',text,re.M)))
 rows.append(m)
rows.sort(key=lambda m:m['start_kst'])
for a,b in zip(rows,rows[1:]):assert a['end_kst']<=b['start_kst']
initial=json.loads((OUT/'initial-preservation.json').read_text())
changed=[f for f,h in initial.items() if not (ROOT/f).is_file() or digest(ROOT/f)!=h]
assert not changed,changed
result={'input_pairs_verified':inputs,'runs':rows,'preserved_existing_files':len(initial),'changed_existing_files':changed,'serial':True,'note':'Initial two result JSON files have UNPARSED; audited_verdict reads only the first top-level response line. Raw files unchanged.'}
(OUT/'validation.json').write_text(json.dumps(result,indent=2))
print(json.dumps({'input_pairs':len(inputs),'runs':len(rows),'preserved':len(initial),'verdicts':[(r['case'],r.get('audited_verdict',r['verdict']),r['wall_s']) for r in rows]},indent=2))

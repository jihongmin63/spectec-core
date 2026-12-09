"""Research-only syntax conversion and serial own-web submissions; no checker."""
import os,sys,re,json,time,datetime,hashlib,urllib.request,urllib.parse,html
from pathlib import Path
os.environ['TZ']='Asia/Seoul'
OUT=Path(__file__).resolve().parent
OLD=OUT.parent/'frozen-join-translation-experiments'
def stamp(): return datetime.datetime.now().astimezone().isoformat()
def parse_ari(text):
 tokens=iter(re.findall(r'\(|\)|[^\s()]+',text))
 def read(t):
  if t!='(': return t
  a=[]
  for t in tokens:
   if t==')': return a
   a.append(read(t))
  raise ValueError('unclosed')
 return [read(t) for t in tokens]
def convert(text):
 forms=parse_ari(text); assert forms[0]==['format','CTRS','join']
 sig={x[1]:int(x[2]) for x in forms if x[0]=='fun'}; variables=set()
 def term(t):
  if isinstance(t,str):
   if t not in sig: variables.add(t)
   else: assert sig[t]==0
   return t
  assert t[0] in sig and len(t)-1==sig[t[0]]
  return t[0]+'('+','.join(map(term,t[1:]))+')'
 rules=[]
 for r in forms:
  if r[0]!='rule': continue
  s=term(r[1])+' -> '+term(r[2])
  if r[3:]:
   assert all(c[0]=='=' and len(c)==3 for c in r[3:])
   s+=' | '+', '.join(term(c[1])+' == '+term(c[2]) for c in r[3:])
  rules.append(s)
 return '(CONDITIONTYPE JOIN)\n(VAR '+' '.join(sorted(variables))+')\n(RULES\n  '+'\n  '.join(rules)+'\n)\n'
def prepare(names):
 for name in names:
  ari=(OLD/(name+'.ari')).read_text()
  for suffix,body in [('.ari',ari),('.cops',convert(ari))]:
   with (OUT/(name+suffix)).open('x') as f: f.write(body)
def submit(name,budget):
 inp=(OUT/(name+'.cops')).read_text(); stem=f'{name}-{budget}'
 payload={'txtTrs':inp,'txtTimeout':str(budget)}
 meta={'case':name,'tool':'CONFident own web (form label v1.0; executable version unknown)','url':'http://zenon.dsic.upv.es/cgi-bin/confident.cgi','budget_s':budget,'start_kst':stamp(),'input_sha256':hashlib.sha256(inp.encode()).hexdigest(),'policy':'UNVERIFIED-TOOL; target only'}
 with (OUT/(stem+'.request.json')).open('x') as f: json.dump(payload,f,indent=2)
 (OUT/'progress.json').write_text(json.dumps(meta,indent=2))
 start=time.monotonic()
 try:
  req=urllib.request.Request(meta['url'],data=urllib.parse.urlencode(payload).encode())
  with urllib.request.urlopen(req,timeout=budget+40) as r:
   raw=r.read();meta.update(http_status=r.status,headers=dict(r.headers))
  (OUT/(stem+'.html')).write_bytes(raw)
  txt=html.unescape(re.sub('<[^>]+>','',raw.decode(errors='replace')))
  (OUT/(stem+'.txt')).write_text(txt)
  first=next((s.strip() for s in txt.splitlines() if s.strip()),'')
  meta['verdict']=first if first in ('YES','NO','MAYBE','TIMEOUT','UNKNOWN','Unknown') else 'UNPARSED'
  meta['first_line']=first
  meta['join_echo']='->*<-' in txt
  meta['raw_sha256']=hashlib.sha256(raw).hexdigest()
 except Exception as e: meta.update(verdict='TRANSPORT-ERROR',error=repr(e))
 meta.update(end_kst=stamp(),wall_s=round(time.monotonic()-start,3))
 (OUT/(stem+'.result.json')).write_text(json.dumps(meta,indent=2))
 (OUT/'progress.json').write_text(json.dumps(meta,indent=2))
 print(json.dumps(meta),flush=True)
if __name__=='__main__':
 if sys.argv[1]=='prepare': prepare(sys.argv[2:])
 else:
  for name in sys.argv[3:]: submit(name,int(sys.argv[2]))

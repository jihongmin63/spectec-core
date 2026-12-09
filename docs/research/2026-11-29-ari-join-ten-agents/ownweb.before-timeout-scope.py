"""Research-only own-web transport. No semantic checker; immutable per-run evidence."""
import argparse,datetime,fcntl,hashlib,html,json,os,re,time,urllib.parse,urllib.request
from pathlib import Path
os.environ['TZ']='Asia/Seoul'
ROOT=Path(__file__).resolve().parent
ENDPOINT='http://zenon.dsic.upv.es/cgi-bin/confident.cgi'
def stamp():return datetime.datetime.now(datetime.timezone(datetime.timedelta(hours=9))).isoformat()
def digest(raw):return hashlib.sha256(raw).hexdigest()
def save(path,data):
 with path.open('x',encoding='utf-8') as f:json.dump(data,f,ensure_ascii=False,indent=2);f.write('\n')
def submit(path,budget,label):
 path=path.resolve();assert path.is_relative_to(ROOT)
 assert path.suffix=='.cops';ari=path.with_suffix('.ari');assert ari.is_file()
 data=path.read_bytes();assert data.startswith(b'(CONDITIONTYPE JOIN)')
 dest=ROOT/'web'/label;dest.mkdir(parents=True,exist_ok=False)
 m={'case':path.stem,'source_path':str(path.relative_to(ROOT)),'label':label,'budget_s':budget,'start_kst':stamp(),'tool':'CONFident own web','form_label':'CONFident v1.0','executable_version':'unknown','url':ENDPOINT,'policy':'UNVERIFIED-TOOL; target result only','cops_sha256':digest(data),'ari_sha256':digest(ari.read_bytes())}
 for suffix,raw in [('.ari',ari.read_bytes()),('.cops',data)]:
  with (dest/('input'+suffix)).open('xb') as f:f.write(raw)
 payload={'txtTrs':data.decode(),'txtTimeout':str(budget)}
 save(dest/'request.json',payload);save(dest/'started.json',m)
 print(json.dumps({'event':'started',**m},ensure_ascii=False),flush=True)
 start=time.monotonic()
 try:
  req=urllib.request.Request(ENDPOINT,data=urllib.parse.urlencode(payload).encode())
  with urllib.request.urlopen(req,timeout=budget+60) as response:
   raw=response.read();m.update(http_status=response.status,headers=dict(response.headers))
  with (dest/'response.html').open('xb') as f:f.write(raw)
  text=html.unescape(re.sub('<[^>]+>','',raw.decode(errors='replace')))
  with (dest/'response.txt').open('x') as f:f.write(text)
  first=next((s.strip() for s in text.splitlines() if s.strip()),'')
  v=re.match(r'^(YES|NO|MAYBE|TIMEOUT|UNKNOWN|Unknown)(?:\s|$)',first)
  m.update(first_line=first,verdict=v.group(1) if v else 'UNPARSED',join_echo='->*<-' in text,raw_sha256=digest(raw),raw_bytes=len(raw),explicit_timeout=bool(re.search(r'^\s*(?:TIMEOUT|Timeout)(?:\s|$)',text,re.M)))
 except Exception as e:m.update(verdict='TRANSPORT-ERROR',error=repr(e),explicit_timeout=False)
 m.update(end_kst=stamp(),wall_s=round(time.monotonic()-start,3));save(dest/'result.json',m)
 print(json.dumps({'event':'completed',**m},ensure_ascii=False),flush=True)
 return m
if __name__=='__main__':
 ap=argparse.ArgumentParser();ap.add_argument('cops',type=Path);ap.add_argument('--label',required=True);ap.add_argument('--budget',type=int,choices=[120,300],default=120);ap.add_argument('--retry-of',type=Path);a=ap.parse_args()
 if a.budget==300:
  assert a.retry_of is not None,'300 requires explicit timeout evidence'
  prev=json.loads(a.retry_of.read_text());assert prev['budget_s']==120 and prev['explicit_timeout']
  assert prev['cops_sha256']==digest(a.cops.read_bytes()),'Retry input must be identical'
 with open('/tmp/spectec-confident-ownweb-20261129.lock','a') as lock:
  fcntl.flock(lock,fcntl.LOCK_EX|fcntl.LOCK_NB)
  submit(a.cops,a.budget,a.label)

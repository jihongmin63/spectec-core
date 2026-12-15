"""Check complete coverage, evidence links, preservation, and paper agreement."""
import collections,hashlib,json,pathlib,re,subprocess,tarfile
O=pathlib.Path(__file__).resolve().parent;R=O.parents[2];A=O.parent/'2026-12-15-confluence-audit'
def read(p):return json.loads(p.read_text())
def sha(p):return hashlib.sha256(p.read_bytes()).hexdigest()
errors=[]
def check(ok,msg):
 if not ok:errors.append(msg)
rows=read(O/'results.json');groups=read(O/'group-results.json');combined=read(O/'combined-results.json');summary=read(O/'summary.json');targets=read(O/'targets.json')
check(len(rows)==80 and len({x['definition'] for x in rows})==80,'80 definitions unique')
check(len(groups)==77 and len({x['representative'] for x in groups})==77,'77 groups unique')
check({x['definition'] for x in rows}=={m['symbol'] for t in targets for m in t['members']},'member expansion exact')
check(len(combined)==398,'combined denominator')
check(dict(collections.Counter(r['verdict'] for r in combined))==summary['combined_counts'],'summary agreement')
for row in groups:
 check(bool(row.get('reviews')),'review missing '+row['representative'])
 check(any(r.get('reviewer')!=row['batch'] and r.get('disposition')=='accepted' for r in row['reviews']),'independent accepted review missing '+row['representative'])
 for link in [row['evidence']]+[r['evidence'] for r in row['reviews']]:
  file,_,anchor=link.partition('#');p=O/file;check(p.is_file(),'evidence file missing '+link)
  if anchor and p.is_file():
   text=p.read_text();headings=re.findall(r'^#+\s+(.+)$',text,re.M);slugs=[re.sub(r'[^\w\- ]','',h.lower()).replace(' ','-') for h in headings]
   check(anchor in slugs or f'id="{anchor}"' in text,'evidence anchor missing '+link)
 for ref in row['source_refs']:
  file=ref.split(':')[0];p=pathlib.Path(file);p=p if p.is_absolute() else R/p
  check(p.is_file(),'source ref missing '+ref)
  if ':' in ref and p.is_file():
   n=re.match(r'(\d+)',ref.split(':',1)[1]);check(n is not None and 1<=int(n[1])<=len(p.read_text().splitlines()),'source line invalid '+ref)
for file in ['source-hashes.json','implementation-hashes.json']:
 for r in read(O/file):check(sha(R/r['path'])==r['sha256'],'original changed '+r['path'])
changed=[]
for r in read(O/'baseline/files.json'):
 p=R/r['path'];same=p.is_file() and sha(p)==r['sha256']
 if not same:changed.append(r['path'])
ack=read(O/'user-acknowledged-workspace-changes.json')
check(set(changed)==set(ack['deleted_paths'])|{'paper/sections/case-study.tex'},'unacknowledged preexisting file changes '+repr(changed))
for path in ack['deleted_paths']:check(not (R/path).exists(),'acknowledged deletion state changed '+path)
check(sha(R/ack['modified_path'])==ack['modified_sha256'],'acknowledged gitignore content changed')
with tarfile.open(O/'baseline/start-state.tar.gz') as archive:
 for r in read(O/'baseline/files.json'):
  f=archive.extractfile(r['path']);check(f is not None and hashlib.sha256(f.read()).hexdigest()==r['sha256'],'baseline archive mismatch '+r['path'])
before=(O/'baseline/case-study.tex').read_text();after=(R/'paper/sections/case-study.tex').read_text();marker='We separately audit confluence for the 398 definitions';suffix='The single \\texttt{FALSE} is'
check(before.split(marker)[0]==after.split(marker)[0],'termination or earlier text changed')
check(before.split(suffix)[1]==after.split(suffix)[1],'existing counterexample attribution or later text changed')
for tool in ['YES','MAYBE']:
 c=summary['combined_by_tool'][tool];line=rf'\texttt{{{tool}}} & {c.get("TRUE",0)} & {c.get("FALSE",0)} & {c.get("UNKNOWN",0)}'
 check(line in after,'paper row mismatch '+tool)
c=summary['combined_counts'];check(f'Total & {c.get("TRUE",0)} & {c.get("FALSE",0)} & {c.get("UNKNOWN",0)}' in after,'paper total mismatch')
check('KunJeong' in after and 'https://github.com/kaist-plrg/p4-spectec/issues/480' in after,'existing attribution missing')
result={'ok':not errors,'errors':errors,'definition_count':len(rows),'group_count':len(groups),'combined_counts':c,'baseline_archive_verified':True,'preexisting_changed_files':changed,'user_acknowledged_cleanup':ack,'audit_changed_existing_files':['paper/sections/case-study.tex'],'termination_prefix_preserved':before.split(marker)[0]==after.split(marker)[0],'old_false_and_later_text_preserved':before.split(suffix)[1]==after.split(suffix)[1]}
(O/'verification.json').write_text(json.dumps(result,indent=2)+'\n');print(json.dumps(result,indent=2));raise SystemExit(bool(errors))

#!/usr/bin/env python3
"""Independent evidence checks. No source interpreter, translator, or solver run."""
import sys
sys.dont_write_bytecode=True
from pathlib import Path
import json,hashlib,re,importlib.util,os,datetime,collections
OUT=Path(__file__).resolve().parent
REPO=OUT.parents[3]
util=OUT.parent/'replay_trs.py'
spec=importlib.util.spec_from_file_location('replay',util);r=importlib.util.module_from_spec(spec);spec.loader.exec_module(r)
checks=[]
def check(name,passed):
 assert passed,name
 checks.append(name)
def sha(p):return hashlib.sha256(p.read_bytes()).hexdigest()
protected=json.loads((OUT/'protected-before.json').read_text())['files']
prior=json.loads((OUT.parent/'source-review-surface-instantiation/protected-before.json').read_text())['files']
allprotected={str(Path(x['path']).resolve()):x for x in protected+prior}
after=[]
for p,item in allprotected.items():
 h=sha(Path(p));check('protected '+p,h==item['sha256']);after.append({'path':p,'sha256':h})
for item in json.loads((OUT/'source-contract-files.json').read_text())['files']:
 check('source contract '+item['path'],sha(REPO/item['path'])==item['sha256'])
for name,wanted in [('range','RESULT 3 w 5'),('offset','RESULT 1 w 1'),('first-match-v3','RESULT 3 w 5'),('shared-premises','RESULT 1 w 1')]:
 stdout=(OUT/(name+'.stdout')).read_text()
 check('native '+name,'FULL_SPEC_ELAB_OK files=79' in stdout and wanted in stdout and (OUT/(name+'.stderr')).read_bytes()==b'')
check('shared literal premises',all(x in (OUT/'shared-premises.stdout').read_text().splitlines() for x in ['RESULT { [] }','RESULT 8 w 171','RESULT d 3','RESULT d 1','RESULT 3 w 5','RESULT 1 w 1']))
recs=[json.loads((OUT/(b+'-trs-replay.json')).read_text()) for b in ['range','offset']]
trs=Path(recs[0]['input']);raw=trs.read_text();rules=[];variables=set();line_numbers=[]
for line_no,line in enumerate(raw.splitlines(),1):
 if line.startswith('(VAR'):variables=set(line[4:].rstrip(')').split())
 m=re.fullmatch(r'  (.*?) -> (.*)',line)
 if m:rules.append((r.parse_term(m[1]),r.parse_term(m[2])));line_numbers.append(line_no)
check('all 6202 rules loaded',len(rules)==6202)
byhead=collections.defaultdict(list)
for lhs,rhs in rules:byhead[lhs[0]].append(lhs)
def ground(t):return t[0] not in variables and all(ground(c) for c in t[1])
def normal(t):
 for lhs in byhead[t[0]]:
  if r.match(lhs,t,variables,{}):return False
 return all(normal(c) for c in t[1])
def nat(t):
 name,args=t
 if name=='bzero':assert not args;return 0
 if name=='bone':assert not args;return 1
 assert name in ['bd0','bd1'] and len(args)==1
 return 2*nat(args[0])+(name=='bd1')
def integer(t):assert t[0]=='int_pos' and len(t[1])==1;return nat(t[1][0])
finals=[]
for rec,wanted,first_line in zip(recs,[(3,5),(1,1)],[5653,5658]):
 branch=rec['branch'];start=r.parse_term(rec['start']);path=rec['path'];final=r.replay(path,start,variables,rules)
 check(branch+' input hash',sha(trs)==rec['input_sha256'])
 check(branch+' replay utility hash',sha(util)==rec['utility_sha256'])
 check(branch+' entire path independent replay',r.show(final)==rec['final'] and final==r.parse_term(rec['expected']))
 check(branch+' initial source line',path[0]['source_line']==first_line and path[0]['position']==[])
 for i,step in enumerate(path):
  lhs,rhs=rules[step['rule']-1];current=r.parse_term(step['before']);bindings={}
  check(branch+' step '+str(i)+' ground/line/match',ground(current) and line_numbers[step['rule']-1]==step['source_line'] and r.match(lhs,r.at(current,step['position']),variables,bindings))
  check(branch+' step '+str(i)+' substitution',step['substitution']=={k:r.show(v) for k,v in sorted(bindings.items())})
 check(branch+' final normal at all positions',normal(final))
 check(branch+' final ground',ground(final))
 check(branch+' final tuple shape',final[0]=='tuple' and final[1][0][0]=='tuple')
 value=final[1][0][1][1]
 check(branch+' decoded literal result',value[0]=='variant_integerLiteral_W_2' and (nat(value[1][0]),integer(value[1][1]))==wanted)
 check(branch+' store unchanged',final[1][0][1][0]==start[1][2])
 check(branch+' gensym state unchanged',final[1][1]==start[1][4])
 finals.append(final)
check('same actual ground start',recs[0]['start']==recs[1]['start'])
check('distinct normal forms',finals[0]!=finals[1])
prov=json.loads((OUT/'fix-provenance.json').read_text())
for item in prov['files']:
 p=REPO/item['saved_as'];data=p.read_bytes()
 check('actual historical blob '+item['label'],hashlib.sha1(b'blob '+str(len(data)).encode()+b'\0'+data).hexdigest()==item['git_blob_oid'] and sha(p)==item['sha256'])
check('candidate same exact source as fix parent',prov['files'][0]['git_blob_oid']==prov['files'][1]['git_blob_oid'])
check('paper raw hash',sha(OUT/'p4-spectec-arxiv-2608.00639v1.html')==json.loads((OUT/'paper-fetch.json').read_text())['sha256'])
check('CPU affinity',set(os.sched_getaffinity(0)) <= {14,15,30,31})
summary={'at_kst':datetime.datetime.now(datetime.timezone(datetime.timedelta(hours=9))).isoformat(),'checks_passed':len(checks),'protected_hashes_unchanged':len(allprotected),'trs_rules':len(rules),'ground_rewrite_steps':sum(len(x['path']) for x in recs),'different_ground_normal_forms':True,'source_defect_classification':'pending parent review','new_source_defects_counted':0,'solver_runs':0,'after_environment_runs':0,'det_mode_supported':False,'cpu_affinity':sorted(os.sched_getaffinity(0)),'checks':checks}
(OUT/'verification.json').write_text(json.dumps(summary,indent=2)+'\n')
(OUT/'protected-after.json').write_text(json.dumps({'files':after},indent=2)+'\n')
print(json.dumps({k:v for k,v in summary.items() if k!='checks'},indent=2))

#!/usr/bin/env python3
import hashlib,json,pathlib,re
OUT=pathlib.Path(__file__).resolve().parent
ROOT=OUT.parents[3]
def sha(p):return hashlib.sha256(p.read_bytes()).hexdigest()
def flat(s):return re.sub(r'\s+','',s)
def blocks(text,prefix):
 lines=text.splitlines();out=[]
 for i,line in enumerate(lines):
  if line.startswith(prefix+'\t'):
   buf=[line.split('\t',1)[1]]
   for following in lines[i+1:]:
    if re.match(r'^[A-Z_]+\t',following) or following.startswith('error:'):break
    buf.append(following)
   out.append('\n'.join(buf).strip())
 return out
rows=json.loads((OUT/'partition-results.json').read_text());assert len(rows)==14
by={r['label']:r for r in rows};assert len(by)==14
for r in rows:
 p=OUT/r['log'];t=p.read_text();assert r['exit_code']==0 and 'HARNESS_ERROR' not in t
 assert sha(p)==r['log_sha256']
 assert int(blocks(t,'INPUT_CHECKS')[-1])>0
 r['full_function_results']=blocks(t,'FUNCTION_RESULT')
for mode in ['IL','SL']:
 get=lambda suffix:(OUT/by[f'Audit_overlap-{mode}-{suffix}']['log']).read_text()
 a=get('1-false');b=get('2-false');normal=get('all-false');check=get('all-true')
 assert a.split('INPUT_TYPECHECK\tOK',1)[1].split('CLAUSE_ENTER',1)[0]==b.split('INPUT_TYPECHECK\tOK',1)[1].split('CLAUSE_ENTER',1)[0],mode
 assert flat(blocks(a,'FUNCTION_RESULT')[-1])=='([],[inboolxNone],[])'
 assert flat(blocks(b,'FUNCTION_RESULT')[-1])=='([],[],[inboolxNone])'
 assert blocks(a,'FUNCTION_RESULT')[-1]==blocks(normal,'FUNCTION_RESULT')[-1]
 assert 'RESULT\tEVALUATION_ERROR' in check
 assert ('both clause 1 and clause 2' in check if mode=='IL' else 'this alternative applies, and so does' in check)
 for case,expected in [('default','([],[inboolxNone],[])'),('optional','([],[],[inboolxNone])'),('given','([inboolxNone],[],[])')]:
  t=(OUT/by[f'Audit_{case}-{mode}-all-true']['log']).read_text()
  assert 'RESULT\tRETURNED' in t and flat(blocks(t,'FUNCTION_RESULT')[-1])==expected
whole=json.loads((OUT/'whole-program/extern-results.json').read_text());assert len(whole)==8
for r in whole:
 assert r['exit_code']==(1 if r['case']=='extern-both' else 0)
 assert r['exit_code']!='TIMEOUT'
installed=ROOT/'_build/install/default/share/spectec-target-p4/specs';current=ROOT/'spectec/specs/p4'
source_checks={str(p.relative_to(current)):sha(p)==sha(installed/p.relative_to(current)) for p in current.rglob('*.spectec')}
assert len(source_checks)==103 and all(source_checks.values())
files=[OUT/'partition.spectec',OUT/'harness/run.ml',OUT/'harness/run.exe',ROOT/'spectec/lib/interp/eval_il/interp.ml',ROOT/'spectec/lib/interp/eval_sl/interp.ml']
files+=list((ROOT/'_build/install/default/lib/spectec').rglob('*.cmxa'))
report={'passed':True,'original_interpreter_runs':14,'same_declared_type_inputs':True,'different_ground_normal_forms':True,'original_determinism_check_rejects_both':True,'branch_selection':'in-memory target clause filtering; original retained clause bodies and premises untouched; not a second unmodified whole-spec execution','extern_typecheck_runs':8,'extern_plain_default_optional_accept':True,'extern_both_rejects':True,'source_files_match_installed':103,'classification':'raw_input_only','accepted_whole_program_defect_established':False,'sha256':{str(p.relative_to(ROOT)):sha(p) for p in files},'whole_program_source_checks':source_checks,'result_details':rows}
(OUT/'verification.json').write_text(json.dumps(report,indent=2)+'\n')
print(json.dumps({k:v for k,v in report.items() if k not in ['sha256','whole_program_source_checks','result_details']},indent=2))

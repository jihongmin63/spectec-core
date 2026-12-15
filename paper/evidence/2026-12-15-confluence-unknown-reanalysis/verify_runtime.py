"""Validate recorded original-interpreter observations, including expected errors."""
import csv,hashlib,json,pathlib
O=pathlib.Path(__file__).resolve().parent;rows=[]
def record(label,p,code,expected,tokens):
 text=p.read_text();ok=code==expected and all(t in text for t in tokens)
 rows.append({'label':label,'log':str(p.relative_to(O)),'sha256':hashlib.sha256(p.read_bytes()).hexdigest(),'exit_code':code,'expected_exit_code':expected,'expected_observations':tokens,'verified':ok})
for mode in ['IL','SL']:
 for name,value in [('Maps_duplicate','Some(int)'),('Maps_duplicate_reversed','Some(bool)')]:
  b=O/'batches/maps/logs';p=b/f'{name}-{mode}.log';record(f'maps-{name}-{mode}',p,int((b/f'{name}-{mode}.status').read_text()),0,['clauses=all','INPUT_TYPECHECK\tOK',f'FUNCTION_RESULT\t{value}','RESULT\tRETURNED','INPUT_CHECKS\t1'])
 b=O/'batches/other/runtime'
 for i in [1,2]:record(f'fresh-{mode}-{i}',b/f'fresh-{mode}-{i}.log',int((b/f'fresh-{mode}-{i}.status').read_text()),0,['clauses=all','FRESH__0,','FRESH__1,','FRESH__2','RESULT\tRETURNED','INPUT_CHECKS\t4'])
 assert (b/f'fresh-{mode}-1.log').read_bytes()==(b/f'fresh-{mode}-2.log').read_bytes()
 record(f'sort-{mode}',b/f'sort-{mode}.log',int((b/f'sort-{mode}.status').read_text()),0,['clauses=all','RESULT\tEVALUATION_ERROR','builtin $sort_ is declared in the spec but not implemented'])
b=O/'batches/numeric'
for row in csv.DictReader((b/'edge-status.tsv').open(),delimiter='\t'):
 case,mode=row['case'],row['mode'];p=b/'edge-logs'/f'{case}-{mode}.log';tokens=['clauses=all','INPUT_TYPECHECK\tOK'];expected=0
 if case in ['sat_s0','satminus_s0','div_zero','div_nonexact']:tokens+=['HARNESS_ERROR','Assertion failed'];expected=2
 elif case=='write_s0':tokens+=['RESULT\tEVALUATION_ERROR','bits_to_int_signed: empty bit list']
 else:
  tokens+=['RESULT\tRETURNED']
  if case=='nat_negative':tokens+=['FUNCTION_RESULT\tNone']
  if case=='nat_s0':tokens+=['FUNCTION_RESULT\tSome(0)']
  if case=='div_exact':tokens+=['FUNCTION_RESULT\td 2']
 record(f'numeric-{case}-{mode}',p,int(row['exit']),expected,tokens)
b=O/'batches/numeric/review-probe-attempts'
for row in csv.DictReader((b/'priority-typed-status.tsv').open(),delimiter='\t'):
 mode=row['mode'];record(f'priority-typed-{mode}',b/f'priority-typed-{mode}.log',int(row['exit']),0,['clauses=all','INPUT_TYPECHECK\tOK','RESULT\tEVALUATION_ERROR','invocation of function $get_tableEntryPriority' if mode=='IL' else 'error: function was not matched','INPUT_CHECKS\t1'])
assert len(rows)==32,len(rows)
r={'ok':all(x['verified'] for x in rows),'observations':len(rows),'source_counterexamples_claimed':0,'scope':'Full original rules with observation-only wrappers; map/number signatures dynamically checked, sort wrapper statically elaborated; no selected-clause witness. Fixed-state fresh repeats do not establish bare-input confluence. Expected runtime errors are partiality observations, not FALSE judgments.','rows':rows}
(O/'runtime-verification.json').write_text(json.dumps(r,indent=2)+'\n');print(json.dumps({'ok':r['ok'],'observations':len(rows),'failed':[x['label'] for x in rows if not x['verified']]},indent=2));raise SystemExit(not r['ok'])

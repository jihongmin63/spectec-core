"""Integrate reviewed source-call reanalysis without changing its inputs."""
import collections,copy,csv,hashlib,json,pathlib
O=pathlib.Path(__file__).resolve().parent;R=O.parents[2];A=O.parent/'2026-12-15-confluence-audit'
def read(p):return json.loads(p.read_text())
def put(n,x):(O/n).write_text(json.dumps(x,indent=2,ensure_ascii=False)+'\n')
targets=read(O/'targets.json');targetmap={r['representative']:r for r in targets};assert len(targetmap)==77
oldrows=read(A/'results.json');oldgroups=read(A/'group-results.json');unknown=[r for r in oldrows if r['verdict']=='UNKNOWN'];assert len(unknown)==80
new={}
for batch in ['maps','numeric','other']:
 rows=read(O/'batches'/batch/'results.json');assigned={r['representative'] for r in read(O/'assignments'/f'{batch}.json')}
 assert len(rows)==len(assigned) and {r['representative'] for r in rows}==assigned
 for row in rows:
  rep=row['representative'];assert rep not in new;assert row['verdict'] in ['TRUE','FALSE','UNKNOWN']
  assert row['source_refs'] and row['evidence'] and row['old_reason_comparison']
  if row['verdict']=='TRUE':assert row['proof'] and not row['remaining_obligations']
  if row['verdict']=='FALSE':assert row['counterexample']
  if row['verdict']=='UNKNOWN':assert row['remaining_obligations']
  ep=O/row['evidence'].split('#')[0];assert ep.is_file(),ep
  row=copy.deepcopy(row);row['batch']=batch;new[rep]=row
assert set(new)==set(targetmap)
review_rows=[]
for p in sorted((O/'reviews').glob('*.json')):
 data=read(p)
 if isinstance(data,list):review_rows.extend(data)
reviews={}
for r in review_rows:reviews.setdefault(r['representative'],[]).append(r)
assert set(new)<=set(reviews),'Independent review missing for some groups'
for rep in new:
 assert any(r.get('disposition')=='accepted' for r in reviews[rep]),rep
 new[rep]['reviews']=reviews[rep]
 new[rep]['input_scope']='finite_ground_declared_typed_values';new[rep]['semantic_scope']='original_source_ground_call';new[rep]['global_ctrs_verdict']='UNKNOWN'
 new[rep]['scope']='Original source-call reductions on finite ground values accepted at the declared input types, including premise and RHS helper reductions; not totality, accepted-P4 reachability, or arbitrary global CTRS confluence.'
expanded=[]
for old in unknown:
 row=copy.deepcopy(new[old['representative']]);row.update(definition=old['definition'],tool_result=old['tool_result'],source_mapping=old['source_mapping'],prior_verdict=old['verdict'])
 row['member_source_map']=targetmap[old['representative']]['source_maps'][old['definition']]
 expanded.append(row)
assert len(expanded)==80 and len({r['definition'] for r in expanded})==80
bydef={r['definition']:r for r in expanded};combined=[bydef.get(r['definition'],r) for r in oldrows];combinedgroups=[new.get(r['representative'],r) for r in oldgroups]
assert len(combined)==398 and len(combinedgroups)==394
for r in oldrows:
 if r['verdict']!='UNKNOWN':assert next(x for x in combined if x['definition']==r['definition'])==r
put('group-results.json',list(new.values()));put('results.json',expanded);put('combined-results.json',combined);put('combined-group-results.json',combinedgroups)
summary={'reanalysis_definitions':80,'reanalysis_groups':77,'reanalysis_counts':dict(collections.Counter(r['verdict'] for r in expanded)),'all_definitions':398,'all_groups':394,'combined_counts':dict(collections.Counter(r['verdict'] for r in combined)),'combined_by_tool':{t:dict(collections.Counter(r['verdict'] for r in combined if r['tool_result']==t)) for t in ['YES','MAYBE']},'unresolved':[{'definition':r['definition'],'representative':r['representative'],'remaining_obligations':r['remaining_obligations']} for r in expanded if r['verdict']=='UNKNOWN'],'prior_true_verdict_changes':0,'global_ctrs_scope':'Unchanged: not established by this source-call audit'}
put('summary.json',summary)
with (O/'results.tsv').open('w') as f:
 w=csv.writer(f,delimiter='\t');w.writerow(['definition','representative','tool_result','verdict','evidence','review'])
 for r in expanded:w.writerow([r['definition'],r['representative'],r['tool_result'],r['verdict'],r['evidence'],','.join(x.get('evidence','') for x in r['reviews'])])
print(json.dumps(summary,indent=2,ensure_ascii=False))

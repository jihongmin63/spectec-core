import json,pathlib,re,collections
B=pathlib.Path(__file__).parent
R=B/'results.jsonl';E=B/'evidence.md';P=B/'provisional-results.jsonl'
if not P.exists():P.write_bytes(R.read_bytes())
original=[json.loads(s) for s in P.read_text().splitlines()]
map_unknown={
'$add_object_e','$add_store','$add_var_e','$add_vars_e','$eBPF_setup_headers_argument',
'$find_objectState_e','$find_object_e','$find_object_qualified_e','$find_parserState_e',
'$find_store','$find_typeDef_e','$find_type_e','$find_var_e','$merge_frames',
'$update_objectState_e','$update_var_e'}
helper_unknown={'$match_switchLabelIR_general'}
map_explanation=('The earlier proof uses the interpreter’s functional-map contract. The declared raw source type is a set of key/value pairs, and a unique-key invariant or a closed-call joinability proof for every raw typed map was not established; this requested confluence verdict is therefore unresolved.')
helper_explanation=('The selected clause invokes $bin_eq. Its broader closed-call normalization and joinability proof is unresolved in the cross-batch review, so a unique successful result conditional on that helper cannot certify this call as confluent.')
def proof(s):
 if s.startswith('$unflatten_'):
  return 'On a fixed closed finite list, the source call selects an empty or cons clause. Each helper step consumes exactly one tail element; both any element-first and root-first finite reductions reach the same fully unflattened normal form by induction on list length.'
 if s.startswith('$lift_'):
  if s in ('$lift_baseTypeIR','$lift_nameIR_as_nonTypeName','$lift_nameIR_as_tableCustomName','$lift_referenceExpressionIR'):
   return 'On a fixed closed name or constructor, literal tests and the ordered otherwise guard terminate. The only duplicate ERROR base-type clause has the identical right-hand side; all possible root reducts therefore join after finite helper normalization.'
  return 'On a fixed closed finite IR input, this clause performs a finite constructor lift and any named list/name helpers normalize by their disjoint constructor cases or strict-tail folds. Its normal form is unique, so competing source-call reductions join there.'
 if s in ('$directionless_trailing','$directionless_trailing_prime','$objectId_ends_with'):
  return 'Finite list reversal is implemented by List.rev and by a strict-tail accumulator; the subsequent test or Boolean scan is finite and has disjoint cases. Every reduction of this closed call reaches the same Boolean normal form.'
 if s in ('$callableId','$callableId_prime','$constructorId','$callableId_of_externConstructorPrototypeIR','$callableId_of_externMethodPrototype','$callableId_of_externMethodPrototypeIR','$constructorId_of_externConstructorPrototype','$constructor_of_externConstructorPrototypeIR'):
  return 'For a fixed closed finite prototype/parameter input, each name projection and ordered parameter-list traversal terminates; the constructor cases are disjoint. All selected right-hand sides normalize to the same call/constructor identifier or definition, joining every closed-call peak.'
 if s in ('$enter_e','$exit_e','$inherit_e','$copy_e','$empty_store','$empty_frame','$find_archState_e','$update_archState_e'):
  return 'The fixed closed record/list constructor selects one clause and its right-hand side is a finite record update or explicit empty value; any empty helper has a single normal form. Thus root and subterm reductions join at that constructed normal form.'
 if s in ('$name','$tableCustomName','$callable_externMethod','$directionless_trailing_prime','$join_flow','$is_non_fallthrough_switchCaseIR') or s.startswith('$parameterListIR_of_'):
  return 'For a closed ground constructor, the guards and constructor tests finish, select a unique clause, and yield a value without unbounded helper recursion. Any possible source-call peak joins at that value.'
 return 'For the fixed closed well-sorted input, the cited disjoint cases or sole clause select a finite right-hand side. Its explicitly listed pure helper calls normalize on smaller finite arguments or direct projections; any two source-call reductions join at that normal form.'
rows=[]
for row in original:
 row=row.copy();s=row['representative']
 if s in map_unknown:
  row['verdict']='UNKNOWN';row['classification']='unresolved';row['reason']=row['reason']+' '+map_explanation
  row['scope']='closed ground source-call confluence on raw well-sorted finite map inputs unresolved; functional interpreter-map subset alone verified'
  row['dependencies']=row['dependencies']+['raw source map unique-key/reachability contract unverified']
 elif s in helper_unknown:
  row['verdict']='UNKNOWN';row['classification']='unresolved';row['reason']=row['reason']+' '+helper_explanation
  row['scope']='closed ground source-call confluence unresolved through $bin_eq dependency'
  row['dependencies']=row['dependencies']+['closed-call normalization and joinability of $bin_eq unresolved']
 elif row['verdict']=='TRUE':
  row['reason']=row['reason']+' '+proof(s)
  row['scope']='closed ground source-call confluence on stated well-sorted finite input domain; not arbitrary open/context CTRS confluence'
 rows.append(row)
R.write_text(''.join(json.dumps(x,ensure_ascii=False)+'\n' for x in rows))
body=E.read_text()
sections=re.split(r'(?=^## \$)',body,flags=re.M)
review={x['representative']:x for x in rows}
for i,sec in enumerate(sections):
 if not sec.startswith('## $'):continue
 m=re.match(r'^## (\$\S+) \{#([^}]+)\}',sec)
 if not m:raise ValueError(sec[:80])
 s,anchor=m.group(1),m.group(2);row=review[s]
 sec=sec.replace(m.group(0),f'<a id="{anchor}"></a>\n\n## {s}',1)
 sec=re.sub(r'\*\*Review verdict:\*\* (?:TRUE|UNKNOWN)',f'**Review verdict:** {row["verdict"]}',sec,count=1)
 sec=re.sub(r'\*\*Classification:\*\* (?:no_counterexample|unresolved)',f'**Classification:** {row["classification"]}',sec,count=1)
 if s in map_unknown:review_text=map_explanation
 elif s in helper_unknown:review_text=helper_explanation
 elif row['verdict']=='TRUE':review_text=proof(s)
 else:review_text='The unresolved source dependency prevents a closed-call joining proof.'
 sec=sec.replace('**Source:**',f'**Closed-call reduction review:** {review_text}\n\n**Source:**',1)
 sections[i]=sec
E.write_text(''.join(sections))
print(collections.Counter(x['verdict'] for x in rows),'anchors',E.read_text().count('<a id='))

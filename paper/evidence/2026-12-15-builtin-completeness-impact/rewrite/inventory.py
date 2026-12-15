#!/usr/bin/env python3
"""Inventory frozen P4 builtin declarations against all rewrite-generation paths."""
from pathlib import Path
import collections,csv,hashlib,json,re
repo=Path('/root/spectec-core')
out=repo/'paper/evidence/2026-12-15-builtin-completeness-impact/rewrite'
run=repo/'sweeps/confluence-matching-fix/confluence-direct-30m-20261213-extern-filtered'
spec=run/'spec'
translator=repo/'spectec/lib/rewrite/translate/builtin.ml'
cases={}
for line,names in [
 (78,'find_map'),(92,'find_maps'),(103,'add_map'),(121,'update_map'),(128,'adds_map'),
 (138,'union_set'),(144,'diff_set'),(150,'intersect_set'),(156,'unions_set'),(163,'sub_set'),(169,'eq_set'),
 (178,'rev_'),(187,'concat_'),(194,'distinct_'),(201,'partition_'),(208,'assoc_'),
 (222,'int_to_text'),(258,'strip_prefix'),(260,'strip_suffix'),(266,'strip_all_whitespace'),
 (403,'pow2'),(414,'shl'),(427,'shr'),(452,'shr_arith'),(474,'bitstr_to_int'),(524,'int_to_bitstr'),
 (551,'bneg'),(560,'band bxor bor'),(684,'bitacc'),(706,'sum_nat max_nat min_nat')]:
 for name in names.split():
  assert name not in cases
  cases[name]=line
# Exhaustiveness check against every literal named in switch arms, excluding
# the two non-builtin saturating functions and helper names.
s=translator.read_text()
assert len(cases)==34
for name,line in cases.items():
 assert f'"{name}"' in s.splitlines()[line-1],(name,line)
assert '| _ -> []' in s
native_omit=set('int_to_text strip_prefix strip_suffix strip_all_whitespace pow2 shl shr shr_arith bneg band bxor bor bitacc sum_nat max_nat min_nat'.split())
assert len(native_omit)==16
native_both={'bitstr_to_int','int_to_bitstr'}
native_only={'text_to_int'}
comparing=set('find_map find_maps add_map update_map adds_map assoc_ distinct_ union_set diff_set intersect_set unions_set sub_set eq_set'.split())
assert len(comparing)==13
registry={}
for p in sorted((repo/'spectec/targets/p4/builtins').glob('*.ml')):
 if p.name not in {'nats.ml','ints.ml','texts.ml','lists.ml','sets.ml','maps.ml','numerics.ml','fresh.ml','ebpf.ml'}: continue
 for m in re.finditer(r'\(\s*"([A-Za-z0-9_]+)"\s*,\s*Define\.',p.read_text(),re.S):
  line=p.read_text()[:m.start()].count('\n')+1
  registry[m.group(1)]=f'{p.relative_to(repo)}:{line}'
rows=[]
for p in sorted(spec.rglob('*.spectec')):
 for line_no,line in enumerate(p.read_text().splitlines(),1):
  m=re.match(r'\s*builtin dec \$([A-Za-z0-9_]+)',line)
  if not m: continue
  name=m.group(1)
  assert not any(row['name']==name for row in rows),name
  if name in cases:
   analysis='builtin_rule_case'; generation=f'spectec/lib/rewrite/translate/builtin.ml:{cases[name]}'
   if name in native_omit: execution='native_maude_delegation'
   elif name in native_both: execution='builtin_rule_case_and_native_delegation'
   else: execution='builtin_rule_case'
  elif name=='fresh_typeId':
   analysis='gensym_synthesized_rule'; execution='gensym_synthesized_rule'; generation='spectec/lib/rewrite/translate/gensym.ml:148'
  else:
   analysis='no_rule'; execution='native_maude_delegation' if name in native_only else 'no_rule'; generation='spectec/lib/rewrite/translate/builtin.ml:740'
  semantic='not_assessed'
  note=''
  if name=='min_nat':
   semantic='known_mismatch'
   note='Structural and native rewrite return 0 for [] and every nonempty nat list; interpreter errors on [] and returns actual minimum otherwise.'
  elif name=='strip_prefix':
   semantic='known_mismatch_on_invalid_input'
   note='Rewrite unconditionally drops prefix length; interpreter errors unless the text starts with that exact prefix.'
  elif name=='strip_suffix':
   semantic='known_mismatch_on_invalid_input'
   note='Rewrite unconditionally takes text length minus suffix length; interpreter errors unless the text ends with that exact suffix.'
  if name in comparing: shape='specialized_by_compared_type_and_pruned_if_unreached'
  elif name=='fresh_typeId': shape='synthesized_when_referenced'
  else: shape='plain_rule_pruned_if_unreached' if analysis=='builtin_rule_case' else 'no_case'
  if analysis=='gensym_synthesized_rule': classification='synthesized_state_rule'
  elif analysis=='no_rule' and name in {'init_objectState','init_archState','eval_extern_function_call','eval_extern_method_call'}:
   classification='opaque_or_callback_no_rewrite_rule'
  elif analysis=='no_rule': classification='unsupported_analysis_builtin'
  elif semantic.startswith('known_mismatch'): classification='generated_rule_known_mismatch'
  else: classification='generated_rule_semantics_unassessed'
  reg=registry.get(name)
  rows.append({'name':name,'declaration':f'{p.relative_to(repo)}:{line_no}',
               'analysis':analysis,'execution':execution,'classification':classification,'interpreter_registered':bool(reg),
               'interpreter_ref':reg,'rule_source':generation,'specialization':shape,
               'semantic_status':semantic,'semantic_note':note})
assert len(rows)==len({x['name'] for x in rows})==50
assert len([x for x in rows if x['analysis']=='builtin_rule_case'])==34
assert len([x for x in rows if x['analysis']=='gensym_synthesized_rule'])==1
assert len([x for x in rows if x['analysis']=='no_rule'])==15
assert len([x for x in rows if x['execution']=='no_rule'])==14
assert 'sort_' not in cases and 'sort_' not in registry
assert 'bitacc_replace' in registry and 'bitacc_replace' not in cases
summary={'denominator':'50 unique BuiltinDecD declarations in the frozen 2026-12-13 P4 spec snapshot',
         'declarations':len(rows),'analysis_builtin_rule_case':34,'analysis_gensym_rule':1,'analysis_no_rule':15,
         'execution_native_only_extra':1,'execution_no_rule':14,
         'interpreter_registered':sum(x['interpreter_registered'] for x in rows),
         'interpreter_unregistered':sum(not x['interpreter_registered'] for x in rows),
         'known_semantic_mismatches':[x['name'] for x in rows if x['semantic_status'].startswith('known_mismatch')],
         'frozen_binary_sha256':hashlib.sha256((run/'bin/spectec').read_bytes()).hexdigest(),
         'frozen_spec_files':len(list(spec.rglob('*.spectec'))),
         'frozen_spec_declaration_names':sorted(x['name'] for x in rows)}
(out/'builtin-status.json').write_text(json.dumps({'summary':summary,'rows':rows},indent=2,ensure_ascii=False)+'\n')
with (out/'builtin-status.tsv').open('w',newline='') as stream:
 keys=['name','declaration','analysis','execution','classification','interpreter_registered','interpreter_ref','rule_source','specialization','semantic_status','semantic_note']
 writer=csv.DictWriter(stream,fieldnames=keys,delimiter='\t');writer.writeheader();writer.writerows(rows)
print(json.dumps(summary,indent=2))

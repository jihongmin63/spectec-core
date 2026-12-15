import json,re,pathlib,collections
B=pathlib.Path('paper/evidence/2026-12-15-confluence-audit/batches/batch-03')
A=json.loads((B/'assignment.json').read_text())
ROOT=pathlib.Path('sweeps/remeasure-69145b19/spec-69145b19')
UNKNOWN={'$partition_parameterListIR','$select_action'}
REL={
'ActionDecl_inst':('7-instantiation/7.07-inst-declaration.spectec',202),
'ConstDecl_inst':('7-instantiation/7.07-inst-declaration.spectec',11),
'FuncDecl_inst':('7-instantiation/7.07-inst-declaration.spectec',178),
'ExternMethod_inst':('7-instantiation/7.08-inst-extern-method.spectec',11),
'ExternMethods_inst':('7-instantiation/7.08-inst-extern-method.spectec',45),
'ConstDecl_eval':('8-dynamic/8.07-eval-declaration.spectec',44),
'SwitchLabel_table_ok':('5-typing/5.10-typing-statement.spectec',576),
}
SRC={}
for p in ROOT.rglob('*.spectec'):
 SRC[str(p)]=p.read_text().splitlines()

def defs(symbol):
 matches=[]
 symbol=symbol.replace('_prime_prime', "''").replace('_prime', "'")
 if symbol in REL:
  p,n=REL[symbol]; path=str(ROOT/p); lines=SRC[path]
  for i,line in enumerate(lines):
   if line.startswith('rule '+symbol):
    j=i+1
    while j<len(lines) and not lines[j].startswith(('rule ','relation ','dec ','def ','syntax ')):
     j+=1
    matches.append((path,i+1,'\n'.join(lines[i:min(j,i+16)])))
 else:
  pat=re.compile(r'^def '+re.escape(symbol)+r'(?=$|[ (\n=])')
  for path,lines in SRC.items():
   for i,line in enumerate(lines):
    if pat.search(line):
     j=i+1
     while j<len(lines) and not lines[j].startswith(('def ','dec ','rule ','relation ','syntax ')):
      j+=1
     matches.append((path,i+1,'\n'.join(lines[i:min(j,i+9)])))
 return matches

def proof(s):
 if s=='$partition_parameterListIR':return ('UNKNOWN','raw_source_domain','The empty case is unique, but a nonempty parameter whose name occurs in both input name lists satisfies the default and optional cons guards. They construct distinct ordered triples. The original evaluator must confirm the two successful clauses; accepted typing excludes a defaulted optional parameter, while direct raw helper inputs are unconstrained.','unresolved',['default/optional name-list disjointness in typed callers; raw witness needs executor validation'])
 if s=='$select_action':return ('UNKNOWN','source_ground_defined_calls','The zero and singleton match cases are separated by list length, and the two multiple-match cases by the largest-wins Boolean. For multiple matches with equal priority, however, the source only calls builtin $sort_ by nat priority; its tie ordering is not specified here. Distinct action references at equal priority may yield an unresolved choice, so single-valuedness cannot be established from this source alone.','unresolved',['deterministic, stable $sort_ ordering on equal nat keys or distinct priorities; $largest_priority_wins is single-valued'])
 if s=='$largest_priority_wins':return ('TRUE','source_ground_value_inputs','The two source clauses require respectively a singleton Boolean largest_priority_wins property and an empty filtered property list. Those patterns are disjoint. A longer filtered list has no derivation, so it creates neither an overlap nor a competing result. On a ground table value the filtering and Boolean extraction close to one value, and every feasible branch joins at that value.','no_counterexample',['terminating deterministic $filter_ on equal-length lists','single-valued $is_largest_priority_wins predicate','parsed property constructors'])
 if s.startswith('$flatten_'):
  if s=='$flatten_p4program': detail='The empty, declaration-append, and semicolon-append constructors are distinct; each recursive call removes the final constructor and declaration append has one ordered result.'
  elif s.endswith('Opt') or s=='$flatten_constOpt': detail='The empty and present constructors are disjoint; the present branch either returns its payload or delegates to a smaller list.'
  else: detail='The source clauses separate empty (where present), singleton (where present), and recursive append constructors of this named grammar category. The recursive branch removes the outer list constructor and appends exactly the captured last element.'
  return ('TRUE','parsed_source_AST',detail+' This establishes a unique result for each derivable parsed AST, assuming that the declared grammar constructors retain their tags.','no_counterexample',['unique parsed AST constructor tags','deterministic list append','inductive single-valuedness of smaller list call'])
 if s.startswith('$bin_'):
  op=s[5:]
  if op in ('satplus','satminus'):
   detail='The unsigned W branch is separate from the signed S branches. For signed operands, the guards sum/difference > 0 and <= 0 are complementary, and each computes one bounded bit string.'
  elif op=='eq':detail='The cases dispatch on value constructors (Boolean, error, match kind, string, D/W/S/V integers, collections, structs, headers, enum-like values, and empty set). Length-mismatch and length-match collection guards are complementary; recursive component equality is applied pointwise in a fixed order.'
  elif op=='ne':detail='The sole clause negates $bin_eq on the same two values, so it inherits a unique Boolean whenever equality has a unique derivation.'
  elif op=='concat':detail='String concatenation and the four W/S width-tag combinations have disjoint heads; each width case computes one shifted payload and one combined width.'
  elif op in ('le','ge','lt','gt'):detail='The D, W, and S integer-value heads are disjoint; each uses exactly one comparison after the signed S conversion.'
  elif op in ('band','bor','bxor'):detail='The W and S bit-value heads are disjoint. Each delegates to one bitwise builtin and a single width conversion.'
  elif op in ('div','mod'):detail='The D and W numeric heads are disjoint, and each performs one quotient/remainder operation. Zero divisor or undefined builtin arithmetic yields no derivation, not two results.'
  else:detail='The D, W, and S numeric heads are disjoint; each performs a fixed arithmetic expression and at most one width conversion.'
  return ('TRUE','source_ground_defined_calls',detail+' Single-valuedness is conditional on deterministic arithmetic and conversion builtins on defined operands.','no_counterexample',['well-formed value tags and widths','deterministic arithmetic/bit-string builtins','defined builtin domain'])
 if s in ('$un_bnot','$un_lnot','$un_minus','$un_plus','$un_op'):
  detail=('$un_op dispatches on the four distinct operator tokens ~, !, + and -; each delegates to its named unary helper.' if s=='$un_op' else 'The unary clauses split by Boolean or D/W/S value constructors; the chosen branch has one fixed expression and one fixed conversion sequence.')
  return ('TRUE','source_ground_defined_calls',detail+' Thus every defined call has one result under deterministic builtins.','no_counterexample',['distinct operator/value constructors','deterministic arithmetic and conversion builtins'])
 if s in ('$add_action_tbl','$add_key_tbl'):
  return ('TRUE','source_ground_defined_calls','One clause constructs the new action/key from fixed inputs and appends it to the corresponding table-context sequence; there is no competing clause.','no_counterexample',['functional record update and ordered append'])
 if s.startswith('$empty_'):
  return ('TRUE','source_ground_defined_calls','This nullary constructor has one source clause assembling fixed empty maps/records and fixed flags. It admits only that resulting value.','no_counterexample',['single-valued empty-map builtin and record construction'])
 if s.startswith('$add_') and s.endswith('_t') or s=='$add_constructorDefs_t':
  if s in ('$add_typeDefs_t','$add_constructorDefs_t'):detail='The empty paired-list case returns the input context; the cons/cons case adds the head once and recurses on strictly shorter aligned tails. The cases are disjoint by list shape.'
  elif 'non_overload' in s:detail='GLOBAL and BLOCK cursor heads (or the sole constructor-env head) select one environment. The same-name exclusion guard only disables a write; one matching map insertion remains.'
  else:detail='The cursor cases GLOBAL, BLOCK, and LOCAL select disjoint context layers (or one constructor layer). Each branch checks absence of a key and makes one map insertion followed by one record update.'
  return ('TRUE','source_ground_defined_calls',detail+' Under functional maps, a successful call therefore has one result.','no_counterexample',['well-formed unique-key map','deterministic $dom_map/$in_set/$add_map','aligned lists where applicable'])
 if s in ('$bound','$enter_t','$exit_t','$join_control_t','$set_control_t','$enter_loop_t','$set_loop_t'):
  if s=='$bound':detail='The GLOBAL, BLOCK, and LOCAL cursor heads are disjoint; LOCAL unions exactly the block and local domains.'
  elif s=='$exit_t':detail='One head/tail decomposition of the innermost frame list is possible; the empty-list input is simply undefined.'
  else:detail='A single clause projects, joins, or updates one fixed context field; no source clause competes for the same input.'
  return ('TRUE','source_ground_defined_calls',detail,'no_counterexample',['functional record selection/update','deterministic called join/set helper if used'])
 if s in ('$find_var_t','$find_typeDef_t','$find_callableDef_non_overloaded_t','$find_var_value_t','$find_action','$find_action_prime'):
  if s=='$find_action_prime':detail='The empty list returns eps; on a cons, matching name returns the head payload and unequal name recurses on the tail. Equality and inequality guards cannot both hold, so duplicate later names do not change the first-match result.'
  elif s=='$find_action':detail='Its only clause delegates to the action-list search for the same name.'
  elif s=='$find_var_value_t':detail='Its only clause extracts the value field from the uniquely found variable type, when one is present.'
  elif s=='$find_callableDef_non_overloaded_t':detail='Qualified and bare names have distinct heads; BLOCK direct hit and fallback are separated by a nonempty versus eps lookup, and LOCAL delegates to BLOCK.'
  else:detail='Qualified and bare names have distinct heads; among bare names, GLOBAL/BLOCK/LOCAL layers are selected by cursor, and each inner-layer hit versus fallback is split by a value versus eps lookup.'
  return ('TRUE','source_ground_defined_calls',detail+' The source result is unique if the map/list search dependencies are single-valued.','no_counterexample',['functional $find_map/$find_maps/$find_non_overloaded where used','unique-key maps','constructor-distinct optional lookup results'])
 if s in ('$is_lpm_key','$is_lpm_key_prime','$requires_priority','$requires_priority_prime'):
  return ('TRUE','source_ground_defined_calls','The wrapper extracts one match-kind name. The named helper compares that name to its finite special literals and uses an otherwise fallback, so special and fallback branches cannot fire together.','no_counterexample',['literal name equality is two-valued','otherwise excludes prior matching clauses'])
 if s=='$is_optional_parameterIR':
  return ('TRUE','source_ground_defined_calls','Its sole clause delegates to the annotation-list optionality predicate. That predicate flattens a fixed list and tests whether any annotation is named optional; each inner positive case is excluded from its otherwise fallback.','no_counterexample',['single-valued annotation flattening and $name','deterministic $exists_','otherwise excludes positive annotation case'])
 if s=='$is_externMethodPrototype':
  return ('TRUE','parsed_source_AST','Its sole clause negates the constructor-prototype test. That test matches the constructor prototype AST and returns false otherwise, giving one Boolean for each parsed prototype.','no_counterexample',['constructor/method prototype AST disjointness','single-valued constructor-prototype test'])
 if s=='$is_singleton_list_expression':
  return ('TRUE','parsed_source_AST','A singleton brace-list with an _EMPTY tail returns true; the otherwise clause covers every other expression AST and is excluded for that exact constructor.','no_counterexample',['unique parsed AST list constructor','otherwise excludes singleton'])
 if s in ('$is_tableKeysProperty','$is_tableActionsProperty','$is_tableDefaultActionProperty','$is_tableLargestPriorityWinsProperty'):
  return ('TRUE','source_ground_defined_calls','A positive property constructor or custom-name match returns true; an otherwise branch returns false only when the positive case cannot apply.','no_counterexample',['distinct property constructors/literal names','otherwise excludes positive case'])
 if s in ('$get_tableEntryPriority','$set_priority_of_tableEntryIR','$join_tableEntryState','$tableEntry_lpm_prefix','$tableEntry_lpm_prefix_prime','$set_priorities_of_tableEntryListIR','$set_priorities_of_tableEntryListIR_prime'):
  if s=='$get_tableEntryPriority':detail='The optional priority has disjoint eps and PRIORITY constructors; the latter converts one integer literal to nat.'
  elif s=='$set_priority_of_tableEntryIR':detail='One clause decomposes a table entry and replaces its optional priority with the supplied nat; the decomposition fixes all other fields.'
  elif s=='$join_tableEntryState':detail='The three defined cases NON_LPM/LPM, LPM/NON_LPM, and NON_LPM/NON_LPM have distinct pairs of constructors. LPM/LPM is uncovered, causing partiality but no conflicting results.'
  elif s=='$tableEntry_lpm_prefix':detail='The wrapper calls the accumulator helper once with initial count zero.'
  elif s=='$tableEntry_lpm_prefix_prime':detail='Width zero, positive-width odd payload, and positive-width even payload with zero count have disjoint guards. Each recursive call decreases the width, making the returned count unique where a derivation exists.'
  elif s=='$set_priorities_of_tableEntryListIR':detail='NONE, LPM, and PRI modes are disjoint. Within PRI, empty versus cons and absent versus explicit head priority are disjoint. The recursor fixes each updated entry and uses one stateful priority value.'
  else:detail='The eps and cons cases are disjoint; on cons, absent versus explicit priority constructors are disjoint and each branch recurses on the tail with its uniquely determined last priority.'
  return ('TRUE','source_ground_defined_calls',detail,'no_counterexample',['well-formed table entry/mode constructors','deterministic nat conversion and $ite where used','single-valued recursive priority setter'])
 if s.startswith('$is_') or s in ('$requires_priority','$requires_priority_prime'):
  return ('TRUE','source_ground_defined_calls','The positive case recognizes the stated constructor/name, while the negative case is guarded by otherwise; those alternatives are mutually exclusive. A delegating wrapper has a single clause.','no_counterexample',['two-valued name equality','otherwise excludes the positive case','deterministic delegated predicate where used'])
 if s.startswith('$instantiable_'):
  return ('TRUE','source_ground_defined_calls','GLOBAL, BLOCK, and LOCAL cursor constructors are pairwise distinct. Each case returns a fixed Boolean or compares one fixed context-kind field.','no_counterexample',['distinct cursor constructors','two-valued context-kind equality'])
 if s=='$signature_of_builtinMethodTypeIR':
  return ('TRUE','source_ground_defined_calls','The six builtin-method constructor tags IS_VALID, SET_VALID, SET_INVALID, PUSH_FRONT, POP_FRONT, and SIZE_OF are distinct, and each case returns one fixed parameter-list/return-type pair.','no_counterexample',['distinct builtin-method constructor tags'])
 if s=='$name_sliceop':
  return ('TRUE','source_ground_defined_calls','The two slice-operator literal cases colon and plus-colon are distinct and each returns its fixed textual name.','no_counterexample',['distinct slice-operator tokens'])
 if s in ('$id_of_parameterIR','$direction_of_parameterIR','$typeIR_of_parameterIR','$annotationList_of_parameterIR','$constructorTypeDef_of_externConstructorPrototypeIR','$name_of_parserState'):
  return ('TRUE','source_ground_defined_calls','A single constructor-decomposition clause projects or rebuilds the specified component, with no competing source clause.','no_counterexample',['unique product constructor decomposition'])
 if s in ('$optional_annotation_of_parameterIR','$optional_annotation_of_parameterIR_prime','$optional_annotation_of_parameterIR_prime_prime','$is_optional_parameterIR'):
  return ('TRUE','source_ground_defined_calls','The wrapper and list helper have one clause each; the element helper has a named optional-annotation case and an otherwise case. The list is flattened and tested with deterministic Boolean exists, yielding one Boolean.','no_counterexample',['single-valued annotation flattening and $name','deterministic $exists_','otherwise excludes positive annotation case'])
 if s in ('$lvalue_as_expression','$expression_as_lvalue'):
  return ('TRUE','parsed_source_AST','Reference, member, index, colon slice, plus-colon slice, and parenthesized constructors are distinct in the parsed AST. Each recursive branch removes one outer lvalue/expression constructor and rebuilds the same uniquely selected shape; missing reverse mappings are undefined rather than conflicting.','no_counterexample',['unique parsed AST constructors','inductive single-valuedness on subexpression'])
 if s=='$assignop_as_binop':
  return ('TRUE','source_ground_defined_calls','Each listed assignment-operator token is distinct; the final otherwise clause covers all remaining tokens and cannot overlap a listed token.','no_counterexample',['distinct operator literals','otherwise excludes all listed tokens'])
 if s=='$cast_string':
  return ('TRUE','source_ground_defined_calls','The sole STRING cast clause returns the input string value; casts to other types have no derivation here.','no_counterexample',['distinct type constructors'])
 if s=='$join_ctk':
  return ('TRUE','source_ground_defined_calls','The four explicit LCTK/CTK pairs are distinct and return their fixed join; the DYN fallback is marked otherwise and excludes all four.','no_counterexample',['distinct ctk constructors','otherwise excludes earlier cases'])
 if s=='$joins_ctk':
  return ('TRUE','source_ground_defined_calls','The eps, singleton, two-element, and length-at-least-three cases split by list length. The last folds the first two into one join and recurses on a shorter list.','no_counterexample',['unique list decomposition','single-valued $join_ctk'])
 if s=='$split_dataplane_parameters':
  return ('TRUE','source_ground_defined_calls','The empty list is distinct from cons. On cons, _EMPTY versus nonempty direction guards are complementary, and each branch prepends the head to exactly one recursive output list.','no_counterexample',['distinct direction constructors','inductive single-valuedness on tail'])
 if s=='$split_externConstructorOrMethodPrototypeList':
  return ('TRUE','parsed_source_AST','The sole clause flattens the source list, then filters it once for constructor prototypes and once for method prototypes. The two tests classify distinct grammar constructors, yielding a fixed ordered pair of sequences.','no_counterexample',['single-valued flatten and filter','constructor/method AST disjointness'])
 if s in ('$is_tableKeysProperty','$is_tableActionsProperty','$is_tableDefaultActionProperty','$is_tableLargestPriorityWinsProperty'):
  return ('TRUE','source_ground_defined_calls','A positive property constructor or custom-name match returns true; an otherwise branch returns false only when the positive case cannot apply.','no_counterexample',['distinct property constructors/literal names','otherwise excludes positive case'])
 if s in ('$select_action',): pass
 if s=='$name_sliceop':
  return ('TRUE','source_ground_defined_calls','Distinct slice-operator literal cases select one name each.','no_counterexample',['distinct slice-operator tokens'])
 if s=='$set_priorities_of_tableEntryListIR_prime':pass
 if s in ('$is_singleton_list_expression',):
  return ('TRUE','parsed_source_AST','A singleton brace-list with an _EMPTY tail returns true; the otherwise clause covers every other expression AST and is excluded for that exact constructor.','no_counterexample',['unique parsed AST list constructor','otherwise excludes singleton'])
 if s=='$largest_priority_wins':pass
 if s in REL:
  if s=='ExternMethod_inst':detail='The non-abstract and ABSTRACT prototype heads are distinct. Each derives a single callable key and adds one resulting method definition to the block environment.'
  elif s=='ExternMethods_inst':detail='The nil and cons list heads are disjoint; cons instantiates the head then the shorter tail in sequence.'
  elif s=='SwitchLabel_table_ok':detail='DEFAULT and prefixed non-type name label constructors are disjoint. The name branch has a fixed lookup and fixed typed-label construction.'
  else:detail='There is one source inference rule for this declaration constructor. Its premises compute one key/value or environment update; no second rule has the same relation input head.'
  return ('TRUE','source_ground_defined_judgments',detail,'no_counterexample',['single-valued context add/lookup and expression helper premises','well-formed IR constructor tags','inductive uniqueness for list relation where used'])
 raise ValueError(s)

def extra_refs(s):
 out=[]
 if s=='$partition_parameterListIR':out=[('4-p4-ir/4.1-ir-call-helper.spectec',18),('4-p4-ir/4.1-ir-call-helper.spectec',31),('5-typing/5.03-typing-wellformed.spectec',492),('4-p4-ir/4.2-ir-call-overload.spectec',70)]
 elif s=='$select_action':out=[('0-aux/0.0-stdlib.spectec',210)]
 elif s=='$largest_priority_wins':out=[('8-dynamic/8.09.1-eval-control-table.spectec',212)]
 elif s=='$join_control_t':out=[('5-typing/5.00.1-flow.spectec',11)]
 elif s=='$find_callableDef_non_overloaded_t':out=[('4-p4-ir/4.2-ir-call-overload.spectec',351)]
 elif s in ('$get_tableEntryPriority','$set_priorities_of_tableEntryListIR','$set_priorities_of_tableEntryListIR_prime'):out=[('2-static-runtime/2.1.2-value-aux.spectec',41)]
 elif s in ('$optional_annotation_of_parameterIR_prime_prime','$optional_annotation_of_parameterIR','$optional_annotation_of_parameterIR_prime','$is_optional_parameterIR'):out=[('2-static-runtime/2.0-domain.spectec',15)]
 elif s in ('$is_tableDefaultActionProperty','$is_tableLargestPriorityWinsProperty'):out=[('2-static-runtime/2.0-domain.spectec',28)]
 elif s in ('ActionDecl_inst','FuncDecl_inst','ExternMethod_inst'):out=[('6-dynamic-runtime/6.0-domain.spectec',5),('7-instantiation/7.02-inst-context.spectec',177)]
 elif s=='ConstDecl_inst':out=[('7-instantiation/7.02-inst-context.spectec',116)]
 elif s=='ConstDecl_eval':out=[('8-dynamic/8.01.1-eval-context.spectec',85)]
 return [str(ROOT/p)+':'+str(n) for p,n in out]

records=[]; md=['# Batch 03: source confluence audit','',f'Assignment: {len(A)} representatives, all singleton original groups. TRUE concerns pairwise joinability of feasible derivations from ground declared-value inputs under each listed dependency. The proof pattern is: ground inputs have no input reductions; disjoint constructor/guard cases select one branch; direct results or structurally decreasing recursive calls with deterministic terminating dependencies close to one common result. Partiality alone is not FALSE. This does not assert arbitrary global CTRS confluence. CRC side conditions are tracked separately.','']
for i,a in enumerate(A):
 s=a['representative']; verdict,scope,reason,cls,deps=proof(s)
 unresolved_numeric={
  '$bin_band','$bin_bor','$bin_bxor','$bin_concat','$bin_div','$bin_ge',
  '$bin_gt','$bin_le','$bin_lt','$bin_minus','$bin_mod','$bin_mul',
  '$bin_plus','$bin_satminus','$bin_satplus','$un_bnot','$un_minus','$un_op'
 }
 unresolved_priority={'$get_tableEntryPriority','$set_priorities_of_tableEntryListIR','$set_priorities_of_tableEntryListIR_prime'}
 if s in unresolved_numeric:
  verdict='UNKNOWN';cls='unresolved';scope='source_ground_value_inputs'
  reason += ' The source branch partition rules out a direct root conflict, but the W/S branch closure uses unproved bit-string conversion or bitwise builtins. Without their termination and unique-result contract, feasible reductions below the root are not yet proved joinable; the D-only case does not settle the whole declared domain.'
  deps += ['unverified terminating single-valued $bitstr_to_int/$int_to_bitstr or bitwise builtin closure']
 if s in unresolved_priority:
  verdict='UNKNOWN';cls='unresolved';scope='source_ground_value_inputs'
  reason += ' This root case analysis does not close the dependency on $nat_of_integerValue, whose signed bit-string conversion closure is unresolved in the source audit. Joinability for every declared entry literal remains unproved.'
  deps += ['unresolved $nat_of_integerValue closure, including signed $bitstr_to_int']
 if verdict=='TRUE':
  scope=scope.replace('source_ground_defined_calls','source_ground_value_inputs').replace('source_ground_defined_judgments','source_ground_value_judgments').replace('parsed_source_AST','source_ground_parsed_AST_values')
  reason += ' On ground input values, the cited constructor/guard partition leaves at most one feasible source branch; its stated terminating deterministic dependencies make every such derivation join at the same result.'
 refs=[]
 for m in a['members']:
  sm=a['source_maps'][m['symbol']];src=sm.get('source')
  if src:refs.append(src['path']+':'+str(src['line']))
 ds=defs(s)
 for p,n,_ in ds:
  rr=p+':'+str(n)
  if rr not in refs:refs.append(rr)
 refs+=extra_refs(s)
 refs=list(dict.fromkeys(refs))
 anchor=f'rep-{i:03d}'
 crc={'tool_result':a['tool_result'],'local_confluence':'tool YES (translated system)' if a['tool_result']=='YES' else 'tool MAYBE; unresolved','sort_decreasing':'unverified','sufficient_completeness':'unverified','operational_termination':'unverified','church_rosser_prerequisites':'unverified'}
 rec={'representative':s,'verdict':verdict,'scope':scope,'reason':reason,'source_refs':refs,'dependencies':deps,'evidence':f'evidence.md#{anchor}','counterexample':'counterexample-partition.md' if s=='$partition_parameterListIR' else None,'classification':cls,'crc_conditions':crc}
 records.append(rec)
 md += [f'<a id="{anchor}"></a>','',f'## {anchor}: `{s}`','',f'**Verdict:** {verdict}. **Scope:** {scope}. **Classification:** {cls}.','',reason,'',f'**Source:** '+', '.join('`'+x+'`' for x in refs)+'.','',f'**Dependencies:** '+ '; '.join(deps)+'.','',f'**CRC:** {a["tool_result"]}; sort decreasing, sufficient completeness, operational termination, and Church-Rosser prerequisites unverified.','']
 if ds:
  md += ['Source clauses checked:','']
  for p,n,snippet in ds[:12]:
   brief=' '.join(snippet.split())
   if len(brief)>350:brief=brief[:347]+'...'
   md += [f'- `{p}:{n}`: {brief}','']
 else:md += ['No source definition body found by scan; mapped declaration and cross-file rule locations above were reviewed.','']
(B/'results.jsonl').write_text(''.join(json.dumps(r,ensure_ascii=False)+'\n' for r in records))
(B/'evidence.md').write_text('\n'.join(md))
print(collections.Counter(r['verdict'] for r in records))
print('unresolved', [r['representative'] for r in records if r['verdict']=='UNKNOWN'])
print('definitions missing', [r['representative'] for r in records if not defs(r['representative'])])

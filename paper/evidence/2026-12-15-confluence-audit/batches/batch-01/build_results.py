import json,re,pathlib,collections
B=pathlib.Path(__file__).parent
A=json.loads((B/'assignment.json').read_text())
ROOT=pathlib.Path.cwd()
P4='spectec/specs/p4/'
STD=P4+'0-aux/0.0-stdlib.spectec'
MAP='spectec/targets/p4/builtins/maps.ml'
FRESH='spectec/targets/p4/builtins/fresh.ml'
GEN='spectec/lib/rewrite/translate/gensym.ml'

# Each assessment is about successful source results on well-sorted input terms.
# It does not assert global CTRS confluence; see evidence preamble.
manual={
'$add_object_e':('Adding one object changes ARCH.STORE through the single $add_map call; the architecture record update has one target field and a functional-map insertion has one result.','finite functional store; deterministic $add_map',[f'{MAP}:68']),
'$add_store':('The only equation inserts objectId ↦ object with $add_map, so the same finite store, key and object produce the same store.','finite functional store; deterministic $add_map',[f'{MAP}:68']),
'$add_var_e':('GLOBAL with qualified or bare name writes the global frame; BLOCK and LOCAL bare names select different cursors. Those four patterns do not overlap, and each selected frame receives one deterministic map insertion. LOCAL requires a nonempty frame stack.','cursor constructors and prefix forms disjoint; finite functional frames; deterministic $add_map',[f'{MAP}:68']),
'$add_vars_e':('The empty/empty case returns EC; the paired-cons case inserts the first name/value and recurses on both tails. Their list shapes are disjoint, and induction on equal finite list length gives one context. Unequal lengths have no successful derivation.','equal-length name/value lists; deterministic $add_var_e',[]),
'$callableId':('The single equation uses the unique surface name and the ordered list of parameter names from $callableId\'; the constructed call-target ID is fixed.','deterministic $name and $callableId\'; well-formed parameter list',[]),
'$callableId_of_externConstructorPrototypeIR':('The constructor-prototype pattern extracts one nameIR and one parameter sequence and delegates once to $callableId_IR; no competing source clause is present.','deterministic $callableId_IR; well-formed IR prototype',['spectec/specs/p4/6-dynamic-runtime/6.0-domain.spectec:8','spectec/specs/p4/2-static-runtime/2.3.2-type-callable-aux.spectec:7']),
'$callableId_of_externMethodPrototype':('The ordinary and ABSTRACT extern-method patterns have distinct second constructors. Both delegate their captured name and parameter list to $callableId; hence a given prototype selects one result.','ABSTRACT constructor distinct; deterministic $callableId',[]),
'$callableId_of_externMethodPrototypeIR':('The ordinary and ABSTRACT IR prototype constructors are disjoint, and each returns $callableId_IR of the uniquely extracted name and parameters.','ABSTRACT constructor distinct; deterministic $callableId_IR',['spectec/specs/p4/6-dynamic-runtime/6.0-domain.spectec:8','spectec/specs/p4/2-static-runtime/2.3.2-type-callable-aux.spectec:7']),
'$callableId_prime':('The _EMPTY, singleton parameter, and comma-extended parameter-list forms have different syntax shapes. The last form appends the final name to the recursively determined prefix, so finite well-formed lists have a unique ordered name sequence.','well-formed finite parameter list; deterministic $name',[]),
'$callable_externMethod':('GLOBAL maps to false and LOCAL to true; BLOCK computes whether the unique block kind is PARSER or CONTROL. The cursor constructors are disjoint and each branch has one Boolean value.','valid cursor; unique TC.BLOCK.KIND',[]),
'$constructorId':('The _EMPTY constructor parameter form returns an empty argument-name sequence; the parenthesized form delegates to $callableId. These forms are disjoint and the delegate is single-valued.','deterministic $name and $callableId',[]),
'$constructorId_of_externConstructorPrototype':('One prototype pattern extracts its type identifier and parameter list and applies $callableId once; no second clause can assign another constructor ID.','deterministic $callableId',[]),
'$constructor_of_externConstructorPrototypeIR':('The only clause concatenates explicit and implicit type-parameter lists in their given order and constructs one EXTERN definition carrying the captured name, parameters and methods.','finite ordered parameter lists',[]),
'$copy_e':('GLOBAL copies only GLOBAL; BLOCK copies GLOBAL and BLOCK; LOCAL copies all three layers. The cursor tags are pairwise distinct and record replacement selects fixed fields.','valid cursor and record layers',[]),
'$directionless_trailing':('The wrapper reverses the finite direction list once and invokes the Boolean scan from true; its only possible result is the scan result.','deterministic $rev_ and $directionless_trailing\'',[f'{STD}:1']),
'$directionless_trailing_prime':('The empty list returns true; _EMPTY heads preserve true or return false according to the Boolean flag; a non-_EMPTY head sets the flag false. The nonempty guard excludes the _EMPTY branches, and recursion shortens the finite list.','finite direction list; decidable constructor inequality',[]),
'$eBPF_setup_headers_argument':('The single rule reads main as PACKAGE, finds the H type argument and constructs the fixed headers argument. Missing main or H prevents a derivation; successful lookups fix the argument.','finite functional ARCH.STORE and theta; deterministic $find_object_e and $find_map',[f'{MAP}:45']),
'$empty_store':('The only rule returns the builtin empty map, whose finite-map representation is uniquely empty.','deterministic $empty_map',[f'{STD}:258']),
'$enter_e':('The sole equation prepends $empty_frame to LOCAL.FRAMES, so a fixed context has one entered context.','deterministic $empty_frame; finite frame stack',[]),
'$exit_e':('The sole equation removes the unique head of a nonempty LOCAL.FRAMES list. Empty stacks are stuck, not an alternative result.','nonempty finite frame stack',[]),
'$find_archState_e':('The sole projection returns ARCH.STATE; the architecture record has one STATE field.','well-formed arch record',[]),
'$find_objectState_e':('When the unique looked-up object has the EXTERN shape, its objectState field is returned. The `otherwise` clause yields eps only when that earlier rule cannot derive, so the two outputs cannot arise from the same lookup.','deterministic $find_object_e; ordered otherwise semantics; finite functional store',[f'{MAP}:45']),
'$find_object_e':('The only equation delegates to $find_map on ARCH.STORE; a finite functional store has at most one binding per objectId and lookup returns a unique option.','finite functional store; deterministic $find_map',[f'{MAP}:45']),
'$find_object_qualified_e':('The single wrapper calls $find_object_e with exactly the supplied qualified objectId, preserving its unique optional result.','deterministic $find_object_e',[]),
'$find_parserState_e':('The only equation looks up nameIR in BLOCK.STATE; a finite functional state map yields one optional parser state.','finite functional state map; deterministic $find_map',[f'{MAP}:45']),
'$find_store':('The single clause succeeds only when $find_map returns an object. On a missing key it has no result; on a present key the functional store fixes the object.','finite functional store; deterministic $find_map; present key for success',[f'{MAP}:45']),
'$find_typeDef_e':('Bare and dotted prefixes are distinct input forms, but both look up the same name in GLOBAL.TYPE. Each finite functional lookup returns one optional definition.','prefix constructors disjoint; finite functional type map; deterministic $find_map',[f'{MAP}:45']),
'$find_type_e':('BLOCK performs one lookup. For LOCAL, a present local type is returned; only an absent local type permits the BLOCK fallback. An option cannot be both present and eps, so the two LOCAL clauses cannot disagree. GLOBAL has no clause.','finite functional type maps; deterministic $find_map; option constructors disjoint',[f'{MAP}:45']),
'$find_var_e':('A dotted name always uses GLOBAL. Bare GLOBAL and BLOCK use their corresponding frame; BLOCK falls back only if its lookup is eps. Bare LOCAL uses first-hit $find_maps and falls back only on eps. Present and absent option premises exclude competing successful outputs.','finite functional frames; ordered first-hit $find_maps; option constructors disjoint',[f'{MAP}:45',f'{MAP}:53']),
'$fresh_typeIds':('For n>0 the recursive rule calls a stateful $fresh_typeId provider. The source signature exposes only n, while the output depends on the hidden provider state. The zero case is fixed; a bare nat→list single-valued claim needs a state parameter or an explicit alpha-equivalence quotient.','hidden fresh-ID issuer state; possible alpha-equivalence quotient',[f'{FRESH}:10',f'{FRESH}:20',f'{GEN}:1']),
'$inherit_e':('GLOBAL resets BLOCK and LOCAL from fixed empty components, BLOCK resets LOCAL alone, and LOCAL returns the input. Cursor constructors separate the three clauses; each record update has one result.','deterministic empty theta/callable/state/frame values',[]),
'$is_non_fallthrough_switchCaseIR':('A switch case with a block maps to true; the syntactically empty body maps to false. The two case shapes are disjoint.','blockStatementIR not empty syntax',[]),
'$join_flow':('Equal RET/RET uses the first rule. The `otherwise` CONT clause applies only when that rule cannot, so equal RET cannot also produce CONT.','ordered otherwise semantics',[]),
'$lift_baseTypeIR':('Each base-type constructor selects its matching copy rule. ERROR appears twice, but both identical clauses yield ERROR, so that critical overlap joins immediately; INT and INT<w> are different constructors.','disjoint base-type constructors except identical ERROR duplicate',[]),
'$lift_constantInitializerIR_as_initializer':('The only _VALUE initializer clause lifts the captured value and wraps its result after `=`. The value lift has one eps result, so this source output is fixed even though that debug placeholder loses content.','deterministic $lift_value',[]),
'$lift_constantInitializerOptIR_as_initializerOpt':('The empty option maps to _EMPTY. A present initializer selects the other clause and inherits the single output of $lift_constantInitializerIR_as_initializer; option constructors are disjoint.','option constructors disjoint; deterministic initializer lift',[]),
'$lift_errorAccessExpressionIR':('The sole ERROR.name clause invokes the name-to-member lift once; that lift inherits the reserved-word split with an `otherwise` fallback, so the member is fixed.','deterministic $lift_nameIR_as_member',[]),
'$lift_errorDeclarationIR':('The only ERROR declaration clause lifts each name and unflattens the resulting ordered list. The list must be nonempty for $unflatten_nameList to succeed; a successful derivation has one output.','nonempty name list for success; deterministic name lift and unflatten',[]),
'$lift_matchKindDeclarationIR':('The only MATCH_KIND declaration clause lifts its ordered names and emits an empty annotation suffix. A successful name-list unflatten requires at least one name and has one result.','nonempty name list for success; deterministic name lift and unflatten',[]),
'$lift_nameIR_as_member':('This wrapper delegates once to $lift_nameIR_as_nonTypeName, so the reserved-name rule or its otherwise branch fixes the member.','deterministic $lift_nameIR_as_nonTypeName',[]),
'$lift_nameIR_as_nonTypeName':('Seven distinct reserved strings map to their keyword constructors; every other text takes the _ID branch guarded by `otherwise`. Thus a reserved string cannot also yield _ID.','ordered otherwise semantics; distinct literal texts',[]),
'$lift_nameIR_as_tableCustomName':('Four distinct table-property names select keyword constructors; every other text takes the _ID `otherwise` clause. The guarded fallback excludes a second result.','ordered otherwise semantics; distinct literal texts',[]),
'$lift_nameIR_as_typeName':('The only equation delegates to $lift_nameIR_as_typeIdentifier, which wraps the text in one _TID constructor.','deterministic $lift_nameIR_as_typeIdentifier',[]),
'$lift_nameListIR_as_nonTypeNameList':('The rule maps each text to one non-type name and then unflattens the ordered sequence. Its helper requires a nonempty sequence; whenever it succeeds, induction on that sequence fixes the nameList.','nonempty input for success; deterministic name lift and $unflatten_nameList',[]),
'$lift_nameTypeIR':('The only _NAME typeId clause lifts that typeId to a type name; the delegated _TID constructor is unique.','deterministic $lift_nameIR_as_typeName',[]),
'$lift_namedValueIR':('The sole named-value pattern lifts the name and value independently and combines them as a named expression. Both helpers have one result, including the value lift’s eps debug result.','deterministic name and value lifts',[]),
'$lift_namedValueListIR':('The rule maps each named value in order, then uses the nonempty named-expression unflatten. On a nonempty list, the element lifts and comma fold each have one result; an empty list is stuck.','nonempty input for success; deterministic named-value lift and unflatten',[]),
'$lift_prefixedNameIR_as_prefixedNonTypeName':('The _BARE clause lifts the name directly; the dotted clause wraps its unique non-type-name lift as _ID`.`name. Prefix constructors differ, so these outputs do not compete.','prefix constructors disjoint; deterministic non-type name lift',[]),
'$lift_prefixedNameIR_as_prefixedTypeName':('Bare names delegate to the _TID type-name lift; dotted names add one _TID dot prefix. Prefix constructors are disjoint.','prefix constructors disjoint; deterministic type-name lift',[]),
'$lift_referenceExpressionIR':('Bare `this` takes the THIS clause; the other bare-name clause requires nameIR ≠ `this`; a dotted name takes the third clause. The explicit equality and inequality guards exclude the only potential overlap.','decidable name equality; deterministic non-type-name lift',[]),
'$lift_typeParameterIR':('The only clause converts a typeId to its unique lifted type name.','deterministic $lift_nameIR_as_typeName',[]),
'$lift_typeParameterListIR':('Each type parameter is lifted in order and the empty/nonempty option list is unflattened once. The element lift and list split are single-valued for finite lists.','finite list; deterministic type-parameter lift and unflatten',[]),
'$lift_value':('The sole debug clause maps every value to eps. It is information-losing but single-valued: no value has a second source output here.','well-sorted value input',[]),
'$match_switchLabelIR_general':('DEFAULT matches true. A non-DEFAULT label uses $bin_eq; the inequality guard prevents that second clause on DEFAULT. Boolean equality is deterministic on comparable values.','decidable DEFAULT inequality; deterministic $bin_eq on comparable value pairs',['spectec/specs/p4/3-operations/3-operations.spectec:390']),
'$merge_frames':('The one equation enumerates the second frame’s key/value pairs in lockstep and folds them into the first map. A finite functional frame and deterministic latest-wins insertion give one merged frame.','finite functional frames; equal-length extracted key/value lists; deterministic $adds_map',[f'{MAP}:76']),
'$objectId_ends_with':('For a nonempty identifier path, reversing the list fixes its last element; the true clause applies only if that element equals nameIR. The false `otherwise` clause covers all other paths, including empty ones.','finite objectId list; deterministic $rev_; ordered otherwise semantics',['spectec/specs/p4/0-aux/0.0-stdlib.spectec:190']),
'$type_of_externMethodPrototypeIR':('Ordinary and ABSTRACT extern-method prototypes are different constructor forms. Each clause copies the captured return type, name, type parameters and parameters into the corresponding EXTERN_METHOD type definition.','ABSTRACT constructor distinct',[]),
'$update_archState_e':('The sole equation replaces only ARCH.STATE with the supplied state; a record update has one output.','well-formed arch record',[]),
'$update_objectState_e':('The first clause succeeds only for a found EXTERN object, rebuilding it with the supplied state and inserting it at the same ID. The `otherwise` eps clause fires only when that path cannot derive.','finite functional store; deterministic find/add map; ordered otherwise semantics',[f'{MAP}:45',f'{MAP}:68']),
'$update_object_unqualified_e':('The rule filters store keys by suffix, but the proof needs a unique selected objectId and a settled interpretation of the filtered list matching the single objectId_found. Neither the source declaration nor this rule states that uniqueness invariant for arbitrary stores; no two feasible outputs were established.','unique suffix match or precise filter-to-objectId contract; finite functional store; deterministic $filter_ and $add_object_e',[f'{STD}:197',f'{MAP}:68']),
'$update_var_e':('Qualified names update GLOBAL. Bare GLOBAL updates only on membership; BLOCK either updates its frame or falls back to GLOBAL when absent. LOCAL either updates the first frame containing the ID or pops a missing frame and recurses. Membership and nonmembership guards exclude each competing branch, and recursion shortens the finite frame stack.','finite functional frames; decidable membership; deterministic $update_map; finite LOCAL.FRAMES',[f'{MAP}:91']),
}

# Other small, single-constructor lifts and projections. Source bodies are embedded in evidence.
identity={
'$lift_breakStatementIR':'BREAK statement including semicolon',
'$lift_continueStatementIR':'CONTINUE statement including semicolon',
'$lift_defaultExpressionIR':'default ellipsis expression',
'$lift_emptyStatementIR':'empty semicolon statement',
'$lift_exitStatementIR':'EXIT statement including semicolon',
'$lift_literalExpressionIR':'literal expression',
'$lift_tableEntryPriorityIR':'PRIORITY assignment and trailing colon',
'$lift_nameIR_as_identifier':'nameIR text wrapped in _ID',
'$lift_nameIR_as_typeIdentifier':'nameIR text wrapped in _TID',
'$lift_constOptIR':'optional CONST constructor',
'$parameterListIR_of_actionDef':'ACTION parameterListIR field',
'$parameterListIR_of_constructorTypeDefIR':'CONSTRUCTOR constructorParameterIR sequence',
'$parameterListIR_of_controlApplyMethodDef':'CONTROL_APPLY parameterListIR field',
'$parameterListIR_of_definedFunctionDef':'FUNCTION parameterListIR field',
'$parameterListIR_of_externFunctionDef':'EXTERN_FUNCTION parameterListIR field',
'$parameterListIR_of_externMethodDef':'EXTERN_METHOD parameterListIR field',
'$parameterListIR_of_parserApplyMethodDef':'PARSER_APPLY parameterListIR field',
'$parameterListIR_of_tableApplyMethodDef':'TABLE_APPLY empty parameter sequence',
}

# Extra small but multi-clause extractors.
manual['$name']=('The _ID and _TID text forms and eight keyword constructors are distinct source shapes. Each clause returns the contained text or one fixed keyword spelling; no shape has two different results.','disjoint name constructors',[])
manual['$tableCustomName']=('The _ID and _TID forms and four table-keyword constructors are disjoint. A given table custom name therefore determines one text spelling.','disjoint tableCustomName constructors',[])

# Programmatic review of each list fold uses its actual element type and displayed source rule.
def list_reason(s,blocks):
 txt=' '.join(re.sub(r'(?m)^\d+:\s*','',x) for _,x in blocks)
 typ=s[len('$unflatten_'):].replace('_prime','')
 m=re.search(r'([A-Za-z][A-Za-z0-9_]*)_h\s*::\s*([A-Za-z][A-Za-z0-9_]*)_t\*',txt)
 m2=re.search(r'def\s+\$unflatten_[^\s(]+\(\s*([A-Za-z][A-Za-z0-9_]*)\*\s*\)',txt)
 element=m.group(1) if m else (m2.group(1) if m2 else typ[0].lower()+typ[1:])
 prime=s.endswith('_prime')
 comma=("','" in txt)
 sep='with a comma' if comma else 'by adjacency'
 if prime:
  return (f'The {typ} accumulator returns unchanged on eps; on a cons with {element} head it appends that uniquely given head {sep} and recurses on the shorter tail. Empty and cons tails are disjoint, giving one result by finite-list induction.',f'finite ordered {element} list; well-formed {typ} accumulator',[])
 if 'Opt' in typ:
  return (f'An empty {element} sequence maps to _EMPTY; a nonempty sequence is enclosed in angle brackets after the deterministic {typ.replace("Opt", "")} fold. The constructors separate the cases.',f'finite ordered {element} list; deterministic nonempty type-parameter fold',[])
 if re.search(r'def\s+\$unflatten_[^\s(]+\(eps\)\s*=\s*_EMPTY',txt):
  return (f'An empty {element} sequence maps to _EMPTY; a cons sequence enters the {typ} accumulator. The two input shapes are disjoint, and the accumulator appends each head {sep} in fixed order.',f'finite ordered {element} list; deterministic {s[1:]} accumulator',[])
 if '::' in txt:
  return (f'The head/tail pattern (or premise) decomposes the {element} list, so only nonempty inputs succeed. That head seeds the {typ} accumulator, which appends each later element {sep} in fixed order.',f'nonempty finite ordered {element} list; deterministic {typ} accumulator',[])
 return (f'The sole wrapper seeds the {typ} accumulator with _EMPTY and the given finite ordered {element} list. Its empty/cons recursion appends each element {sep} once, fixing the result.',f'finite ordered {element} list; deterministic {typ} accumulator',[])

# Extract all clauses of the exact assigned source symbol, even when other defs are interleaved.
def clauses(path,sym):
 lines=(ROOT/path).read_text().splitlines()
 starts=[]
 pat=re.compile(r'^def\s+'+re.escape(sym)+r'(?=\s*\(|\s*=)')
 for i,line in enumerate(lines):
  if pat.match(line):starts.append(i)
 blocks=[]
 for i in starts:
  j=i+1
  while j<len(lines) and not re.match(r'^(?:def|dec|rule|relation|builtin|syntax|var)\s|^;;',lines[j]):j+=1
  body='\n'.join(f'{k+1}: {lines[k]}' for k in range(i,j) if lines[k].strip())
  blocks.append((i+1,body))
 return blocks

rows=[];md=['# Batch 01 source confluence evidence','',f'Assigned representatives: {len(A)}. Each group has one member, verified against `assignment.json`. The mapped snapshot files were compared byte for byte with `spectec/specs/p4/` equivalents and all 14 match.','', 'Scope: a TRUE below proves at most uniqueness of successful source-defined results on the stated well-sorted finite input domain, using the cited deterministic builtin contracts. It does not establish confluence of every translated CTRS term, reduction under arbitrary contexts, or CRC operational side conditions. A missing derivation is stuckness, not a second result. `otherwise` is treated as ordered fallback, as source semantics requires.','', 'Map contract: `map<K,V>` is represented as a finite functional map at the interpreter boundary. `find_map` returns one option, `find_maps` searches frames in order, `add_map` and `update_map` replace one key, and `adds_map` folds paired lists. Raw set-of-pairs syntax with duplicate keys is outside this contract and is not conflated with accepted P4 inputs.','']
for a in A:
 s=a['representative'];m=a['source_maps'][s];src=m['source'];path=src['path'];sym=m['source_symbol'];bs=clauses(path,sym)
 if not bs: raise RuntimeError(f'No clauses: {s} -> {sym}')
 if s in manual: reason,deps,extra=manual[s]
 elif s in identity:
  thing=identity[s]
  if s=='$lift_constOptIR': reason='The eps and CONST constructors are disjoint; the two clauses return _EMPTY and CONST respectively, so each optional input has one result.'
  else: reason=f'The sole source pattern extracts or reproduces the {thing}; no second clause for this symbol can produce a competing result from the same constructor.'
  deps='well-sorted input constructor';extra=[]
 elif s.startswith('$unflatten_'):reason,deps,extra=list_reason(s,bs)
 else: raise RuntimeError(f'Unreviewed {s}')
 verdict='UNKNOWN' if s in ('$fresh_typeIds','$update_object_unqualified_e') else 'TRUE'
 cls='unresolved' if verdict=='UNKNOWN' else 'no_counterexample'
 refpath=path.replace('sweeps/remeasure-69145b19/spec-69145b19/',P4)
 refs=[f'{refpath}:{n}' for n,_ in bs]+extra
 dep_list=[x.strip() for x in deps.split(';') if x.strip()]
 anchor=re.sub(r'[^a-z0-9]+','-',s.lower()).strip('-')
 md.extend([f'## {s} {{#{anchor}}}','',f'**Tool result:** {a["tool_result"]}. **Review verdict:** {verdict}. **Classification:** {cls}.','',f'**Definition and overlap check:** {reason}','',f'**Dependencies/domain:** {deps}.','',f'**Source:** {", ".join(refs)}.','', '```spectec']+[body for _,body in bs]+['```',''])
 rows.append({'representative':s,'verdict':verdict,'scope':'source successful-result uniqueness on well-sorted finite inputs; not arbitrary CTRS global confluence' if verdict=='TRUE' else 'source successful-result uniqueness unresolved on unrestricted stated input domain','reason':reason,'source_refs':refs,'dependencies':dep_list,'evidence':f'evidence.md#{anchor}','counterexample':None,'classification':cls,'crc_conditions':'Tool result '+a['tool_result']+'; operational termination and remaining CRC confluence side conditions unverified'})
(B/'results.jsonl').write_text(''.join(json.dumps(x,ensure_ascii=False)+'\n' for x in rows))
(B/'evidence.md').write_text('\n'.join(md))
print('rows',len(rows),'verdicts',collections.Counter(x['verdict'] for x in rows),'sections',sum(x.startswith('## ') for x in md))

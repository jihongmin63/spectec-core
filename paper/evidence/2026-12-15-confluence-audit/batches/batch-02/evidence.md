# Batch 02 original-source confluence audit

Scope: closed ground SpecTec source calls with constructor-normal-form typed arguments. Raw typed map pair sequences, including duplicate keys, remain in scope as concrete inputs; no accepted-P4-program invariant is presumed. TRUE means the selected source branch and all its RHS/condition helper reductions terminate at one normal form, so reductions from the same call join there. UNKNOWN marks unresolved dependency closure or proof. This does not establish global translated CTRS confluence, deterministic-CTRS side conditions, or reachability from accepted P4 programs. A stuck input is not a nonconfluence witness.

Proof method: distinct constructors or complementary guards choose at most one feasible root rule; `otherwise` excludes earlier successful rules. Ground arguments have no internal redexes. Resolved source helpers and primitive operations normalize uniquely, and the per-section measure rules out infinite RHS/condition reduction. Thus independent reductions within the chosen RHS commute to the same normal form. Builtin single-valuedness is never inferred from CRC YES; unresolved builtins force UNKNOWN.

Map dependency check: `spectec/targets/p4/builtins/maps.ml:45-80` implements lookup and addition on OCaml `Map.Make` values, so its calls are functional after conversion. The present source domain includes raw typed pair sets with duplicate keys. The conversion and duplicate-key normalization contract for those raw inputs was not closed here; all assigned rules that require these builtins remain UNKNOWN. This does not affect direct source projections such as `$dom_map`, which inspect the given concrete pair sequence without calling `Map.Make`.

## $add_annotationList

Verdict: **TRUE**, for closed ground source-call confluence on the stated typed domain. Tool: YES. CRC tool result YES; separate termination indicator yes; the parent transcript audit reports locally-confluent text for CRC YES only; sort-decreasing success, sufficient completeness, operational termination, Church-Rosser conditions, and global CTRS confluence unverified here.

Proof: The absent optional annotation, empty list with a present annotation, and nonempty list with a present annotation are disjoint shapes. Each branch constructs exactly one list; there is no same-input overlap to join. Normalization/joinability: The selected source branch has no recursive call; its projections, finite comprehensions, and resolved primitive operations normalize directly.

Dependencies: unique parsing of declared source constructors and finite ground inputs; equality and arithmetic tests have classical deterministic results; otherwise excludes every preceding feasible clause.

Original member mappings and rule clauses:

- `$add_annotationList` → `$add_annotationList` (exact) at `sweeps/remeasure-69145b19/spec-69145b19/4-p4-ir/4.3-annotation.spectec:61`. All its source clauses: L61 def $add_annotationList(annotationList, eps) = annotationList | L62 def $add_annotationList(_EMPTY, annotation) = annotation | L63 def $add_annotationList(annotationListNonEmpty, annotation) = annotationListNonEmpty annotation

Overlap and joinability: The disjoint or complementary cases above give the same result for any two feasible source derivations; no nonjoinable source-result peak remains under the stated domain and resolved dependencies.

## $add_callableDef_non_overload_i

Verdict: **UNKNOWN**, for closed ground source-call confluence on the stated typed domain. Tool: YES. CRC tool result YES; separate termination indicator yes; the parent transcript audit reports locally-confluent text for CRC YES only; sort-decreasing success, sufficient completeness, operational termination, Church-Rosser conditions, and global CTRS confluence unverified here.

Local argument: GLOBAL and BLOCK are distinct cursor tags; the identifier projection and nonmembership test bind a unique name and Boolean, and add_map then fixes the updated callable environment. A false guard merely removes a derivation; it creates no alternative result. Local head/premise analysis does not complete a source result uniqueness proof because $add_map is only shown deterministic after conversion to a finite functional Map.Make value, while raw typed duplicate-key map pair sequences lack a checked normalization contract.

Dependencies: unique parsing of declared source constructors and finite ground inputs; equality and arithmetic tests have classical deterministic results; otherwise excludes every preceding feasible clause; $add_map is single-valued on source maps; $dom_map and $in_set are single-valued where tested; UNRESOLVED: $add_map is only shown deterministic after conversion to a finite functional Map.Make value, while raw typed duplicate-key map pair sequences lack a checked normalization contract.

Original member mappings and rule clauses:

- `$add_callableDef_non_overload_i` → `$add_callableDef_non_overload_i` (exact) at `sweeps/remeasure-69145b19/spec-69145b19/7-instantiation/7.02-inst-context.spectec:196`. All its source clauses: L196 def $add_callableDef_non_overload_i(GLOBAL, IC, callableId, callableDef) = IC[ .GLOBAL.CALLABLE = callableDefEnv ] -- if id `( _ `) = callableId -- if `{ (id_k `( _ `))* `} = $dom_map<callableId, callableDef>(IC.GLOBAL.CALLABLE) -- if ~$in_set<id>(id, `{ id_k* `}) -- if callableDefEnv = $add_map<callableId, callableDef>(IC.GLOBAL.CALLABLE, callableId, callableDef) | L203 def $add_callableDef_non_overload_i(BLOCK, IC, callableId, callableDef) = IC[ .BLOCK.CALLABLE = callableDefEnv ] -- if id `( _ `) = callableId -- if `{ (id_k `( _ `))* `} = $dom_map<callableId, callableDef>(IC.BLOCK.CALLABLE) -- if ~$in_set<id>(id, `{ id_k* `}) -- if callableDefEnv = $add_map<callableId, callableDef>(IC.BLOCK.CALLABLE, callableId, callableDef)

Overlap and joinability: No admissible same-input, two-result nonjoinable peak was constructed. The unresolved dependency prevents closing the source uniqueness argument; stuck inputs or distinct intermediate reducts do not establish FALSE.

## $add_callableDef_overload_i

Verdict: **UNKNOWN**, for closed ground source-call confluence on the stated typed domain. Tool: YES. CRC tool result YES; separate termination indicator yes; the parent transcript audit reports locally-confluent text for CRC YES only; sort-decreasing success, sufficient completeness, operational termination, Church-Rosser conditions, and global CTRS confluence unverified here.

Local argument: GLOBAL and BLOCK are distinct cursor tags; the nonmembership test selects feasibility, and add_map uniquely fixes the updated overloaded callable environment. A false guard merely removes a derivation; it creates no alternative result. Local head/premise analysis does not complete a source result uniqueness proof because $add_map is only shown deterministic after conversion to a finite functional Map.Make value, while raw typed duplicate-key map pair sequences lack a checked normalization contract.

Dependencies: unique parsing of declared source constructors and finite ground inputs; equality and arithmetic tests have classical deterministic results; otherwise excludes every preceding feasible clause; $add_map is single-valued on source maps; $dom_map and $in_set are single-valued where tested; UNRESOLVED: $add_map is only shown deterministic after conversion to a finite functional Map.Make value, while raw typed duplicate-key map pair sequences lack a checked normalization contract.

Original member mappings and rule clauses:

- `$add_callableDef_overload_i` → `$add_callableDef_overload_i` (exact) at `sweeps/remeasure-69145b19/spec-69145b19/7-instantiation/7.02-inst-context.spectec:181`. All its source clauses: L181 def $add_callableDef_overload_i(GLOBAL, IC, callableId, callableDef) = IC[ .GLOBAL.CALLABLE = callableDefEnv ] -- if ~$in_set<callableId>(callableId, $dom_map<callableId, callableDef>(IC.GLOBAL.CALLABLE)) -- if callableDefEnv = $add_map<callableId, callableDef>(IC.GLOBAL.CALLABLE, callableId, callableDef) | L186 def $add_callableDef_overload_i(BLOCK, IC, callableId, callableDef) = IC[ .BLOCK.CALLABLE = callableDefEnv ] -- if ~$in_set<callableId>(callableId, $dom_map<callableId, callableDef>(IC.BLOCK.CALLABLE)) -- if callableDefEnv = $add_map<callableId, callableDef>(IC.BLOCK.CALLABLE, callableId, callableDef)

Overlap and joinability: No admissible same-input, two-result nonjoinable peak was constructed. The unresolved dependency prevents closing the source uniqueness argument; stuck inputs or distinct intermediate reducts do not establish FALSE.

## $add_constructorDef_i

Verdict: **UNKNOWN**, for closed ground source-call confluence on the stated typed domain. Tool: YES. CRC tool result YES; separate termination indicator yes; the parent transcript audit reports locally-confluent text for CRC YES only; sort-decreasing success, sufficient completeness, operational termination, Church-Rosser conditions, and global CTRS confluence unverified here.

Local argument: The sole constructor-definition clause updates GLOBAL.CONSTRUCTOR with one add_map result. Unequal lengths are outside successful clauses, not a second answer. Local head/premise analysis does not complete a source result uniqueness proof because $add_map is only shown deterministic after conversion to a finite functional Map.Make value, while raw typed duplicate-key map pair sequences lack a checked normalization contract.

Dependencies: unique parsing of declared source constructors and finite ground inputs; equality and arithmetic tests have classical deterministic results; otherwise excludes every preceding feasible clause; $add_map is single-valued on source maps; induction on the finite parallel-list length; UNRESOLVED: $add_map is only shown deterministic after conversion to a finite functional Map.Make value, while raw typed duplicate-key map pair sequences lack a checked normalization contract.

Original member mappings and rule clauses:

- `$add_constructorDef_i` → `$add_constructorDef_i` (exact) at `sweeps/remeasure-69145b19/spec-69145b19/7-instantiation/7.02-inst-context.spectec:243`. All its source clauses: L243 def $add_constructorDef_i(IC, callableId, constructorDef) = IC[ .GLOBAL.CONSTRUCTOR = constructorDefEnv ] -- if constructorDefEnv = $add_map<callableId, constructorDef>( IC.GLOBAL.CONSTRUCTOR, callableId, constructorDef)

Overlap and joinability: No admissible same-input, two-result nonjoinable peak was constructed. The unresolved dependency prevents closing the source uniqueness argument; stuck inputs or distinct intermediate reducts do not establish FALSE.

## $add_constructorDefs_i

Verdict: **UNKNOWN**, for closed ground source-call confluence on the stated typed domain. Tool: YES. CRC tool result YES; separate termination indicator yes; the parent transcript audit reports locally-confluent text for CRC YES only; sort-decreasing success, sufficient completeness, operational termination, Church-Rosser conditions, and global CTRS confluence unverified here.

Local argument: Empty parallel lists return the input context; nonempty parallel lists split uniquely into heads and tails and compose add_constructorDef_i in fixed order. Unequal lengths are outside successful clauses, not a second answer. Local head/premise analysis does not complete a source result uniqueness proof because $add_map is only shown deterministic after conversion to a finite functional Map.Make value, while raw typed duplicate-key map pair sequences lack a checked normalization contract.

Dependencies: unique parsing of declared source constructors and finite ground inputs; equality and arithmetic tests have classical deterministic results; otherwise excludes every preceding feasible clause; $add_map is single-valued on source maps; induction on the finite parallel-list length; UNRESOLVED: $add_map is only shown deterministic after conversion to a finite functional Map.Make value, while raw typed duplicate-key map pair sequences lack a checked normalization contract.

Original member mappings and rule clauses:

- `$add_constructorDefs_i` → `$add_constructorDefs_i` (exact) at `sweeps/remeasure-69145b19/spec-69145b19/7-instantiation/7.02-inst-context.spectec:249`. All its source clauses: L249 def $add_constructorDefs_i(IC, eps, eps) = IC | L250 def $add_constructorDefs_i( IC, callableId_h :: callableId_t*, constructorDef_h :: constructorDef_t*) = IC'' -- if IC' = $add_constructorDef_i(IC, callableId_h, constructorDef_h) -- if IC'' = $add_constructorDefs_i(IC', callableId_t*, constructorDef_t*)

Overlap and joinability: No admissible same-input, two-result nonjoinable peak was constructed. The unresolved dependency prevents closing the source uniqueness argument; stuck inputs or distinct intermediate reducts do not establish FALSE.

## $add_parserState_i

Verdict: **UNKNOWN**, for closed ground source-call confluence on the stated typed domain. Tool: YES. CRC tool result YES; separate termination indicator yes; the parent transcript audit reports locally-confluent text for CRC YES only; sort-decreasing success, sufficient completeness, operational termination, Church-Rosser conditions, and global CTRS confluence unverified here.

Local argument: The single parser-state clause checks nonmembership and updates one block state map; it has no competing source clause. A false guard merely removes a derivation; it creates no alternative result. Local head/premise analysis does not complete a source result uniqueness proof because $add_map is only shown deterministic after conversion to a finite functional Map.Make value, while raw typed duplicate-key map pair sequences lack a checked normalization contract.

Dependencies: unique parsing of declared source constructors and finite ground inputs; equality and arithmetic tests have classical deterministic results; otherwise excludes every preceding feasible clause; $add_map is single-valued on source maps; $dom_map and $in_set are single-valued where tested; UNRESOLVED: $add_map is only shown deterministic after conversion to a finite functional Map.Make value, while raw typed duplicate-key map pair sequences lack a checked normalization contract.

Original member mappings and rule clauses:

- `$add_parserState_i` → `$add_parserState_i` (exact) at `sweeps/remeasure-69145b19/spec-69145b19/7-instantiation/7.02-inst-context.spectec:152`. All its source clauses: L152 def $add_parserState_i(IC, nameIR, parserStateIR) = IC[ .BLOCK.STATE = stateEnv ] -- if ~$in_set<nameIR>( nameIR, $dom_map<nameIR, parserStateIR>(IC.BLOCK.STATE)) -- if stateEnv = $add_map<nameIR, parserStateIR>(IC.BLOCK.STATE, nameIR, parserStateIR)

Overlap and joinability: No admissible same-input, two-result nonjoinable peak was constructed. The unresolved dependency prevents closing the source uniqueness argument; stuck inputs or distinct intermediate reducts do not establish FALSE.

## $add_typeDef_i

Verdict: **UNKNOWN**, for closed ground source-call confluence on the stated typed domain. Tool: YES. CRC tool result YES; separate termination indicator yes; the parent transcript audit reports locally-confluent text for CRC YES only; sort-decreasing success, sufficient completeness, operational termination, Church-Rosser conditions, and global CTRS confluence unverified here.

Local argument: The single GLOBAL type-definition clause updates one map; no cursor alternatives overlap. A false guard merely removes a derivation; it creates no alternative result. Local head/premise analysis does not complete a source result uniqueness proof because $add_map is only shown deterministic after conversion to a finite functional Map.Make value, while raw typed duplicate-key map pair sequences lack a checked normalization contract.

Dependencies: unique parsing of declared source constructors and finite ground inputs; equality and arithmetic tests have classical deterministic results; otherwise excludes every preceding feasible clause; $add_map is single-valued on source maps; $dom_map and $in_set are single-valued where tested; UNRESOLVED: $add_map is only shown deterministic after conversion to a finite functional Map.Make value, while raw typed duplicate-key map pair sequences lack a checked normalization contract.

Original member mappings and rule clauses:

- `$add_typeDef_i` → `$add_typeDef_i` (exact) at `sweeps/remeasure-69145b19/spec-69145b19/7-instantiation/7.02-inst-context.spectec:142`. All its source clauses: L142 def $add_typeDef_i(GLOBAL, IC, typeId, typeDefIR) = IC[ .GLOBAL.TYPE = typeDefEnv ] -- if typeDefEnv = $add_map<typeId, typeDefIR>(IC.GLOBAL.TYPE, typeId, typeDefIR)

Overlap and joinability: No admissible same-input, two-result nonjoinable peak was constructed. The unresolved dependency prevents closing the source uniqueness argument; stuck inputs or distinct intermediate reducts do not establish FALSE.

## $add_type_i

Verdict: **UNKNOWN**, for closed ground source-call confluence on the stated typed domain. Tool: YES. CRC tool result YES; separate termination indicator yes; the parent transcript audit reports locally-confluent text for CRC YES only; sort-decreasing success, sufficient completeness, operational termination, Church-Rosser conditions, and global CTRS confluence unverified here.

Local argument: BLOCK and LOCAL are disjoint cursor constructors, and each updates exactly its own type map. A false guard merely removes a derivation; it creates no alternative result. Local head/premise analysis does not complete a source result uniqueness proof because $add_map is only shown deterministic after conversion to a finite functional Map.Make value, while raw typed duplicate-key map pair sequences lack a checked normalization contract.

Dependencies: unique parsing of declared source constructors and finite ground inputs; equality and arithmetic tests have classical deterministic results; otherwise excludes every preceding feasible clause; $add_map is single-valued on source maps; $dom_map and $in_set are single-valued where tested; UNRESOLVED: $add_map is only shown deterministic after conversion to a finite functional Map.Make value, while raw typed duplicate-key map pair sequences lack a checked normalization contract.

Original member mappings and rule clauses:

- `$add_type_i` → `$add_type_i` (exact) at `sweeps/remeasure-69145b19/spec-69145b19/7-instantiation/7.02-inst-context.spectec:165`. All its source clauses: L165 def $add_type_i(BLOCK, IC, typeId, typeIR) = IC[ .BLOCK.TYPE = theta ] -- if theta = $add_map<typeId, typeIR>(IC.BLOCK.TYPE, typeId, typeIR) | L167 def $add_type_i(LOCAL, IC, typeId, typeIR) = IC[ .LOCAL.TYPE = theta ] -- if theta = $add_map<typeId, typeIR>(IC.LOCAL.TYPE, typeId, typeIR)

Overlap and joinability: No admissible same-input, two-result nonjoinable peak was constructed. The unresolved dependency prevents closing the source uniqueness argument; stuck inputs or distinct intermediate reducts do not establish FALSE.

## $add_types_i

Verdict: **UNKNOWN**, for closed ground source-call confluence on the stated typed domain. Tool: YES. CRC tool result YES; separate termination indicator yes; the parent transcript audit reports locally-confluent text for CRC YES only; sort-decreasing success, sufficient completeness, operational termination, Church-Rosser conditions, and global CTRS confluence unverified here.

Local argument: Empty parallel lists return the input context; nonempty lists split uniquely and recurse after the unique add_type_i update. Unequal lengths are outside successful clauses, not a second answer. Local head/premise analysis does not complete a source result uniqueness proof because $add_map is only shown deterministic after conversion to a finite functional Map.Make value, while raw typed duplicate-key map pair sequences lack a checked normalization contract.

Dependencies: unique parsing of declared source constructors and finite ground inputs; equality and arithmetic tests have classical deterministic results; otherwise excludes every preceding feasible clause; $add_map is single-valued on source maps; induction on the finite parallel-list length; UNRESOLVED: $add_map is only shown deterministic after conversion to a finite functional Map.Make value, while raw typed duplicate-key map pair sequences lack a checked normalization contract.

Original member mappings and rule clauses:

- `$add_types_i` → `$add_types_i` (exact) at `sweeps/remeasure-69145b19/spec-69145b19/7-instantiation/7.02-inst-context.spectec:170`. All its source clauses: L170 def $add_types_i(p, IC, eps, eps) = IC | L171 def $add_types_i(p, IC, typeId_h :: typeId_t*, typeIR_h :: typeIR_t*) = $add_types_i(p, IC', typeId_t*, typeIR_t*) -- if IC' = $add_type_i(p, IC, typeId_h, typeIR_h)

Overlap and joinability: No admissible same-input, two-result nonjoinable peak was constructed. The unresolved dependency prevents closing the source uniqueness argument; stuck inputs or distinct intermediate reducts do not establish FALSE.

## $add_var_i

Verdict: **UNKNOWN**, for closed ground source-call confluence on the stated typed domain. Tool: MAYBE. CRC tool result MAYBE; separate termination indicator yes; the parent transcript audit reports locally-confluent text for CRC YES only; sort-decreasing success, sufficient completeness, operational termination, Church-Rosser conditions, and global CTRS confluence unverified here.

Local argument: GLOBAL, BLOCK and LOCAL are disjoint cursor constructors. LOCAL first decomposes the innermost frame uniquely; each feasible branch checks absence and adds the value to exactly one map. A false guard merely removes a derivation; it creates no alternative result. Local head/premise analysis does not complete a source result uniqueness proof because $add_map is only shown deterministic after conversion to a finite functional Map.Make value, while raw typed duplicate-key map pair sequences lack a checked normalization contract.

Dependencies: unique parsing of declared source constructors and finite ground inputs; equality and arithmetic tests have classical deterministic results; otherwise excludes every preceding feasible clause; $add_map is single-valued on source maps; $dom_map and $in_set are single-valued where tested; UNRESOLVED: $add_map is only shown deterministic after conversion to a finite functional Map.Make value, while raw typed duplicate-key map pair sequences lack a checked normalization contract.

Original member mappings and rule clauses:

- `$add_var_i` → `$add_var_i` (exact) at `sweeps/remeasure-69145b19/spec-69145b19/7-instantiation/7.02-inst-context.spectec:121`. All its source clauses: L121 def $add_var_i(GLOBAL, IC, id, value) = IC[ .GLOBAL.FRAME = frame ] -- if ~$in_set<id>(id, $dom_map<id, value>(IC.GLOBAL.FRAME)) -- if frame = $add_map<id, value>(IC.GLOBAL.FRAME, id, value) | L124 def $add_var_i(BLOCK, IC, id, value) = IC[ .BLOCK.FRAME = frame ] -- if ~$in_set<id>(id, $dom_map<id, value>(IC.BLOCK.FRAME)) -- if frame = $add_map<id, value>(IC.BLOCK.FRAME, id, value) | L127 def $add_var_i(LOCAL, IC, id, value) = IC[ .LOCAL.FRAMES = frame_h' :: frame_t* ] -- if IC.LOCAL.FRAMES = frame_h :: frame_t* -- if ~$in_set<id>(id, $dom_map<id, value>(frame_h)) -- if frame_h' = $add_map<id, value>(frame_h, id, value)

Overlap and joinability: No admissible same-input, two-result nonjoinable peak was constructed. The unresolved dependency prevents closing the source uniqueness argument; stuck inputs or distinct intermediate reducts do not establish FALSE.

## $add_vars_i

Verdict: **UNKNOWN**, for closed ground source-call confluence on the stated typed domain. Tool: MAYBE. CRC tool result MAYBE; separate termination indicator yes; the parent transcript audit reports locally-confluent text for CRC YES only; sort-decreasing success, sufficient completeness, operational termination, Church-Rosser conditions, and global CTRS confluence unverified here.

Local argument: Empty parallel lists return the input context; nonempty lists split uniquely and recurse after the unique add_var_i update. Unequal lengths are outside successful clauses, not a second answer. Local head/premise analysis does not complete a source result uniqueness proof because $add_map is only shown deterministic after conversion to a finite functional Map.Make value, while raw typed duplicate-key map pair sequences lack a checked normalization contract.

Dependencies: unique parsing of declared source constructors and finite ground inputs; equality and arithmetic tests have classical deterministic results; otherwise excludes every preceding feasible clause; $add_map is single-valued on source maps; induction on the finite parallel-list length; UNRESOLVED: $add_map is only shown deterministic after conversion to a finite functional Map.Make value, while raw typed duplicate-key map pair sequences lack a checked normalization contract.

Original member mappings and rule clauses:

- `$add_vars_i` → `$add_vars_i` (exact) at `sweeps/remeasure-69145b19/spec-69145b19/7-instantiation/7.02-inst-context.spectec:132`. All its source clauses: L132 def $add_vars_i(p, IC, eps, eps) = IC | L133 def $add_vars_i(p, IC, id_h :: id_t*, value_h :: value_t*) = IC'' -- if IC' = $add_var_i(p, IC, id_h, value_h) -- if IC'' = $add_vars_i(p, IC', id_t*, value_t*)

Overlap and joinability: No admissible same-input, two-result nonjoinable peak was constructed. The unresolved dependency prevents closing the source uniqueness argument; stuck inputs or distinct intermediate reducts do not establish FALSE.

## $apply_cast

Verdict: **TRUE**, for closed ground source-call confluence on the stated typed domain. Tool: YES. CRC tool result YES; separate termination indicator yes; the parent transcript audit reports locally-confluent text for CRC YES only; sort-decreasing success, sufficient completeness, operational termination, Church-Rosser conditions, and global CTRS confluence unverified here.

Proof: The empty cast list returns the expression; a cons list constructs one cast with the uniquely extracted knownness field and recurses on its strict tail. The two list shapes cannot overlap, so every successful derivation has the same nested cast. Normalization/joinability: Every recursive call consumes a strict finite list tail; closed subcalls terminate by length induction.

Dependencies: unique parsing of declared source constructors and finite ground inputs; equality and arithmetic tests have classical deterministic results; otherwise excludes every preceding feasible clause; unique extraction of the input compile-time-knownness field; induction on the finite cast list.

Original member mappings and rule clauses:

- `$apply_cast` → `$apply_cast` (exact) at `sweeps/remeasure-69145b19/spec-69145b19/5-typing/5.05.2-typing-casting.spectec:659`. All its source clauses: L659 def $apply_cast(typedExpressionIR, eps) = typedExpressionIR | L660 def $apply_cast(typedExpressionIR, typeIR_h :: typeIR_t*) = $apply_cast(typedExpressionIR_cast, typeIR_t*) -- if _ '#' `( _ ctk `) = typedExpressionIR -- if typedExpressionIR_cast = (`(typeIR_h`) typedExpressionIR) '#' `( typeIR_h ctk `)

Overlap and joinability: The disjoint or complementary cases above give the same result for any two feasible source derivations; no nonjoinable source-result peak remains under the stated domain and resolved dependencies.

## $callableId_IR

Verdict: **TRUE**, for closed ground source-call confluence on the stated typed domain. Tool: YES. CRC tool result YES; separate termination indicator yes; the parent transcript audit reports locally-confluent text for CRC YES only; sort-decreasing success, sufficient completeness, operational termination, Church-Rosser conditions, and global CTRS confluence unverified here.

Proof: There is one clause: each parameter is mapped in order to its identifier, then paired with the fixed input name. A pointwise unique identifier projection makes the entire callable ID unique. Normalization/joinability: The selected source branch has no recursive call; its projections, finite comprehensions, and resolved primitive operations normalize directly. Dependency closure: $id_of_parameterIR has one nonrecursive source rule projecting the unique id field of each parameter; its pointwise application terminates on the finite parameter list.

Dependencies: unique parsing of declared source constructors and finite ground inputs; equality and arithmetic tests have classical deterministic results; otherwise excludes every preceding feasible clause; $id_of_parameterIR is single-valued for each parameter; $id_of_parameterIR has one nonrecursive source rule projecting the unique id field of each parameter; its pointwise application terminates on the finite parameter list..

Original member mappings and rule clauses:

- `$callableId_IR` → `$callableId_IR` (exact) at `sweeps/remeasure-69145b19/spec-69145b19/6-dynamic-runtime/6.0-domain.spectec:8`. All its source clauses: L8 def $callableId_IR(nameIR, parameterIR*) = nameIR `( id* `) -- if (id = $id_of_parameterIR(parameterIR))*

Dependency closure: $id_of_parameterIR has one nonrecursive source rule projecting the unique id field of each parameter; its pointwise application terminates on the finite parameter list. Sources: `sweeps/remeasure-69145b19/spec-69145b19/2-static-runtime/2.3.2-type-callable-aux.spectec:7`.

Overlap and joinability: The disjoint or complementary cases above give the same result for any two feasible source derivations; no nonjoinable source-result peak remains under the stated domain and resolved dependencies.

## $chain_casts_prime

Verdict: **TRUE**, for closed ground source-call confluence on the stated typed domain. Tool: YES. CRC tool result YES; separate termination indicator yes; the parent transcript audit reports locally-confluent text for CRC YES only; sort-decreasing success, sufficient completeness, operational termination, Church-Rosser conditions, and global CTRS confluence unverified here.

Proof: An empty cast chain preserves the current type and an inhabited chain returns its unique head and tail. Those shapes are disjoint and no premises can choose another result. Normalization/joinability: The selected source branch has no recursive call; its projections, finite comprehensions, and resolved primitive operations normalize directly.

Dependencies: unique parsing of declared source constructors and finite ground inputs; equality and arithmetic tests have classical deterministic results; otherwise excludes every preceding feasible clause.

Original member mappings and rule clauses:

- `$chain_casts_prime` → `$chain_casts'` (prime) at `sweeps/remeasure-69145b19/spec-69145b19/5-typing/5.05.2-typing-casting.spectec:14`. All its source clauses: L14 def $chain_casts'(typeIR_cur, eps) = (typeIR_cur, eps) | L15 def $chain_casts'(typeIR_cur, typeIR_h :: typeIR_t*) = (typeIR_h, typeIR_t*)

Overlap and joinability: The disjoint or complementary cases above give the same result for any two feasible source derivations; no nonjoinable source-result peak remains under the stated domain and resolved dependencies.

## $codom_map

Verdict: **TRUE**, for closed ground source-call confluence on the stated typed domain. Tool: YES. CRC tool result YES; separate termination indicator yes; the parent transcript audit reports locally-confluent text for CRC YES only; sort-decreasing success, sufficient completeness, operational termination, Church-Rosser conditions, and global CTRS confluence unverified here.

Proof: The sole generic map-pattern clause projects the ordered values from one concrete sequence of key:value pairs. Its type instantiation changes element sorts but not the projection; no alternate clause competes. If maps are identified extensionally as unordered sets, this record concerns the supplied concrete source representation. Normalization/joinability: The selected source branch has no recursive call; its projections, finite comprehensions, and resolved primitive operations normalize directly.

Dependencies: unique parsing of declared source constructors and finite ground inputs; equality and arithmetic tests have classical deterministic results; otherwise excludes every preceding feasible clause; the input map has a fixed concrete pair sequence.

Original member mappings and rule clauses:

- `$codom_map` → `$codom_map` (exact) at `sweeps/remeasure-69145b19/spec-69145b19/0-aux/0.0-stdlib.spectec:267`. All its source clauses: L267 def $codom_map<K, V>(`{ (K ':' V)* `}) = `{ V* `}

Overlap and joinability: The disjoint or complementary cases above give the same result for any two feasible source derivations; no nonjoinable source-result peak remains under the stated domain and resolved dependencies.

## $concat_text

Verdict: **TRUE**, for closed ground source-call confluence on the stated typed domain. Tool: YES. CRC tool result YES; separate termination indicator yes; the parent transcript audit reports locally-confluent text for CRC YES only; sort-decreasing success, sufficient completeness, operational termination, Church-Rosser conditions, and global CTRS confluence unverified here.

Proof: The empty text list yields the empty text; a cons list prepends its fixed head to the recursive result of its strict tail. Constructor disjointness and induction give one concatenation. Normalization/joinability: Every recursive call consumes a strict finite list tail; closed subcalls terminate by length induction.

Dependencies: unique parsing of declared source constructors and finite ground inputs; equality and arithmetic tests have classical deterministic results; otherwise excludes every preceding feasible clause; text concatenation is single-valued; induction on list length.

Original member mappings and rule clauses:

- `$concat_text` → `$concat_text` (exact) at `sweeps/remeasure-69145b19/spec-69145b19/0-aux/0.0-stdlib.spectec:59`. All its source clauses: L59 def $concat_text(eps) = "" | L60 def $concat_text(t_h :: t_t*) = t_h ++ $concat_text(t_t*)

Overlap and joinability: The disjoint or complementary cases above give the same result for any two feasible source derivations; no nonjoinable source-result peak remains under the stated domain and resolved dependencies.

## $contains

Verdict: **TRUE**, for closed ground source-call confluence on the stated typed domain. Tool: YES. CRC tool result YES; separate termination indicator no; the parent transcript audit reports locally-confluent text for CRC YES only; sort-decreasing success, sufficient completeness, operational termination, Church-Rosser conditions, and global CTRS confluence unverified here.

Proof: The wrapper makes exactly one call to contains' with index zero and the fixed input length. Invalid index/length combinations may lack a result but cannot produce two. Normalization/joinability: The fixed bound n_len is never increased and the recursive index grows by one; the nonnegative gap n_len-n decreases.

Dependencies: unique parsing of declared source constructors and finite ground inputs; equality and arithmetic tests have classical deterministic results; otherwise excludes every preceding feasible clause; text indexing is single-valued for valid indices; induction on n_len minus n for 0 <= n <= n_len.

Original member mappings and rule clauses:

- `$contains` → `$contains` (exact) at `sweeps/remeasure-69145b19/spec-69145b19/0-aux/0.0-stdlib.spectec:138`. All its source clauses: L138 def $contains(t, t_c) = $contains'(0, |t|, t, t_c)

Overlap and joinability: The disjoint or complementary cases above give the same result for any two feasible source derivations; no nonjoinable source-result peak remains under the stated domain and resolved dependencies.

## $contains_prime

Verdict: **TRUE**, for closed ground source-call confluence on the stated typed domain. Tool: YES. CRC tool result YES; separate termination indicator no; the parent transcript audit reports locally-confluent text for CRC YES only; sort-decreasing success, sufficient completeness, operational termination, Church-Rosser conditions, and global CTRS confluence unverified here.

Proof: At n = n_len the result is false. For n < n_len, character equality and inequality are complementary: a match returns true, otherwise recursion advances the index. The base and guarded steps cannot both fire. Invalid index/length combinations may lack a result but cannot produce two. Normalization/joinability: The fixed bound n_len is never increased and the recursive index grows by one; the nonnegative gap n_len-n decreases.

Dependencies: unique parsing of declared source constructors and finite ground inputs; equality and arithmetic tests have classical deterministic results; otherwise excludes every preceding feasible clause; text indexing is single-valued for valid indices; induction on n_len minus n for 0 <= n <= n_len.

Original member mappings and rule clauses:

- `$contains_prime` → `$contains'` (prime) at `sweeps/remeasure-69145b19/spec-69145b19/0-aux/0.0-stdlib.spectec:139`. All its source clauses: L139 def $contains'(n_len, n_len, t, t_c) = false | L140 def $contains'(n, n_len, t, t_c) = true -- if $(n < n_len) -- if t[n] = t_c | L143 def $contains'(n, n_len, t, t_c) = $contains'($(n + 1), n_len, t, t_c) -- if $(n < n_len) -- if t[n] =/= t_c

Overlap and joinability: The disjoint or complementary cases above give the same result for any two feasible source derivations; no nonjoinable source-result peak remains under the stated domain and resolved dependencies.

## $ctk_of_typedExpressionIR

Verdict: **TRUE**, for closed ground source-call confluence on the stated typed domain. Tool: YES. CRC tool result YES; separate termination indicator yes; the parent transcript audit reports locally-confluent text for CRC YES only; sort-decreasing success, sufficient completeness, operational termination, Church-Rosser conditions, and global CTRS confluence unverified here.

Proof: The one typed-expression pattern projects its unique knownness field. There is no feasible competing projection or nonjoinable peak. Normalization/joinability: The selected source branch has no recursive call; its projections, finite comprehensions, and resolved primitive operations normalize directly.

Dependencies: unique parsing of declared source constructors and finite ground inputs; equality and arithmetic tests have classical deterministic results; otherwise excludes every preceding feasible clause.

Original member mappings and rule clauses:

- `$ctk_of_typedExpressionIR` → `$ctk_of_typedExpressionIR` (exact) at `sweeps/remeasure-69145b19/spec-69145b19/4-p4-ir/4.0-ir-syntax.spectec:211`. All its source clauses: L211 def $ctk_of_typedExpressionIR(typedExpressionIR) = ctk -- if _ '#' `( _ ctk `) = typedExpressionIR

Overlap and joinability: The disjoint or complementary cases above give the same result for any two feasible source derivations; no nonjoinable source-result peak remains under the stated domain and resolved dependencies.

## $dom_map_callableId_callableDef

Verdict: **TRUE**, for closed ground source-call confluence on the stated typed domain. Tool: YES. CRC tool result YES; separate termination indicator yes; the parent transcript audit reports locally-confluent text for CRC YES only; sort-decreasing success, sufficient completeness, operational termination, Church-Rosser conditions, and global CTRS confluence unverified here.

Proof: The sole generic map-pattern clause projects the ordered keys from one concrete sequence of key:value pairs. Its type instantiation changes element sorts but not the projection; no alternate clause competes. If maps are identified extensionally as unordered sets, this record concerns the supplied concrete source representation. Normalization/joinability: The selected source branch has no recursive call; its projections, finite comprehensions, and resolved primitive operations normalize directly.

Dependencies: unique parsing of declared source constructors and finite ground inputs; equality and arithmetic tests have classical deterministic results; otherwise excludes every preceding feasible clause; the input map has a fixed concrete pair sequence.

Original member mappings and rule clauses:

- `$dom_map_callableId_callableDef` → `$dom_map` (specialized-prefix) at `sweeps/remeasure-69145b19/spec-69145b19/0-aux/0.0-stdlib.spectec:263`. All its source clauses: L263 def $dom_map<K, V>(`{ (K ':' V)* `}) = `{ K* `}

Overlap and joinability: The disjoint or complementary cases above give the same result for any two feasible source derivations; no nonjoinable source-result peak remains under the stated domain and resolved dependencies.

## $dom_map_callableId_callableTypeDefIR

Verdict: **TRUE**, for closed ground source-call confluence on the stated typed domain. Tool: YES. CRC tool result YES; separate termination indicator yes; the parent transcript audit reports locally-confluent text for CRC YES only; sort-decreasing success, sufficient completeness, operational termination, Church-Rosser conditions, and global CTRS confluence unverified here.

Proof: The sole generic map-pattern clause projects the ordered keys from one concrete sequence of key:value pairs. Its type instantiation changes element sorts but not the projection; no alternate clause competes. If maps are identified extensionally as unordered sets, this record concerns the supplied concrete source representation. Normalization/joinability: The selected source branch has no recursive call; its projections, finite comprehensions, and resolved primitive operations normalize directly.

Dependencies: unique parsing of declared source constructors and finite ground inputs; equality and arithmetic tests have classical deterministic results; otherwise excludes every preceding feasible clause; the input map has a fixed concrete pair sequence.

Original member mappings and rule clauses:

- `$dom_map_callableId_callableTypeDefIR` → `$dom_map` (specialized-prefix) at `sweeps/remeasure-69145b19/spec-69145b19/0-aux/0.0-stdlib.spectec:263`. All its source clauses: L263 def $dom_map<K, V>(`{ (K ':' V)* `}) = `{ K* `}

Overlap and joinability: The disjoint or complementary cases above give the same result for any two feasible source derivations; no nonjoinable source-result peak remains under the stated domain and resolved dependencies.

## $dom_map_callableId_constructorTypeDefIR

Verdict: **TRUE**, for closed ground source-call confluence on the stated typed domain. Tool: YES. CRC tool result YES; separate termination indicator yes; the parent transcript audit reports locally-confluent text for CRC YES only; sort-decreasing success, sufficient completeness, operational termination, Church-Rosser conditions, and global CTRS confluence unverified here.

Proof: The sole generic map-pattern clause projects the ordered keys from one concrete sequence of key:value pairs. Its type instantiation changes element sorts but not the projection; no alternate clause competes. If maps are identified extensionally as unordered sets, this record concerns the supplied concrete source representation. Normalization/joinability: The selected source branch has no recursive call; its projections, finite comprehensions, and resolved primitive operations normalize directly.

Dependencies: unique parsing of declared source constructors and finite ground inputs; equality and arithmetic tests have classical deterministic results; otherwise excludes every preceding feasible clause; the input map has a fixed concrete pair sequence.

Original member mappings and rule clauses:

- `$dom_map_callableId_constructorTypeDefIR` → `$dom_map` (specialized-prefix) at `sweeps/remeasure-69145b19/spec-69145b19/0-aux/0.0-stdlib.spectec:263`. All its source clauses: L263 def $dom_map<K, V>(`{ (K ':' V)* `}) = `{ K* `}

Overlap and joinability: The disjoint or complementary cases above give the same result for any two feasible source derivations; no nonjoinable source-result peak remains under the stated domain and resolved dependencies.

## $dom_map_id_value

Verdict: **TRUE**, for closed ground source-call confluence on the stated typed domain. Tool: YES. CRC tool result YES; separate termination indicator yes; the parent transcript audit reports locally-confluent text for CRC YES only; sort-decreasing success, sufficient completeness, operational termination, Church-Rosser conditions, and global CTRS confluence unverified here.

Proof: The sole generic map-pattern clause projects the ordered keys from one concrete sequence of key:value pairs. Its type instantiation changes element sorts but not the projection; no alternate clause competes. If maps are identified extensionally as unordered sets, this record concerns the supplied concrete source representation. Normalization/joinability: The selected source branch has no recursive call; its projections, finite comprehensions, and resolved primitive operations normalize directly.

Dependencies: unique parsing of declared source constructors and finite ground inputs; equality and arithmetic tests have classical deterministic results; otherwise excludes every preceding feasible clause; the input map has a fixed concrete pair sequence.

Original member mappings and rule clauses:

- `$dom_map_id_value` → `$dom_map` (specialized-prefix) at `sweeps/remeasure-69145b19/spec-69145b19/0-aux/0.0-stdlib.spectec:263`. All its source clauses: L263 def $dom_map<K, V>(`{ (K ':' V)* `}) = `{ K* `}

Overlap and joinability: The disjoint or complementary cases above give the same result for any two feasible source derivations; no nonjoinable source-result peak remains under the stated domain and resolved dependencies.

## $dom_map_id_varTypeIR

Verdict: **TRUE**, for closed ground source-call confluence on the stated typed domain. Tool: YES. CRC tool result YES; separate termination indicator yes; the parent transcript audit reports locally-confluent text for CRC YES only; sort-decreasing success, sufficient completeness, operational termination, Church-Rosser conditions, and global CTRS confluence unverified here.

Proof: The sole generic map-pattern clause projects the ordered keys from one concrete sequence of key:value pairs. Its type instantiation changes element sorts but not the projection; no alternate clause competes. If maps are identified extensionally as unordered sets, this record concerns the supplied concrete source representation. Normalization/joinability: The selected source branch has no recursive call; its projections, finite comprehensions, and resolved primitive operations normalize directly.

Dependencies: unique parsing of declared source constructors and finite ground inputs; equality and arithmetic tests have classical deterministic results; otherwise excludes every preceding feasible clause; the input map has a fixed concrete pair sequence.

Original member mappings and rule clauses:

- `$dom_map_id_varTypeIR` → `$dom_map` (specialized-prefix) at `sweeps/remeasure-69145b19/spec-69145b19/0-aux/0.0-stdlib.spectec:263`. All its source clauses: L263 def $dom_map<K, V>(`{ (K ':' V)* `}) = `{ K* `}

Overlap and joinability: The disjoint or complementary cases above give the same result for any two feasible source derivations; no nonjoinable source-result peak remains under the stated domain and resolved dependencies.

## $dom_map_nameIR_parserStateIR

Verdict: **TRUE**, for closed ground source-call confluence on the stated typed domain. Tool: YES. CRC tool result YES; separate termination indicator yes; the parent transcript audit reports locally-confluent text for CRC YES only; sort-decreasing success, sufficient completeness, operational termination, Church-Rosser conditions, and global CTRS confluence unverified here.

Proof: The sole generic map-pattern clause projects the ordered keys from one concrete sequence of key:value pairs. Its type instantiation changes element sorts but not the projection; no alternate clause competes. If maps are identified extensionally as unordered sets, this record concerns the supplied concrete source representation. Normalization/joinability: The selected source branch has no recursive call; its projections, finite comprehensions, and resolved primitive operations normalize directly.

Dependencies: unique parsing of declared source constructors and finite ground inputs; equality and arithmetic tests have classical deterministic results; otherwise excludes every preceding feasible clause; the input map has a fixed concrete pair sequence.

Original member mappings and rule clauses:

- `$dom_map_nameIR_parserStateIR` → `$dom_map` (specialized-prefix) at `sweeps/remeasure-69145b19/spec-69145b19/0-aux/0.0-stdlib.spectec:263`. All its source clauses: L263 def $dom_map<K, V>(`{ (K ':' V)* `}) = `{ K* `}

Overlap and joinability: The disjoint or complementary cases above give the same result for any two feasible source derivations; no nonjoinable source-result peak remains under the stated domain and resolved dependencies.

## $dom_map_typeId_infer

Verdict: **TRUE**, for closed ground source-call confluence on the stated typed domain. Tool: YES. CRC tool result YES; separate termination indicator yes; the parent transcript audit reports locally-confluent text for CRC YES only; sort-decreasing success, sufficient completeness, operational termination, Church-Rosser conditions, and global CTRS confluence unverified here.

Proof: The sole generic map-pattern clause projects the ordered keys from one concrete sequence of key:value pairs. Its type instantiation changes element sorts but not the projection; no alternate clause competes. If maps are identified extensionally as unordered sets, this record concerns the supplied concrete source representation. Normalization/joinability: The selected source branch has no recursive call; its projections, finite comprehensions, and resolved primitive operations normalize directly.

Dependencies: unique parsing of declared source constructors and finite ground inputs; equality and arithmetic tests have classical deterministic results; otherwise excludes every preceding feasible clause; the input map has a fixed concrete pair sequence.

Original member mappings and rule clauses:

- `$dom_map_typeId_infer` → `$dom_map` (specialized-prefix) at `sweeps/remeasure-69145b19/spec-69145b19/0-aux/0.0-stdlib.spectec:263`. All its source clauses: L263 def $dom_map<K, V>(`{ (K ':' V)* `}) = `{ K* `}

Overlap and joinability: The disjoint or complementary cases above give the same result for any two feasible source derivations; no nonjoinable source-result peak remains under the stated domain and resolved dependencies.

## $dom_map_typeId_typeDefIR

Verdict: **TRUE**, for closed ground source-call confluence on the stated typed domain. Tool: YES. CRC tool result YES; separate termination indicator yes; the parent transcript audit reports locally-confluent text for CRC YES only; sort-decreasing success, sufficient completeness, operational termination, Church-Rosser conditions, and global CTRS confluence unverified here.

Proof: The sole generic map-pattern clause projects the ordered keys from one concrete sequence of key:value pairs. Its type instantiation changes element sorts but not the projection; no alternate clause competes. If maps are identified extensionally as unordered sets, this record concerns the supplied concrete source representation. Normalization/joinability: The selected source branch has no recursive call; its projections, finite comprehensions, and resolved primitive operations normalize directly.

Dependencies: unique parsing of declared source constructors and finite ground inputs; equality and arithmetic tests have classical deterministic results; otherwise excludes every preceding feasible clause; the input map has a fixed concrete pair sequence.

Original member mappings and rule clauses:

- `$dom_map_typeId_typeDefIR` → `$dom_map` (specialized-prefix) at `sweeps/remeasure-69145b19/spec-69145b19/0-aux/0.0-stdlib.spectec:263`. All its source clauses: L263 def $dom_map<K, V>(`{ (K ':' V)* `}) = `{ K* `}

Overlap and joinability: The disjoint or complementary cases above give the same result for any two feasible source derivations; no nonjoinable source-result peak remains under the stated domain and resolved dependencies.

## $empty_callableDefEnv

Verdict: **TRUE**, for closed ground source-call confluence on the stated typed domain. Tool: YES. CRC tool result YES; separate termination indicator yes; the parent transcript audit reports locally-confluent text for CRC YES only; sort-decreasing success, sufficient completeness, operational termination, Church-Rosser conditions, and global CTRS confluence unverified here.

Proof: The sole $empty_callableDefEnv rule delegates to empty_map at this definition's fixed key and value sorts, so it selects the same empty pair set on every evaluation. No second rule head applies to the same input. Normalization/joinability: The helper chain consists only of fixed empty constructors and record construction, with no recursion.

Dependencies: unique parsing of declared source constructors and finite ground inputs; equality and arithmetic tests have classical deterministic results; otherwise excludes every preceding feasible clause; $empty_map is the fixed empty pair set where used.

Original member mappings and rule clauses:

- `$empty_callableDefEnv` → `$empty_callableDefEnv` (exact) at `sweeps/remeasure-69145b19/spec-69145b19/7-instantiation/7.01.1-dynamic-env.spectec:21`. All its source clauses: L21 def $empty_callableDefEnv() = $empty_map<callableId, callableDef>

Overlap and joinability: The disjoint or complementary cases above give the same result for any two feasible source derivations; no nonjoinable source-result peak remains under the stated domain and resolved dependencies.

## $empty_constraint

Verdict: **TRUE**, for closed ground source-call confluence on the stated typed domain. Tool: YES. CRC tool result YES; separate termination indicator yes; the parent transcript audit reports locally-confluent text for CRC YES only; sort-decreasing success, sufficient completeness, operational termination, Church-Rosser conditions, and global CTRS confluence unverified here.

Proof: The sole empty_constraint rule pairs every input type ID with UNKNOWN in input order. No second rule head applies to the same input. Normalization/joinability: The selected source branch has no recursive call; its projections, finite comprehensions, and resolved primitive operations normalize directly.

Dependencies: unique parsing of declared source constructors and finite ground inputs; equality and arithmetic tests have classical deterministic results; otherwise excludes every preceding feasible clause.

Original member mappings and rule clauses:

- `$empty_constraint` → `$empty_constraint` (exact) at `sweeps/remeasure-69145b19/spec-69145b19/5-typing/5.15.2-typing-call-inference.spectec:21`. All its source clauses: L21 def $empty_constraint(typeId*) = `{ (typeId ':' UNKNOWN)* `}

Overlap and joinability: The disjoint or complementary cases above give the same result for any two feasible source derivations; no nonjoinable source-result peak remains under the stated domain and resolved dependencies.

## $empty_constructorDefEnv

Verdict: **TRUE**, for closed ground source-call confluence on the stated typed domain. Tool: YES. CRC tool result YES; separate termination indicator yes; the parent transcript audit reports locally-confluent text for CRC YES only; sort-decreasing success, sufficient completeness, operational termination, Church-Rosser conditions, and global CTRS confluence unverified here.

Proof: The sole $empty_constructorDefEnv rule delegates to empty_map at this definition's fixed key and value sorts, so it selects the same empty pair set on every evaluation. No second rule head applies to the same input. Normalization/joinability: The helper chain consists only of fixed empty constructors and record construction, with no recursion.

Dependencies: unique parsing of declared source constructors and finite ground inputs; equality and arithmetic tests have classical deterministic results; otherwise excludes every preceding feasible clause; $empty_map is the fixed empty pair set where used.

Original member mappings and rule clauses:

- `$empty_constructorDefEnv` → `$empty_constructorDefEnv` (exact) at `sweeps/remeasure-69145b19/spec-69145b19/7-instantiation/7.01.1-dynamic-env.spectec:27`. All its source clauses: L27 def $empty_constructorDefEnv() = $empty_map<callableId, constructorDef>

Overlap and joinability: The disjoint or complementary cases above give the same result for any two feasible source derivations; no nonjoinable source-result peak remains under the stated domain and resolved dependencies.

## $empty_frame

Verdict: **TRUE**, for closed ground source-call confluence on the stated typed domain. Tool: YES. CRC tool result YES; separate termination indicator yes; the parent transcript audit reports locally-confluent text for CRC YES only; sort-decreasing success, sufficient completeness, operational termination, Church-Rosser conditions, and global CTRS confluence unverified here.

Proof: The sole $empty_frame rule delegates to empty_map at this definition's fixed key and value sorts, so it selects the same empty pair set on every evaluation. No second rule head applies to the same input. Normalization/joinability: The helper chain consists only of fixed empty constructors and record construction, with no recursion.

Dependencies: unique parsing of declared source constructors and finite ground inputs; equality and arithmetic tests have classical deterministic results; otherwise excludes every preceding feasible clause; $empty_map is the fixed empty pair set where used.

Original member mappings and rule clauses:

- `$empty_frame` → `$empty_frame` (exact) at `sweeps/remeasure-69145b19/spec-69145b19/7-instantiation/7.01.1-dynamic-env.spectec:9`. All its source clauses: L9 def $empty_frame = $empty_map<id, value>

Overlap and joinability: The disjoint or complementary cases above give the same result for any two feasible source derivations; no nonjoinable source-result peak remains under the stated domain and resolved dependencies.

## $empty_instContext

Verdict: **TRUE**, for closed ground source-call confluence on the stated typed domain. Tool: YES. CRC tool result YES; separate termination indicator yes; the parent transcript audit reports locally-confluent text for CRC YES only; sort-decreasing success, sufficient completeness, operational termination, Church-Rosser conditions, and global CTRS confluence unverified here.

Proof: The sole empty_instContext rule builds the fixed empty GLOBAL, BLOCK and LOCAL records, then combines them with an empty PATH; each field is bound by one premise in sequence. No second rule head applies to the same input. Normalization/joinability: The helper chain consists only of fixed empty constructors and record construction, with no recursion. Dependency closure: $empty_typeDefEnv has one nonrecursive source rule delegating to $empty_map<typeId,typeDefIR>, whose literal empty result is proved in this batch.

Dependencies: unique parsing of declared source constructors and finite ground inputs; equality and arithmetic tests have classical deterministic results; otherwise excludes every preceding feasible clause; $empty_map is the fixed empty pair set where used; $empty_typeDefEnv has one nonrecursive source rule delegating to $empty_map<typeId,typeDefIR>, whose literal empty result is proved in this batch..

Original member mappings and rule clauses:

- `$empty_instContext` → `$empty_instContext` (exact) at `sweeps/remeasure-69145b19/spec-69145b19/7-instantiation/7.02-inst-context.spectec:46`. All its source clauses: L46 def $empty_instContext = IC -- if globalInstLayer = { CONSTRUCTOR $empty_constructorDefEnv, TYPE $empty_typeDefEnv, CALLABLE $empty_callableDefEnv, FRAME $empty_frame } -- if blockInstLayer = { TYPE $empty_theta, CALLABLE $empty_callableDefEnv, STATE $empty_stateEnv, FRAME $empty_frame } -- if localInstLayer = { TYPE $empty_theta, FRAMES ([ $empty_frame ]) } -- if IC = { PATH ([]), GLOBAL globalInstLayer, BLOCK blockInstLayer, LOCAL localInstLayer }

Dependency closure: $empty_typeDefEnv has one nonrecursive source rule delegating to $empty_map<typeId,typeDefIR>, whose literal empty result is proved in this batch. Sources: `sweeps/remeasure-69145b19/spec-69145b19/5-typing/5.01-static-env.spectec:20`.

Overlap and joinability: The disjoint or complementary cases above give the same result for any two feasible source derivations; no nonjoinable source-result peak remains under the stated domain and resolved dependencies.

## $empty_map_callableId_callableDef

Verdict: **TRUE**, for closed ground source-call confluence on the stated typed domain. Tool: YES. CRC tool result YES; separate termination indicator yes; the parent transcript audit reports locally-confluent text for CRC YES only; sort-decreasing success, sufficient completeness, operational termination, Church-Rosser conditions, and global CTRS confluence unverified here.

Proof: The sole $empty_map_callableId_callableDef rule delegates to empty_map at this definition's fixed key and value sorts, so it selects the same empty pair set on every evaluation. No second rule head applies to the same input. Normalization/joinability: The helper chain consists only of fixed empty constructors and record construction, with no recursion.

Dependencies: unique parsing of declared source constructors and finite ground inputs; equality and arithmetic tests have classical deterministic results; otherwise excludes every preceding feasible clause; $empty_map is the fixed empty pair set where used.

Original member mappings and rule clauses:

- `$empty_map_callableId_callableDef` → `$empty_map` (specialized-prefix) at `sweeps/remeasure-69145b19/spec-69145b19/0-aux/0.0-stdlib.spectec:259`. All its source clauses: L259 def $empty_map<K, V> = `{ eps `}

Overlap and joinability: The disjoint or complementary cases above give the same result for any two feasible source derivations; no nonjoinable source-result peak remains under the stated domain and resolved dependencies.

## $empty_map_callableId_callableTypeDefIR

Verdict: **TRUE**, for closed ground source-call confluence on the stated typed domain. Tool: YES. CRC tool result YES; separate termination indicator yes; the parent transcript audit reports locally-confluent text for CRC YES only; sort-decreasing success, sufficient completeness, operational termination, Church-Rosser conditions, and global CTRS confluence unverified here.

Proof: The sole $empty_map_callableId_callableTypeDefIR rule delegates to empty_map at this definition's fixed key and value sorts, so it selects the same empty pair set on every evaluation. No second rule head applies to the same input. Normalization/joinability: The helper chain consists only of fixed empty constructors and record construction, with no recursion.

Dependencies: unique parsing of declared source constructors and finite ground inputs; equality and arithmetic tests have classical deterministic results; otherwise excludes every preceding feasible clause; $empty_map is the fixed empty pair set where used.

Original member mappings and rule clauses:

- `$empty_map_callableId_callableTypeDefIR` → `$empty_map` (specialized-prefix) at `sweeps/remeasure-69145b19/spec-69145b19/0-aux/0.0-stdlib.spectec:259`. All its source clauses: L259 def $empty_map<K, V> = `{ eps `}

Overlap and joinability: The disjoint or complementary cases above give the same result for any two feasible source derivations; no nonjoinable source-result peak remains under the stated domain and resolved dependencies.

## $empty_map_callableId_constructorDef

Verdict: **TRUE**, for closed ground source-call confluence on the stated typed domain. Tool: YES. CRC tool result YES; separate termination indicator yes; the parent transcript audit reports locally-confluent text for CRC YES only; sort-decreasing success, sufficient completeness, operational termination, Church-Rosser conditions, and global CTRS confluence unverified here.

Proof: The sole $empty_map_callableId_constructorDef rule delegates to empty_map at this definition's fixed key and value sorts, so it selects the same empty pair set on every evaluation. No second rule head applies to the same input. Normalization/joinability: The helper chain consists only of fixed empty constructors and record construction, with no recursion.

Dependencies: unique parsing of declared source constructors and finite ground inputs; equality and arithmetic tests have classical deterministic results; otherwise excludes every preceding feasible clause; $empty_map is the fixed empty pair set where used.

Original member mappings and rule clauses:

- `$empty_map_callableId_constructorDef` → `$empty_map` (specialized-prefix) at `sweeps/remeasure-69145b19/spec-69145b19/0-aux/0.0-stdlib.spectec:259`. All its source clauses: L259 def $empty_map<K, V> = `{ eps `}

Overlap and joinability: The disjoint or complementary cases above give the same result for any two feasible source derivations; no nonjoinable source-result peak remains under the stated domain and resolved dependencies.

## $empty_map_constructorId_constructorTypeDefIR

Verdict: **TRUE**, for closed ground source-call confluence on the stated typed domain. Tool: YES. CRC tool result YES; separate termination indicator yes; the parent transcript audit reports locally-confluent text for CRC YES only; sort-decreasing success, sufficient completeness, operational termination, Church-Rosser conditions, and global CTRS confluence unverified here.

Proof: The sole $empty_map_constructorId_constructorTypeDefIR rule delegates to empty_map at this definition's fixed key and value sorts, so it selects the same empty pair set on every evaluation. No second rule head applies to the same input. Normalization/joinability: The helper chain consists only of fixed empty constructors and record construction, with no recursion.

Dependencies: unique parsing of declared source constructors and finite ground inputs; equality and arithmetic tests have classical deterministic results; otherwise excludes every preceding feasible clause; $empty_map is the fixed empty pair set where used.

Original member mappings and rule clauses:

- `$empty_map_constructorId_constructorTypeDefIR` → `$empty_map` (specialized-prefix) at `sweeps/remeasure-69145b19/spec-69145b19/0-aux/0.0-stdlib.spectec:259`. All its source clauses: L259 def $empty_map<K, V> = `{ eps `}

Overlap and joinability: The disjoint or complementary cases above give the same result for any two feasible source derivations; no nonjoinable source-result peak remains under the stated domain and resolved dependencies.

## $empty_map_id_parserStateIR

Verdict: **TRUE**, for closed ground source-call confluence on the stated typed domain. Tool: YES. CRC tool result YES; separate termination indicator yes; the parent transcript audit reports locally-confluent text for CRC YES only; sort-decreasing success, sufficient completeness, operational termination, Church-Rosser conditions, and global CTRS confluence unverified here.

Proof: The sole $empty_map_id_parserStateIR rule delegates to empty_map at this definition's fixed key and value sorts, so it selects the same empty pair set on every evaluation. No second rule head applies to the same input. Normalization/joinability: The helper chain consists only of fixed empty constructors and record construction, with no recursion.

Dependencies: unique parsing of declared source constructors and finite ground inputs; equality and arithmetic tests have classical deterministic results; otherwise excludes every preceding feasible clause; $empty_map is the fixed empty pair set where used.

Original member mappings and rule clauses:

- `$empty_map_id_parserStateIR` → `$empty_map` (specialized-prefix) at `sweeps/remeasure-69145b19/spec-69145b19/0-aux/0.0-stdlib.spectec:259`. All its source clauses: L259 def $empty_map<K, V> = `{ eps `}

Overlap and joinability: The disjoint or complementary cases above give the same result for any two feasible source derivations; no nonjoinable source-result peak remains under the stated domain and resolved dependencies.

## $empty_map_id_value

Verdict: **TRUE**, for closed ground source-call confluence on the stated typed domain. Tool: YES. CRC tool result YES; separate termination indicator yes; the parent transcript audit reports locally-confluent text for CRC YES only; sort-decreasing success, sufficient completeness, operational termination, Church-Rosser conditions, and global CTRS confluence unverified here.

Proof: The sole $empty_map_id_value rule delegates to empty_map at this definition's fixed key and value sorts, so it selects the same empty pair set on every evaluation. No second rule head applies to the same input. Normalization/joinability: The helper chain consists only of fixed empty constructors and record construction, with no recursion.

Dependencies: unique parsing of declared source constructors and finite ground inputs; equality and arithmetic tests have classical deterministic results; otherwise excludes every preceding feasible clause; $empty_map is the fixed empty pair set where used.

Original member mappings and rule clauses:

- `$empty_map_id_value` → `$empty_map` (specialized-prefix) at `sweeps/remeasure-69145b19/spec-69145b19/0-aux/0.0-stdlib.spectec:259`. All its source clauses: L259 def $empty_map<K, V> = `{ eps `}

Overlap and joinability: The disjoint or complementary cases above give the same result for any two feasible source derivations; no nonjoinable source-result peak remains under the stated domain and resolved dependencies.

## $empty_map_id_varTypeIR

Verdict: **TRUE**, for closed ground source-call confluence on the stated typed domain. Tool: YES. CRC tool result YES; separate termination indicator yes; the parent transcript audit reports locally-confluent text for CRC YES only; sort-decreasing success, sufficient completeness, operational termination, Church-Rosser conditions, and global CTRS confluence unverified here.

Proof: The sole $empty_map_id_varTypeIR rule delegates to empty_map at this definition's fixed key and value sorts, so it selects the same empty pair set on every evaluation. No second rule head applies to the same input. Normalization/joinability: The helper chain consists only of fixed empty constructors and record construction, with no recursion.

Dependencies: unique parsing of declared source constructors and finite ground inputs; equality and arithmetic tests have classical deterministic results; otherwise excludes every preceding feasible clause; $empty_map is the fixed empty pair set where used.

Original member mappings and rule clauses:

- `$empty_map_id_varTypeIR` → `$empty_map` (specialized-prefix) at `sweeps/remeasure-69145b19/spec-69145b19/0-aux/0.0-stdlib.spectec:259`. All its source clauses: L259 def $empty_map<K, V> = `{ eps `}

Overlap and joinability: The disjoint or complementary cases above give the same result for any two feasible source derivations; no nonjoinable source-result peak remains under the stated domain and resolved dependencies.

## $empty_map_objectId_object

Verdict: **TRUE**, for closed ground source-call confluence on the stated typed domain. Tool: YES. CRC tool result YES; separate termination indicator yes; the parent transcript audit reports locally-confluent text for CRC YES only; sort-decreasing success, sufficient completeness, operational termination, Church-Rosser conditions, and global CTRS confluence unverified here.

Proof: The sole $empty_map_objectId_object rule delegates to empty_map at this definition's fixed key and value sorts, so it selects the same empty pair set on every evaluation. No second rule head applies to the same input. Normalization/joinability: The helper chain consists only of fixed empty constructors and record construction, with no recursion.

Dependencies: unique parsing of declared source constructors and finite ground inputs; equality and arithmetic tests have classical deterministic results; otherwise excludes every preceding feasible clause; $empty_map is the fixed empty pair set where used.

Original member mappings and rule clauses:

- `$empty_map_objectId_object` → `$empty_map` (specialized-prefix) at `sweeps/remeasure-69145b19/spec-69145b19/0-aux/0.0-stdlib.spectec:259`. All its source clauses: L259 def $empty_map<K, V> = `{ eps `}

Overlap and joinability: The disjoint or complementary cases above give the same result for any two feasible source derivations; no nonjoinable source-result peak remains under the stated domain and resolved dependencies.

## $empty_map_typeId_typeDefIR

Verdict: **TRUE**, for closed ground source-call confluence on the stated typed domain. Tool: YES. CRC tool result YES; separate termination indicator yes; the parent transcript audit reports locally-confluent text for CRC YES only; sort-decreasing success, sufficient completeness, operational termination, Church-Rosser conditions, and global CTRS confluence unverified here.

Proof: The sole $empty_map_typeId_typeDefIR rule delegates to empty_map at this definition's fixed key and value sorts, so it selects the same empty pair set on every evaluation. No second rule head applies to the same input. Normalization/joinability: The helper chain consists only of fixed empty constructors and record construction, with no recursion.

Dependencies: unique parsing of declared source constructors and finite ground inputs; equality and arithmetic tests have classical deterministic results; otherwise excludes every preceding feasible clause; $empty_map is the fixed empty pair set where used.

Original member mappings and rule clauses:

- `$empty_map_typeId_typeDefIR` → `$empty_map` (specialized-prefix) at `sweeps/remeasure-69145b19/spec-69145b19/0-aux/0.0-stdlib.spectec:259`. All its source clauses: L259 def $empty_map<K, V> = `{ eps `}

Overlap and joinability: The disjoint or complementary cases above give the same result for any two feasible source derivations; no nonjoinable source-result peak remains under the stated domain and resolved dependencies.

## $empty_map_typeId_typeIR

Verdict: **TRUE**, for closed ground source-call confluence on the stated typed domain. Tool: YES. CRC tool result YES; separate termination indicator yes; the parent transcript audit reports locally-confluent text for CRC YES only; sort-decreasing success, sufficient completeness, operational termination, Church-Rosser conditions, and global CTRS confluence unverified here.

Proof: The sole $empty_map_typeId_typeIR rule delegates to empty_map at this definition's fixed key and value sorts, so it selects the same empty pair set on every evaluation. No second rule head applies to the same input. Normalization/joinability: The helper chain consists only of fixed empty constructors and record construction, with no recursion.

Dependencies: unique parsing of declared source constructors and finite ground inputs; equality and arithmetic tests have classical deterministic results; otherwise excludes every preceding feasible clause; $empty_map is the fixed empty pair set where used.

Original member mappings and rule clauses:

- `$empty_map_typeId_typeIR` → `$empty_map` (specialized-prefix) at `sweeps/remeasure-69145b19/spec-69145b19/0-aux/0.0-stdlib.spectec:259`. All its source clauses: L259 def $empty_map<K, V> = `{ eps `}

Overlap and joinability: The disjoint or complementary cases above give the same result for any two feasible source derivations; no nonjoinable source-result peak remains under the stated domain and resolved dependencies.

## $empty_set

Verdict: **TRUE**, for closed ground source-call confluence on the stated typed domain. Tool: YES. CRC tool result YES; separate termination indicator yes; the parent transcript audit reports locally-confluent text for CRC YES only; sort-decreasing success, sufficient completeness, operational termination, Church-Rosser conditions, and global CTRS confluence unverified here.

Proof: The sole empty_set rule returns the literal empty element sequence inside set braces. No second rule head applies to the same input. Normalization/joinability: The selected source branch has no recursive call; its projections, finite comprehensions, and resolved primitive operations normalize directly.

Dependencies: unique parsing of declared source constructors and finite ground inputs; equality and arithmetic tests have classical deterministic results; otherwise excludes every preceding feasible clause.

Original member mappings and rule clauses:

- `$empty_set` → `$empty_set` (exact) at `sweeps/remeasure-69145b19/spec-69145b19/0-aux/0.0-stdlib.spectec:223`. All its source clauses: L223 def $empty_set<K> = `{ eps `}

Overlap and joinability: The disjoint or complementary cases above give the same result for any two feasible source derivations; no nonjoinable source-result peak remains under the stated domain and resolved dependencies.

## $empty_stateEnv

Verdict: **TRUE**, for closed ground source-call confluence on the stated typed domain. Tool: YES. CRC tool result YES; separate termination indicator yes; the parent transcript audit reports locally-confluent text for CRC YES only; sort-decreasing success, sufficient completeness, operational termination, Church-Rosser conditions, and global CTRS confluence unverified here.

Proof: The sole $empty_stateEnv rule delegates to empty_map at this definition's fixed key and value sorts, so it selects the same empty pair set on every evaluation. No second rule head applies to the same input. Normalization/joinability: The helper chain consists only of fixed empty constructors and record construction, with no recursion.

Dependencies: unique parsing of declared source constructors and finite ground inputs; equality and arithmetic tests have classical deterministic results; otherwise excludes every preceding feasible clause; $empty_map is the fixed empty pair set where used.

Original member mappings and rule clauses:

- `$empty_stateEnv` → `$empty_stateEnv` (exact) at `sweeps/remeasure-69145b19/spec-69145b19/7-instantiation/7.01.1-dynamic-env.spectec:15`. All its source clauses: L15 def $empty_stateEnv() = $empty_map<id, parserStateIR>

Overlap and joinability: The disjoint or complementary cases above give the same result for any two feasible source derivations; no nonjoinable source-result peak remains under the stated domain and resolved dependencies.

## $empty_strictness

Verdict: **TRUE**, for closed ground source-call confluence on the stated typed domain. Tool: YES. CRC tool result YES; separate termination indicator yes; the parent transcript audit reports locally-confluent text for CRC YES only; sort-decreasing success, sufficient completeness, operational termination, Church-Rosser conditions, and global CTRS confluence unverified here.

Proof: The sole empty_strictness rule pairs every input type ID with STRICT in input order. No second rule head applies to the same input. Normalization/joinability: The selected source branch has no recursive call; its projections, finite comprehensions, and resolved primitive operations normalize directly.

Dependencies: unique parsing of declared source constructors and finite ground inputs; equality and arithmetic tests have classical deterministic results; otherwise excludes every preceding feasible clause.

Original member mappings and rule clauses:

- `$empty_strictness` → `$empty_strictness` (exact) at `sweeps/remeasure-69145b19/spec-69145b19/5-typing/5.15.2-typing-call-inference.spectec:12`. All its source clauses: L12 def $empty_strictness(typeId*) = `{ (typeId ':' STRICT)* `}

Overlap and joinability: The disjoint or complementary cases above give the same result for any two feasible source derivations; no nonjoinable source-result peak remains under the stated domain and resolved dependencies.

## $empty_theta

Verdict: **TRUE**, for closed ground source-call confluence on the stated typed domain. Tool: YES. CRC tool result YES; separate termination indicator yes; the parent transcript audit reports locally-confluent text for CRC YES only; sort-decreasing success, sufficient completeness, operational termination, Church-Rosser conditions, and global CTRS confluence unverified here.

Proof: The sole $empty_theta rule delegates to empty_map at this definition's fixed key and value sorts, so it selects the same empty pair set on every evaluation. No second rule head applies to the same input. Normalization/joinability: The helper chain consists only of fixed empty constructors and record construction, with no recursion.

Dependencies: unique parsing of declared source constructors and finite ground inputs; equality and arithmetic tests have classical deterministic results; otherwise excludes every preceding feasible clause; $empty_map is the fixed empty pair set where used.

Original member mappings and rule clauses:

- `$empty_theta` → `$empty_theta` (exact) at `sweeps/remeasure-69145b19/spec-69145b19/2-static-runtime/2.5.2-type-subst.spectec:8`. All its source clauses: L8 def $empty_theta = $empty_map<typeId, typeIR>

Overlap and joinability: The disjoint or complementary cases above give the same result for any two feasible source derivations; no nonjoinable source-result peak remains under the stated domain and resolved dependencies.

## $ends_with

Verdict: **TRUE**, for closed ground source-call confluence on the stated typed domain. Tool: YES. CRC tool result YES; separate termination indicator yes; the parent transcript audit reports locally-confluent text for CRC YES only; sort-decreasing success, sufficient completeness, operational termination, Church-Rosser conditions, and global CTRS confluence unverified here.

Proof: The true $ends_with rule checks the length bound and equality of the suffix from the uniquely computed final start index; false is guarded by otherwise. These choices are exclusive even when the candidate affix is longer than the text. Normalization/joinability: The selected source branch has no recursive call; its projections, finite comprehensions, and resolved primitive operations normalize directly.

Dependencies: unique parsing of declared source constructors and finite ground inputs; equality and arithmetic tests have classical deterministic results; otherwise excludes every preceding feasible clause; text length and slicing are single-valued.

Original member mappings and rule clauses:

- `$ends_with` → `$ends_with` (exact) at `sweeps/remeasure-69145b19/spec-69145b19/0-aux/0.0-stdlib.spectec:108`. All its source clauses: L108 def $ends_with(t, t_suffix) = true -- if $(|t_suffix| <= |t|) -- if n_start = $(|t| - |t_suffix|) -- if t[n_start : |t_suffix|] = t_suffix | L112 def $ends_with(t, t_suffix) = false -- otherwise

Overlap and joinability: The disjoint or complementary cases above give the same result for any two feasible source derivations; no nonjoinable source-result peak remains under the stated domain and resolved dependencies.

## $enter_i

Verdict: **TRUE**, for closed ground source-call confluence on the stated typed domain. Tool: YES. CRC tool result YES; separate termination indicator yes; the parent transcript audit reports locally-confluent text for CRC YES only; sort-decreasing success, sufficient completeness, operational termination, Church-Rosser conditions, and global CTRS confluence unverified here.

Proof: The one enter rule prepends exactly one empty frame to the unique LOCAL.FRAMES field. No two feasible rules produce divergent contexts. Normalization/joinability: The helper chain consists only of fixed empty constructors and record construction, with no recursion.

Dependencies: unique parsing of declared source constructors and finite ground inputs; equality and arithmetic tests have classical deterministic results; otherwise excludes every preceding feasible clause; record-field update is single-valued; empty context helpers are single-valued where called.

Original member mappings and rule clauses:

- `$enter_i` → `$enter_i` (exact) at `sweeps/remeasure-69145b19/spec-69145b19/7-instantiation/7.02-inst-context.spectec:73`. All its source clauses: L73 def $enter_i(IC) = IC[ .LOCAL.FRAMES = $empty_frame :: IC.LOCAL.FRAMES ]

Overlap and joinability: The disjoint or complementary cases above give the same result for any two feasible source derivations; no nonjoinable source-result peak remains under the stated domain and resolved dependencies.

## $enter_path_i

Verdict: **TRUE**, for closed ground source-call confluence on the stated typed domain. Tool: YES. CRC tool result YES; separate termination indicator yes; the parent transcript audit reports locally-confluent text for CRC YES only; sort-decreasing success, sufficient completeness, operational termination, Church-Rosser conditions, and global CTRS confluence unverified here.

Proof: The one path-enter rule appends the supplied ID to the unique PATH field. No two feasible rules produce divergent contexts. Normalization/joinability: The selected source branch has no recursive call; its projections, finite comprehensions, and resolved primitive operations normalize directly.

Dependencies: unique parsing of declared source constructors and finite ground inputs; equality and arithmetic tests have classical deterministic results; otherwise excludes every preceding feasible clause; record-field update is single-valued; empty context helpers are single-valued where called.

Original member mappings and rule clauses:

- `$enter_path_i` → `$enter_path_i` (exact) at `sweeps/remeasure-69145b19/spec-69145b19/7-instantiation/7.02-inst-context.spectec:88`. All its source clauses: L88 def $enter_path_i(IC, id) = IC[ .PATH = IC.PATH ++ id ]

Overlap and joinability: The disjoint or complementary cases above give the same result for any two feasible source derivations; no nonjoinable source-result peak remains under the stated domain and resolved dependencies.

## $exists_

Verdict: **TRUE**, for closed ground source-call confluence on the stated typed domain. Tool: YES. CRC tool result YES; separate termination indicator yes; the parent transcript audit reports locally-confluent text for CRC YES only; sort-decreasing success, sufficient completeness, operational termination, Church-Rosser conditions, and global CTRS confluence unverified here.

Proof: The empty Boolean list gives the fixed identity; a cons list combines the fixed head with the unique result on its tail by disjunction from false. The shapes are disjoint and induction gives one Boolean. Normalization/joinability: Every recursive call consumes a strict finite list tail; closed subcalls terminate by length induction.

Dependencies: unique parsing of declared source constructors and finite ground inputs; equality and arithmetic tests have classical deterministic results; otherwise excludes every preceding feasible clause; Boolean operations are single-valued; induction on list length.

Original member mappings and rule clauses:

- `$exists_` → `$exists_` (exact) at `sweeps/remeasure-69145b19/spec-69145b19/0-aux/0.0-stdlib.spectec:167`. All its source clauses: L167 def $exists_(eps) = false | L168 def $exists_(b_h :: b_t*) = b_h \/ $exists_(b_t*)

Overlap and joinability: The disjoint or complementary cases above give the same result for any two feasible source derivations; no nonjoinable source-result peak remains under the stated domain and resolved dependencies.

## $exit_i

Verdict: **TRUE**, for closed ground source-call confluence on the stated typed domain. Tool: MAYBE. CRC tool result MAYBE; separate termination indicator yes; the parent transcript audit reports locally-confluent text for CRC YES only; sort-decreasing success, sufficient completeness, operational termination, Church-Rosser conditions, and global CTRS confluence unverified here.

Proof: The sole exit rule requires a nonempty frame list, whose head and tail are unique; it writes that tail. An empty list is simply outside its successful domain. No two feasible rules produce divergent contexts. Normalization/joinability: The selected source branch has no recursive call; its projections, finite comprehensions, and resolved primitive operations normalize directly.

Dependencies: unique parsing of declared source constructors and finite ground inputs; equality and arithmetic tests have classical deterministic results; otherwise excludes every preceding feasible clause; record-field update is single-valued; empty context helpers are single-valued where called.

Original member mappings and rule clauses:

- `$exit_i` → `$exit_i` (exact) at `sweeps/remeasure-69145b19/spec-69145b19/7-instantiation/7.02-inst-context.spectec:78`. All its source clauses: L78 def $exit_i(IC) = IC[ .LOCAL.FRAMES = frame_t* ] -- if IC.LOCAL.FRAMES = frame_h :: frame_t*

Overlap and joinability: The disjoint or complementary cases above give the same result for any two feasible source derivations; no nonjoinable source-result peak remains under the stated domain and resolved dependencies.

## $extend_map_typeId_typeIR

Verdict: **UNKNOWN**, for closed ground source-call confluence on the stated typed domain. Tool: MAYBE. CRC tool result MAYBE; separate termination indicator yes; the parent transcript audit reports locally-confluent text for CRC YES only; sort-decreasing success, sufficient completeness, operational termination, Church-Rosser conditions, and global CTRS confluence unverified here.

Local argument: The only rule decomposes the two concrete pair sequences, then calls adds_map once with the second sequence's keys and values. With functional adds_map, the output pair set is unique; no competing source clause exists. Local head/premise analysis does not complete a source result uniqueness proof because $adds_map is only shown deterministic after conversion to a finite functional Map.Make value, while raw typed duplicate-key map pair sequences lack a checked normalization contract.

Dependencies: unique parsing of declared source constructors and finite ground inputs; equality and arithmetic tests have classical deterministic results; otherwise excludes every preceding feasible clause; $adds_map is single-valued on source maps; UNRESOLVED: $adds_map is only shown deterministic after conversion to a finite functional Map.Make value, while raw typed duplicate-key map pair sequences lack a checked normalization contract.

Original member mappings and rule clauses:

- `$extend_map_typeId_typeIR` → `$extend_map` (specialized-prefix) at `sweeps/remeasure-69145b19/spec-69145b19/0-aux/0.0-stdlib.spectec:285`. All its source clauses: L285 def $extend_map<K, V>(`{ (K_a ':' V_a)* `}, `{ (K_b ':' V_b)* `}) = `{ (K_c ':' V_c)* `} -- if `{ (K_c ':' V_c)* `} = $adds_map<K, V>(`{ (K_a ':' V_a)* `}, K_b*, V_b*)

Overlap and joinability: No admissible same-input, two-result nonjoinable peak was constructed. The unresolved dependency prevents closing the source uniqueness argument; stuck inputs or distinct intermediate reducts do not establish FALSE.

## $filter__externConstructorOrMethodPrototype

Verdict: **TRUE**, for closed ground source-call confluence on the stated typed domain. Tool: YES. CRC tool result YES; separate termination indicator yes; the parent transcript audit reports locally-confluent text for CRC YES only; sort-decreasing success, sufficient completeness, operational termination, Church-Rosser conditions, and global CTRS confluence unverified here.

Proof: For the $filter__externConstructorOrMethodPrototype specialization, both input lists empty yields empty. On nonempty aligned lists the fixed head Boolean is either true (keep the element) or false (drop it); those guards are complementary, and recursion uses strict tails. Mismatched lengths have no successful rule, not two results. Normalization/joinability: Every recursive call consumes a strict finite list tail; closed subcalls terminate by length induction.

Dependencies: unique parsing of declared source constructors and finite ground inputs; equality and arithmetic tests have classical deterministic results; otherwise excludes every preceding feasible clause; Boolean negation is classical; induction on the two finite lists.

Original member mappings and rule clauses:

- `$filter__externConstructorOrMethodPrototype` → `$filter_` (specialized-prefix) at `sweeps/remeasure-69145b19/spec-69145b19/0-aux/0.0-stdlib.spectec:199`. All its source clauses: L199 def $filter_<X>(eps, eps) = eps | L200 def $filter_<X>(X_h :: X_t*, b_h :: b_t*) = X_h :: $filter_<X>(X_t*, b_t*) -- if b_h | L203 def $filter_<X>(X_h :: X_t*, b_h :: b_t*) = $filter_<X>(X_t*, b_t*) -- if ~b_h

Overlap and joinability: The disjoint or complementary cases above give the same result for any two feasible source derivations; no nonjoinable source-result peak remains under the stated domain and resolved dependencies.

## $filter__fieldValue

Verdict: **TRUE**, for closed ground source-call confluence on the stated typed domain. Tool: YES. CRC tool result YES; separate termination indicator yes; the parent transcript audit reports locally-confluent text for CRC YES only; sort-decreasing success, sufficient completeness, operational termination, Church-Rosser conditions, and global CTRS confluence unverified here.

Proof: For the $filter__fieldValue specialization, both input lists empty yields empty. On nonempty aligned lists the fixed head Boolean is either true (keep the element) or false (drop it); those guards are complementary, and recursion uses strict tails. Mismatched lengths have no successful rule, not two results. Normalization/joinability: Every recursive call consumes a strict finite list tail; closed subcalls terminate by length induction.

Dependencies: unique parsing of declared source constructors and finite ground inputs; equality and arithmetic tests have classical deterministic results; otherwise excludes every preceding feasible clause; Boolean negation is classical; induction on the two finite lists.

Original member mappings and rule clauses:

- `$filter__fieldValue` → `$filter_` (specialized-prefix) at `sweeps/remeasure-69145b19/spec-69145b19/0-aux/0.0-stdlib.spectec:199`. All its source clauses: L199 def $filter_<X>(eps, eps) = eps | L200 def $filter_<X>(X_h :: X_t*, b_h :: b_t*) = X_h :: $filter_<X>(X_t*, b_t*) -- if b_h | L203 def $filter_<X>(X_h :: X_t*, b_h :: b_t*) = $filter_<X>(X_t*, b_t*) -- if ~b_h

Overlap and joinability: The disjoint or complementary cases above give the same result for any two feasible source derivations; no nonjoinable source-result peak remains under the stated domain and resolved dependencies.

## $filter__id

Verdict: **TRUE**, for closed ground source-call confluence on the stated typed domain. Tool: YES. CRC tool result YES; separate termination indicator yes; the parent transcript audit reports locally-confluent text for CRC YES only; sort-decreasing success, sufficient completeness, operational termination, Church-Rosser conditions, and global CTRS confluence unverified here.

Proof: For the $filter__id specialization, both input lists empty yields empty. On nonempty aligned lists the fixed head Boolean is either true (keep the element) or false (drop it); those guards are complementary, and recursion uses strict tails. Mismatched lengths have no successful rule, not two results. Normalization/joinability: Every recursive call consumes a strict finite list tail; closed subcalls terminate by length induction.

Dependencies: unique parsing of declared source constructors and finite ground inputs; equality and arithmetic tests have classical deterministic results; otherwise excludes every preceding feasible clause; Boolean negation is classical; induction on the two finite lists.

Original member mappings and rule clauses:

- `$filter__id` → `$filter_` (specialized-prefix) at `sweeps/remeasure-69145b19/spec-69145b19/0-aux/0.0-stdlib.spectec:199`. All its source clauses: L199 def $filter_<X>(eps, eps) = eps | L200 def $filter_<X>(X_h :: X_t*, b_h :: b_t*) = X_h :: $filter_<X>(X_t*, b_t*) -- if b_h | L203 def $filter_<X>(X_h :: X_t*, b_h :: b_t*) = $filter_<X>(X_t*, b_t*) -- if ~b_h

Overlap and joinability: The disjoint or complementary cases above give the same result for any two feasible source derivations; no nonjoinable source-result peak remains under the stated domain and resolved dependencies.

## $filter__objectId_quest

Verdict: **TRUE**, for closed ground source-call confluence on the stated typed domain. Tool: YES. CRC tool result YES; separate termination indicator yes; the parent transcript audit reports locally-confluent text for CRC YES only; sort-decreasing success, sufficient completeness, operational termination, Church-Rosser conditions, and global CTRS confluence unverified here.

Proof: For the $filter__objectId_quest specialization, both input lists empty yields empty. On nonempty aligned lists the fixed head Boolean is either true (keep the element) or false (drop it); those guards are complementary, and recursion uses strict tails. Mismatched lengths have no successful rule, not two results. Normalization/joinability: Every recursive call consumes a strict finite list tail; closed subcalls terminate by length induction.

Dependencies: unique parsing of declared source constructors and finite ground inputs; equality and arithmetic tests have classical deterministic results; otherwise excludes every preceding feasible clause; Boolean negation is classical; induction on the two finite lists.

Original member mappings and rule clauses:

- `$filter__objectId_quest` → `$filter_` (specialized-prefix) at `sweeps/remeasure-69145b19/spec-69145b19/0-aux/0.0-stdlib.spectec:199`. All its source clauses: L199 def $filter_<X>(eps, eps) = eps | L200 def $filter_<X>(X_h :: X_t*, b_h :: b_t*) = X_h :: $filter_<X>(X_t*, b_t*) -- if b_h | L203 def $filter_<X>(X_h :: X_t*, b_h :: b_t*) = $filter_<X>(X_t*, b_t*) -- if ~b_h

Overlap and joinability: The disjoint or complementary cases above give the same result for any two feasible source derivations; no nonjoinable source-result peak remains under the stated domain and resolved dependencies.

## $filter__object_quest

Verdict: **TRUE**, for closed ground source-call confluence on the stated typed domain. Tool: YES. CRC tool result YES; separate termination indicator yes; the parent transcript audit reports locally-confluent text for CRC YES only; sort-decreasing success, sufficient completeness, operational termination, Church-Rosser conditions, and global CTRS confluence unverified here.

Proof: For the $filter__object_quest specialization, both input lists empty yields empty. On nonempty aligned lists the fixed head Boolean is either true (keep the element) or false (drop it); those guards are complementary, and recursion uses strict tails. Mismatched lengths have no successful rule, not two results. Normalization/joinability: Every recursive call consumes a strict finite list tail; closed subcalls terminate by length induction.

Dependencies: unique parsing of declared source constructors and finite ground inputs; equality and arithmetic tests have classical deterministic results; otherwise excludes every preceding feasible clause; Boolean negation is classical; induction on the two finite lists.

Original member mappings and rule clauses:

- `$filter__object_quest` → `$filter_` (specialized-prefix) at `sweeps/remeasure-69145b19/spec-69145b19/0-aux/0.0-stdlib.spectec:199`. All its source clauses: L199 def $filter_<X>(eps, eps) = eps | L200 def $filter_<X>(X_h :: X_t*, b_h :: b_t*) = X_h :: $filter_<X>(X_t*, b_t*) -- if b_h | L203 def $filter_<X>(X_h :: X_t*, b_h :: b_t*) = $filter_<X>(X_t*, b_t*) -- if ~b_h

Overlap and joinability: The disjoint or complementary cases above give the same result for any two feasible source derivations; no nonjoinable source-result peak remains under the stated domain and resolved dependencies.

## $filter__switchCaseIR

Verdict: **TRUE**, for closed ground source-call confluence on the stated typed domain. Tool: YES. CRC tool result YES; separate termination indicator yes; the parent transcript audit reports locally-confluent text for CRC YES only; sort-decreasing success, sufficient completeness, operational termination, Church-Rosser conditions, and global CTRS confluence unverified here.

Proof: For the $filter__switchCaseIR specialization, both input lists empty yields empty. On nonempty aligned lists the fixed head Boolean is either true (keep the element) or false (drop it); those guards are complementary, and recursion uses strict tails. Mismatched lengths have no successful rule, not two results. Normalization/joinability: Every recursive call consumes a strict finite list tail; closed subcalls terminate by length induction.

Dependencies: unique parsing of declared source constructors and finite ground inputs; equality and arithmetic tests have classical deterministic results; otherwise excludes every preceding feasible clause; Boolean negation is classical; induction on the two finite lists.

Original member mappings and rule clauses:

- `$filter__switchCaseIR` → `$filter_` (specialized-prefix) at `sweeps/remeasure-69145b19/spec-69145b19/0-aux/0.0-stdlib.spectec:199`. All its source clauses: L199 def $filter_<X>(eps, eps) = eps | L200 def $filter_<X>(X_h :: X_t*, b_h :: b_t*) = X_h :: $filter_<X>(X_t*, b_t*) -- if b_h | L203 def $filter_<X>(X_h :: X_t*, b_h :: b_t*) = $filter_<X>(X_t*, b_t*) -- if ~b_h

Overlap and joinability: The disjoint or complementary cases above give the same result for any two feasible source derivations; no nonjoinable source-result peak remains under the stated domain and resolved dependencies.

## $filter__tableCustomPropertyIR

Verdict: **TRUE**, for closed ground source-call confluence on the stated typed domain. Tool: YES. CRC tool result YES; separate termination indicator yes; the parent transcript audit reports locally-confluent text for CRC YES only; sort-decreasing success, sufficient completeness, operational termination, Church-Rosser conditions, and global CTRS confluence unverified here.

Proof: For the $filter__tableCustomPropertyIR specialization, both input lists empty yields empty. On nonempty aligned lists the fixed head Boolean is either true (keep the element) or false (drop it); those guards are complementary, and recursion uses strict tails. Mismatched lengths have no successful rule, not two results. Normalization/joinability: Every recursive call consumes a strict finite list tail; closed subcalls terminate by length induction.

Dependencies: unique parsing of declared source constructors and finite ground inputs; equality and arithmetic tests have classical deterministic results; otherwise excludes every preceding feasible clause; Boolean negation is classical; induction on the two finite lists.

Original member mappings and rule clauses:

- `$filter__tableCustomPropertyIR` → `$filter_` (specialized-prefix) at `sweeps/remeasure-69145b19/spec-69145b19/0-aux/0.0-stdlib.spectec:199`. All its source clauses: L199 def $filter_<X>(eps, eps) = eps | L200 def $filter_<X>(X_h :: X_t*, b_h :: b_t*) = X_h :: $filter_<X>(X_t*, b_t*) -- if b_h | L203 def $filter_<X>(X_h :: X_t*, b_h :: b_t*) = $filter_<X>(X_t*, b_t*) -- if ~b_h

Overlap and joinability: The disjoint or complementary cases above give the same result for any two feasible source derivations; no nonjoinable source-result peak remains under the stated domain and resolved dependencies.

## $filter__tableKeyIR

Verdict: **TRUE**, for closed ground source-call confluence on the stated typed domain. Tool: YES. CRC tool result YES; separate termination indicator yes; the parent transcript audit reports locally-confluent text for CRC YES only; sort-decreasing success, sufficient completeness, operational termination, Church-Rosser conditions, and global CTRS confluence unverified here.

Proof: For the $filter__tableKeyIR specialization, both input lists empty yields empty. On nonempty aligned lists the fixed head Boolean is either true (keep the element) or false (drop it); those guards are complementary, and recursion uses strict tails. Mismatched lengths have no successful rule, not two results. Normalization/joinability: Every recursive call consumes a strict finite list tail; closed subcalls terminate by length induction.

Dependencies: unique parsing of declared source constructors and finite ground inputs; equality and arithmetic tests have classical deterministic results; otherwise excludes every preceding feasible clause; Boolean negation is classical; induction on the two finite lists.

Original member mappings and rule clauses:

- `$filter__tableKeyIR` → `$filter_` (specialized-prefix) at `sweeps/remeasure-69145b19/spec-69145b19/0-aux/0.0-stdlib.spectec:199`. All its source clauses: L199 def $filter_<X>(eps, eps) = eps | L200 def $filter_<X>(X_h :: X_t*, b_h :: b_t*) = X_h :: $filter_<X>(X_t*, b_t*) -- if b_h | L203 def $filter_<X>(X_h :: X_t*, b_h :: b_t*) = $filter_<X>(X_t*, b_t*) -- if ~b_h

Overlap and joinability: The disjoint or complementary cases above give the same result for any two feasible source derivations; no nonjoinable source-result peak remains under the stated domain and resolved dependencies.

## $filter__tableProperty

Verdict: **TRUE**, for closed ground source-call confluence on the stated typed domain. Tool: YES. CRC tool result YES; separate termination indicator yes; the parent transcript audit reports locally-confluent text for CRC YES only; sort-decreasing success, sufficient completeness, operational termination, Church-Rosser conditions, and global CTRS confluence unverified here.

Proof: For the $filter__tableProperty specialization, both input lists empty yields empty. On nonempty aligned lists the fixed head Boolean is either true (keep the element) or false (drop it); those guards are complementary, and recursion uses strict tails. Mismatched lengths have no successful rule, not two results. Normalization/joinability: Every recursive call consumes a strict finite list tail; closed subcalls terminate by length induction.

Dependencies: unique parsing of declared source constructors and finite ground inputs; equality and arithmetic tests have classical deterministic results; otherwise excludes every preceding feasible clause; Boolean negation is classical; induction on the two finite lists.

Original member mappings and rule clauses:

- `$filter__tableProperty` → `$filter_` (specialized-prefix) at `sweeps/remeasure-69145b19/spec-69145b19/0-aux/0.0-stdlib.spectec:199`. All its source clauses: L199 def $filter_<X>(eps, eps) = eps | L200 def $filter_<X>(X_h :: X_t*, b_h :: b_t*) = X_h :: $filter_<X>(X_t*, b_t*) -- if b_h | L203 def $filter_<X>(X_h :: X_t*, b_h :: b_t*) = $filter_<X>(X_t*, b_t*) -- if ~b_h

Overlap and joinability: The disjoint or complementary cases above give the same result for any two feasible source derivations; no nonjoinable source-result peak remains under the stated domain and resolved dependencies.

## $filter__tablePropertyIR

Verdict: **TRUE**, for closed ground source-call confluence on the stated typed domain. Tool: YES. CRC tool result YES; separate termination indicator yes; the parent transcript audit reports locally-confluent text for CRC YES only; sort-decreasing success, sufficient completeness, operational termination, Church-Rosser conditions, and global CTRS confluence unverified here.

Proof: For the $filter__tablePropertyIR specialization, both input lists empty yields empty. On nonempty aligned lists the fixed head Boolean is either true (keep the element) or false (drop it); those guards are complementary, and recursion uses strict tails. Mismatched lengths have no successful rule, not two results. Normalization/joinability: Every recursive call consumes a strict finite list tail; closed subcalls terminate by length induction.

Dependencies: unique parsing of declared source constructors and finite ground inputs; equality and arithmetic tests have classical deterministic results; otherwise excludes every preceding feasible clause; Boolean negation is classical; induction on the two finite lists.

Original member mappings and rule clauses:

- `$filter__tablePropertyIR` → `$filter_` (specialized-prefix) at `sweeps/remeasure-69145b19/spec-69145b19/0-aux/0.0-stdlib.spectec:199`. All its source clauses: L199 def $filter_<X>(eps, eps) = eps | L200 def $filter_<X>(X_h :: X_t*, b_h :: b_t*) = X_h :: $filter_<X>(X_t*, b_t*) -- if b_h | L203 def $filter_<X>(X_h :: X_t*, b_h :: b_t*) = $filter_<X>(X_t*, b_t*) -- if ~b_h

Overlap and joinability: The disjoint or complementary cases above give the same result for any two feasible source derivations; no nonjoinable source-result peak remains under the stated domain and resolved dependencies.

## $find_callableDef_non_overload_i

Verdict: **TRUE**, for closed ground source-call confluence on the stated typed domain. Tool: MAYBE. CRC tool result MAYBE; separate termination indicator yes; the parent transcript audit reports locally-confluent text for CRC YES only; sort-decreasing success, sufficient completeness, operational termination, Church-Rosser conditions, and global CTRS confluence unverified here.

Proof: Dotted names only consult GLOBAL. For bare names, GLOBAL, BLOCK and LOCAL cursors are distinct; BLOCK's found and absent lookup premises are mutually exclusive, with absence delegating to GLOBAL. LOCAL delegates to BLOCK. The callableDef specialization of find_non_overloaded is proved below from its finite-list filter, so no precedence branch can yield two triples. Normalization/joinability: Lookup can descend only LOCAL to BLOCK to GLOBAL, while the non-overloaded list search consumes a finite pair-list tail.

Dependencies: unique parsing of declared source constructors and finite ground inputs; equality and arithmetic tests have classical deterministic results; otherwise excludes every preceding feasible clause; $find_non_overloaded<callableDef> is source-proved in this batch; option absence and presence are exclusive.

Original member mappings and rule clauses:

- `$find_callableDef_non_overload_i` → `$find_callableDef_non_overload_i` (exact) at `sweeps/remeasure-69145b19/spec-69145b19/7-instantiation/7.02-inst-context.spectec:217`. All its source clauses: L217 def $find_callableDef_non_overload_i(p, IC, '.' nameIR) = eps -- if eps = $find_non_overloaded<callableDef>(IC.GLOBAL.CALLABLE, nameIR) | L220 def $find_callableDef_non_overload_i(p, IC, '.' nameIR) = (GLOBAL, callableId, callableDef) -- if (callableId, callableDef) = $find_non_overloaded<callableDef>(IC.GLOBAL.CALLABLE, nameIR) | L223 def $find_callableDef_non_overload_i(GLOBAL, IC, _BARE nameIR) = $find_callableDef_non_overload_i(GLOBAL, IC, '.' nameIR) | L225 def $find_callableDef_non_overload_i(BLOCK, IC, _BARE nameIR) = (BLOCK, callableId, callableDef) -- if (callableId, callableDef) = $find_non_overloaded<callableDef>(IC.BLOCK.CALLABLE, nameIR) | L229 def $find_callableDef_non_overload_i(BLOCK, IC, _BARE nameIR) = $find_callableDef_non_overload_i(GLOBAL, IC, _BARE nameIR) -- if eps = $find_non_overloaded<callableDef>(IC.BLOCK.CALLABLE, nameIR) | L233 def $find_callableDef_non_overload_i(LOCAL, IC, _BARE nameIR) = $find_callableDef_non_overload_i(BLOCK, IC, _BARE nameIR)

Overlap and joinability: The disjoint or complementary cases above give the same result for any two feasible source derivations; no nonjoinable source-result peak remains under the stated domain and resolved dependencies.

## $find_name_annotation_opt

Verdict: **TRUE**, for closed ground source-call confluence on the stated typed domain. Tool: MAYBE. CRC tool result MAYBE; separate termination indicator yes; the parent transcript audit reports locally-confluent text for CRC YES only; sort-decreasing success, sufficient completeness, operational termination, Church-Rosser conditions, and global CTRS confluence unverified here.

Proof: The empty list returns absent. A singleton annotation either has name 'name' or does not; equality and inequality exclude overlap. For a longer list, the last annotation's absent and present finder results select opposite branches; the fallback otherwise rule excludes all earlier feasible rules. Recursive calls shorten the list. Normalization/joinability: Every recursive call consumes a strict finite list tail; closed subcalls terminate by length induction. Dependency closure: $name has ten disjoint, nonrecursive constructor clauses: _ID and _TID project text, and eight distinct keywords return fixed spellings. Thus this dependency terminates with one normal form on every typed name.

Dependencies: unique parsing of declared source constructors and finite ground inputs; equality and arithmetic tests have classical deterministic results; otherwise excludes every preceding feasible clause; $name is single-valued; option presence and absence are exclusive; induction on annotation-list length; $name has ten disjoint, nonrecursive constructor clauses: _ID and _TID project text, and eight distinct keywords return fixed spellings. Thus this dependency terminates with one normal form on every typed name..

Original member mappings and rule clauses:

- `$find_name_annotation_opt` → `$find_name_annotation_opt` (exact) at `sweeps/remeasure-69145b19/spec-69145b19/4-p4-ir/4.3-annotation.spectec:41`. All its source clauses: L41 def $find_name_annotation_opt(_EMPTY) = eps | L42 def $find_name_annotation_opt(annotation) = annotation -- if '@' name `( annotationBody `) = annotation -- if "name" = $name(name) | L45 def $find_name_annotation_opt(annotation) = eps -- if '@' name `( annotationBody `) = annotation -- if "name" =/= $name(name) | L48 def $find_name_annotation_opt(annotationListNonEmpty annotation) = $find_name_annotation_opt(annotationListNonEmpty) -- if eps = $find_name_annotation_opt(annotation) | L51 def $find_name_annotation_opt(annotationListNonEmpty annotation) = annotation_found -- if annotation_found = $find_name_annotation_opt(annotation) | L54 def $find_name_annotation_opt(_) = eps -- otherwise

Dependency closure: $name has ten disjoint, nonrecursive constructor clauses: _ID and _TID project text, and eight distinct keywords return fixed spellings. Thus this dependency terminates with one normal form on every typed name. Sources: `sweeps/remeasure-69145b19/spec-69145b19/2-static-runtime/2.0-domain.spectec:17`, `sweeps/remeasure-69145b19/spec-69145b19/2-static-runtime/2.0-domain.spectec:18`, `sweeps/remeasure-69145b19/spec-69145b19/2-static-runtime/2.0-domain.spectec:19`, `sweeps/remeasure-69145b19/spec-69145b19/2-static-runtime/2.0-domain.spectec:20`, `sweeps/remeasure-69145b19/spec-69145b19/2-static-runtime/2.0-domain.spectec:21`, `sweeps/remeasure-69145b19/spec-69145b19/2-static-runtime/2.0-domain.spectec:22`, `sweeps/remeasure-69145b19/spec-69145b19/2-static-runtime/2.0-domain.spectec:23`, `sweeps/remeasure-69145b19/spec-69145b19/2-static-runtime/2.0-domain.spectec:24`, `sweeps/remeasure-69145b19/spec-69145b19/2-static-runtime/2.0-domain.spectec:25`, `sweeps/remeasure-69145b19/spec-69145b19/2-static-runtime/2.0-domain.spectec:26`.

Overlap and joinability: The disjoint or complementary cases above give the same result for any two feasible source derivations; no nonjoinable source-result peak remains under the stated domain and resolved dependencies.

## $find_non_overloaded_callableDef

Verdict: **TRUE**, for closed ground source-call confluence on the stated typed domain. Tool: MAYBE. CRC tool result MAYBE; separate termination indicator yes; the parent transcript audit reports locally-confluent text for CRC YES only; sort-decreasing success, sufficient completeness, operational termination, Church-Rosser conditions, and global CTRS confluence unverified here.

Proof: For this concrete value type, the first rule can return only the uniquely computed single pair from find_non_overloadeds; otherwise returns absent only when that premise is infeasible. The two clauses are exclusive by otherwise. Multiple matches may make the pair premise fail but do not create another output. Normalization/joinability: The only helper searches a finite pair list with a strict-tail recursion; the wrapper itself has no recursion.

Dependencies: unique parsing of declared source constructors and finite ground inputs; equality and arithmetic tests have classical deterministic results; otherwise excludes every preceding feasible clause; $find_non_overloadeds is single-valued for this instantiation; otherwise has failure-complement semantics.

Original member mappings and rule clauses:

- `$find_non_overloaded_callableDef` → `$find_non_overloaded` (specialized-prefix) at `sweeps/remeasure-69145b19/spec-69145b19/4-p4-ir/4.2-ir-call-overload.spectec:356`. All its source clauses: L356 def $find_non_overloaded<V>( `{ (callableId ':' V)* `}, nameIR_f) = (callableId_found, V_found) -- if (callableId_found, V_found) = $find_non_overloadeds<V>(`{ (callableId ':' V)* `}, nameIR_f) | L361 def $find_non_overloaded<V>( `{ (callableId ':' V)* `}, nameIR_f) = eps -- otherwise

Overlap and joinability: The disjoint or complementary cases above give the same result for any two feasible source derivations; no nonjoinable source-result peak remains under the stated domain and resolved dependencies.

## $find_non_overloaded_callableTypeDefIR

Verdict: **TRUE**, for closed ground source-call confluence on the stated typed domain. Tool: MAYBE. CRC tool result MAYBE; separate termination indicator yes; the parent transcript audit reports locally-confluent text for CRC YES only; sort-decreasing success, sufficient completeness, operational termination, Church-Rosser conditions, and global CTRS confluence unverified here.

Proof: For this concrete value type, the first rule can return only the uniquely computed single pair from find_non_overloadeds; otherwise returns absent only when that premise is infeasible. The two clauses are exclusive by otherwise. Multiple matches may make the pair premise fail but do not create another output. Normalization/joinability: The only helper searches a finite pair list with a strict-tail recursion; the wrapper itself has no recursion.

Dependencies: unique parsing of declared source constructors and finite ground inputs; equality and arithmetic tests have classical deterministic results; otherwise excludes every preceding feasible clause; $find_non_overloadeds is single-valued for this instantiation; otherwise has failure-complement semantics.

Original member mappings and rule clauses:

- `$find_non_overloaded_callableTypeDefIR` → `$find_non_overloaded` (specialized-prefix) at `sweeps/remeasure-69145b19/spec-69145b19/4-p4-ir/4.2-ir-call-overload.spectec:356`. All its source clauses: L356 def $find_non_overloaded<V>( `{ (callableId ':' V)* `}, nameIR_f) = (callableId_found, V_found) -- if (callableId_found, V_found) = $find_non_overloadeds<V>(`{ (callableId ':' V)* `}, nameIR_f) | L361 def $find_non_overloaded<V>( `{ (callableId ':' V)* `}, nameIR_f) = eps -- otherwise

Overlap and joinability: The disjoint or complementary cases above give the same result for any two feasible source derivations; no nonjoinable source-result peak remains under the stated domain and resolved dependencies.

## $find_non_overloaded_externMethodTypeDefIR

Verdict: **TRUE**, for closed ground source-call confluence on the stated typed domain. Tool: MAYBE. CRC tool result MAYBE; separate termination indicator yes; the parent transcript audit reports locally-confluent text for CRC YES only; sort-decreasing success, sufficient completeness, operational termination, Church-Rosser conditions, and global CTRS confluence unverified here.

Proof: For this concrete value type, the first rule can return only the uniquely computed single pair from find_non_overloadeds; otherwise returns absent only when that premise is infeasible. The two clauses are exclusive by otherwise. Multiple matches may make the pair premise fail but do not create another output. Normalization/joinability: The only helper searches a finite pair list with a strict-tail recursion; the wrapper itself has no recursion.

Dependencies: unique parsing of declared source constructors and finite ground inputs; equality and arithmetic tests have classical deterministic results; otherwise excludes every preceding feasible clause; $find_non_overloadeds is single-valued for this instantiation; otherwise has failure-complement semantics.

Original member mappings and rule clauses:

- `$find_non_overloaded_externMethodTypeDefIR` → `$find_non_overloaded` (specialized-prefix) at `sweeps/remeasure-69145b19/spec-69145b19/4-p4-ir/4.2-ir-call-overload.spectec:356`. All its source clauses: L356 def $find_non_overloaded<V>( `{ (callableId ':' V)* `}, nameIR_f) = (callableId_found, V_found) -- if (callableId_found, V_found) = $find_non_overloadeds<V>(`{ (callableId ':' V)* `}, nameIR_f) | L361 def $find_non_overloaded<V>( `{ (callableId ':' V)* `}, nameIR_f) = eps -- otherwise

Overlap and joinability: The disjoint or complementary cases above give the same result for any two feasible source derivations; no nonjoinable source-result peak remains under the stated domain and resolved dependencies.

## $find_non_overloadeds_callableDef

Verdict: **TRUE**, for closed ground source-call confluence on the stated typed domain. Tool: YES. CRC tool result YES; separate termination indicator yes; the parent transcript audit reports locally-confluent text for CRC YES only; sort-decreasing success, sufficient completeness, operational termination, Church-Rosser conditions, and global CTRS confluence unverified here.

Proof: For this concrete value type, the empty map sequence returns empty. On a pair-list cons, the callable ID has one name; matching the requested name keeps the head and a different name drops it. The equality/inequality guards exclude overlap and the recursive tail is strictly shorter. Normalization/joinability: Every recursive call consumes a strict finite list tail; closed subcalls terminate by length induction.

Dependencies: unique parsing of declared source constructors and finite ground inputs; equality and arithmetic tests have classical deterministic results; otherwise excludes every preceding feasible clause; callable-ID name decomposition is unique; induction on concrete pair-list length.

Original member mappings and rule clauses:

- `$find_non_overloadeds_callableDef` → `$find_non_overloadeds` (specialized-prefix) at `sweeps/remeasure-69145b19/spec-69145b19/4-p4-ir/4.2-ir-call-overload.spectec:366`. All its source clauses: L366 def $find_non_overloadeds<V>(`{ eps `}, nameIR_f) = eps | L367 def $find_non_overloadeds<V>( `{ (callableId_h ':' V_h) :: (callableId_t ':' V_t)* `}, nameIR_f) = (callableId_h, V_h) :: (callableId_t_found, V_t_found)* -- if nameIR_f `( _ `) = callableId_h -- if (callableId_t_found, V_t_found)* = $find_non_overloadeds<V>(`{ (callableId_t ':' V_t)* `}, nameIR_f) | L373 def $find_non_overloadeds<V>( `{ (callableId_h ':' V_h) :: (callableId_t ':' V_t)* `}, nameIR_f) = (callableId_t_found, V_t_found)* -- if nameIR_f_h `( _ `) = callableId_h -- if nameIR_f =/= nameIR_f_h -- if (callableId_t_found, V_t_found)* = $find_non_overloadeds<V>(`{ (callableId_t ':' V_t)* `}, nameIR_f)

Overlap and joinability: The disjoint or complementary cases above give the same result for any two feasible source derivations; no nonjoinable source-result peak remains under the stated domain and resolved dependencies.

## $find_non_overloadeds_callableTypeDefIR

Verdict: **TRUE**, for closed ground source-call confluence on the stated typed domain. Tool: YES. CRC tool result YES; separate termination indicator yes; the parent transcript audit reports locally-confluent text for CRC YES only; sort-decreasing success, sufficient completeness, operational termination, Church-Rosser conditions, and global CTRS confluence unverified here.

Proof: For this concrete value type, the empty map sequence returns empty. On a pair-list cons, the callable ID has one name; matching the requested name keeps the head and a different name drops it. The equality/inequality guards exclude overlap and the recursive tail is strictly shorter. Normalization/joinability: Every recursive call consumes a strict finite list tail; closed subcalls terminate by length induction.

Dependencies: unique parsing of declared source constructors and finite ground inputs; equality and arithmetic tests have classical deterministic results; otherwise excludes every preceding feasible clause; callable-ID name decomposition is unique; induction on concrete pair-list length.

Original member mappings and rule clauses:

- `$find_non_overloadeds_callableTypeDefIR` → `$find_non_overloadeds` (specialized-prefix) at `sweeps/remeasure-69145b19/spec-69145b19/4-p4-ir/4.2-ir-call-overload.spectec:366`. All its source clauses: L366 def $find_non_overloadeds<V>(`{ eps `}, nameIR_f) = eps | L367 def $find_non_overloadeds<V>( `{ (callableId_h ':' V_h) :: (callableId_t ':' V_t)* `}, nameIR_f) = (callableId_h, V_h) :: (callableId_t_found, V_t_found)* -- if nameIR_f `( _ `) = callableId_h -- if (callableId_t_found, V_t_found)* = $find_non_overloadeds<V>(`{ (callableId_t ':' V_t)* `}, nameIR_f) | L373 def $find_non_overloadeds<V>( `{ (callableId_h ':' V_h) :: (callableId_t ':' V_t)* `}, nameIR_f) = (callableId_t_found, V_t_found)* -- if nameIR_f_h `( _ `) = callableId_h -- if nameIR_f =/= nameIR_f_h -- if (callableId_t_found, V_t_found)* = $find_non_overloadeds<V>(`{ (callableId_t ':' V_t)* `}, nameIR_f)

Overlap and joinability: The disjoint or complementary cases above give the same result for any two feasible source derivations; no nonjoinable source-result peak remains under the stated domain and resolved dependencies.

## $find_non_overloadeds_externMethodTypeDefIR

Verdict: **TRUE**, for closed ground source-call confluence on the stated typed domain. Tool: YES. CRC tool result YES; separate termination indicator yes; the parent transcript audit reports locally-confluent text for CRC YES only; sort-decreasing success, sufficient completeness, operational termination, Church-Rosser conditions, and global CTRS confluence unverified here.

Proof: For this concrete value type, the empty map sequence returns empty. On a pair-list cons, the callable ID has one name; matching the requested name keeps the head and a different name drops it. The equality/inequality guards exclude overlap and the recursive tail is strictly shorter. Normalization/joinability: Every recursive call consumes a strict finite list tail; closed subcalls terminate by length induction.

Dependencies: unique parsing of declared source constructors and finite ground inputs; equality and arithmetic tests have classical deterministic results; otherwise excludes every preceding feasible clause; callable-ID name decomposition is unique; induction on concrete pair-list length.

Original member mappings and rule clauses:

- `$find_non_overloadeds_externMethodTypeDefIR` → `$find_non_overloadeds` (specialized-prefix) at `sweeps/remeasure-69145b19/spec-69145b19/4-p4-ir/4.2-ir-call-overload.spectec:366`. All its source clauses: L366 def $find_non_overloadeds<V>(`{ eps `}, nameIR_f) = eps | L367 def $find_non_overloadeds<V>( `{ (callableId_h ':' V_h) :: (callableId_t ':' V_t)* `}, nameIR_f) = (callableId_h, V_h) :: (callableId_t_found, V_t_found)* -- if nameIR_f `( _ `) = callableId_h -- if (callableId_t_found, V_t_found)* = $find_non_overloadeds<V>(`{ (callableId_t ':' V_t)* `}, nameIR_f) | L373 def $find_non_overloadeds<V>( `{ (callableId_h ':' V_h) :: (callableId_t ':' V_t)* `}, nameIR_f) = (callableId_t_found, V_t_found)* -- if nameIR_f_h `( _ `) = callableId_h -- if nameIR_f =/= nameIR_f_h -- if (callableId_t_found, V_t_found)* = $find_non_overloadeds<V>(`{ (callableId_t ':' V_t)* `}, nameIR_f)

Overlap and joinability: The disjoint or complementary cases above give the same result for any two feasible source derivations; no nonjoinable source-result peak remains under the stated domain and resolved dependencies.

## $find_typeDef_i

Verdict: **UNKNOWN**, for closed ground source-call confluence on the stated typed domain. Tool: YES. CRC tool result YES; separate termination indicator yes; the parent transcript audit reports locally-confluent text for CRC YES only; sort-decreasing success, sufficient completeness, operational termination, Church-Rosser conditions, and global CTRS confluence unverified here.

Local argument: Bare and dotted prefixed-name constructors are disjoint, and both use the same one GLOBAL.TYPE lookup. Given a functional find_map, each input has at most one option result. Local head/premise analysis does not complete a source result uniqueness proof because $find_map is only shown deterministic on Map.Make values, while raw typed duplicate-key map pair sequences lack a checked normalization contract.

Dependencies: unique parsing of declared source constructors and finite ground inputs; equality and arithmetic tests have classical deterministic results; otherwise excludes every preceding feasible clause; $find_map is single-valued on source maps; UNRESOLVED: $find_map is only shown deterministic on Map.Make values, while raw typed duplicate-key map pair sequences lack a checked normalization contract.

Original member mappings and rule clauses:

- `$find_typeDef_i` → `$find_typeDef_i` (exact) at `sweeps/remeasure-69145b19/spec-69145b19/7-instantiation/7.02-inst-context.spectec:286`. All its source clauses: L286 def $find_typeDef_i(_, IC, _BARE nameIR) = $find_map<typeId, typeDefIR>(IC.GLOBAL.TYPE, nameIR) | L288 def $find_typeDef_i(_, IC, '.' nameIR) = $find_map<typeId, typeDefIR>(IC.GLOBAL.TYPE, nameIR)

Overlap and joinability: No admissible same-input, two-result nonjoinable peak was constructed. The unresolved dependency prevents closing the source uniqueness argument; stuck inputs or distinct intermediate reducts do not establish FALSE.

## $find_var_i

Verdict: **UNKNOWN**, for closed ground source-call confluence on the stated typed domain. Tool: MAYBE. CRC tool result MAYBE; separate termination indicator yes; the parent transcript audit reports locally-confluent text for CRC YES only; sort-decreasing success, sufficient completeness, operational termination, Church-Rosser conditions, and global CTRS confluence unverified here.

Local argument: A dotted name consults GLOBAL directly. For bare names, cursor tags partition GLOBAL, BLOCK and LOCAL; each nearer found lookup and absent fallback is selected by mutually exclusive option results. The fixed search order LOCAL then BLOCK then GLOBAL yields at most one value. Local head/premise analysis does not complete a source result uniqueness proof because $find_map and $find_maps are only shown deterministic on Map.Make values, while raw typed duplicate-key map pair sequences lack a checked normalization contract.

Dependencies: unique parsing of declared source constructors and finite ground inputs; equality and arithmetic tests have classical deterministic results; otherwise excludes every preceding feasible clause; $find_map and $find_maps are single-valued; lookup absence and presence are exclusive; UNRESOLVED: $find_map and $find_maps are only shown deterministic on Map.Make values, while raw typed duplicate-key map pair sequences lack a checked normalization contract.

Original member mappings and rule clauses:

- `$find_var_i` → `$find_var_i` (exact) at `sweeps/remeasure-69145b19/spec-69145b19/7-instantiation/7.02-inst-context.spectec:266`. All its source clauses: L266 def $find_var_i('.' id, p, IC) = value -- if value = $find_map<id, value>(IC.GLOBAL.FRAME, id) | L268 def $find_var_i(_BARE id, GLOBAL, IC) = value -- if value = $find_map<id, value>(IC.GLOBAL.FRAME, id) | L270 def $find_var_i(_BARE id, BLOCK, IC) = value -- if value = $find_map<id, value>(IC.BLOCK.FRAME, id) | L272 def $find_var_i(_BARE id, BLOCK, IC) = $find_var_i(_BARE id, GLOBAL, IC) -- if eps = $find_map<id, value>(IC.BLOCK.FRAME, id) | L275 def $find_var_i(_BARE id, LOCAL, IC) = value -- if value = $find_maps<id, value>(IC.LOCAL.FRAMES, id) | L277 def $find_var_i(_BARE id, LOCAL, IC) = $find_var_i(_BARE id, BLOCK, IC) -- if eps = $find_maps<id, value>(IC.LOCAL.FRAMES, id)

Overlap and joinability: No admissible same-input, two-result nonjoinable peak was constructed. The unresolved dependency prevents closing the source uniqueness argument; stuck inputs or distinct intermediate reducts do not establish FALSE.

## $flatten_objectInitializerOptIR

Verdict: **TRUE**, for closed ground source-call confluence on the stated typed domain. Tool: YES. CRC tool result YES; separate termination indicator yes; the parent transcript audit reports locally-confluent text for CRC YES only; sort-decreasing success, sufficient completeness, operational termination, Church-Rosser conditions, and global CTRS confluence unverified here.

Proof: Absent initializer returns empty; a present '=' initializer returns its unique declaration list. Consequently every feasible derivation has the same result. Normalization/joinability: The selected source branch has no recursive call; its projections, finite comprehensions, and resolved primitive operations normalize directly.

Dependencies: unique parsing of declared source constructors and finite ground inputs; equality and arithmetic tests have classical deterministic results; otherwise excludes every preceding feasible clause.

Original member mappings and rule clauses:

- `$flatten_objectInitializerOptIR` → `$flatten_objectInitializerOptIR` (exact) at `sweeps/remeasure-69145b19/spec-69145b19/4-p4-ir/4.0-ir-syntax.spectec:555`. All its source clauses: L555 def $flatten_objectInitializerOptIR(eps) = eps | L556 def $flatten_objectInitializerOptIR('=' `{ objectDeclarationListIR `}) = objectDeclarationListIR

Overlap and joinability: The disjoint or complementary cases above give the same result for any two feasible source derivations; no nonjoinable source-result peak remains under the stated domain and resolved dependencies.

## $flatten_prefixedNameIR

Verdict: **TRUE**, for closed ground source-call confluence on the stated typed domain. Tool: YES. CRC tool result YES; separate termination indicator yes; the parent transcript audit reports locally-confluent text for CRC YES only; sort-decreasing success, sufficient completeness, operational termination, Church-Rosser conditions, and global CTRS confluence unverified here.

Proof: Bare and dotted names are different constructors; the dotted case adds one fixed dot to the input name. Consequently every feasible derivation has the same result. Normalization/joinability: The selected source branch has no recursive call; its projections, finite comprehensions, and resolved primitive operations normalize directly.

Dependencies: unique parsing of declared source constructors and finite ground inputs; equality and arithmetic tests have classical deterministic results; otherwise excludes every preceding feasible clause.

Original member mappings and rule clauses:

- `$flatten_prefixedNameIR` → `$flatten_prefixedNameIR` (exact) at `sweeps/remeasure-69145b19/spec-69145b19/4-p4-ir/4.0-ir-syntax.spectec:21`. All its source clauses: L21 def $flatten_prefixedNameIR(_BARE nameIR) = nameIR | L22 def $flatten_prefixedNameIR('.' nameIR) = "." ++ nameIR

Overlap and joinability: The disjoint or complementary cases above give the same result for any two feasible source derivations; no nonjoinable source-result peak remains under the stated domain and resolved dependencies.

## $forall_

Verdict: **TRUE**, for closed ground source-call confluence on the stated typed domain. Tool: YES. CRC tool result YES; separate termination indicator yes; the parent transcript audit reports locally-confluent text for CRC YES only; sort-decreasing success, sufficient completeness, operational termination, Church-Rosser conditions, and global CTRS confluence unverified here.

Proof: The empty Boolean list gives the fixed identity; a cons list combines the fixed head with the unique result on its tail by conjunction from true. The shapes are disjoint and induction gives one Boolean. Normalization/joinability: Every recursive call consumes a strict finite list tail; closed subcalls terminate by length induction.

Dependencies: unique parsing of declared source constructors and finite ground inputs; equality and arithmetic tests have classical deterministic results; otherwise excludes every preceding feasible clause; Boolean operations are single-valued; induction on list length.

Original member mappings and rule clauses:

- `$forall_` → `$forall_` (exact) at `sweeps/remeasure-69145b19/spec-69145b19/0-aux/0.0-stdlib.spectec:173`. All its source clauses: L173 def $forall_(eps) = true | L174 def $forall_(b_h :: b_t*) = b_h /\ $forall_(b_t*)

Overlap and joinability: The disjoint or complementary cases above give the same result for any two feasible source derivations; no nonjoinable source-result peak remains under the stated domain and resolved dependencies.

## $in_set_callableId

Verdict: **TRUE**, for closed ground source-call confluence on the stated typed domain. Tool: YES. CRC tool result YES; separate termination indicator yes; the parent transcript audit reports locally-confluent text for CRC YES only; sort-decreasing success, sufficient completeness, operational termination, Church-Rosser conditions, and global CTRS confluence unverified here.

Proof: The sole in_set rule for the $in_set_callableId element sort tests membership against the fixed concrete element sequence. Membership has a single Boolean result, and no second source clause competes. Normalization/joinability: The selected source branch has no recursive call; its projections, finite comprehensions, and resolved primitive operations normalize directly.

Dependencies: unique parsing of declared source constructors and finite ground inputs; equality and arithmetic tests have classical deterministic results; otherwise excludes every preceding feasible clause; sequence membership is single-valued.

Original member mappings and rule clauses:

- `$in_set_callableId` → `$in_set` (specialized-prefix) at `sweeps/remeasure-69145b19/spec-69145b19/0-aux/0.0-stdlib.spectec:227`. All its source clauses: L227 def $in_set<K>(K, `{ K_e* `}) = K <- K_e*

Overlap and joinability: The disjoint or complementary cases above give the same result for any two feasible source derivations; no nonjoinable source-result peak remains under the stated domain and resolved dependencies.

## $in_set_id

Verdict: **TRUE**, for closed ground source-call confluence on the stated typed domain. Tool: YES. CRC tool result YES; separate termination indicator yes; the parent transcript audit reports locally-confluent text for CRC YES only; sort-decreasing success, sufficient completeness, operational termination, Church-Rosser conditions, and global CTRS confluence unverified here.

Proof: The sole in_set rule for the $in_set_id element sort tests membership against the fixed concrete element sequence. Membership has a single Boolean result, and no second source clause competes. Normalization/joinability: The selected source branch has no recursive call; its projections, finite comprehensions, and resolved primitive operations normalize directly.

Dependencies: unique parsing of declared source constructors and finite ground inputs; equality and arithmetic tests have classical deterministic results; otherwise excludes every preceding feasible clause; sequence membership is single-valued.

Original member mappings and rule clauses:

- `$in_set_id` → `$in_set` (specialized-prefix) at `sweeps/remeasure-69145b19/spec-69145b19/0-aux/0.0-stdlib.spectec:227`. All its source clauses: L227 def $in_set<K>(K, `{ K_e* `}) = K <- K_e*

Overlap and joinability: The disjoint or complementary cases above give the same result for any two feasible source derivations; no nonjoinable source-result peak remains under the stated domain and resolved dependencies.

## $in_set_nameIR

Verdict: **TRUE**, for closed ground source-call confluence on the stated typed domain. Tool: YES. CRC tool result YES; separate termination indicator yes; the parent transcript audit reports locally-confluent text for CRC YES only; sort-decreasing success, sufficient completeness, operational termination, Church-Rosser conditions, and global CTRS confluence unverified here.

Proof: The sole in_set rule for the $in_set_nameIR element sort tests membership against the fixed concrete element sequence. Membership has a single Boolean result, and no second source clause competes. Normalization/joinability: The selected source branch has no recursive call; its projections, finite comprehensions, and resolved primitive operations normalize directly.

Dependencies: unique parsing of declared source constructors and finite ground inputs; equality and arithmetic tests have classical deterministic results; otherwise excludes every preceding feasible clause; sequence membership is single-valued.

Original member mappings and rule clauses:

- `$in_set_nameIR` → `$in_set` (specialized-prefix) at `sweeps/remeasure-69145b19/spec-69145b19/0-aux/0.0-stdlib.spectec:227`. All its source clauses: L227 def $in_set<K>(K, `{ K_e* `}) = K <- K_e*

Overlap and joinability: The disjoint or complementary cases above give the same result for any two feasible source derivations; no nonjoinable source-result peak remains under the stated domain and resolved dependencies.

## $in_set_typeId

Verdict: **TRUE**, for closed ground source-call confluence on the stated typed domain. Tool: YES. CRC tool result YES; separate termination indicator yes; the parent transcript audit reports locally-confluent text for CRC YES only; sort-decreasing success, sufficient completeness, operational termination, Church-Rosser conditions, and global CTRS confluence unverified here.

Proof: The sole in_set rule for the $in_set_typeId element sort tests membership against the fixed concrete element sequence. Membership has a single Boolean result, and no second source clause competes. Normalization/joinability: The selected source branch has no recursive call; its projections, finite comprehensions, and resolved primitive operations normalize directly.

Dependencies: unique parsing of declared source constructors and finite ground inputs; equality and arithmetic tests have classical deterministic results; otherwise excludes every preceding feasible clause; sequence membership is single-valued.

Original member mappings and rule clauses:

- `$in_set_typeId` → `$in_set` (specialized-prefix) at `sweeps/remeasure-69145b19/spec-69145b19/0-aux/0.0-stdlib.spectec:227`. All its source clauses: L227 def $in_set<K>(K, `{ K_e* `}) = K <- K_e*

Overlap and joinability: The disjoint or complementary cases above give the same result for any two feasible source derivations; no nonjoinable source-result peak remains under the stated domain and resolved dependencies.

## $inherit_i

Verdict: **TRUE**, for closed ground source-call confluence on the stated typed domain. Tool: YES. CRC tool result YES; separate termination indicator yes; the parent transcript audit reports locally-confluent text for CRC YES only; sort-decreasing success, sufficient completeness, operational termination, Church-Rosser conditions, and global CTRS confluence unverified here.

Proof: GLOBAL, BLOCK and LOCAL cursor tags are disjoint. GLOBAL resets both lower layers, BLOCK resets only LOCAL, and LOCAL returns the input; each reset uses fixed empty constructors. No two feasible rules produce divergent contexts. Normalization/joinability: The helper chain consists only of fixed empty constructors and record construction, with no recursion.

Dependencies: unique parsing of declared source constructors and finite ground inputs; equality and arithmetic tests have classical deterministic results; otherwise excludes every preceding feasible clause; record-field update is single-valued; empty context helpers are single-valued where called.

Original member mappings and rule clauses:

- `$inherit_i` → `$inherit_i` (exact) at `sweeps/remeasure-69145b19/spec-69145b19/7-instantiation/7.02-inst-context.spectec:97`. All its source clauses: L97 def $inherit_i(GLOBAL, IC) = IC[ .BLOCK = blockInstLayer ][ .LOCAL = localInstLayer ] -- if blockInstLayer = { TYPE $empty_theta, CALLABLE $empty_callableDefEnv, STATE $empty_stateEnv, FRAME $empty_frame } -- if localInstLayer = { TYPE $empty_theta, FRAMES ([ $empty_frame ]) } | L105 def $inherit_i(BLOCK, IC) = IC[ .LOCAL = localInstLayer ] -- if localInstLayer = { TYPE $empty_theta, FRAMES ([ $empty_frame ]) } | L108 def $inherit_i(LOCAL, IC) = IC

Overlap and joinability: The disjoint or complementary cases above give the same result for any two feasible source derivations; no nonjoinable source-result peak remains under the stated domain and resolved dependencies.

## $init_

Verdict: **TRUE**, for closed ground source-call confluence on the stated typed domain. Tool: MAYBE. CRC tool result MAYBE; separate termination indicator no; the parent transcript audit reports locally-confluent text for CRC YES only; sort-decreasing success, sufficient completeness, operational termination, Church-Rosser conditions, and global CTRS confluence unverified here.

Proof: At zero $init_ returns empty; at nonzero it computes the unique predecessor and init_ prepends predecessor n-1 to its recursive list of earlier naturals. Zero and nonzero are exclusive, so induction gives one sequence. Normalization/joinability: Every recursive call consumes a strict finite list tail; closed subcalls terminate by length induction.

Dependencies: unique parsing of declared source constructors and finite ground inputs; equality and arithmetic tests have classical deterministic results; otherwise excludes every preceding feasible clause; natural subtraction is single-valued; induction on input natural.

Original member mappings and rule clauses:

- `$init_` → `$init_` (exact) at `sweeps/remeasure-69145b19/spec-69145b19/0-aux/0.0-stdlib.spectec:178`. All its source clauses: L178 def $init_(0) = eps | L179 def $init_(n) = n' :: $init_(n') -- if n =/= 0 -- if n' = $(n - 1)

Overlap and joinability: The disjoint or complementary cases above give the same result for any two feasible source derivations; no nonjoinable source-result peak remains under the stated domain and resolved dependencies.

## $int_of_integerValue

Verdict: **UNKNOWN**, for closed ground source-call confluence on the stated typed domain. Tool: MAYBE. CRC tool result MAYBE; separate termination indicator no; the parent transcript audit reports locally-confluent text for CRC YES only; sort-decreasing success, sufficient completeness, operational termination, Church-Rosser conditions, and global CTRS confluence unverified here.

Local argument: The D, S, W and V integer-value constructors are distinct. Each branch either projects its stored integer or applies bitstr_to_int once; assuming that builtin is functional, a single input cannot choose different integer results. Local head/premise analysis does not complete a source result uniqueness proof because $bitstr_to_int is a builtin declaration with no source rule proof in this batch.

Dependencies: unique parsing of declared source constructors and finite ground inputs; equality and arithmetic tests have classical deterministic results; otherwise excludes every preceding feasible clause; $bitstr_to_int is single-valued; UNRESOLVED: $bitstr_to_int is a builtin declaration with no source rule proof in this batch.

Original member mappings and rule clauses:

- `$int_of_integerValue` → `$int_of_integerValue` (exact) at `sweeps/remeasure-69145b19/spec-69145b19/2-static-runtime/2.1.2-value-aux.spectec:36`. All its source clauses: L36 def $int_of_integerValue(D i) = i | L37 def $int_of_integerValue(w S i) = $bitstr_to_int(w, i) | L38 def $int_of_integerValue(w W i) = i | L39 def $int_of_integerValue(_ '.' _ V i) = i

Overlap and joinability: No admissible same-input, two-result nonjoinable peak was constructed. The unresolved dependency prevents closing the source uniqueness argument; stuck inputs or distinct intermediate reducts do not establish FALSE.

## $invalidate_header

Verdict: **TRUE**, for closed ground source-call confluence on the stated typed domain. Tool: YES. CRC tool result YES; separate termination indicator yes; the parent transcript audit reports locally-confluent text for CRC YES only; sort-decreasing success, sufficient completeness, operational termination, Church-Rosser conditions, and global CTRS confluence unverified here.

Proof: The single HEADER clause replaces its unique validity flag with false and preserves the fields. Thus each member has at most one successful result. Normalization/joinability: The selected source branch has no recursive call; its projections, finite comprehensions, and resolved primitive operations normalize directly.

Dependencies: unique parsing of declared source constructors and finite ground inputs; equality and arithmetic tests have classical deterministic results; otherwise excludes every preceding feasible clause.

Original member mappings and rule clauses:

- `$invalidate_header` → `$invalidate_header` (exact) at `sweeps/remeasure-69145b19/spec-69145b19/2-static-runtime/2.1.2-value-aux.spectec:110`. All its source clauses: L110 def $invalidate_header(HEADER typeId `{ _ ';' fieldValue* `}) = HEADER typeId `{ false ';' fieldValue* `}

Overlap and joinability: The disjoint or complementary cases above give the same result for any two feasible source derivations; no nonjoinable source-result peak remains under the stated domain and resolved dependencies.

## $invalidate_headerUnion

Verdict: **TRUE**, for closed ground source-call confluence on the stated typed domain. Tool: YES. CRC tool result YES; separate termination indicator yes; the parent transcript audit reports locally-confluent text for CRC YES only; sort-decreasing success, sufficient completeness, operational termination, Church-Rosser conditions, and global CTRS confluence unverified here.

Proof: The HEADER_UNION clause maps invalidate_value pointwise over its finite fields. The grouped invalidate_value member has HEADER and HEADER_UNION alternatives with disjoint outer tags; each delegates to its corresponding unique invalidator. Thus each member has at most one successful result. Normalization/joinability: Each recursive invalidation reaches a proper nested field of a finite ground value; the value-tree size decreases.

Dependencies: unique parsing of declared source constructors and finite ground inputs; equality and arithmetic tests have classical deterministic results; otherwise excludes every preceding feasible clause; $invalidate_value is single-valued on each finite nested field; induction on finite value structure.

Original member mappings and rule clauses:

- `$invalidate_headerUnion` → `$invalidate_headerUnion` (exact) at `sweeps/remeasure-69145b19/spec-69145b19/2-static-runtime/2.1.2-value-aux.spectec:112`. All its source clauses: L112 def $invalidate_headerUnion(HEADER_UNION typeId `{ (value_field nameIR_field ';')* `}) = HEADER_UNION typeId `{ (value_field_invalidated nameIR_field ';')* `} -- if (value_field_invalidated = $invalidate_value(value_field))*
- `$invalidate_value` → `$invalidate_value` (exact) at `sweeps/remeasure-69145b19/spec-69145b19/2-static-runtime/2.1.2-value-aux.spectec:116`. All its source clauses: L116 def $invalidate_value(headerValue) = $invalidate_header(headerValue) | L118 def $invalidate_value(headerUnionValue) = $invalidate_headerUnion(headerUnionValue)

Overlap and joinability: The disjoint or complementary cases above give the same result for any two feasible source derivations; no nonjoinable source-result peak remains under the stated domain and resolved dependencies.

## $isValid_header

Verdict: **TRUE**, for closed ground source-call confluence on the stated typed domain. Tool: YES. CRC tool result YES; separate termination indicator yes; the parent transcript audit reports locally-confluent text for CRC YES only; sort-decreasing success, sufficient completeness, operational termination, Church-Rosser conditions, and global CTRS confluence unverified here.

Proof: The sole HEADER clause projects the fixed validity flag. Thus each member has at most one successful result. Normalization/joinability: The selected source branch has no recursive call; its projections, finite comprehensions, and resolved primitive operations normalize directly.

Dependencies: unique parsing of declared source constructors and finite ground inputs; equality and arithmetic tests have classical deterministic results; otherwise excludes every preceding feasible clause.

Original member mappings and rule clauses:

- `$isValid_header` → `$isValid_header` (exact) at `sweeps/remeasure-69145b19/spec-69145b19/2-static-runtime/2.1.2-value-aux.spectec:99`. All its source clauses: L99 def $isValid_header(headerValue) = b_valid -- if HEADER _ `{ b_valid ';' _ `} = headerValue

Overlap and joinability: The disjoint or complementary cases above give the same result for any two feasible source derivations; no nonjoinable source-result peak remains under the stated domain and resolved dependencies.

## $is_concrete_extern_object_prime_prime

Verdict: **TRUE**, for closed ground source-call confluence on the stated typed domain. Tool: YES. CRC tool result YES; separate termination indicator yes; the parent transcript audit reports locally-confluent text for CRC YES only; sort-decreasing success, sufficient completeness, operational termination, Church-Rosser conditions, and global CTRS confluence unverified here.

Proof: A concrete EXTERN_METHOD pattern returns true; the fallback returns false only otherwise. Constructor matching and the fallback cannot both derive, so the predicate is single-valued for any typed method definition. Normalization/joinability: The selected source branch has no recursive call; its projections, finite comprehensions, and resolved primitive operations normalize directly.

Dependencies: unique parsing of declared source constructors and finite ground inputs; equality and arithmetic tests have classical deterministic results; otherwise excludes every preceding feasible clause.

Original member mappings and rule clauses:

- `$is_concrete_extern_object_prime_prime` → `$is_concrete_extern_object''` (prime) at `sweeps/remeasure-69145b19/spec-69145b19/5-typing/5.06.1-typing-expression.spectec:1441`. All its source clauses: L1441 def $is_concrete_extern_object''( EXTERN_METHOD _ `< _ ',' _ `> `( _ `) ':' _) = true | L1444 def $is_concrete_extern_object''(externMethodTypeDefIR) = false -- otherwise

Overlap and joinability: The disjoint or complementary cases above give the same result for any two feasible source derivations; no nonjoinable source-result peak remains under the stated domain and resolved dependencies.

## $is_some_

Verdict: **TRUE**, for closed ground source-call confluence on the stated typed domain. Tool: YES. CRC tool result YES; separate termination indicator yes; the parent transcript audit reports locally-confluent text for CRC YES only; sort-decreasing success, sufficient completeness, operational termination, Church-Rosser conditions, and global CTRS confluence unverified here.

Proof: The optional input is either absent eps or a present value of its declared element sort. These constructors are disjoint; the two rules return their fixed Boolean or sequence results, respectively. Normalization/joinability: The selected source branch has no recursive call; its projections, finite comprehensions, and resolved primitive operations normalize directly.

Dependencies: unique parsing of declared source constructors and finite ground inputs; equality and arithmetic tests have classical deterministic results; otherwise excludes every preceding feasible clause.

Original member mappings and rule clauses:

- `$is_some_` → `$is_some_` (exact) at `sweeps/remeasure-69145b19/spec-69145b19/0-aux/0.0-stdlib.spectec:153`. All its source clauses: L153 def $is_some_<X>(eps) = false | L154 def $is_some_<X>(X) = true

Overlap and joinability: The disjoint or complementary cases above give the same result for any two feasible source derivations; no nonjoinable source-result peak remains under the stated domain and resolved dependencies.

## $ite_boolValue

Verdict: **TRUE**, for closed ground source-call confluence on the stated typed domain. Tool: YES. CRC tool result YES; separate termination indicator yes; the parent transcript audit reports locally-confluent text for CRC YES only; sort-decreasing success, sufficient completeness, operational termination, Church-Rosser conditions, and global CTRS confluence unverified here.

Proof: The $ite_boolValue specialization has exactly true and false Boolean heads. They are disjoint constructors and return the corresponding fixed argument without premises; every typed input has one branch and no root peak. Normalization/joinability: The selected source branch has no recursive call; its projections, finite comprehensions, and resolved primitive operations normalize directly.

Dependencies: unique parsing of declared source constructors and finite ground inputs; equality and arithmetic tests have classical deterministic results; otherwise excludes every preceding feasible clause.

Original member mappings and rule clauses:

- `$ite_boolValue` → `$ite` (specialized-prefix) at `sweeps/remeasure-69145b19/spec-69145b19/0-aux/0.0-stdlib.spectec:20`. All its source clauses: L20 def $ite<X>(true, X_t, X_f) = X_t | L21 def $ite<X>(false, X_t, X_f) = X_f

Overlap and joinability: The disjoint or complementary cases above give the same result for any two feasible source derivations; no nonjoinable source-result peak remains under the stated domain and resolved dependencies.

## $ite_callTargetMatch

Verdict: **TRUE**, for closed ground source-call confluence on the stated typed domain. Tool: YES. CRC tool result YES; separate termination indicator yes; the parent transcript audit reports locally-confluent text for CRC YES only; sort-decreasing success, sufficient completeness, operational termination, Church-Rosser conditions, and global CTRS confluence unverified here.

Proof: The $ite_callTargetMatch specialization has exactly true and false Boolean heads. They are disjoint constructors and return the corresponding fixed argument without premises; every typed input has one branch and no root peak. Normalization/joinability: The selected source branch has no recursive call; its projections, finite comprehensions, and resolved primitive operations normalize directly.

Dependencies: unique parsing of declared source constructors and finite ground inputs; equality and arithmetic tests have classical deterministic results; otherwise excludes every preceding feasible clause.

Original member mappings and rule clauses:

- `$ite_callTargetMatch` → `$ite` (specialized-prefix) at `sweeps/remeasure-69145b19/spec-69145b19/0-aux/0.0-stdlib.spectec:20`. All its source clauses: L20 def $ite<X>(true, X_t, X_f) = X_t | L21 def $ite<X>(false, X_t, X_f) = X_f

Overlap and joinability: The disjoint or complementary cases above give the same result for any two feasible source derivations; no nonjoinable source-result peak remains under the stated domain and resolved dependencies.

## $ite_controlPlaneNameIR

Verdict: **TRUE**, for closed ground source-call confluence on the stated typed domain. Tool: YES. CRC tool result YES; separate termination indicator yes; the parent transcript audit reports locally-confluent text for CRC YES only; sort-decreasing success, sufficient completeness, operational termination, Church-Rosser conditions, and global CTRS confluence unverified here.

Proof: The $ite_controlPlaneNameIR specialization has exactly true and false Boolean heads. They are disjoint constructors and return the corresponding fixed argument without premises; every typed input has one branch and no root peak. Normalization/joinability: The selected source branch has no recursive call; its projections, finite comprehensions, and resolved primitive operations normalize directly.

Dependencies: unique parsing of declared source constructors and finite ground inputs; equality and arithmetic tests have classical deterministic results; otherwise excludes every preceding feasible clause.

Original member mappings and rule clauses:

- `$ite_controlPlaneNameIR` → `$ite` (specialized-prefix) at `sweeps/remeasure-69145b19/spec-69145b19/0-aux/0.0-stdlib.spectec:20`. All its source clauses: L20 def $ite<X>(true, X_t, X_f) = X_t | L21 def $ite<X>(false, X_t, X_f) = X_f

Overlap and joinability: The disjoint or complementary cases above give the same result for any two feasible source derivations; no nonjoinable source-result peak remains under the stated domain and resolved dependencies.

## $ite_int

Verdict: **TRUE**, for closed ground source-call confluence on the stated typed domain. Tool: YES. CRC tool result YES; separate termination indicator yes; the parent transcript audit reports locally-confluent text for CRC YES only; sort-decreasing success, sufficient completeness, operational termination, Church-Rosser conditions, and global CTRS confluence unverified here.

Proof: The $ite_int specialization has exactly true and false Boolean heads. They are disjoint constructors and return the corresponding fixed argument without premises; every typed input has one branch and no root peak. Normalization/joinability: The selected source branch has no recursive call; its projections, finite comprehensions, and resolved primitive operations normalize directly.

Dependencies: unique parsing of declared source constructors and finite ground inputs; equality and arithmetic tests have classical deterministic results; otherwise excludes every preceding feasible clause.

Original member mappings and rule clauses:

- `$ite_int` → `$ite` (specialized-prefix) at `sweeps/remeasure-69145b19/spec-69145b19/0-aux/0.0-stdlib.spectec:20`. All its source clauses: L20 def $ite<X>(true, X_t, X_f) = X_t | L21 def $ite<X>(false, X_t, X_f) = X_f

Overlap and joinability: The disjoint or complementary cases above give the same result for any two feasible source derivations; no nonjoinable source-result peak remains under the stated domain and resolved dependencies.

## $ite_objectId_quest

Verdict: **TRUE**, for closed ground source-call confluence on the stated typed domain. Tool: YES. CRC tool result YES; separate termination indicator yes; the parent transcript audit reports locally-confluent text for CRC YES only; sort-decreasing success, sufficient completeness, operational termination, Church-Rosser conditions, and global CTRS confluence unverified here.

Proof: The $ite_objectId_quest specialization has exactly true and false Boolean heads. They are disjoint constructors and return the corresponding fixed argument without premises; every typed input has one branch and no root peak. Normalization/joinability: The selected source branch has no recursive call; its projections, finite comprehensions, and resolved primitive operations normalize directly.

Dependencies: unique parsing of declared source constructors and finite ground inputs; equality and arithmetic tests have classical deterministic results; otherwise excludes every preceding feasible clause.

Original member mappings and rule clauses:

- `$ite_objectId_quest` → `$ite` (specialized-prefix) at `sweeps/remeasure-69145b19/spec-69145b19/0-aux/0.0-stdlib.spectec:20`. All its source clauses: L20 def $ite<X>(true, X_t, X_f) = X_t | L21 def $ite<X>(false, X_t, X_f) = X_f

Overlap and joinability: The disjoint or complementary cases above give the same result for any two feasible source derivations; no nonjoinable source-result peak remains under the stated domain and resolved dependencies.

## $ite_object_quest

Verdict: **TRUE**, for closed ground source-call confluence on the stated typed domain. Tool: YES. CRC tool result YES; separate termination indicator yes; the parent transcript audit reports locally-confluent text for CRC YES only; sort-decreasing success, sufficient completeness, operational termination, Church-Rosser conditions, and global CTRS confluence unverified here.

Proof: The $ite_object_quest specialization has exactly true and false Boolean heads. They are disjoint constructors and return the corresponding fixed argument without premises; every typed input has one branch and no root peak. Normalization/joinability: The selected source branch has no recursive call; its projections, finite comprehensions, and resolved primitive operations normalize directly.

Dependencies: unique parsing of declared source constructors and finite ground inputs; equality and arithmetic tests have classical deterministic results; otherwise excludes every preceding feasible clause.

Original member mappings and rule clauses:

- `$ite_object_quest` → `$ite` (specialized-prefix) at `sweeps/remeasure-69145b19/spec-69145b19/0-aux/0.0-stdlib.spectec:20`. All its source clauses: L20 def $ite<X>(true, X_t, X_f) = X_t | L21 def $ite<X>(false, X_t, X_f) = X_f

Overlap and joinability: The disjoint or complementary cases above give the same result for any two feasible source derivations; no nonjoinable source-result peak remains under the stated domain and resolved dependencies.

## $ite_text

Verdict: **TRUE**, for closed ground source-call confluence on the stated typed domain. Tool: YES. CRC tool result YES; separate termination indicator yes; the parent transcript audit reports locally-confluent text for CRC YES only; sort-decreasing success, sufficient completeness, operational termination, Church-Rosser conditions, and global CTRS confluence unverified here.

Proof: The $ite_text specialization has exactly true and false Boolean heads. They are disjoint constructors and return the corresponding fixed argument without premises; every typed input has one branch and no root peak. Normalization/joinability: The selected source branch has no recursive call; its projections, finite comprehensions, and resolved primitive operations normalize directly.

Dependencies: unique parsing of declared source constructors and finite ground inputs; equality and arithmetic tests have classical deterministic results; otherwise excludes every preceding feasible clause.

Original member mappings and rule clauses:

- `$ite_text` → `$ite` (specialized-prefix) at `sweeps/remeasure-69145b19/spec-69145b19/0-aux/0.0-stdlib.spectec:20`. All its source clauses: L20 def $ite<X>(true, X_t, X_f) = X_t | L21 def $ite<X>(false, X_t, X_f) = X_f

Overlap and joinability: The disjoint or complementary cases above give the same result for any two feasible source derivations; no nonjoinable source-result peak remains under the stated domain and resolved dependencies.

## $join_text

Verdict: **TRUE**, for closed ground source-call confluence on the stated typed domain. Tool: MAYBE. CRC tool result MAYBE; separate termination indicator yes; the parent transcript audit reports locally-confluent text for CRC YES only; sort-decreasing success, sufficient completeness, operational termination, Church-Rosser conditions, and global CTRS confluence unverified here.

Proof: The text sequence has exactly three disjoint length classes: zero, one and at least two. The first two return fixed text; the last inserts one separator after the head and recurses on a shorter nonempty tail. Induction gives one joined text. Normalization/joinability: Every recursive call consumes a strict finite list tail; closed subcalls terminate by length induction.

Dependencies: unique parsing of declared source constructors and finite ground inputs; equality and arithmetic tests have classical deterministic results; otherwise excludes every preceding feasible clause; text concatenation is single-valued; induction on list length.

Original member mappings and rule clauses:

- `$join_text` → `$join_text` (exact) at `sweeps/remeasure-69145b19/spec-69145b19/0-aux/0.0-stdlib.spectec:64`. All its source clauses: L64 def $join_text(eps, t_sep) = "" | L65 def $join_text([ t_h ], t_sep) = t_h | L66 def $join_text(t_h1 :: t_h2 :: t_t*, t_sep) = t_h1 ++ t_sep ++ $join_text(t_h2 :: t_t*, t_sep)

Overlap and joinability: The disjoint or complementary cases above give the same result for any two feasible source derivations; no nonjoinable source-result peak remains under the stated domain and resolved dependencies.

## $modulo

Verdict: **TRUE**, for closed ground source-call confluence on the stated typed domain. Tool: YES. CRC tool result YES; separate termination indicator yes; the parent transcript audit reports locally-confluent text for CRC YES only; sort-decreasing success, sufficient completeness, operational termination, Church-Rosser conditions, and global CTRS confluence unverified here.

Proof: The divisor is either zero, yielding absent, or nonzero, yielding one arithmetic remainder; the tests are complements. No same-input divergent answer is feasible. Normalization/joinability: The selected source branch has no recursive call; its projections, finite comprehensions, and resolved primitive operations normalize directly.

Dependencies: unique parsing of declared source constructors and finite ground inputs; equality and arithmetic tests have classical deterministic results; otherwise excludes every preceding feasible clause; integer remainder is single-valued.

Original member mappings and rule clauses:

- `$modulo` → `$modulo` (exact) at `sweeps/remeasure-69145b19/spec-69145b19/0-aux/0.2-example.spectec:4`. All its source clauses: L4 def $modulo(n_a, n_b) = $(n_a \ n_b) -- if n_b =/= 0 | L6 def $modulo(n_a, n_b) = eps -- if n_b = 0

Overlap and joinability: The disjoint or complementary cases above give the same result for any two feasible source derivations; no nonjoinable source-result peak remains under the stated domain and resolved dependencies.

## $modulo_42

Verdict: **TRUE**, for closed ground source-call confluence on the stated typed domain. Tool: MAYBE. CRC tool result MAYBE; separate termination indicator yes; the parent transcript audit reports locally-confluent text for CRC YES only; sort-decreasing success, sufficient completeness, operational termination, Church-Rosser conditions, and global CTRS confluence unverified here.

Proof: The only rule invokes modulo with the fixed nonzero divisor 42; its single result binds the output. No same-input divergent answer is feasible. Normalization/joinability: The only helper is modulo on fixed divisor 42, whose nonzero arithmetic branch has no recursion.

Dependencies: unique parsing of declared source constructors and finite ground inputs; equality and arithmetic tests have classical deterministic results; otherwise excludes every preceding feasible clause; integer remainder is single-valued; $modulo is single-valued for the fixed nonzero divisor.

Original member mappings and rule clauses:

- `$modulo_42` → `$modulo_42` (exact) at `sweeps/remeasure-69145b19/spec-69145b19/0-aux/0.2-example.spectec:12`. All its source clauses: L12 def $modulo_42(n) = n_result -- if n_result = $modulo(n, 42)

Overlap and joinability: The disjoint or complementary cases above give the same result for any two feasible source derivations; no nonjoinable source-result peak remains under the stated domain and resolved dependencies.

## $name_annotation_opt

Verdict: **TRUE**, for closed ground source-call confluence on the stated typed domain. Tool: MAYBE. CRC tool result MAYBE; separate termination indicator yes; the parent transcript audit reports locally-confluent text for CRC YES only; sort-decreasing success, sufficient completeness, operational termination, Church-Rosser conditions, and global CTRS confluence unverified here.

Proof: The named annotation case requires a matching 'name' token and quoted text. The eps fallback applies only otherwise, so it cannot overlap a successful extraction. Unique token parsing and $name give one option result. Normalization/joinability: The selected source branch has no recursive call; its projections, finite comprehensions, and resolved primitive operations normalize directly. Dependency closure: $name has ten disjoint, nonrecursive constructor clauses: _ID and _TID project text, and eight distinct keywords return fixed spellings. Thus this dependency terminates with one normal form on every typed name.

Dependencies: unique parsing of declared source constructors and finite ground inputs; equality and arithmetic tests have classical deterministic results; otherwise excludes every preceding feasible clause; $name is single-valued; $name has ten disjoint, nonrecursive constructor clauses: _ID and _TID project text, and eight distinct keywords return fixed spellings. Thus this dependency terminates with one normal form on every typed name..

Original member mappings and rule clauses:

- `$name_annotation_opt` → `$name_annotation_opt` (exact) at `sweeps/remeasure-69145b19/spec-69145b19/4-p4-ir/4.3-annotation.spectec:18`. All its source clauses: L18 def $name_annotation_opt('@' name `( annotationBody `)) = text -- if "name" = $name(name) -- if _EMPTY annotationToken = annotationBody -- if '"' text '"' = annotationToken | L22 def $name_annotation_opt(annotation) = eps -- otherwise

Dependency closure: $name has ten disjoint, nonrecursive constructor clauses: _ID and _TID project text, and eight distinct keywords return fixed spellings. Thus this dependency terminates with one normal form on every typed name. Sources: `sweeps/remeasure-69145b19/spec-69145b19/2-static-runtime/2.0-domain.spectec:17`, `sweeps/remeasure-69145b19/spec-69145b19/2-static-runtime/2.0-domain.spectec:18`, `sweeps/remeasure-69145b19/spec-69145b19/2-static-runtime/2.0-domain.spectec:19`, `sweeps/remeasure-69145b19/spec-69145b19/2-static-runtime/2.0-domain.spectec:20`, `sweeps/remeasure-69145b19/spec-69145b19/2-static-runtime/2.0-domain.spectec:21`, `sweeps/remeasure-69145b19/spec-69145b19/2-static-runtime/2.0-domain.spectec:22`, `sweeps/remeasure-69145b19/spec-69145b19/2-static-runtime/2.0-domain.spectec:23`, `sweeps/remeasure-69145b19/spec-69145b19/2-static-runtime/2.0-domain.spectec:24`, `sweeps/remeasure-69145b19/spec-69145b19/2-static-runtime/2.0-domain.spectec:25`, `sweeps/remeasure-69145b19/spec-69145b19/2-static-runtime/2.0-domain.spectec:26`.

Overlap and joinability: The disjoint or complementary cases above give the same result for any two feasible source derivations; no nonjoinable source-result peak remains under the stated domain and resolved dependencies.

## $nat_of_integerValue

Verdict: **UNKNOWN**, for closed ground source-call confluence on the stated typed domain. Tool: MAYBE. CRC tool result MAYBE; separate termination indicator no; the parent transcript audit reports locally-confluent text for CRC YES only; sort-decreasing success, sufficient completeness, operational termination, Church-Rosser conditions, and global CTRS confluence unverified here.

Local argument: If int_of_integerValue yields a natural, the first clause returns that unique n; otherwise returns absent. The otherwise guard excludes overlap, including negative integer representations. Local head/premise analysis does not complete a source result uniqueness proof because $int_of_integerValue depends on unproved $bitstr_to_int.

Dependencies: unique parsing of declared source constructors and finite ground inputs; equality and arithmetic tests have classical deterministic results; otherwise excludes every preceding feasible clause; $int_of_integerValue is single-valued; integer-to-natural membership is unambiguous; UNRESOLVED: $int_of_integerValue depends on unproved $bitstr_to_int.

Original member mappings and rule clauses:

- `$nat_of_integerValue` → `$nat_of_integerValue` (exact) at `sweeps/remeasure-69145b19/spec-69145b19/2-static-runtime/2.1.2-value-aux.spectec:44`. All its source clauses: L44 def $nat_of_integerValue(integerValue) = n -- if n = $int_of_integerValue(integerValue) | L46 def $nat_of_integerValue(integerValue) = eps -- otherwise

Overlap and joinability: No admissible same-input, two-result nonjoinable peak was constructed. The unresolved dependency prevents closing the source uniqueness argument; stuck inputs or distinct intermediate reducts do not establish FALSE.

## $opt_as_seq__nameIR

Verdict: **TRUE**, for closed ground source-call confluence on the stated typed domain. Tool: YES. CRC tool result YES; separate termination indicator yes; the parent transcript audit reports locally-confluent text for CRC YES only; sort-decreasing success, sufficient completeness, operational termination, Church-Rosser conditions, and global CTRS confluence unverified here.

Proof: The optional input is either absent eps or a present value of its declared element sort. These constructors are disjoint; the two rules return their fixed Boolean or sequence results, respectively. Normalization/joinability: The selected source branch has no recursive call; its projections, finite comprehensions, and resolved primitive operations normalize directly.

Dependencies: unique parsing of declared source constructors and finite ground inputs; equality and arithmetic tests have classical deterministic results; otherwise excludes every preceding feasible clause.

Original member mappings and rule clauses:

- `$opt_as_seq__nameIR` → `$opt_as_seq_` (specialized-prefix) at `sweeps/remeasure-69145b19/spec-69145b19/0-aux/0.0-stdlib.spectec:157`. All its source clauses: L157 def $opt_as_seq_<X>(eps) = eps | L158 def $opt_as_seq_<X>(X) = [ X ]

Overlap and joinability: The disjoint or complementary cases above give the same result for any two feasible source derivations; no nonjoinable source-result peak remains under the stated domain and resolved dependencies.

## $opt_as_seq__tableMatch

Verdict: **TRUE**, for closed ground source-call confluence on the stated typed domain. Tool: YES. CRC tool result YES; separate termination indicator yes; the parent transcript audit reports locally-confluent text for CRC YES only; sort-decreasing success, sufficient completeness, operational termination, Church-Rosser conditions, and global CTRS confluence unverified here.

Proof: The optional input is either absent eps or a present value of its declared element sort. These constructors are disjoint; the two rules return their fixed Boolean or sequence results, respectively. Normalization/joinability: The selected source branch has no recursive call; its projections, finite comprehensions, and resolved primitive operations normalize directly.

Dependencies: unique parsing of declared source constructors and finite ground inputs; equality and arithmetic tests have classical deterministic results; otherwise excludes every preceding feasible clause.

Original member mappings and rule clauses:

- `$opt_as_seq__tableMatch` → `$opt_as_seq_` (specialized-prefix) at `sweeps/remeasure-69145b19/spec-69145b19/0-aux/0.0-stdlib.spectec:157`. All its source clauses: L157 def $opt_as_seq_<X>(eps) = eps | L158 def $opt_as_seq_<X>(X) = [ X ]

Overlap and joinability: The disjoint or complementary cases above give the same result for any two feasible source derivations; no nonjoinable source-result peak remains under the stated domain and resolved dependencies.

## $parameterListIR_of_actionTypeDefIR

Verdict: **TRUE**, for closed ground source-call confluence on the stated typed domain. Tool: YES. CRC tool result YES; separate termination indicator yes; the parent transcript audit reports locally-confluent text for CRC YES only; sort-decreasing success, sufficient completeness, operational termination, Church-Rosser conditions, and global CTRS confluence unverified here.

Proof: The sole $parameterListIR_of_actionTypeDefIR clause projects the unique parameter-list field of its declared callable constructor. No alternate feasible clause selects another list. Normalization/joinability: The selected source branch has no recursive call; its projections, finite comprehensions, and resolved primitive operations normalize directly.

Dependencies: unique parsing of declared source constructors and finite ground inputs; equality and arithmetic tests have classical deterministic results; otherwise excludes every preceding feasible clause.

Original member mappings and rule clauses:

- `$parameterListIR_of_actionTypeDefIR` → `$parameterListIR_of_actionTypeDefIR` (exact) at `sweeps/remeasure-69145b19/spec-69145b19/2-static-runtime/2.3.4-type-callable-def-aux.spectec:95`. All its source clauses: L95 def $parameterListIR_of_actionTypeDefIR(_ ACTION _ `( parameterIR* `)) = parameterIR*

Overlap and joinability: The disjoint or complementary cases above give the same result for any two feasible source derivations; no nonjoinable source-result peak remains under the stated domain and resolved dependencies.

## $parameterListIR_of_controlApplyMethodTypeIR

Verdict: **TRUE**, for closed ground source-call confluence on the stated typed domain. Tool: YES. CRC tool result YES; separate termination indicator yes; the parent transcript audit reports locally-confluent text for CRC YES only; sort-decreasing success, sufficient completeness, operational termination, Church-Rosser conditions, and global CTRS confluence unverified here.

Proof: The sole $parameterListIR_of_controlApplyMethodTypeIR clause projects the unique parameter-list field of its declared callable constructor. No alternate feasible clause selects another list. Normalization/joinability: The selected source branch has no recursive call; its projections, finite comprehensions, and resolved primitive operations normalize directly.

Dependencies: unique parsing of declared source constructors and finite ground inputs; equality and arithmetic tests have classical deterministic results; otherwise excludes every preceding feasible clause.

Original member mappings and rule clauses:

- `$parameterListIR_of_controlApplyMethodTypeIR` → `$parameterListIR_of_controlApplyMethodTypeIR` (exact) at `sweeps/remeasure-69145b19/spec-69145b19/2-static-runtime/2.3.4-type-callable-def-aux.spectec:148`. All its source clauses: L148 def $parameterListIR_of_controlApplyMethodTypeIR( CONTROL_APPLY `( parameterIR* `)) = parameterIR*

Overlap and joinability: The disjoint or complementary cases above give the same result for any two feasible source derivations; no nonjoinable source-result peak remains under the stated domain and resolved dependencies.

## $parameterListIR_of_definedFunctionTypeDefIR

Verdict: **TRUE**, for closed ground source-call confluence on the stated typed domain. Tool: YES. CRC tool result YES; separate termination indicator yes; the parent transcript audit reports locally-confluent text for CRC YES only; sort-decreasing success, sufficient completeness, operational termination, Church-Rosser conditions, and global CTRS confluence unverified here.

Proof: The sole $parameterListIR_of_definedFunctionTypeDefIR clause projects the unique parameter-list field of its declared callable constructor. No alternate feasible clause selects another list. Normalization/joinability: The selected source branch has no recursive call; its projections, finite comprehensions, and resolved primitive operations normalize directly.

Dependencies: unique parsing of declared source constructors and finite ground inputs; equality and arithmetic tests have classical deterministic results; otherwise excludes every preceding feasible clause.

Original member mappings and rule clauses:

- `$parameterListIR_of_definedFunctionTypeDefIR` → `$parameterListIR_of_definedFunctionTypeDefIR` (exact) at `sweeps/remeasure-69145b19/spec-69145b19/2-static-runtime/2.3.4-type-callable-def-aux.spectec:108`. All its source clauses: L108 def $parameterListIR_of_definedFunctionTypeDefIR( FUNCTION _ `< _ ',' _ `> `( parameterIR* `) ':' _) = parameterIR*

Overlap and joinability: The disjoint or complementary cases above give the same result for any two feasible source derivations; no nonjoinable source-result peak remains under the stated domain and resolved dependencies.

## $parameterListIR_of_externFunctionTypeDefIR

Verdict: **TRUE**, for closed ground source-call confluence on the stated typed domain. Tool: YES. CRC tool result YES; separate termination indicator yes; the parent transcript audit reports locally-confluent text for CRC YES only; sort-decreasing success, sufficient completeness, operational termination, Church-Rosser conditions, and global CTRS confluence unverified here.

Proof: The sole $parameterListIR_of_externFunctionTypeDefIR clause projects the unique parameter-list field of its declared callable constructor. No alternate feasible clause selects another list. Normalization/joinability: The selected source branch has no recursive call; its projections, finite comprehensions, and resolved primitive operations normalize directly.

Dependencies: unique parsing of declared source constructors and finite ground inputs; equality and arithmetic tests have classical deterministic results; otherwise excludes every preceding feasible clause.

Original member mappings and rule clauses:

- `$parameterListIR_of_externFunctionTypeDefIR` → `$parameterListIR_of_externFunctionTypeDefIR` (exact) at `sweeps/remeasure-69145b19/spec-69145b19/2-static-runtime/2.3.4-type-callable-def-aux.spectec:114`. All its source clauses: L114 def $parameterListIR_of_externFunctionTypeDefIR( EXTERN_FUNCTION _ `< _ ',' _ `> `( parameterIR* `) ':' _) = parameterIR*

Overlap and joinability: The disjoint or complementary cases above give the same result for any two feasible source derivations; no nonjoinable source-result peak remains under the stated domain and resolved dependencies.

## $parameterListIR_of_externMethodTypeDefIR

Verdict: **TRUE**, for closed ground source-call confluence on the stated typed domain. Tool: YES. CRC tool result YES; separate termination indicator yes; the parent transcript audit reports locally-confluent text for CRC YES only; sort-decreasing success, sufficient completeness, operational termination, Church-Rosser conditions, and global CTRS confluence unverified here.

Proof: The ordinary EXTERN_METHOD and EXTERN_METHOD ABSTRACT syntax forms are distinct and both project their sole parameter-list field. No alternate feasible clause selects another list. Normalization/joinability: The selected source branch has no recursive call; its projections, finite comprehensions, and resolved primitive operations normalize directly.

Dependencies: unique parsing of declared source constructors and finite ground inputs; equality and arithmetic tests have classical deterministic results; otherwise excludes every preceding feasible clause.

Original member mappings and rule clauses:

- `$parameterListIR_of_externMethodTypeDefIR` → `$parameterListIR_of_externMethodTypeDefIR` (exact) at `sweeps/remeasure-69145b19/spec-69145b19/2-static-runtime/2.3.4-type-callable-def-aux.spectec:133`. All its source clauses: L133 def $parameterListIR_of_externMethodTypeDefIR( EXTERN_METHOD _ `< _ ',' _ `> `( parameterIR* `) ':' _) = parameterIR* | L136 def $parameterListIR_of_externMethodTypeDefIR( EXTERN_METHOD ABSTRACT _ `< _ ',' _ `> `( parameterIR* `) ':' _) = parameterIR*

Overlap and joinability: The disjoint or complementary cases above give the same result for any two feasible source derivations; no nonjoinable source-result peak remains under the stated domain and resolved dependencies.

## $parameterListIR_of_parserApplyMethodTypeIR

Verdict: **TRUE**, for closed ground source-call confluence on the stated typed domain. Tool: YES. CRC tool result YES; separate termination indicator yes; the parent transcript audit reports locally-confluent text for CRC YES only; sort-decreasing success, sufficient completeness, operational termination, Church-Rosser conditions, and global CTRS confluence unverified here.

Proof: The sole $parameterListIR_of_parserApplyMethodTypeIR clause projects the unique parameter-list field of its declared callable constructor. No alternate feasible clause selects another list. Normalization/joinability: The selected source branch has no recursive call; its projections, finite comprehensions, and resolved primitive operations normalize directly.

Dependencies: unique parsing of declared source constructors and finite ground inputs; equality and arithmetic tests have classical deterministic results; otherwise excludes every preceding feasible clause.

Original member mappings and rule clauses:

- `$parameterListIR_of_parserApplyMethodTypeIR` → `$parameterListIR_of_parserApplyMethodTypeIR` (exact) at `sweeps/remeasure-69145b19/spec-69145b19/2-static-runtime/2.3.4-type-callable-def-aux.spectec:142`. All its source clauses: L142 def $parameterListIR_of_parserApplyMethodTypeIR( PARSER_APPLY `( parameterIR* `)) = parameterIR*

Overlap and joinability: The disjoint or complementary cases above give the same result for any two feasible source derivations; no nonjoinable source-result peak remains under the stated domain and resolved dependencies.

## $parameterListIR_of_tableApplyMethodTypeDefIR

Verdict: **TRUE**, for closed ground source-call confluence on the stated typed domain. Tool: YES. CRC tool result YES; separate termination indicator yes; the parent transcript audit reports locally-confluent text for CRC YES only; sort-decreasing success, sufficient completeness, operational termination, Church-Rosser conditions, and global CTRS confluence unverified here.

Proof: The only TABLE_APPLY rule returns eps, independent of the input's other fields. No alternate feasible clause selects another list. Normalization/joinability: The selected source branch has no recursive call; its projections, finite comprehensions, and resolved primitive operations normalize directly.

Dependencies: unique parsing of declared source constructors and finite ground inputs; equality and arithmetic tests have classical deterministic results; otherwise excludes every preceding feasible clause.

Original member mappings and rule clauses:

- `$parameterListIR_of_tableApplyMethodTypeDefIR` → `$parameterListIR_of_tableApplyMethodTypeDefIR` (exact) at `sweeps/remeasure-69145b19/spec-69145b19/2-static-runtime/2.3.4-type-callable-def-aux.spectec:154`. All its source clauses: L154 def $parameterListIR_of_tableApplyMethodTypeDefIR(tableApplyMethodTypeIR) = eps

Overlap and joinability: The disjoint or complementary cases above give the same result for any two feasible source derivations; no nonjoinable source-result peak remains under the stated domain and resolved dependencies.

## $prefixedNonTypeName

Verdict: **TRUE**, for closed ground source-call confluence on the stated typed domain. Tool: YES. CRC tool result YES; separate termination indicator yes; the parent transcript audit reports locally-confluent text for CRC YES only; sort-decreasing success, sufficient completeness, operational termination, Church-Rosser conditions, and global CTRS confluence unverified here.

Proof: An unqualified non-type name and the explicitly prefixed _ID name are disjoint syntax forms; each projects the unique name into its corresponding tag. Consequently every feasible derivation has the same result. Normalization/joinability: The selected source branch has no recursive call; its projections, finite comprehensions, and resolved primitive operations normalize directly. Dependency closure: $name has ten disjoint, nonrecursive constructor clauses: _ID and _TID project text, and eight distinct keywords return fixed spellings. Thus this dependency terminates with one normal form on every typed name.

Dependencies: unique parsing of declared source constructors and finite ground inputs; equality and arithmetic tests have classical deterministic results; otherwise excludes every preceding feasible clause; $name is single-valued; $name has ten disjoint, nonrecursive constructor clauses: _ID and _TID project text, and eight distinct keywords return fixed spellings. Thus this dependency terminates with one normal form on every typed name..

Original member mappings and rule clauses:

- `$prefixedNonTypeName` → `$prefixedNonTypeName` (exact) at `sweeps/remeasure-69145b19/spec-69145b19/4-p4-ir/4.0-ir-syntax.spectec:11`. All its source clauses: L11 def $prefixedNonTypeName(nonTypeName) = _BARE $name(nonTypeName) | L12 def $prefixedNonTypeName(_ID '.' nonTypeName) = '.' $name(nonTypeName)

Dependency closure: $name has ten disjoint, nonrecursive constructor clauses: _ID and _TID project text, and eight distinct keywords return fixed spellings. Thus this dependency terminates with one normal form on every typed name. Sources: `sweeps/remeasure-69145b19/spec-69145b19/2-static-runtime/2.0-domain.spectec:17`, `sweeps/remeasure-69145b19/spec-69145b19/2-static-runtime/2.0-domain.spectec:18`, `sweeps/remeasure-69145b19/spec-69145b19/2-static-runtime/2.0-domain.spectec:19`, `sweeps/remeasure-69145b19/spec-69145b19/2-static-runtime/2.0-domain.spectec:20`, `sweeps/remeasure-69145b19/spec-69145b19/2-static-runtime/2.0-domain.spectec:21`, `sweeps/remeasure-69145b19/spec-69145b19/2-static-runtime/2.0-domain.spectec:22`, `sweeps/remeasure-69145b19/spec-69145b19/2-static-runtime/2.0-domain.spectec:23`, `sweeps/remeasure-69145b19/spec-69145b19/2-static-runtime/2.0-domain.spectec:24`, `sweeps/remeasure-69145b19/spec-69145b19/2-static-runtime/2.0-domain.spectec:25`, `sweeps/remeasure-69145b19/spec-69145b19/2-static-runtime/2.0-domain.spectec:26`.

Overlap and joinability: The disjoint or complementary cases above give the same result for any two feasible source derivations; no nonjoinable source-result peak remains under the stated domain and resolved dependencies.

## $prefixedTypeName

Verdict: **TRUE**, for closed ground source-call confluence on the stated typed domain. Tool: YES. CRC tool result YES; separate termination indicator yes; the parent transcript audit reports locally-confluent text for CRC YES only; sort-decreasing success, sufficient completeness, operational termination, Church-Rosser conditions, and global CTRS confluence unverified here.

Proof: An unqualified type name and the explicitly prefixed _TID name are disjoint syntax forms; each projects the unique name into its corresponding tag. Consequently every feasible derivation has the same result. Normalization/joinability: The selected source branch has no recursive call; its projections, finite comprehensions, and resolved primitive operations normalize directly. Dependency closure: $name has ten disjoint, nonrecursive constructor clauses: _ID and _TID project text, and eight distinct keywords return fixed spellings. Thus this dependency terminates with one normal form on every typed name.

Dependencies: unique parsing of declared source constructors and finite ground inputs; equality and arithmetic tests have classical deterministic results; otherwise excludes every preceding feasible clause; $name is single-valued; $name has ten disjoint, nonrecursive constructor clauses: _ID and _TID project text, and eight distinct keywords return fixed spellings. Thus this dependency terminates with one normal form on every typed name..

Original member mappings and rule clauses:

- `$prefixedTypeName` → `$prefixedTypeName` (exact) at `sweeps/remeasure-69145b19/spec-69145b19/4-p4-ir/4.0-ir-syntax.spectec:16`. All its source clauses: L16 def $prefixedTypeName(typeName) = _BARE $name(typeName) | L17 def $prefixedTypeName(_TID '.' typeName) = '.' $name(typeName)

Dependency closure: $name has ten disjoint, nonrecursive constructor clauses: _ID and _TID project text, and eight distinct keywords return fixed spellings. Thus this dependency terminates with one normal form on every typed name. Sources: `sweeps/remeasure-69145b19/spec-69145b19/2-static-runtime/2.0-domain.spectec:17`, `sweeps/remeasure-69145b19/spec-69145b19/2-static-runtime/2.0-domain.spectec:18`, `sweeps/remeasure-69145b19/spec-69145b19/2-static-runtime/2.0-domain.spectec:19`, `sweeps/remeasure-69145b19/spec-69145b19/2-static-runtime/2.0-domain.spectec:20`, `sweeps/remeasure-69145b19/spec-69145b19/2-static-runtime/2.0-domain.spectec:21`, `sweeps/remeasure-69145b19/spec-69145b19/2-static-runtime/2.0-domain.spectec:22`, `sweeps/remeasure-69145b19/spec-69145b19/2-static-runtime/2.0-domain.spectec:23`, `sweeps/remeasure-69145b19/spec-69145b19/2-static-runtime/2.0-domain.spectec:24`, `sweeps/remeasure-69145b19/spec-69145b19/2-static-runtime/2.0-domain.spectec:25`, `sweeps/remeasure-69145b19/spec-69145b19/2-static-runtime/2.0-domain.spectec:26`.

Overlap and joinability: The disjoint or complementary cases above give the same result for any two feasible source derivations; no nonjoinable source-result peak remains under the stated domain and resolved dependencies.

## $repeat__strict

Verdict: **TRUE**, for closed ground source-call confluence on the stated typed domain. Tool: YES. CRC tool result YES; separate termination indicator no; the parent transcript audit reports locally-confluent text for CRC YES only; sort-decreasing success, sufficient completeness, operational termination, Church-Rosser conditions, and global CTRS confluence unverified here.

Proof: At zero $repeat__strict returns empty; at nonzero it computes the unique predecessor and $repeat__strict prepends the fixed input element to its recursive list of copies. Zero and nonzero are exclusive, so induction gives one sequence. Normalization/joinability: Every recursive call consumes a strict finite list tail; closed subcalls terminate by length induction.

Dependencies: unique parsing of declared source constructors and finite ground inputs; equality and arithmetic tests have classical deterministic results; otherwise excludes every preceding feasible clause; natural subtraction is single-valued; induction on input natural.

Original member mappings and rule clauses:

- `$repeat__strict` → `$repeat_` (specialized-prefix) at `sweeps/remeasure-69145b19/spec-69145b19/0-aux/0.0-stdlib.spectec:185`. All its source clauses: L185 def $repeat_<X>(X, 0) = eps | L186 def $repeat_<X>(X, n) = X ++ $repeat_<X>(X, n') -- if n =/= 0 -- if n' = $(n - 1)

Overlap and joinability: The disjoint or complementary cases above give the same result for any two feasible source derivations; no nonjoinable source-result peak remains under the stated domain and resolved dependencies.

## $repeat__value

Verdict: **TRUE**, for closed ground source-call confluence on the stated typed domain. Tool: YES. CRC tool result YES; separate termination indicator no; the parent transcript audit reports locally-confluent text for CRC YES only; sort-decreasing success, sufficient completeness, operational termination, Church-Rosser conditions, and global CTRS confluence unverified here.

Proof: At zero $repeat__value returns empty; at nonzero it computes the unique predecessor and $repeat__value prepends the fixed input element to its recursive list of copies. Zero and nonzero are exclusive, so induction gives one sequence. Normalization/joinability: Every recursive call consumes a strict finite list tail; closed subcalls terminate by length induction.

Dependencies: unique parsing of declared source constructors and finite ground inputs; equality and arithmetic tests have classical deterministic results; otherwise excludes every preceding feasible clause; natural subtraction is single-valued; induction on input natural.

Original member mappings and rule clauses:

- `$repeat__value` → `$repeat_` (specialized-prefix) at `sweeps/remeasure-69145b19/spec-69145b19/0-aux/0.0-stdlib.spectec:185`. All its source clauses: L185 def $repeat_<X>(X, 0) = eps | L186 def $repeat_<X>(X, n) = X ++ $repeat_<X>(X, n') -- if n =/= 0 -- if n' = $(n - 1)

Overlap and joinability: The disjoint or complementary cases above give the same result for any two feasible source derivations; no nonjoinable source-result peak remains under the stated domain and resolved dependencies.

## $replace_text

Verdict: **TRUE**, for closed ground source-call confluence on the stated typed domain. Tool: YES. CRC tool result YES; separate termination indicator no; the parent transcript audit reports locally-confluent text for CRC YES only; sort-decreasing success, sufficient completeness, operational termination, Church-Rosser conditions, and global CTRS confluence unverified here.

Proof: The sole $replace_text wrapper calls $replace_text' with index 0 and the unique initial text length. A single-valued helper gives exactly one result. Normalization/joinability: The wrapper calls its prime helper once; that helper's fixed-bound index gap decreases on every recursive step.

Dependencies: unique parsing of declared source constructors and finite ground inputs; equality and arithmetic tests have classical deterministic results; otherwise excludes every preceding feasible clause; $replace_text' is single-valued.

Original member mappings and rule clauses:

- `$replace_text` → `$replace_text` (exact) at `sweeps/remeasure-69145b19/spec-69145b19/0-aux/0.0-stdlib.spectec:72`. All its source clauses: L72 def $replace_text(t, t_old, t_new) = $replace_text'(0, |t|, t, t_old, t_new)

Overlap and joinability: The disjoint or complementary cases above give the same result for any two feasible source derivations; no nonjoinable source-result peak remains under the stated domain and resolved dependencies.

## $replace_text_except

Verdict: **TRUE**, for closed ground source-call confluence on the stated typed domain. Tool: YES. CRC tool result YES; separate termination indicator no; the parent transcript audit reports locally-confluent text for CRC YES only; sort-decreasing success, sufficient completeness, operational termination, Church-Rosser conditions, and global CTRS confluence unverified here.

Proof: The sole $replace_text_except wrapper calls $replace_text_except' with index 0 and the unique initial text length. A single-valued helper gives exactly one result. Normalization/joinability: The wrapper calls its prime helper once; that helper's fixed-bound index gap decreases on every recursive step.

Dependencies: unique parsing of declared source constructors and finite ground inputs; equality and arithmetic tests have classical deterministic results; otherwise excludes every preceding feasible clause; $replace_text_except' is single-valued.

Original member mappings and rule clauses:

- `$replace_text_except` → `$replace_text_except` (exact) at `sweeps/remeasure-69145b19/spec-69145b19/0-aux/0.0-stdlib.spectec:83`. All its source clauses: L83 def $replace_text_except(t, t_old, t_new) = $replace_text_except'(0, |t|, t, t_old, t_new)

Overlap and joinability: The disjoint or complementary cases above give the same result for any two feasible source derivations; no nonjoinable source-result peak remains under the stated domain and resolved dependencies.

## $replace_text_except_prime

Verdict: **TRUE**, for closed ground source-call confluence on the stated typed domain. Tool: YES. CRC tool result YES; separate termination indicator no; the parent transcript audit reports locally-confluent text for CRC YES only; sort-decreasing success, sufficient completeness, operational termination, Church-Rosser conditions, and global CTRS confluence unverified here.

Proof: For $replace_text_except_prime, the base n=n_len returns the current text; the step requires n<n_len and thus cannot overlap the base. Its fixed ite test replaces a nonmatching indexed character, then increments the index. Unique indexing, text update and induction on n_len-n give one result on valid indices. Out-of-range indices may be stuck but never branch. Normalization/joinability: The fixed bound n_len is never increased and the recursive index grows by one; the nonnegative gap n_len-n decreases.

Dependencies: unique parsing of declared source constructors and finite ground inputs; equality and arithmetic tests have classical deterministic results; otherwise excludes every preceding feasible clause; text indexing/replacement is single-valued; $ite<text> is single-valued; induction for 0 <= n <= n_len.

Original member mappings and rule clauses:

- `$replace_text_except_prime` → `$replace_text_except'` (prime) at `sweeps/remeasure-69145b19/spec-69145b19/0-aux/0.0-stdlib.spectec:85`. All its source clauses: L85 def $replace_text_except'(n_len, n_len, t, t_old, t_new) = t | L86 def $replace_text_except'(n, n_len, t, t_old, t_new) = $replace_text_except'($(n + 1), n_len, t_replaced, t_old, t_new) -- if $(n < n_len) -- if t_replaced = $ite<text>(t[n] = t_old, t, t[ [n] = t_new ])

Overlap and joinability: The disjoint or complementary cases above give the same result for any two feasible source derivations; no nonjoinable source-result peak remains under the stated domain and resolved dependencies.

## $replace_text_prime

Verdict: **TRUE**, for closed ground source-call confluence on the stated typed domain. Tool: YES. CRC tool result YES; separate termination indicator no; the parent transcript audit reports locally-confluent text for CRC YES only; sort-decreasing success, sufficient completeness, operational termination, Church-Rosser conditions, and global CTRS confluence unverified here.

Proof: For $replace_text_prime, the base n=n_len returns the current text; the step requires n<n_len and thus cannot overlap the base. Its fixed ite test replaces a matching indexed character, then increments the index. Unique indexing, text update and induction on n_len-n give one result on valid indices. Out-of-range indices may be stuck but never branch. Normalization/joinability: The fixed bound n_len is never increased and the recursive index grows by one; the nonnegative gap n_len-n decreases.

Dependencies: unique parsing of declared source constructors and finite ground inputs; equality and arithmetic tests have classical deterministic results; otherwise excludes every preceding feasible clause; text indexing/replacement is single-valued; $ite<text> is single-valued; induction for 0 <= n <= n_len.

Original member mappings and rule clauses:

- `$replace_text_prime` → `$replace_text'` (prime) at `sweeps/remeasure-69145b19/spec-69145b19/0-aux/0.0-stdlib.spectec:74`. All its source clauses: L74 def $replace_text'(n_len, n_len, t, t_old, t_new) = t | L75 def $replace_text'(n, n_len, t, t_old, t_new) = $replace_text'($(n + 1), n_len, t_replaced, t_old, t_new) -- if $(n < n_len) -- if t_replaced = $ite<text>(t[n] = t_old, t[ [n] = t_new ], t)

Overlap and joinability: The disjoint or complementary cases above give the same result for any two feasible source derivations; no nonjoinable source-result peak remains under the stated domain and resolved dependencies.

## $resolve_constraint

Verdict: **UNKNOWN**, for closed ground source-call confluence on the stated typed domain. Tool: MAYBE. CRC tool result MAYBE; separate termination indicator yes; the parent transcript audit reports locally-confluent text for CRC YES only; sort-decreasing success, sufficient completeness, operational termination, Church-Rosser conditions, and global CTRS confluence unverified here.

Local argument: The empty constraint returns empty. A cons entry has disjoint KNOWN AS and UNKNOWN constructors; KNOWN projects its type, while UNKNOWN requires one LAX lookup and supplies BOOL. In each feasible case recursion consumes the tail, so induction fixes the resulting map sequence. A STRICT or absent lookup can block an UNKNOWN entry but cannot yield another answer. Local head/premise analysis does not complete a source result uniqueness proof because $find_map is only shown deterministic on Map.Make values, while raw typed duplicate-key map pair sequences lack a checked normalization contract.

Dependencies: unique parsing of declared source constructors and finite ground inputs; equality and arithmetic tests have classical deterministic results; otherwise excludes every preceding feasible clause; $find_map is single-valued; induction on finite constraint sequence; UNRESOLVED: $find_map is only shown deterministic on Map.Make values, while raw typed duplicate-key map pair sequences lack a checked normalization contract.

Original member mappings and rule clauses:

- `$resolve_constraint` → `$resolve_constraint` (exact) at `sweeps/remeasure-69145b19/spec-69145b19/5-typing/5.15.2-typing-call-inference.spectec:297`. All its source clauses: L297 def $resolve_constraint(strictness, `{ eps `}) = `{ eps `} | L298 def $resolve_constraint(strictness, `{ (typeId_h ':' infer_h) :: (typeId_t ':' infer_t)* `}) = `{ (typeId_h ':' typeIR_h) :: (typeId_t ':' typeIR_t)* `} -- if KNOWN AS typeIR_h = infer_h -- if `{ (typeId_t ':' typeIR_t)* `} = $resolve_constraint(strictness, `{ (typeId_t ':' infer_t)* `}) | L303 def $resolve_constraint(strictness, `{ (typeId_h ':' infer_h) :: (typeId_t ':' infer_t)* `}) = `{ (typeId_h ':' BOOL) :: (typeId_t ':' typeIR_t)* `} -- if UNKNOWN = infer_h -- if $find_map<typeId, strict>(strictness, typeId_h) = LAX -- if `{ (typeId_t ':' typeIR_t)* `} = $resolve_constraint(strictness, `{ (typeId_t ':' infer_t)* `})

Overlap and joinability: No admissible same-input, two-result nonjoinable peak was constructed. The unresolved dependency prevents closing the source uniqueness argument; stuck inputs or distinct intermediate reducts do not establish FALSE.

## $starts_with

Verdict: **TRUE**, for closed ground source-call confluence on the stated typed domain. Tool: YES. CRC tool result YES; separate termination indicator yes; the parent transcript audit reports locally-confluent text for CRC YES only; sort-decreasing success, sufficient completeness, operational termination, Church-Rosser conditions, and global CTRS confluence unverified here.

Proof: The true $starts_with rule checks the length bound and equality of the prefix from index zero; false is guarded by otherwise. These choices are exclusive even when the candidate affix is longer than the text. Normalization/joinability: The selected source branch has no recursive call; its projections, finite comprehensions, and resolved primitive operations normalize directly.

Dependencies: unique parsing of declared source constructors and finite ground inputs; equality and arithmetic tests have classical deterministic results; otherwise excludes every preceding feasible clause; text length and slicing are single-valued.

Original member mappings and rule clauses:

- `$starts_with` → `$starts_with` (exact) at `sweeps/remeasure-69145b19/spec-69145b19/0-aux/0.0-stdlib.spectec:100`. All its source clauses: L100 def $starts_with(t, t_prefix) = true -- if $(|t_prefix| <= |t|) -- if t[0 : |t_prefix|] = t_prefix | L103 def $starts_with(t, t_prefix) = false -- otherwise

Overlap and joinability: The disjoint or complementary cases above give the same result for any two feasible source derivations; no nonjoinable source-result peak remains under the stated domain and resolved dependencies.

## $strip_prefix_rec

Verdict: **UNKNOWN**, for closed ground source-call confluence on the stated typed domain. Tool: YES. CRC tool result YES; separate termination indicator no; the parent transcript audit reports locally-confluent text for CRC YES only; sort-decreasing success, sufficient completeness, operational termination, Church-Rosser conditions, and global CTRS confluence unverified here.

Local argument: The recursive $strip_prefix_rec rule requires a nonempty affix and a true $starts_with result; otherwise returns the unchanged text only when that rule is infeasible. A faithful $strip_prefix removes the fixed nonempty affix, making the recursive text shorter. This is locally exclusive but the builtin is unresolved. Local head/premise analysis does not complete a source result uniqueness proof because $strip_prefix is a builtin declaration with no source rule proof in this batch.

Dependencies: unique parsing of declared source constructors and finite ground inputs; equality and arithmetic tests have classical deterministic results; otherwise excludes every preceding feasible clause; $starts_with is single-valued; $strip_prefix is single-valued and removes the stated affix; induction on text length; UNRESOLVED: $strip_prefix is a builtin declaration with no source rule proof in this batch.

Original member mappings and rule clauses:

- `$strip_prefix_rec` → `$strip_prefix_rec` (exact) at `sweeps/remeasure-69145b19/spec-69145b19/0-aux/0.0-stdlib.spectec:117`. All its source clauses: L117 def $strip_prefix_rec(t, t_prefix) = $strip_prefix_rec(t_stripped, t_prefix) -- if $(|t_prefix| > 0) -- if $starts_with(t, t_prefix) -- if t_stripped = $strip_prefix(t, t_prefix) | L122 def $strip_prefix_rec(t, t_prefix) = t -- otherwise

Overlap and joinability: No admissible same-input, two-result nonjoinable peak was constructed. The unresolved dependency prevents closing the source uniqueness argument; stuck inputs or distinct intermediate reducts do not establish FALSE.

## $strip_suffix_rec

Verdict: **UNKNOWN**, for closed ground source-call confluence on the stated typed domain. Tool: YES. CRC tool result YES; separate termination indicator no; the parent transcript audit reports locally-confluent text for CRC YES only; sort-decreasing success, sufficient completeness, operational termination, Church-Rosser conditions, and global CTRS confluence unverified here.

Local argument: The recursive $strip_suffix_rec rule requires a nonempty affix and a true $ends_with result; otherwise returns the unchanged text only when that rule is infeasible. A faithful $strip_suffix removes the fixed nonempty affix, making the recursive text shorter. This is locally exclusive but the builtin is unresolved. Local head/premise analysis does not complete a source result uniqueness proof because $strip_suffix is a builtin declaration with no source rule proof in this batch.

Dependencies: unique parsing of declared source constructors and finite ground inputs; equality and arithmetic tests have classical deterministic results; otherwise excludes every preceding feasible clause; $ends_with is single-valued; $strip_suffix is single-valued and removes the stated affix; induction on text length; UNRESOLVED: $strip_suffix is a builtin declaration with no source rule proof in this batch.

Original member mappings and rule clauses:

- `$strip_suffix_rec` → `$strip_suffix_rec` (exact) at `sweeps/remeasure-69145b19/spec-69145b19/0-aux/0.0-stdlib.spectec:127`. All its source clauses: L127 def $strip_suffix_rec(t, t_suffix) = $strip_suffix_rec(t_stripped, t_suffix) -- if $(|t_suffix| > 0) -- if $ends_with(t, t_suffix) -- if t_stripped = $strip_suffix(t, t_suffix) | L132 def $strip_suffix_rec(t, t_suffix) = t -- otherwise

Overlap and joinability: No admissible same-input, two-result nonjoinable peak was constructed. The unresolved dependency prevents closing the source uniqueness argument; stuck inputs or distinct intermediate reducts do not establish FALSE.

## $switchLabelIR_of_switchCaseIR

Verdict: **TRUE**, for closed ground source-call confluence on the stated typed domain. Tool: YES. CRC tool result YES; separate termination indicator yes; the parent transcript audit reports locally-confluent text for CRC YES only; sort-decreasing success, sufficient completeness, operational termination, Church-Rosser conditions, and global CTRS confluence unverified here.

Proof: The switch case with a block and the case without a block have distinct syntax; both project the fixed label. There is no feasible competing projection or nonjoinable peak. Normalization/joinability: The selected source branch has no recursive call; its projections, finite comprehensions, and resolved primitive operations normalize directly.

Dependencies: unique parsing of declared source constructors and finite ground inputs; equality and arithmetic tests have classical deterministic results; otherwise excludes every preceding feasible clause.

Original member mappings and rule clauses:

- `$switchLabelIR_of_switchCaseIR` → `$switchLabelIR_of_switchCaseIR` (exact) at `sweeps/remeasure-69145b19/spec-69145b19/4-p4-ir/4.0-ir-syntax.spectec:453`. All its source clauses: L453 def $switchLabelIR_of_switchCaseIR(switchLabelIR ':' _) = switchLabelIR | L454 def $switchLabelIR_of_switchCaseIR(switchLabelIR ':') = switchLabelIR

Overlap and joinability: The disjoint or complementary cases above give the same result for any two feasible source derivations; no nonjoinable source-result peak remains under the stated domain and resolved dependencies.

## $tableActionReferenceIR_of_tableActionIR

Verdict: **TRUE**, for closed ground source-call confluence on the stated typed domain. Tool: YES. CRC tool result YES; separate termination indicator yes; the parent transcript audit reports locally-confluent text for CRC YES only; sort-decreasing success, sufficient completeness, operational termination, Church-Rosser conditions, and global CTRS confluence unverified here.

Proof: The sole table-action pattern projects the one reference field. There is no feasible competing projection or nonjoinable peak. Normalization/joinability: The selected source branch has no recursive call; its projections, finite comprehensions, and resolved primitive operations normalize directly.

Dependencies: unique parsing of declared source constructors and finite ground inputs; equality and arithmetic tests have classical deterministic results; otherwise excludes every preceding feasible clause.

Original member mappings and rule clauses:

- `$tableActionReferenceIR_of_tableActionIR` → `$tableActionReferenceIR_of_tableActionIR` (exact) at `sweeps/remeasure-69145b19/spec-69145b19/4-p4-ir/4.0-ir-syntax.spectec:773`. All its source clauses: L773 def $tableActionReferenceIR_of_tableActionIR( _ tableActionReferenceIR '#' `( _ ',' _ `) ';') = tableActionReferenceIR

Overlap and joinability: The disjoint or complementary cases above give the same result for any two feasible source derivations; no nonjoinable source-result peak remains under the stated domain and resolved dependencies.

## $tableEntryPriorityOptIR_of_tableEntryIR

Verdict: **TRUE**, for closed ground source-call confluence on the stated typed domain. Tool: YES. CRC tool result YES; separate termination indicator yes; the parent transcript audit reports locally-confluent text for CRC YES only; sort-decreasing success, sufficient completeness, operational termination, Church-Rosser conditions, and global CTRS confluence unverified here.

Proof: The sole table-entry pattern binds the unique optional priority field. There is no feasible competing projection or nonjoinable peak. Normalization/joinability: The selected source branch has no recursive call; its projections, finite comprehensions, and resolved primitive operations normalize directly.

Dependencies: unique parsing of declared source constructors and finite ground inputs; equality and arithmetic tests have classical deterministic results; otherwise excludes every preceding feasible clause.

Original member mappings and rule clauses:

- `$tableEntryPriorityOptIR_of_tableEntryIR` → `$tableEntryPriorityOptIR_of_tableEntryIR` (exact) at `sweeps/remeasure-69145b19/spec-69145b19/4-p4-ir/4.0-ir-syntax.spectec:794`. All its source clauses: L794 def $tableEntryPriorityOptIR_of_tableEntryIR(tableEntryIR) = tableEntryPriorityOptIR -- if _ tableEntryPriorityOptIR _ ':' _ _ ';' = tableEntryIR

Overlap and joinability: The disjoint or complementary cases above give the same result for any two feasible source derivations; no nonjoinable source-result peak remains under the stated domain and resolved dependencies.

## $type_of_typedExpressionIR

Verdict: **TRUE**, for closed ground source-call confluence on the stated typed domain. Tool: YES. CRC tool result YES; separate termination indicator yes; the parent transcript audit reports locally-confluent text for CRC YES only; sort-decreasing success, sufficient completeness, operational termination, Church-Rosser conditions, and global CTRS confluence unverified here.

Proof: The one typed-expression pattern projects its unique type field. There is no feasible competing projection or nonjoinable peak. Normalization/joinability: The selected source branch has no recursive call; its projections, finite comprehensions, and resolved primitive operations normalize directly.

Dependencies: unique parsing of declared source constructors and finite ground inputs; equality and arithmetic tests have classical deterministic results; otherwise excludes every preceding feasible clause.

Original member mappings and rule clauses:

- `$type_of_typedExpressionIR` → `$type_of_typedExpressionIR` (exact) at `sweeps/remeasure-69145b19/spec-69145b19/4-p4-ir/4.0-ir-syntax.spectec:206`. All its source clauses: L206 def $type_of_typedExpressionIR(typedExpressionIR) = typeIR -- if _ '#' `( typeIR _ `) = typedExpressionIR

Overlap and joinability: The disjoint or complementary cases above give the same result for any two feasible source derivations; no nonjoinable source-result peak remains under the stated domain and resolved dependencies.

## $type_of_typedLvalueIR

Verdict: **TRUE**, for closed ground source-call confluence on the stated typed domain. Tool: YES. CRC tool result YES; separate termination indicator yes; the parent transcript audit reports locally-confluent text for CRC YES only; sort-decreasing success, sufficient completeness, operational termination, Church-Rosser conditions, and global CTRS confluence unverified here.

Proof: The one typed-lvalue pattern projects its unique type field. There is no feasible competing projection or nonjoinable peak. Normalization/joinability: The selected source branch has no recursive call; its projections, finite comprehensions, and resolved primitive operations normalize directly.

Dependencies: unique parsing of declared source constructors and finite ground inputs; equality and arithmetic tests have classical deterministic results; otherwise excludes every preceding feasible clause.

Original member mappings and rule clauses:

- `$type_of_typedLvalueIR` → `$type_of_typedLvalueIR` (exact) at `sweeps/remeasure-69145b19/spec-69145b19/4-p4-ir/4.0-ir-syntax.spectec:280`. All its source clauses: L280 def $type_of_typedLvalueIR(typedLvalueIR) = typeIR -- if _ '#' `( typeIR `) = typedLvalueIR

Overlap and joinability: The disjoint or complementary cases above give the same result for any two feasible source derivations; no nonjoinable source-result peak remains under the stated domain and resolved dependencies.

## $typedLvalueIR_as_typedExpressionIR

Verdict: **TRUE**, for closed ground source-call confluence on the stated typed domain. Tool: MAYBE. CRC tool result MAYBE; separate termination indicator yes; the parent transcript audit reports locally-confluent text for CRC YES only; sort-decreasing success, sufficient completeness, operational termination, Church-Rosser conditions, and global CTRS confluence unverified here.

Proof: Reference, member access, index, slice and plus-width lvalue constructors are distinct. The reference case is direct; each other case recursively converts the unique base lvalue and preserves its fixed index/member. Structural induction on the finite lvalue tree gives at most one expression option; an unconvertible base only blocks derivation. Normalization/joinability: Every recursive conversion reaches a proper base lvalue of the finite input tree.

Dependencies: unique parsing of declared source constructors and finite ground inputs; equality and arithmetic tests have classical deterministic results; otherwise excludes every preceding feasible clause; induction on finite typed-lvalue structure.

Original member mappings and rule clauses:

- `$typedLvalueIR_as_typedExpressionIR` → `$typedLvalueIR_as_typedExpressionIR` (exact) at `sweeps/remeasure-69145b19/spec-69145b19/4-p4-ir/4.0-ir-syntax.spectec:286`. All its source clauses: L286 def $typedLvalueIR_as_typedExpressionIR( referenceExpressionIR '#' `( typeIR `)) = referenceExpressionIR '#' `( typeIR DYN `) | L289 def $typedLvalueIR_as_typedExpressionIR( (typedLvalueIR '.' nameIR) '#' `( typeIR `)) = (typedExpressionIR '.' nameIR) '#' `( typeIR DYN `) -- if typedExpressionIR = $typedLvalueIR_as_typedExpressionIR(typedLvalueIR) | L294 def $typedLvalueIR_as_typedExpressionIR( (typedLvalueIR_base `[ typedExpressionIR_index `]) '#' `( typeIR `)) = (typedExpressionIR_base `[ typedExpressionIR_index `]) '#' `( typeIR DYN `) -- if typedExpressionIR_base = $typedLvalueIR_as_typedExpressionIR(typedLvalueIR_base) | L299 def $typedLvalueIR_as_typedExpressionIR( (typedLvalueIR_base `[ typedExpressionIR_hi ':' typedExpressionIR_lo `]) '#' `( typeIR `)) = (typedExpressionIR_base `[ typedExpressionIR_hi ':' typedExpressionIR_lo `]) '#' `( typeIR DYN `) -- if typedExpressionIR_base = $typedLvalueIR_as_typedExpressionIR(typedLvalueIR_base) | L304 def $typedLvalueIR_as_typedExpressionIR( (typedLvalueIR_base `[ typedExpressionIR_l '+:' typedExpressionIR_w `]) '#' `( typeIR `)) = (typedExpressionIR_base `[ typedExpressionIR_l '+:' typedExpressionIR_w `]) '#' `( typeIR DYN `) -- if typedExpressionIR_base = $typedLvalueIR_as_typedExpressionIR(typedLvalueIR_base)

Overlap and joinability: The disjoint or complementary cases above give the same result for any two feasible source derivations; no nonjoinable source-result peak remains under the stated domain and resolved dependencies.

## $update_fieldValue

Verdict: **TRUE**, for closed ground source-call confluence on the stated typed domain. Tool: YES. CRC tool result YES; separate termination indicator yes; the parent transcript audit reports locally-confluent text for CRC YES only; sort-decreasing success, sufficient completeness, operational termination, Church-Rosser conditions, and global CTRS confluence unverified here.

Proof: The empty field list returns empty. For a cons, head-name equality updates that first field and stops; inequality preserves the head and recurses on the tail. The complementary tests exclude overlap, and induction fixes the result. Normalization/joinability: Every recursive call consumes a strict finite list tail; closed subcalls terminate by length induction.

Dependencies: unique parsing of declared source constructors and finite ground inputs; equality and arithmetic tests have classical deterministic results; otherwise excludes every preceding feasible clause; name equality is single-valued; induction on field-list length.

Original member mappings and rule clauses:

- `$update_fieldValue` → `$update_fieldValue` (exact) at `sweeps/remeasure-69145b19/spec-69145b19/2-static-runtime/2.1.2-value-aux.spectec:55`. All its source clauses: L55 def $update_fieldValue(eps, nameIR, value) = eps | L57 def $update_fieldValue( (value_field_h nameIR_field_h ';') :: fieldValue_t*, nameIR, value) = (value nameIR ';') :: fieldValue_t* -- if nameIR_field_h = nameIR | L63 def $update_fieldValue( (value_field_h nameIR_field_h ';') :: fieldValue_t*, nameIR, value) = (value_field_h nameIR_field_h ';') :: $update_fieldValue(fieldValue_t*, nameIR, value) -- if nameIR_field_h =/= nameIR

Overlap and joinability: The disjoint or complementary cases above give the same result for any two feasible source derivations; no nonjoinable source-result peak remains under the stated domain and resolved dependencies.

## $update_headerUnion

Verdict: **TRUE**, for closed ground source-call confluence on the stated typed domain. Tool: YES. CRC tool result YES; separate termination indicator yes; the parent transcript audit reports locally-confluent text for CRC YES only; sort-decreasing success, sufficient completeness, operational termination, Church-Rosser conditions, and global CTRS confluence unverified here.

Proof: The empty field list returns empty. On a cons, equal field name preserves the head; unequal name permits a single HEADER decomposition, flips its validity to false, and recurses. Equality and inequality exclude overlap; a nonheader unequal field may be stuck but not ambiguous. Normalization/joinability: Every recursive call consumes a strict finite list tail; closed subcalls terminate by length induction.

Dependencies: unique parsing of declared source constructors and finite ground inputs; equality and arithmetic tests have classical deterministic results; otherwise excludes every preceding feasible clause; induction on field-list length.

Original member mappings and rule clauses:

- `$update_headerUnion` → `$update_headerUnion` (exact) at `sweeps/remeasure-69145b19/spec-69145b19/2-static-runtime/2.1.2-value-aux.spectec:76`. All its source clauses: L76 def $update_headerUnion(eps, nameIR) = eps | L77 def $update_headerUnion( (value_field_h nameIR_field_h ';') :: fieldValue_t*, nameIR) = (value_field_h nameIR_field_h ';') :: $update_headerUnion(fieldValue_t*, nameIR) -- if nameIR_field_h = nameIR | L82 def $update_headerUnion( (value_field_h nameIR_field_h ';') :: fieldValue_t*, nameIR) = (value_field_h_update nameIR_field_h ';') :: $update_headerUnion(fieldValue_t*, nameIR) -- if nameIR_field_h =/= nameIR -- if HEADER typeId `{ _ ';' fieldValue* `} = value_field_h -- if value_field_h_update = HEADER typeId `{ false ';' fieldValue* `}

Overlap and joinability: The disjoint or complementary cases above give the same result for any two feasible source derivations; no nonjoinable source-result peak remains under the stated domain and resolved dependencies.

## $width_of_integerTypeIR

Verdict: **TRUE**, for closed ground source-call confluence on the stated typed domain. Tool: YES. CRC tool result YES; separate termination indicator yes; the parent transcript audit reports locally-confluent text for CRC YES only; sort-decreasing success, sufficient completeness, operational termination, Church-Rosser conditions, and global CTRS confluence unverified here.

Proof: INT without width, INT with width, BIT and VARBIT are distinct integer-type forms. Each rule directly returns absent or the unique embedded width; no guards or recursive alternatives exist. Normalization/joinability: The selected source branch has no recursive call; its projections, finite comprehensions, and resolved primitive operations normalize directly.

Dependencies: unique parsing of declared source constructors and finite ground inputs; equality and arithmetic tests have classical deterministic results; otherwise excludes every preceding feasible clause.

Original member mappings and rule clauses:

- `$width_of_integerTypeIR` → `$width_of_integerTypeIR` (exact) at `sweeps/remeasure-69145b19/spec-69145b19/2-static-runtime/2.2.3-type-aux.spectec:28`. All its source clauses: L28 def $width_of_integerTypeIR(INT) = eps | L29 def $width_of_integerTypeIR(INT `< n `>) = n | L30 def $width_of_integerTypeIR(BIT `< n `>) = n | L31 def $width_of_integerTypeIR(VARBIT `< n `>) = n

Overlap and joinability: The disjoint or complementary cases above give the same result for any two feasible source derivations; no nonjoinable source-result peak remains under the stated domain and resolved dependencies.

## $write_value_field_from_bits_prime

Verdict: **UNKNOWN**, for closed ground source-call confluence on the stated typed domain. Tool: MAYBE. CRC tool result MAYBE; separate termination indicator no; the parent transcript audit reports locally-confluent text for CRC YES only; sort-decreasing success, sufficient completeness, operational termination, Church-Rosser conditions, and global CTRS confluence unverified here.

Local argument: All four mapped helper definitions were checked separately: write_value_from_bits' branches on disjoint value constructors (B, W, S, V, STRUCT, HEADER, enum, ARRAY, HEADER_STACK), with V width zero versus positive excluded by guards; write_values_from_bits' and write_value_fields_from_bits' split empty versus cons and thread the unique residual bits through strict tails; write_value_field_from_bits' has one field pattern and delegates once. Functional bit conversion and slicing plus structural induction on the value/list trees give one pair (updated value, residual bits) whenever feasible. Insufficient bits block a branch; they do not create a second result. Local head/premise analysis does not complete a source result uniqueness proof because bit conversion builtins have no source rule proofs in this batch.

Dependencies: unique parsing of declared source constructors and finite ground inputs; equality and arithmetic tests have classical deterministic results; otherwise excludes every preceding feasible clause; $int_to_bitstr, $bits_to_int_signed, $bits_to_int_unsigned are single-valued; bit-list slicing is single-valued; induction on finite value and field/list structure; UNRESOLVED: bit conversion builtins have no source rule proofs in this batch.

Original member mappings and rule clauses:

- `$write_value_field_from_bits_prime` → `$write_value_field_from_bits'` (prime) at `sweeps/remeasure-69145b19/spec-69145b19/2-static-runtime/2.1.2-value-aux.spectec:175`. All its source clauses: L175 def $write_value_field_from_bits'( value id ';', n_var, b*) = (value_updated id ';', b_rest*) -- if (value_updated, b_rest*) = $write_value_from_bits'(value, n_var, b*)
- `$write_value_fields_from_bits_prime` → `$write_value_fields_from_bits'` (prime) at `sweeps/remeasure-69145b19/spec-69145b19/2-static-runtime/2.1.2-value-aux.spectec:166`. All its source clauses: L166 def $write_value_fields_from_bits'(eps, n_var, b*) = (eps, b*) | L167 def $write_value_fields_from_bits'( fieldValue_h :: fieldValue_t*, n_var, b*) = (fieldValue_h_updated :: fieldValue_t_updated*, b_rest*) -- if (fieldValue_h_updated, b_t*) = $write_value_field_from_bits'(fieldValue_h, n_var, b*) -- if (fieldValue_t_updated*, b_rest*) = $write_value_fields_from_bits'(fieldValue_t*, n_var, b_t*)
- `$write_value_from_bits_prime` → `$write_value_from_bits'` (prime) at `sweeps/remeasure-69145b19/spec-69145b19/2-static-runtime/2.1.2-value-aux.spectec:135`. All its source clauses: L135 def $write_value_from_bits'(_B _, n_var, b_h :: b_t*) = (_B b_h, b_t*) | L136 def $write_value_from_bits'(w W _, n_var, b*) = (w W i, b_t*) -- if $(|b*| >= w) -- if b_h* = b*[0 : w] -- if n_t = $(|b*| - w) -- if b_t* = b*[w : n_t] -- if i = $int_to_bitstr(w, $bits_to_int_unsigned(b_h*)) | L142 def $write_value_from_bits'(w S _, n_var, b*) = (w S i, b_t*) -- if $(|b*| >= w) -- if b_h* = b*[0 : w] -- if n_t = $(|b*| - w) -- if b_t* = b*[w : n_t] -- if i = $int_to_bitstr(w, $bits_to_int_signed(b_h*)) | L148 def $write_value_from_bits'(n_max '.' _ V i, 0, b*) = (n_max '.' 0 V i, b*) | L149 def $write_value_from_bits'(n_max '.' _ V _, n_var, b*) = (n_max '.' n_var V i, b_t*) -- if $(n_var > 0) -- if $(|b*| >= n_var) -- if b_h* = b*[0 : n_var] -- if n_t = $(|b*| - n_var) -- if b_t* = b*[n_var : n_t] -- if i = $int_to_bitstr(n_var, $bits_to_int_signed(b_h*)) | L181 def $write_value_from_bits'( STRUCT typeId `{ fieldValue* `}, n_var, b*) = (STRUCT typeId `{ fieldValue_updated* `}, b_rest*) -- if (fieldValue_updated*, b_rest*) = $write_value_fields_from_bits'(fieldValue*, n_var, b*) | L186 def $write_value_from_bits'( HEADER typeId `{ _ ';' fieldValue* `}, n_var, b*) = (HEADER typeId `{ true ';' fieldValue_updated* `}, b_rest*) -- if (fieldValue_updated*, b_rest*) = $write_value_fields_from_bits'(fieldValue*, n_var, b*) | L192 def $write_value_from_bits'( typeId '.' nameIR '.' value, n_var, b*) = (typeId '.' "__UNSPECIFIED" '.' value_updated, b_rest*) -- if (value_updated, b_rest*) = $write_value_from_bits'(value, n_var, b*) | L197 def $write_value_from_bits'( ARRAY `[ value* `], n_var, b*) = (ARRAY `[ value_updated* `], b_rest*) -- if (value_updated*, b_rest*) = $write_values_from_bits'(value*, n_var, b*) | L202 def $write_value_from_bits'( HEADER_STACK `[ value* `( n_idx `) `], n_var, b*) = (HEADER_STACK `[ value_updated* `( n_idx `) `], b_rest*) -- if (value_updated*, b_rest*) = $write_values_from_bits'(value*, n_var, b*)
- `$write_values_from_bits_prime` → `$write_values_from_bits'` (prime) at `sweeps/remeasure-69145b19/spec-69145b19/2-static-runtime/2.1.2-value-aux.spectec:157`. All its source clauses: L157 def $write_values_from_bits'(eps, n_var, b*) = (eps, b*) | L158 def $write_values_from_bits'( value_h :: value_t*, n_var, b*) = (value_h_updated :: value_t_updated*, b_rest*) -- if (value_h_updated, b_t*) = $write_value_from_bits'(value_h, n_var, b*) -- if (value_t_updated*, b_rest*) = $write_values_from_bits'(value_t*, n_var, b_t*)

Overlap and joinability: No admissible same-input, two-result nonjoinable peak was constructed. The unresolved dependency prevents closing the source uniqueness argument; stuck inputs or distinct intermediate reducts do not establish FALSE.

## $write_value_from_bits

Verdict: **UNKNOWN**, for closed ground source-call confluence on the stated typed domain. Tool: MAYBE. CRC tool result MAYBE; separate termination indicator no; the parent transcript audit reports locally-confluent text for CRC YES only; sort-decreasing success, sufficient completeness, operational termination, Church-Rosser conditions, and global CTRS confluence unverified here.

Local argument: The wrapper has one rule: it accepts only a helper result with an empty residual bit list, then projects the updated value. If the helper is single-valued, a fixed input yields at most one such value; excess bits merely block a result. Local head/premise analysis does not complete a source result uniqueness proof because $write_value_from_bits' depends on unproved bit conversion builtins.

Dependencies: unique parsing of declared source constructors and finite ground inputs; equality and arithmetic tests have classical deterministic results; otherwise excludes every preceding feasible clause; $write_value_from_bits' is single-valued; UNRESOLVED: $write_value_from_bits' depends on unproved bit conversion builtins.

Original member mappings and rule clauses:

- `$write_value_from_bits` → `$write_value_from_bits` (exact) at `sweeps/remeasure-69145b19/spec-69145b19/2-static-runtime/2.1.2-value-aux.spectec:131`. All its source clauses: L131 def $write_value_from_bits(value, n_var, b*) = value_updated -- if (value_updated, eps) = $write_value_from_bits'(value, n_var, b*)

Overlap and joinability: No admissible same-input, two-result nonjoinable peak was constructed. The unresolved dependency prevents closing the source uniqueness argument; stuck inputs or distinct intermediate reducts do not establish FALSE.

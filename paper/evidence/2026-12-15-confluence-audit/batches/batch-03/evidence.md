# Batch 03: source confluence audit

Assignment: 131 representatives, all singleton original groups. TRUE concerns pairwise joinability of feasible derivations from ground declared-value inputs under each listed dependency. The proof pattern is: ground inputs have no input reductions; disjoint constructor/guard cases select one branch; direct results or structurally decreasing recursive calls with deterministic terminating dependencies close to one common result. Partiality alone is not FALSE. This does not assert arbitrary global CTRS confluence. CRC side conditions are tracked separately.

<a id="rep-000"></a>

## rep-000: `$add_action_tbl`

**Verdict:** TRUE. **Scope:** source_ground_value_inputs. **Classification:** no_counterexample.

One clause constructs the new action/key from fixed inputs and appends it to the corresponding table-context sequence; there is no competing clause. On ground input values, the cited constructor/guard partition leaves at most one feasible source branch; its stated terminating deterministic dependencies make every such derivation join at the same result.

**Source:** `sweeps/remeasure-69145b19/spec-69145b19/5-typing/5.02.2-typing-table-context.spectec:83`.

**Dependencies:** functional record update and ordered append.

**CRC:** YES; sort decreasing, sufficient completeness, operational termination, and Church-Rosser prerequisites unverified.

Source clauses checked:

- `sweeps/remeasure-69145b19/spec-69145b19/5-typing/5.02.2-typing-table-context.spectec:83`: def $add_action_tbl(TBLC, prefixedNameIR, parameterIR*, argumentListIR) = TBLC[ .ACTIONS = TBLC.ACTIONS ++ [ matchAction ] ] -- if matchAction = prefixedNameIR `( parameterIR* '@' argumentListIR `) ;; ;; Checkers ;;; Checker for lpm keys

<a id="rep-001"></a>

## rep-001: `$add_callableDef_non_overload_t`

**Verdict:** TRUE. **Scope:** source_ground_value_inputs. **Classification:** no_counterexample.

GLOBAL and BLOCK cursor heads (or the sole constructor-env head) select one environment. The same-name exclusion guard only disables a write; one matching map insertion remains. Under functional maps, a successful call therefore has one result. On ground input values, the cited constructor/guard partition leaves at most one feasible source branch; its stated terminating deterministic dependencies make every such derivation join at the same result.

**Source:** `sweeps/remeasure-69145b19/spec-69145b19/5-typing/5.02.1-typing-context.spectec:298`, `sweeps/remeasure-69145b19/spec-69145b19/5-typing/5.02.1-typing-context.spectec:308`.

**Dependencies:** well-formed unique-key map; deterministic $dom_map/$in_set/$add_map; aligned lists where applicable.

**CRC:** YES; sort decreasing, sufficient completeness, operational termination, and Church-Rosser prerequisites unverified.

Source clauses checked:

- `sweeps/remeasure-69145b19/spec-69145b19/5-typing/5.02.1-typing-context.spectec:298`: def $add_callableDef_non_overload_t(GLOBAL, TC, callableId, callableTypeDefIR) = TC' -- if callableTypeDefEnv = TC.GLOBAL.CALLABLE -- if nameIR `( _ `) = callableId -- if `{ (nameIR_k `( _ `))* `} = $dom_map<callableId, callableTypeDefIR>(callableTypeDefEnv) -- if ~$in_set<nameIR>(nameIR, `{ nameIR_k* `}) -- if callableTypeDefEnv_update = $add_m...

- `sweeps/remeasure-69145b19/spec-69145b19/5-typing/5.02.1-typing-context.spectec:308`: def $add_callableDef_non_overload_t(BLOCK, TC, callableId, callableTypeDefIR) = TC' -- if callableTypeDefEnv = TC.BLOCK.CALLABLE -- if nameIR `( _ `) = callableId -- if `{ (nameIR_k `( _ `))* `} = $dom_map<callableId, callableTypeDefIR>(callableTypeDefEnv) -- if ~$in_set<nameIR>(nameIR, `{ nameIR_k* `}) -- if callableTypeDefEnv_update = $add_map...

<a id="rep-002"></a>

## rep-002: `$add_callableDef_overload_t`

**Verdict:** TRUE. **Scope:** source_ground_value_inputs. **Classification:** no_counterexample.

The cursor cases GLOBAL, BLOCK, and LOCAL select disjoint context layers (or one constructor layer). Each branch checks absence of a key and makes one map insertion followed by one record update. Under functional maps, a successful call therefore has one result. On ground input values, the cited constructor/guard partition leaves at most one feasible source branch; its stated terminating deterministic dependencies make every such derivation join at the same result.

**Source:** `sweeps/remeasure-69145b19/spec-69145b19/5-typing/5.02.1-typing-context.spectec:277`, `sweeps/remeasure-69145b19/spec-69145b19/5-typing/5.02.1-typing-context.spectec:285`.

**Dependencies:** well-formed unique-key map; deterministic $dom_map/$in_set/$add_map; aligned lists where applicable.

**CRC:** MAYBE; sort decreasing, sufficient completeness, operational termination, and Church-Rosser prerequisites unverified.

Source clauses checked:

- `sweeps/remeasure-69145b19/spec-69145b19/5-typing/5.02.1-typing-context.spectec:277`: def $add_callableDef_overload_t(GLOBAL, TC, callableId, callableTypeDefIR) = TC' -- if callableTypeDefEnv = TC.GLOBAL.CALLABLE -- if ~$in_set<callableId>( callableId, $dom_map<callableId, callableTypeDefIR>(callableTypeDefEnv)) -- if callableTypeDefEnv_update = $add_map<callableId, callableTypeDefIR>( callableTypeDefEnv, callableId, callableType...

- `sweeps/remeasure-69145b19/spec-69145b19/5-typing/5.02.1-typing-context.spectec:285`: def $add_callableDef_overload_t(BLOCK, TC, callableId, callableTypeDefIR) = TC' -- if callableTypeDefEnv = TC.BLOCK.CALLABLE -- if ~$in_set<callableId>( callableId, $dom_map<callableId, callableTypeDefIR>(callableTypeDefEnv)) -- if callableTypeDefEnv_update = $add_map<callableId, callableTypeDefIR>( callableTypeDefEnv, callableId, callableTypeDe...

<a id="rep-003"></a>

## rep-003: `$add_constructorDef_non_overload_t`

**Verdict:** TRUE. **Scope:** source_ground_value_inputs. **Classification:** no_counterexample.

GLOBAL and BLOCK cursor heads (or the sole constructor-env head) select one environment. The same-name exclusion guard only disables a write; one matching map insertion remains. Under functional maps, a successful call therefore has one result. On ground input values, the cited constructor/guard partition leaves at most one feasible source branch; its stated terminating deterministic dependencies make every such derivation join at the same result.

**Source:** `sweeps/remeasure-69145b19/spec-69145b19/5-typing/5.02.1-typing-context.spectec:340`.

**Dependencies:** well-formed unique-key map; deterministic $dom_map/$in_set/$add_map; aligned lists where applicable.

**CRC:** YES; sort decreasing, sufficient completeness, operational termination, and Church-Rosser prerequisites unverified.

Source clauses checked:

- `sweeps/remeasure-69145b19/spec-69145b19/5-typing/5.02.1-typing-context.spectec:340`: def $add_constructorDef_non_overload_t(TC, callableId, constructorTypeDefIR) = TC' -- if constructorTypeDefEnv = TC.GLOBAL.CONSTRUCTOR -- if nameIR `( _ `) = callableId -- if `{ (nameIR_k `( _ `))* `} = $dom_map<callableId, constructorTypeDefIR>(constructorTypeDefEnv) -- if ~$in_set<nameIR>(nameIR, `{ nameIR_k* `}) -- if constructorTypeDefEnv_up...

<a id="rep-004"></a>

## rep-004: `$add_constructorDef_t`

**Verdict:** TRUE. **Scope:** source_ground_value_inputs. **Classification:** no_counterexample.

The cursor cases GLOBAL, BLOCK, and LOCAL select disjoint context layers (or one constructor layer). Each branch checks absence of a key and makes one map insertion followed by one record update. Under functional maps, a successful call therefore has one result. On ground input values, the cited constructor/guard partition leaves at most one feasible source branch; its stated terminating deterministic dependencies make every such derivation join at the same result.

**Source:** `sweeps/remeasure-69145b19/spec-69145b19/5-typing/5.02.1-typing-context.spectec:331`.

**Dependencies:** well-formed unique-key map; deterministic $dom_map/$in_set/$add_map; aligned lists where applicable.

**CRC:** MAYBE; sort decreasing, sufficient completeness, operational termination, and Church-Rosser prerequisites unverified.

Source clauses checked:

- `sweeps/remeasure-69145b19/spec-69145b19/5-typing/5.02.1-typing-context.spectec:331`: def $add_constructorDef_t(TC, callableId, constructorTypeDefIR) = TC' -- if constructorTypeDefEnv = TC.GLOBAL.CONSTRUCTOR -- if ~$in_set<callableId>( callableId, $dom_map<callableId, constructorTypeDefIR>(constructorTypeDefEnv)) -- if constructorTypeDefEnv_update = $add_map<callableId, constructorTypeDefIR>( constructorTypeDefEnv, callableId, co...

<a id="rep-005"></a>

## rep-005: `$add_constructorDefs_t`

**Verdict:** TRUE. **Scope:** source_ground_value_inputs. **Classification:** no_counterexample.

The empty paired-list case returns the input context; the cons/cons case adds the head once and recurses on strictly shorter aligned tails. The cases are disjoint by list shape. Under functional maps, a successful call therefore has one result. On ground input values, the cited constructor/guard partition leaves at most one feasible source branch; its stated terminating deterministic dependencies make every such derivation join at the same result.

**Source:** `sweeps/remeasure-69145b19/spec-69145b19/5-typing/5.02.1-typing-context.spectec:351`, `sweeps/remeasure-69145b19/spec-69145b19/5-typing/5.02.1-typing-context.spectec:352`.

**Dependencies:** well-formed unique-key map; deterministic $dom_map/$in_set/$add_map; aligned lists where applicable.

**CRC:** MAYBE; sort decreasing, sufficient completeness, operational termination, and Church-Rosser prerequisites unverified.

Source clauses checked:

- `sweeps/remeasure-69145b19/spec-69145b19/5-typing/5.02.1-typing-context.spectec:351`: def $add_constructorDefs_t(TC, eps, eps) = TC

- `sweeps/remeasure-69145b19/spec-69145b19/5-typing/5.02.1-typing-context.spectec:352`: def $add_constructorDefs_t( TC, callableId_h :: callableId_t*, constructorTypeDefIR_h :: constructorTypeDefIR_t*) = TC'' -- if TC' = $add_constructorDef_t(TC, callableId_h, constructorTypeDefIR_h) -- if TC'' = $add_constructorDefs_t(TC', callableId_t*, constructorTypeDefIR_t*) ;; ;; Finders

<a id="rep-006"></a>

## rep-006: `$add_key_tbl`

**Verdict:** TRUE. **Scope:** source_ground_value_inputs. **Classification:** no_counterexample.

One clause constructs the new action/key from fixed inputs and appends it to the corresponding table-context sequence; there is no competing clause. On ground input values, the cited constructor/guard partition leaves at most one feasible source branch; its stated terminating deterministic dependencies make every such derivation join at the same result.

**Source:** `sweeps/remeasure-69145b19/spec-69145b19/5-typing/5.02.2-typing-table-context.spectec:73`.

**Dependencies:** functional record update and ordered append.

**CRC:** YES; sort decreasing, sufficient completeness, operational termination, and Church-Rosser prerequisites unverified.

Source clauses checked:

- `sweeps/remeasure-69145b19/spec-69145b19/5-typing/5.02.2-typing-table-context.spectec:73`: def $add_key_tbl(TBLC, id, typeIR) = TBLC[ .KEYS = TBLC.KEYS ++ [ matchKey ] ] -- if matchKey = typeIR ':' id ;;; Adder for actions

<a id="rep-007"></a>

## rep-007: `$add_typeDef_t`

**Verdict:** TRUE. **Scope:** source_ground_value_inputs. **Classification:** no_counterexample.

The cursor cases GLOBAL, BLOCK, and LOCAL select disjoint context layers (or one constructor layer). Each branch checks absence of a key and makes one map insertion followed by one record update. Under functional maps, a successful call therefore has one result. On ground input values, the cited constructor/guard partition leaves at most one feasible source branch; its stated terminating deterministic dependencies make every such derivation join at the same result.

**Source:** `sweeps/remeasure-69145b19/spec-69145b19/5-typing/5.02.1-typing-context.spectec:239`, `sweeps/remeasure-69145b19/spec-69145b19/5-typing/5.02.1-typing-context.spectec:245`, `sweeps/remeasure-69145b19/spec-69145b19/5-typing/5.02.1-typing-context.spectec:251`.

**Dependencies:** well-formed unique-key map; deterministic $dom_map/$in_set/$add_map; aligned lists where applicable.

**CRC:** MAYBE; sort decreasing, sufficient completeness, operational termination, and Church-Rosser prerequisites unverified.

Source clauses checked:

- `sweeps/remeasure-69145b19/spec-69145b19/5-typing/5.02.1-typing-context.spectec:239`: def $add_typeDef_t(GLOBAL, TC, typeId, typeDefIR) = TC' -- if typeDefEnv = TC.GLOBAL.TYPE -- if ~$in_set<typeId>(typeId, $dom_map<typeId, typeDefIR>(typeDefEnv)) -- if typeDefEnv_update = $add_map<typeId, typeDefIR>(typeDefEnv, typeId, typeDefIR) -- if TC' = TC [ .GLOBAL.TYPE = typeDefEnv_update ]

- `sweeps/remeasure-69145b19/spec-69145b19/5-typing/5.02.1-typing-context.spectec:245`: def $add_typeDef_t(BLOCK, TC, typeId, typeDefIR) = TC' -- if typeDefEnv = TC.BLOCK.TYPE -- if ~$in_set<typeId>(typeId, $dom_map<typeId, typeDefIR>(typeDefEnv)) -- if typeDefEnv_update = $add_map<typeId, typeDefIR>(typeDefEnv, typeId, typeDefIR) -- if TC' = TC [ .BLOCK.TYPE = typeDefEnv_update ]

- `sweeps/remeasure-69145b19/spec-69145b19/5-typing/5.02.1-typing-context.spectec:251`: def $add_typeDef_t(LOCAL, TC, typeId, typeDefIR) = TC' -- if typeDefEnv = TC.LOCAL.TYPE -- if ~$in_set<typeId>(typeId, $dom_map<typeId, typeDefIR>(typeDefEnv)) -- if typeDefEnv_update = $add_map<typeId, typeDefIR>(typeDefEnv, typeId, typeDefIR) -- if TC' = TC [ .LOCAL.TYPE = typeDefEnv_update ]

<a id="rep-008"></a>

## rep-008: `$add_typeDefs_t`

**Verdict:** TRUE. **Scope:** source_ground_value_inputs. **Classification:** no_counterexample.

The empty paired-list case returns the input context; the cons/cons case adds the head once and recurses on strictly shorter aligned tails. The cases are disjoint by list shape. Under functional maps, a successful call therefore has one result. On ground input values, the cited constructor/guard partition leaves at most one feasible source branch; its stated terminating deterministic dependencies make every such derivation join at the same result.

**Source:** `sweeps/remeasure-69145b19/spec-69145b19/5-typing/5.02.1-typing-context.spectec:258`, `sweeps/remeasure-69145b19/spec-69145b19/5-typing/5.02.1-typing-context.spectec:259`.

**Dependencies:** well-formed unique-key map; deterministic $dom_map/$in_set/$add_map; aligned lists where applicable.

**CRC:** MAYBE; sort decreasing, sufficient completeness, operational termination, and Church-Rosser prerequisites unverified.

Source clauses checked:

- `sweeps/remeasure-69145b19/spec-69145b19/5-typing/5.02.1-typing-context.spectec:258`: def $add_typeDefs_t(p, TC, eps, eps) = TC

- `sweeps/remeasure-69145b19/spec-69145b19/5-typing/5.02.1-typing-context.spectec:259`: def $add_typeDefs_t(p, TC, typeId_h :: typeId_t*, typeDefIR_h :: typeDefIR_t*) = TC'' -- if TC' = $add_typeDef_t(p, TC, typeId_h, typeDefIR_h) -- if TC'' = $add_typeDefs_t(p, TC', typeId_t*, typeDefIR_t*) ;;; Adder for type parameters

<a id="rep-009"></a>

## rep-009: `$annotationList_of_parameterIR`

**Verdict:** TRUE. **Scope:** source_ground_value_inputs. **Classification:** no_counterexample.

A single constructor-decomposition clause projects or rebuilds the specified component, with no competing source clause. On ground input values, the cited constructor/guard partition leaves at most one feasible source branch; its stated terminating deterministic dependencies make every such derivation join at the same result.

**Source:** `sweeps/remeasure-69145b19/spec-69145b19/2-static-runtime/2.3.2-type-callable-aux.spectec:30`.

**Dependencies:** unique product constructor decomposition.

**CRC:** YES; sort decreasing, sufficient completeness, operational termination, and Church-Rosser prerequisites unverified.

Source clauses checked:

- `sweeps/remeasure-69145b19/spec-69145b19/2-static-runtime/2.3.2-type-callable-aux.spectec:30`: def $annotationList_of_parameterIR(annotationList _ _ _ _) = annotationList

<a id="rep-010"></a>

## rep-010: `$assignop_as_binop`

**Verdict:** TRUE. **Scope:** source_ground_value_inputs. **Classification:** no_counterexample.

Each listed assignment-operator token is distinct; the final otherwise clause covers all remaining tokens and cannot overlap a listed token. On ground input values, the cited constructor/guard partition leaves at most one feasible source branch; its stated terminating deterministic dependencies make every such derivation join at the same result.

**Source:** `sweeps/remeasure-69145b19/spec-69145b19/1-p4-surface/1-syntax.spectec:741`, `sweeps/remeasure-69145b19/spec-69145b19/1-p4-surface/1-syntax.spectec:742`, `sweeps/remeasure-69145b19/spec-69145b19/1-p4-surface/1-syntax.spectec:743`, `sweeps/remeasure-69145b19/spec-69145b19/1-p4-surface/1-syntax.spectec:744`, `sweeps/remeasure-69145b19/spec-69145b19/1-p4-surface/1-syntax.spectec:745`, `sweeps/remeasure-69145b19/spec-69145b19/1-p4-surface/1-syntax.spectec:746`, `sweeps/remeasure-69145b19/spec-69145b19/1-p4-surface/1-syntax.spectec:747`, `sweeps/remeasure-69145b19/spec-69145b19/1-p4-surface/1-syntax.spectec:748`, `sweeps/remeasure-69145b19/spec-69145b19/1-p4-surface/1-syntax.spectec:749`, `sweeps/remeasure-69145b19/spec-69145b19/1-p4-surface/1-syntax.spectec:750`, `sweeps/remeasure-69145b19/spec-69145b19/1-p4-surface/1-syntax.spectec:751`, `sweeps/remeasure-69145b19/spec-69145b19/1-p4-surface/1-syntax.spectec:752`, `sweeps/remeasure-69145b19/spec-69145b19/1-p4-surface/1-syntax.spectec:753`.

**Dependencies:** distinct operator literals; otherwise excludes all listed tokens.

**CRC:** YES; sort decreasing, sufficient completeness, operational termination, and Church-Rosser prerequisites unverified.

Source clauses checked:

- `sweeps/remeasure-69145b19/spec-69145b19/1-p4-surface/1-syntax.spectec:741`: def $assignop_as_binop('+=') = '+'

- `sweeps/remeasure-69145b19/spec-69145b19/1-p4-surface/1-syntax.spectec:742`: def $assignop_as_binop('-=') = '-'

- `sweeps/remeasure-69145b19/spec-69145b19/1-p4-surface/1-syntax.spectec:743`: def $assignop_as_binop('|+|=') = '|+|'

- `sweeps/remeasure-69145b19/spec-69145b19/1-p4-surface/1-syntax.spectec:744`: def $assignop_as_binop('|-|=') = '|-|'

- `sweeps/remeasure-69145b19/spec-69145b19/1-p4-surface/1-syntax.spectec:745`: def $assignop_as_binop('*=') = '*'

- `sweeps/remeasure-69145b19/spec-69145b19/1-p4-surface/1-syntax.spectec:746`: def $assignop_as_binop('/=') = '/'

- `sweeps/remeasure-69145b19/spec-69145b19/1-p4-surface/1-syntax.spectec:747`: def $assignop_as_binop('%=') = '%'

- `sweeps/remeasure-69145b19/spec-69145b19/1-p4-surface/1-syntax.spectec:748`: def $assignop_as_binop('<<=') = '<<'

- `sweeps/remeasure-69145b19/spec-69145b19/1-p4-surface/1-syntax.spectec:749`: def $assignop_as_binop('>>=') = '>>'

- `sweeps/remeasure-69145b19/spec-69145b19/1-p4-surface/1-syntax.spectec:750`: def $assignop_as_binop('&=') = '&'

- `sweeps/remeasure-69145b19/spec-69145b19/1-p4-surface/1-syntax.spectec:751`: def $assignop_as_binop('^=') = '^'

- `sweeps/remeasure-69145b19/spec-69145b19/1-p4-surface/1-syntax.spectec:752`: def $assignop_as_binop('|=') = '|'

<a id="rep-011"></a>

## rep-011: `$bin_band`

**Verdict:** UNKNOWN. **Scope:** source_ground_value_inputs. **Classification:** unresolved.

The W and S bit-value heads are disjoint. Each delegates to one bitwise builtin and a single width conversion. Single-valuedness is conditional on deterministic arithmetic and conversion builtins on defined operands. The source branch partition rules out a direct root conflict, but the W/S branch closure uses unproved bit-string conversion or bitwise builtins. Without their termination and unique-result contract, feasible reductions below the root are not yet proved joinable; the D-only case does not settle the whole declared domain.

**Source:** `sweeps/remeasure-69145b19/spec-69145b19/3-operations/3-operations.spectec:494`, `sweeps/remeasure-69145b19/spec-69145b19/3-operations/3-operations.spectec:496`.

**Dependencies:** well-formed value tags and widths; deterministic arithmetic/bit-string builtins; defined builtin domain; unverified terminating single-valued $bitstr_to_int/$int_to_bitstr or bitwise builtin closure.

**CRC:** MAYBE; sort decreasing, sufficient completeness, operational termination, and Church-Rosser prerequisites unverified.

Source clauses checked:

- `sweeps/remeasure-69145b19/spec-69145b19/3-operations/3-operations.spectec:494`: def $bin_band(w W i_l, w W i_r) = w W i' -- if i' = $int_to_bitstr(w, $band(i_l, i_r))

- `sweeps/remeasure-69145b19/spec-69145b19/3-operations/3-operations.spectec:496`: def $bin_band(w S i_l, w S i_r) = w S i' -- if i_l' = $bitstr_to_int(w, i_l) -- if i_r' = $bitstr_to_int(w, i_r) -- if i' = $int_to_bitstr(w, $band(i_l', i_r'))

<a id="rep-012"></a>

## rep-012: `$bin_bor`

**Verdict:** UNKNOWN. **Scope:** source_ground_value_inputs. **Classification:** unresolved.

The W and S bit-value heads are disjoint. Each delegates to one bitwise builtin and a single width conversion. Single-valuedness is conditional on deterministic arithmetic and conversion builtins on defined operands. The source branch partition rules out a direct root conflict, but the W/S branch closure uses unproved bit-string conversion or bitwise builtins. Without their termination and unique-result contract, feasible reductions below the root are not yet proved joinable; the D-only case does not settle the whole declared domain.

**Source:** `sweeps/remeasure-69145b19/spec-69145b19/3-operations/3-operations.spectec:524`, `sweeps/remeasure-69145b19/spec-69145b19/3-operations/3-operations.spectec:526`.

**Dependencies:** well-formed value tags and widths; deterministic arithmetic/bit-string builtins; defined builtin domain; unverified terminating single-valued $bitstr_to_int/$int_to_bitstr or bitwise builtin closure.

**CRC:** MAYBE; sort decreasing, sufficient completeness, operational termination, and Church-Rosser prerequisites unverified.

Source clauses checked:

- `sweeps/remeasure-69145b19/spec-69145b19/3-operations/3-operations.spectec:524`: def $bin_bor(w W i_l, w W i_r) = w W i' -- if i' = $int_to_bitstr(w, $bor(i_l, i_r))

- `sweeps/remeasure-69145b19/spec-69145b19/3-operations/3-operations.spectec:526`: def $bin_bor(w S i_l, w S i_r) = w S i' -- if i_l' = $bitstr_to_int(w, i_l) -- if i_r' = $bitstr_to_int(w, i_r) -- if i' = $int_to_bitstr(w, $bor(i_l', i_r'))

<a id="rep-013"></a>

## rep-013: `$bin_bxor`

**Verdict:** UNKNOWN. **Scope:** source_ground_value_inputs. **Classification:** unresolved.

The W and S bit-value heads are disjoint. Each delegates to one bitwise builtin and a single width conversion. Single-valuedness is conditional on deterministic arithmetic and conversion builtins on defined operands. The source branch partition rules out a direct root conflict, but the W/S branch closure uses unproved bit-string conversion or bitwise builtins. Without their termination and unique-result contract, feasible reductions below the root are not yet proved joinable; the D-only case does not settle the whole declared domain.

**Source:** `sweeps/remeasure-69145b19/spec-69145b19/3-operations/3-operations.spectec:509`, `sweeps/remeasure-69145b19/spec-69145b19/3-operations/3-operations.spectec:511`.

**Dependencies:** well-formed value tags and widths; deterministic arithmetic/bit-string builtins; defined builtin domain; unverified terminating single-valued $bitstr_to_int/$int_to_bitstr or bitwise builtin closure.

**CRC:** MAYBE; sort decreasing, sufficient completeness, operational termination, and Church-Rosser prerequisites unverified.

Source clauses checked:

- `sweeps/remeasure-69145b19/spec-69145b19/3-operations/3-operations.spectec:509`: def $bin_bxor(w W i_l, w W i_r) = w W i' -- if i' = $int_to_bitstr(w, $bxor(i_l, i_r))

- `sweeps/remeasure-69145b19/spec-69145b19/3-operations/3-operations.spectec:511`: def $bin_bxor(w S i_l, w S i_r) = w S i' -- if i_l' = $bitstr_to_int(w, i_l) -- if i_r' = $bitstr_to_int(w, i_r) -- if i' = $int_to_bitstr(w, $bxor(i_l', i_r'))

<a id="rep-014"></a>

## rep-014: `$bin_concat`

**Verdict:** UNKNOWN. **Scope:** source_ground_value_inputs. **Classification:** unresolved.

String concatenation and the four W/S width-tag combinations have disjoint heads; each width case computes one shifted payload and one combined width. Single-valuedness is conditional on deterministic arithmetic and conversion builtins on defined operands. The source branch partition rules out a direct root conflict, but the W/S branch closure uses unproved bit-string conversion or bitwise builtins. Without their termination and unique-result contract, feasible reductions below the root are not yet proved joinable; the D-only case does not settle the whole declared domain.

**Source:** `sweeps/remeasure-69145b19/spec-69145b19/3-operations/3-operations.spectec:539`, `sweeps/remeasure-69145b19/spec-69145b19/3-operations/3-operations.spectec:540`, `sweeps/remeasure-69145b19/spec-69145b19/3-operations/3-operations.spectec:545`, `sweeps/remeasure-69145b19/spec-69145b19/3-operations/3-operations.spectec:550`, `sweeps/remeasure-69145b19/spec-69145b19/3-operations/3-operations.spectec:556`.

**Dependencies:** well-formed value tags and widths; deterministic arithmetic/bit-string builtins; defined builtin domain; unverified terminating single-valued $bitstr_to_int/$int_to_bitstr or bitwise builtin closure.

**CRC:** MAYBE; sort decreasing, sufficient completeness, operational termination, and Church-Rosser prerequisites unverified.

Source clauses checked:

- `sweeps/remeasure-69145b19/spec-69145b19/3-operations/3-operations.spectec:539`: def $bin_concat('"' t_l '"', '"' t_r '"') = '"' (t_l ++ t_r) '"'

- `sweeps/remeasure-69145b19/spec-69145b19/3-operations/3-operations.spectec:540`: def $bin_concat(w_l W i_l, w_r W i_r) = w W i'' -- if i_l' = $shl(i_l, w_r) -- if i_l'' = $(i_l' + i_r) -- if w = $(w_l + w_r) -- if i'' = $int_to_bitstr(w, i_l'')

- `sweeps/remeasure-69145b19/spec-69145b19/3-operations/3-operations.spectec:545`: def $bin_concat(w_l W i_l, w_r S i_r) = w W i'' -- if i_l' = $shl(i_l, w_r) -- if i_l'' = $(i_l' + i_r) -- if w = $(w_l + w_r) -- if i'' = $int_to_bitstr(w, i_l'')

- `sweeps/remeasure-69145b19/spec-69145b19/3-operations/3-operations.spectec:550`: def $bin_concat(w_l S i_l, w_r W i_r) = w S i''' -- if i_l' = $bitstr_to_int(w_l, i_l) -- if i_l'' = $shl(i_l', w_r) -- if i_l''' = $(i_l'' + i_r) -- if w = $(w_l + w_r) -- if i''' = $int_to_bitstr(w, i_l''')

- `sweeps/remeasure-69145b19/spec-69145b19/3-operations/3-operations.spectec:556`: def $bin_concat(w_l S i_l, w_r S i_r) = w S i''' -- if i_l' = $bitstr_to_int(w_l, i_l) -- if i_l'' = $shl(i_l', w_r) -- if i_l''' = $(i_l'' + i_r) -- if w = $(w_l + w_r) -- if i''' = $int_to_bitstr(w, i_l''')

<a id="rep-015"></a>

## rep-015: `$bin_div`

**Verdict:** UNKNOWN. **Scope:** source_ground_value_inputs. **Classification:** unresolved.

The D and W numeric heads are disjoint, and each performs one quotient/remainder operation. Zero divisor or undefined builtin arithmetic yields no derivation, not two results. Single-valuedness is conditional on deterministic arithmetic and conversion builtins on defined operands. The source branch partition rules out a direct root conflict, but the W/S branch closure uses unproved bit-string conversion or bitwise builtins. Without their termination and unique-result contract, feasible reductions below the root are not yet proved joinable; the D-only case does not settle the whole declared domain.

**Source:** `sweeps/remeasure-69145b19/spec-69145b19/3-operations/3-operations.spectec:218`, `sweeps/remeasure-69145b19/spec-69145b19/3-operations/3-operations.spectec:219`.

**Dependencies:** well-formed value tags and widths; deterministic arithmetic/bit-string builtins; defined builtin domain; unverified terminating single-valued $bitstr_to_int/$int_to_bitstr or bitwise builtin closure.

**CRC:** MAYBE; sort decreasing, sufficient completeness, operational termination, and Church-Rosser prerequisites unverified.

Source clauses checked:

- `sweeps/remeasure-69145b19/spec-69145b19/3-operations/3-operations.spectec:218`: def $bin_div(D i_l, D i_r) = D $(i_l / i_r)

- `sweeps/remeasure-69145b19/spec-69145b19/3-operations/3-operations.spectec:219`: def $bin_div(w W i_l, w W i_r) = w W i' -- if i_l' = $bitstr_to_int(w, i_l) -- if i_r' = $bitstr_to_int(w, i_r) -- if i' = $int_to_bitstr(w, $(i_l' / i_r'))

<a id="rep-016"></a>

## rep-016: `$bin_eq`

**Verdict:** TRUE. **Scope:** source_ground_value_inputs. **Classification:** no_counterexample.

The cases dispatch on value constructors (Boolean, error, match kind, string, D/W/S/V integers, collections, structs, headers, enum-like values, and empty set). Length-mismatch and length-match collection guards are complementary; recursive component equality is applied pointwise in a fixed order. Single-valuedness is conditional on deterministic arithmetic and conversion builtins on defined operands. On ground input values, the cited constructor/guard partition leaves at most one feasible source branch; its stated terminating deterministic dependencies make every such derivation join at the same result.

**Source:** `sweeps/remeasure-69145b19/spec-69145b19/3-operations/3-operations.spectec:395`, `sweeps/remeasure-69145b19/spec-69145b19/3-operations/3-operations.spectec:396`, `sweeps/remeasure-69145b19/spec-69145b19/3-operations/3-operations.spectec:397`, `sweeps/remeasure-69145b19/spec-69145b19/3-operations/3-operations.spectec:398`, `sweeps/remeasure-69145b19/spec-69145b19/3-operations/3-operations.spectec:401`, `sweeps/remeasure-69145b19/spec-69145b19/3-operations/3-operations.spectec:402`, `sweeps/remeasure-69145b19/spec-69145b19/3-operations/3-operations.spectec:404`, `sweeps/remeasure-69145b19/spec-69145b19/3-operations/3-operations.spectec:406`, `sweeps/remeasure-69145b19/spec-69145b19/3-operations/3-operations.spectec:409`, `sweeps/remeasure-69145b19/spec-69145b19/3-operations/3-operations.spectec:412`, `sweeps/remeasure-69145b19/spec-69145b19/3-operations/3-operations.spectec:415`, `sweeps/remeasure-69145b19/spec-69145b19/3-operations/3-operations.spectec:418`, `sweeps/remeasure-69145b19/spec-69145b19/3-operations/3-operations.spectec:421`, `sweeps/remeasure-69145b19/spec-69145b19/3-operations/3-operations.spectec:424`, `sweeps/remeasure-69145b19/spec-69145b19/3-operations/3-operations.spectec:427`, `sweeps/remeasure-69145b19/spec-69145b19/3-operations/3-operations.spectec:430`, `sweeps/remeasure-69145b19/spec-69145b19/3-operations/3-operations.spectec:435`, `sweeps/remeasure-69145b19/spec-69145b19/3-operations/3-operations.spectec:440`, `sweeps/remeasure-69145b19/spec-69145b19/3-operations/3-operations.spectec:449`, `sweeps/remeasure-69145b19/spec-69145b19/3-operations/3-operations.spectec:458`, `sweeps/remeasure-69145b19/spec-69145b19/3-operations/3-operations.spectec:467`, `sweeps/remeasure-69145b19/spec-69145b19/3-operations/3-operations.spectec:469`, `sweeps/remeasure-69145b19/spec-69145b19/3-operations/3-operations.spectec:473`.

**Dependencies:** well-formed value tags and widths; deterministic arithmetic/bit-string builtins; defined builtin domain.

**CRC:** YES; sort decreasing, sufficient completeness, operational termination, and Church-Rosser prerequisites unverified.

Source clauses checked:

- `sweeps/remeasure-69145b19/spec-69145b19/3-operations/3-operations.spectec:395`: def $bin_eq(_B b_a, _B b_b) = (b_a = b_b)

- `sweeps/remeasure-69145b19/spec-69145b19/3-operations/3-operations.spectec:396`: def $bin_eq(ERROR '.' id_a, ERROR '.' id_b) = (id_a = id_b)

- `sweeps/remeasure-69145b19/spec-69145b19/3-operations/3-operations.spectec:397`: def $bin_eq(MATCH_KIND '.' id_a, MATCH_KIND '.' id_b) = (id_a = id_b)

- `sweeps/remeasure-69145b19/spec-69145b19/3-operations/3-operations.spectec:398`: def $bin_eq(stringValue_a, stringValue_b) = (stringValue_a = stringValue_b)

- `sweeps/remeasure-69145b19/spec-69145b19/3-operations/3-operations.spectec:401`: def $bin_eq(D i_a, D i_b) = (i_a = i_b)

- `sweeps/remeasure-69145b19/spec-69145b19/3-operations/3-operations.spectec:402`: def $bin_eq(w_a W i_a, w_b W i_b) = (w_a = w_b) /\ (i_a = i_b)

- `sweeps/remeasure-69145b19/spec-69145b19/3-operations/3-operations.spectec:404`: def $bin_eq(w_a S i_a, w_b S i_b) = (w_a = w_b) /\ (i_a = i_b)

- `sweeps/remeasure-69145b19/spec-69145b19/3-operations/3-operations.spectec:406`: def $bin_eq(w_max_a '.' _ V i_a, w_max_b '.' _ V i_b) = (w_max_a = w_max_b) /\ (i_a = i_b)

- `sweeps/remeasure-69145b19/spec-69145b19/3-operations/3-operations.spectec:409`: def $bin_eq(LIST `[ value_a* `], LIST `[ value_b* `]) = false -- if |value_a*| =/= |value_b*|

- `sweeps/remeasure-69145b19/spec-69145b19/3-operations/3-operations.spectec:412`: def $bin_eq(LIST `[ value_a* `], LIST `[ value_b* `]) = $forall_($bin_eq(value_a, value_b)*) -- if |value_a*| = |value_b*|

- `sweeps/remeasure-69145b19/spec-69145b19/3-operations/3-operations.spectec:415`: def $bin_eq(TUPLE `( value_a* `), TUPLE `( value_b* `)) = |value_a*| = |value_b*| /\ $forall_($bin_eq(value_a, value_b)*)

- `sweeps/remeasure-69145b19/spec-69145b19/3-operations/3-operations.spectec:418`: def $bin_eq(SEQ `( value_a* `), SEQ `( value_b* `)) = false -- if |value_a*| =/= |value_b*|

<a id="rep-017"></a>

## rep-017: `$bin_ge`

**Verdict:** UNKNOWN. **Scope:** source_ground_value_inputs. **Classification:** unresolved.

The D, W, and S integer-value heads are disjoint; each uses exactly one comparison after the signed S conversion. Single-valuedness is conditional on deterministic arithmetic and conversion builtins on defined operands. The source branch partition rules out a direct root conflict, but the W/S branch closure uses unproved bit-string conversion or bitwise builtins. Without their termination and unique-result contract, feasible reductions below the root are not yet proved joinable; the D-only case does not settle the whole declared domain.

**Source:** `sweeps/remeasure-69145b19/spec-69145b19/3-operations/3-operations.spectec:350`, `sweeps/remeasure-69145b19/spec-69145b19/3-operations/3-operations.spectec:351`, `sweeps/remeasure-69145b19/spec-69145b19/3-operations/3-operations.spectec:352`.

**Dependencies:** well-formed value tags and widths; deterministic arithmetic/bit-string builtins; defined builtin domain; unverified terminating single-valued $bitstr_to_int/$int_to_bitstr or bitwise builtin closure.

**CRC:** MAYBE; sort decreasing, sufficient completeness, operational termination, and Church-Rosser prerequisites unverified.

Source clauses checked:

- `sweeps/remeasure-69145b19/spec-69145b19/3-operations/3-operations.spectec:350`: def $bin_ge(D i_l, D i_r) = $(i_l >= i_r)

- `sweeps/remeasure-69145b19/spec-69145b19/3-operations/3-operations.spectec:351`: def $bin_ge(w W i_l, w W i_r) = $(i_l >= i_r)

- `sweeps/remeasure-69145b19/spec-69145b19/3-operations/3-operations.spectec:352`: def $bin_ge(w S i_l, w S i_r) = $(i_l' >= i_r') -- if i_l' = $bitstr_to_int(w, i_l) -- if i_r' = $bitstr_to_int(w, i_r)

<a id="rep-018"></a>

## rep-018: `$bin_gt`

**Verdict:** UNKNOWN. **Scope:** source_ground_value_inputs. **Classification:** unresolved.

The D, W, and S integer-value heads are disjoint; each uses exactly one comparison after the signed S conversion. Single-valuedness is conditional on deterministic arithmetic and conversion builtins on defined operands. The source branch partition rules out a direct root conflict, but the W/S branch closure uses unproved bit-string conversion or bitwise builtins. Without their termination and unique-result contract, feasible reductions below the root are not yet proved joinable; the D-only case does not settle the whole declared domain.

**Source:** `sweeps/remeasure-69145b19/spec-69145b19/3-operations/3-operations.spectec:380`, `sweeps/remeasure-69145b19/spec-69145b19/3-operations/3-operations.spectec:381`, `sweeps/remeasure-69145b19/spec-69145b19/3-operations/3-operations.spectec:382`.

**Dependencies:** well-formed value tags and widths; deterministic arithmetic/bit-string builtins; defined builtin domain; unverified terminating single-valued $bitstr_to_int/$int_to_bitstr or bitwise builtin closure.

**CRC:** MAYBE; sort decreasing, sufficient completeness, operational termination, and Church-Rosser prerequisites unverified.

Source clauses checked:

- `sweeps/remeasure-69145b19/spec-69145b19/3-operations/3-operations.spectec:380`: def $bin_gt(D i_l, D i_r) = $(i_l > i_r)

- `sweeps/remeasure-69145b19/spec-69145b19/3-operations/3-operations.spectec:381`: def $bin_gt(w W i_l, w W i_r) = $(i_l > i_r)

- `sweeps/remeasure-69145b19/spec-69145b19/3-operations/3-operations.spectec:382`: def $bin_gt(w S i_l, w S i_r) = $(i_l' > i_r') -- if i_l' = $bitstr_to_int(w, i_l) -- if i_r' = $bitstr_to_int(w, i_r)

<a id="rep-019"></a>

## rep-019: `$bin_le`

**Verdict:** UNKNOWN. **Scope:** source_ground_value_inputs. **Classification:** unresolved.

The D, W, and S integer-value heads are disjoint; each uses exactly one comparison after the signed S conversion. Single-valuedness is conditional on deterministic arithmetic and conversion builtins on defined operands. The source branch partition rules out a direct root conflict, but the W/S branch closure uses unproved bit-string conversion or bitwise builtins. Without their termination and unique-result contract, feasible reductions below the root are not yet proved joinable; the D-only case does not settle the whole declared domain.

**Source:** `sweeps/remeasure-69145b19/spec-69145b19/3-operations/3-operations.spectec:335`, `sweeps/remeasure-69145b19/spec-69145b19/3-operations/3-operations.spectec:336`, `sweeps/remeasure-69145b19/spec-69145b19/3-operations/3-operations.spectec:337`.

**Dependencies:** well-formed value tags and widths; deterministic arithmetic/bit-string builtins; defined builtin domain; unverified terminating single-valued $bitstr_to_int/$int_to_bitstr or bitwise builtin closure.

**CRC:** MAYBE; sort decreasing, sufficient completeness, operational termination, and Church-Rosser prerequisites unverified.

Source clauses checked:

- `sweeps/remeasure-69145b19/spec-69145b19/3-operations/3-operations.spectec:335`: def $bin_le(D i_l, D i_r) = $(i_l <= i_r)

- `sweeps/remeasure-69145b19/spec-69145b19/3-operations/3-operations.spectec:336`: def $bin_le(w W i_l, w W i_r) = $(i_l <= i_r)

- `sweeps/remeasure-69145b19/spec-69145b19/3-operations/3-operations.spectec:337`: def $bin_le(w S i_l, w S i_r) = $(i_l' <= i_r') -- if i_l' = $bitstr_to_int(w, i_l) -- if i_r' = $bitstr_to_int(w, i_r)

<a id="rep-020"></a>

## rep-020: `$bin_lt`

**Verdict:** UNKNOWN. **Scope:** source_ground_value_inputs. **Classification:** unresolved.

The D, W, and S integer-value heads are disjoint; each uses exactly one comparison after the signed S conversion. Single-valuedness is conditional on deterministic arithmetic and conversion builtins on defined operands. The source branch partition rules out a direct root conflict, but the W/S branch closure uses unproved bit-string conversion or bitwise builtins. Without their termination and unique-result contract, feasible reductions below the root are not yet proved joinable; the D-only case does not settle the whole declared domain.

**Source:** `sweeps/remeasure-69145b19/spec-69145b19/3-operations/3-operations.spectec:365`, `sweeps/remeasure-69145b19/spec-69145b19/3-operations/3-operations.spectec:366`, `sweeps/remeasure-69145b19/spec-69145b19/3-operations/3-operations.spectec:367`.

**Dependencies:** well-formed value tags and widths; deterministic arithmetic/bit-string builtins; defined builtin domain; unverified terminating single-valued $bitstr_to_int/$int_to_bitstr or bitwise builtin closure.

**CRC:** MAYBE; sort decreasing, sufficient completeness, operational termination, and Church-Rosser prerequisites unverified.

Source clauses checked:

- `sweeps/remeasure-69145b19/spec-69145b19/3-operations/3-operations.spectec:365`: def $bin_lt(D i_l, D i_r) = $(i_l < i_r)

- `sweeps/remeasure-69145b19/spec-69145b19/3-operations/3-operations.spectec:366`: def $bin_lt(w W i_l, w W i_r) = $(i_l < i_r)

- `sweeps/remeasure-69145b19/spec-69145b19/3-operations/3-operations.spectec:367`: def $bin_lt(w S i_l, w S i_r) = $(i_l' < i_r') -- if i_l' = $bitstr_to_int(w, i_l) -- if i_r' = $bitstr_to_int(w, i_r)

<a id="rep-021"></a>

## rep-021: `$bin_minus`

**Verdict:** UNKNOWN. **Scope:** source_ground_value_inputs. **Classification:** unresolved.

The D, W, and S numeric heads are disjoint; each performs a fixed arithmetic expression and at most one width conversion. Single-valuedness is conditional on deterministic arithmetic and conversion builtins on defined operands. The source branch partition rules out a direct root conflict, but the W/S branch closure uses unproved bit-string conversion or bitwise builtins. Without their termination and unique-result contract, feasible reductions below the root are not yet proved joinable; the D-only case does not settle the whole declared domain.

**Source:** `sweeps/remeasure-69145b19/spec-69145b19/3-operations/3-operations.spectec:152`, `sweeps/remeasure-69145b19/spec-69145b19/3-operations/3-operations.spectec:153`, `sweeps/remeasure-69145b19/spec-69145b19/3-operations/3-operations.spectec:157`.

**Dependencies:** well-formed value tags and widths; deterministic arithmetic/bit-string builtins; defined builtin domain; unverified terminating single-valued $bitstr_to_int/$int_to_bitstr or bitwise builtin closure.

**CRC:** MAYBE; sort decreasing, sufficient completeness, operational termination, and Church-Rosser prerequisites unverified.

Source clauses checked:

- `sweeps/remeasure-69145b19/spec-69145b19/3-operations/3-operations.spectec:152`: def $bin_minus(D i_l, D i_r) = D $(i_l - i_r)

- `sweeps/remeasure-69145b19/spec-69145b19/3-operations/3-operations.spectec:153`: def $bin_minus(w W i_l, w W i_r) = w W i' -- if i_l' = $bitstr_to_int(w, i_l) -- if i_r' = $bitstr_to_int(w, i_r) -- if i' = $int_to_bitstr(w, $(i_l' - i_r'))

- `sweeps/remeasure-69145b19/spec-69145b19/3-operations/3-operations.spectec:157`: def $bin_minus(w S i_l, w S i_r) = w S i' -- if i_l' = $bitstr_to_int(w, i_l) -- if i_r' = $bitstr_to_int(w, i_r) -- if i' = $int_to_bitstr(w, $(i_l' - i_r'))

<a id="rep-022"></a>

## rep-022: `$bin_mod`

**Verdict:** UNKNOWN. **Scope:** source_ground_value_inputs. **Classification:** unresolved.

The D and W numeric heads are disjoint, and each performs one quotient/remainder operation. Zero divisor or undefined builtin arithmetic yields no derivation, not two results. Single-valuedness is conditional on deterministic arithmetic and conversion builtins on defined operands. The source branch partition rules out a direct root conflict, but the W/S branch closure uses unproved bit-string conversion or bitwise builtins. Without their termination and unique-result contract, feasible reductions below the root are not yet proved joinable; the D-only case does not settle the whole declared domain.

**Source:** `sweeps/remeasure-69145b19/spec-69145b19/3-operations/3-operations.spectec:232`, `sweeps/remeasure-69145b19/spec-69145b19/3-operations/3-operations.spectec:233`.

**Dependencies:** well-formed value tags and widths; deterministic arithmetic/bit-string builtins; defined builtin domain; unverified terminating single-valued $bitstr_to_int/$int_to_bitstr or bitwise builtin closure.

**CRC:** MAYBE; sort decreasing, sufficient completeness, operational termination, and Church-Rosser prerequisites unverified.

Source clauses checked:

- `sweeps/remeasure-69145b19/spec-69145b19/3-operations/3-operations.spectec:232`: def $bin_mod(D i_l, D i_r) = D $(i_l \ i_r)

- `sweeps/remeasure-69145b19/spec-69145b19/3-operations/3-operations.spectec:233`: def $bin_mod(w W i_l, w W i_r) = w W i' -- if i_l' = $bitstr_to_int(w, i_l) -- if i_r' = $bitstr_to_int(w, i_r) -- if i' = $int_to_bitstr(w, $(i_l' \ i_r'))

<a id="rep-023"></a>

## rep-023: `$bin_mul`

**Verdict:** UNKNOWN. **Scope:** source_ground_value_inputs. **Classification:** unresolved.

The D, W, and S numeric heads are disjoint; each performs a fixed arithmetic expression and at most one width conversion. Single-valuedness is conditional on deterministic arithmetic and conversion builtins on defined operands. The source branch partition rules out a direct root conflict, but the W/S branch closure uses unproved bit-string conversion or bitwise builtins. Without their termination and unique-result contract, feasible reductions below the root are not yet proved joinable; the D-only case does not settle the whole declared domain.

**Source:** `sweeps/remeasure-69145b19/spec-69145b19/3-operations/3-operations.spectec:200`, `sweeps/remeasure-69145b19/spec-69145b19/3-operations/3-operations.spectec:201`, `sweeps/remeasure-69145b19/spec-69145b19/3-operations/3-operations.spectec:205`.

**Dependencies:** well-formed value tags and widths; deterministic arithmetic/bit-string builtins; defined builtin domain; unverified terminating single-valued $bitstr_to_int/$int_to_bitstr or bitwise builtin closure.

**CRC:** MAYBE; sort decreasing, sufficient completeness, operational termination, and Church-Rosser prerequisites unverified.

Source clauses checked:

- `sweeps/remeasure-69145b19/spec-69145b19/3-operations/3-operations.spectec:200`: def $bin_mul(D i_l, D i_r) = D $(i_l * i_r)

- `sweeps/remeasure-69145b19/spec-69145b19/3-operations/3-operations.spectec:201`: def $bin_mul(w W i_l, w W i_r) = w W i' -- if i_l' = $bitstr_to_int(w, i_l) -- if i_r' = $bitstr_to_int(w, i_r) -- if i' = $int_to_bitstr(w, $(i_l' * i_r'))

- `sweeps/remeasure-69145b19/spec-69145b19/3-operations/3-operations.spectec:205`: def $bin_mul(w S i_l, w S i_r) = w S i' -- if i_l' = $bitstr_to_int(w, i_l) -- if i_r' = $bitstr_to_int(w, i_r) -- if i' = $int_to_bitstr(w, $(i_l' * i_r'))

<a id="rep-024"></a>

## rep-024: `$bin_ne`

**Verdict:** TRUE. **Scope:** source_ground_value_inputs. **Classification:** no_counterexample.

The sole clause negates $bin_eq on the same two values, so it inherits a unique Boolean whenever equality has a unique derivation. Single-valuedness is conditional on deterministic arithmetic and conversion builtins on defined operands. On ground input values, the cited constructor/guard partition leaves at most one feasible source branch; its stated terminating deterministic dependencies make every such derivation join at the same result.

**Source:** `sweeps/remeasure-69145b19/spec-69145b19/3-operations/3-operations.spectec:484`.

**Dependencies:** well-formed value tags and widths; deterministic arithmetic/bit-string builtins; defined builtin domain.

**CRC:** YES; sort decreasing, sufficient completeness, operational termination, and Church-Rosser prerequisites unverified.

Source clauses checked:

- `sweeps/remeasure-69145b19/spec-69145b19/3-operations/3-operations.spectec:484`: def $bin_ne(value_l, value_r) = ~$bin_eq(value_l, value_r)

<a id="rep-025"></a>

## rep-025: `$bin_plus`

**Verdict:** UNKNOWN. **Scope:** source_ground_value_inputs. **Classification:** unresolved.

The D, W, and S numeric heads are disjoint; each performs a fixed arithmetic expression and at most one width conversion. Single-valuedness is conditional on deterministic arithmetic and conversion builtins on defined operands. The source branch partition rules out a direct root conflict, but the W/S branch closure uses unproved bit-string conversion or bitwise builtins. Without their termination and unique-result contract, feasible reductions below the root are not yet proved joinable; the D-only case does not settle the whole declared domain.

**Source:** `sweeps/remeasure-69145b19/spec-69145b19/3-operations/3-operations.spectec:103`, `sweeps/remeasure-69145b19/spec-69145b19/3-operations/3-operations.spectec:104`, `sweeps/remeasure-69145b19/spec-69145b19/3-operations/3-operations.spectec:108`.

**Dependencies:** well-formed value tags and widths; deterministic arithmetic/bit-string builtins; defined builtin domain; unverified terminating single-valued $bitstr_to_int/$int_to_bitstr or bitwise builtin closure.

**CRC:** MAYBE; sort decreasing, sufficient completeness, operational termination, and Church-Rosser prerequisites unverified.

Source clauses checked:

- `sweeps/remeasure-69145b19/spec-69145b19/3-operations/3-operations.spectec:103`: def $bin_plus(D i_l, D i_r) = D $(i_l + i_r)

- `sweeps/remeasure-69145b19/spec-69145b19/3-operations/3-operations.spectec:104`: def $bin_plus(w W i_l, w W i_r) = w W i' -- if i_l' = $bitstr_to_int(w, i_l) -- if i_r' = $bitstr_to_int(w, i_r) -- if i' = $int_to_bitstr(w, $(i_l' + i_r'))

- `sweeps/remeasure-69145b19/spec-69145b19/3-operations/3-operations.spectec:108`: def $bin_plus(w S i_l, w S i_r) = w S i' -- if i_l' = $bitstr_to_int(w, i_l) -- if i_r' = $bitstr_to_int(w, i_r) -- if i' = $int_to_bitstr(w, $(i_l' + i_r'))

<a id="rep-026"></a>

## rep-026: `$bin_satminus`

**Verdict:** UNKNOWN. **Scope:** source_ground_value_inputs. **Classification:** unresolved.

The unsigned W branch is separate from the signed S branches. For signed operands, the guards sum/difference > 0 and <= 0 are complementary, and each computes one bounded bit string. Single-valuedness is conditional on deterministic arithmetic and conversion builtins on defined operands. The source branch partition rules out a direct root conflict, but the W/S branch closure uses unproved bit-string conversion or bitwise builtins. Without their termination and unique-result contract, feasible reductions below the root are not yet proved joinable; the D-only case does not settle the whole declared domain.

**Source:** `sweeps/remeasure-69145b19/spec-69145b19/3-operations/3-operations.spectec:170`, `sweeps/remeasure-69145b19/spec-69145b19/3-operations/3-operations.spectec:173`, `sweeps/remeasure-69145b19/spec-69145b19/3-operations/3-operations.spectec:182`.

**Dependencies:** well-formed value tags and widths; deterministic arithmetic/bit-string builtins; defined builtin domain; unverified terminating single-valued $bitstr_to_int/$int_to_bitstr or bitwise builtin closure.

**CRC:** MAYBE; sort decreasing, sufficient completeness, operational termination, and Church-Rosser prerequisites unverified.

Source clauses checked:

- `sweeps/remeasure-69145b19/spec-69145b19/3-operations/3-operations.spectec:170`: def $bin_satminus(w W i_l, w W i_r) = w W i' -- if i = $(i_l - i_r) -- if i' = $ite<int>($(i >= 0), i, 0)

- `sweeps/remeasure-69145b19/spec-69145b19/3-operations/3-operations.spectec:173`: def $bin_satminus(w S i_l, w S i_r) = w S i''' -- if i_l' = $bitstr_to_int(w, i_l) -- if i_r' = $bitstr_to_int(w, i_r) -- if i' = $(i_l' - i_r') -- if $(i' > 0) -- if w' = $(w - 1) -- if i_max = $pow2(w') -- if i'' = $ite<int>($(i' < i_max), i', $(i_max - 1)) -- if i''' = $int_to_bitstr(w, i'')

- `sweeps/remeasure-69145b19/spec-69145b19/3-operations/3-operations.spectec:182`: def $bin_satminus(w S i_l, w S i_r) = w S i''' -- if i_l' = $bitstr_to_int(w, i_l) -- if i_r' = $bitstr_to_int(w, i_r) -- if i' = $(i_l' - i_r') -- if $(i' <= 0) -- if w' = $(w - 1) -- if i_min = -$pow2(w') -- if i'' = $ite<int>($(i' >= i_min), i', i_min) -- if i''' = $int_to_bitstr(w, i'')

<a id="rep-027"></a>

## rep-027: `$bin_satplus`

**Verdict:** UNKNOWN. **Scope:** source_ground_value_inputs. **Classification:** unresolved.

The unsigned W branch is separate from the signed S branches. For signed operands, the guards sum/difference > 0 and <= 0 are complementary, and each computes one bounded bit string. Single-valuedness is conditional on deterministic arithmetic and conversion builtins on defined operands. The source branch partition rules out a direct root conflict, but the W/S branch closure uses unproved bit-string conversion or bitwise builtins. Without their termination and unique-result contract, feasible reductions below the root are not yet proved joinable; the D-only case does not settle the whole declared domain.

**Source:** `sweeps/remeasure-69145b19/spec-69145b19/3-operations/3-operations.spectec:121`, `sweeps/remeasure-69145b19/spec-69145b19/3-operations/3-operations.spectec:125`, `sweeps/remeasure-69145b19/spec-69145b19/3-operations/3-operations.spectec:134`.

**Dependencies:** well-formed value tags and widths; deterministic arithmetic/bit-string builtins; defined builtin domain; unverified terminating single-valued $bitstr_to_int/$int_to_bitstr or bitwise builtin closure.

**CRC:** MAYBE; sort decreasing, sufficient completeness, operational termination, and Church-Rosser prerequisites unverified.

Source clauses checked:

- `sweeps/remeasure-69145b19/spec-69145b19/3-operations/3-operations.spectec:121`: def $bin_satplus(w W i_l, w W i_r) = w W i' -- if i = $(i_l + i_r) -- if i_max = $pow2(w) -- if i' = $ite<int>($(i < i_max), i, $(i_max - 1))

- `sweeps/remeasure-69145b19/spec-69145b19/3-operations/3-operations.spectec:125`: def $bin_satplus(w S i_l, w S i_r) = w S i''' -- if i_l' = $bitstr_to_int(w, i_l) -- if i_r' = $bitstr_to_int(w, i_r) -- if i' = $(i_l' + i_r') -- if $(i' > 0) -- if w' = $(w - 1) -- if i_max = $pow2(w') -- if i'' = $ite<int>($(i' < i_max), i', $(i_max - 1)) -- if i''' = $int_to_bitstr(w, i'')

- `sweeps/remeasure-69145b19/spec-69145b19/3-operations/3-operations.spectec:134`: def $bin_satplus(w S i_l, w S i_r) = w S i''' -- if i_l' = $bitstr_to_int(w, i_l) -- if i_r' = $bitstr_to_int(w, i_r) -- if i' = $(i_l' + i_r') -- if $(i' <= 0) -- if w' = $(w - 1) -- if i_min = -$pow2(w') -- if i'' = $ite<int>($(i' >= i_min), i', i_min) -- if i''' = $int_to_bitstr(w, i'')

<a id="rep-028"></a>

## rep-028: `$bound`

**Verdict:** TRUE. **Scope:** source_ground_value_inputs. **Classification:** no_counterexample.

The GLOBAL, BLOCK, and LOCAL cursor heads are disjoint; LOCAL unions exactly the block and local domains. On ground input values, the cited constructor/guard partition leaves at most one feasible source branch; its stated terminating deterministic dependencies make every such derivation join at the same result.

**Source:** `sweeps/remeasure-69145b19/spec-69145b19/5-typing/5.02.1-typing-context.spectec:112`, `sweeps/remeasure-69145b19/spec-69145b19/5-typing/5.02.1-typing-context.spectec:113`, `sweeps/remeasure-69145b19/spec-69145b19/5-typing/5.02.1-typing-context.spectec:114`.

**Dependencies:** functional record selection/update; deterministic called join/set helper if used.

**CRC:** YES; sort decreasing, sufficient completeness, operational termination, and Church-Rosser prerequisites unverified.

Source clauses checked:

- `sweeps/remeasure-69145b19/spec-69145b19/5-typing/5.02.1-typing-context.spectec:112`: def $bound(GLOBAL, TC) = `{ eps `}

- `sweeps/remeasure-69145b19/spec-69145b19/5-typing/5.02.1-typing-context.spectec:113`: def $bound(BLOCK, TC) = $dom_map<typeId, typeDefIR>(TC.BLOCK.TYPE)

- `sweeps/remeasure-69145b19/spec-69145b19/5-typing/5.02.1-typing-context.spectec:114`: def $bound(LOCAL, TC) = $union_set<typeId>(B_block, B_local) -- if B_block = $bound(BLOCK, TC) -- if B_local = $dom_map<typeId, typeDefIR>(TC.LOCAL.TYPE) ;; ;; Frame entry and exit ;;

<a id="rep-029"></a>

## rep-029: `$cast_string`

**Verdict:** TRUE. **Scope:** source_ground_value_inputs. **Classification:** no_counterexample.

The sole STRING cast clause returns the input string value; casts to other types have no derivation here. On ground input values, the cited constructor/guard partition leaves at most one feasible source branch; its stated terminating deterministic dependencies make every such derivation join at the same result.

**Source:** `sweeps/remeasure-69145b19/spec-69145b19/3-operations/3-operations.spectec:684`.

**Dependencies:** distinct type constructors.

**CRC:** YES; sort decreasing, sufficient completeness, operational termination, and Church-Rosser prerequisites unverified.

Source clauses checked:

- `sweeps/remeasure-69145b19/spec-69145b19/3-operations/3-operations.spectec:684`: def $cast_string(STRING, stringValue) = stringValue

<a id="rep-030"></a>

## rep-030: `$constructorTypeDef_of_externConstructorPrototypeIR`

**Verdict:** TRUE. **Scope:** source_ground_value_inputs. **Classification:** no_counterexample.

A single constructor-decomposition clause projects or rebuilds the specified component, with no competing source clause. On ground input values, the cited constructor/guard partition leaves at most one feasible source branch; its stated terminating deterministic dependencies make every such derivation join at the same result.

**Source:** `sweeps/remeasure-69145b19/spec-69145b19/5-typing/5.11-typing-declaration.spectec:581`.

**Dependencies:** unique product constructor decomposition.

**CRC:** YES; sort decreasing, sufficient completeness, operational termination, and Church-Rosser prerequisites unverified.

Source clauses checked:

- `sweeps/remeasure-69145b19/spec-69145b19/5-typing/5.11-typing-declaration.spectec:581`: def $constructorTypeDef_of_externConstructorPrototypeIR( typeParameterListIR_expl, typeIR, _ nameIR `< ',' typeParameterListIR_impl `> `( parameterIR* `) ';') = constructorTypeDefIR -- if typeParameterListIR = typeParameterListIR_expl ++ typeParameterListIR_impl -- if constructorTypeDefIR = CONSTRUCTOR `< typeParameterListIR_expl ',' typeParamet...

<a id="rep-031"></a>

## rep-031: `$direction_of_parameterIR`

**Verdict:** TRUE. **Scope:** source_ground_value_inputs. **Classification:** no_counterexample.

A single constructor-decomposition clause projects or rebuilds the specified component, with no competing source clause. On ground input values, the cited constructor/guard partition leaves at most one feasible source branch; its stated terminating deterministic dependencies make every such derivation join at the same result.

**Source:** `sweeps/remeasure-69145b19/spec-69145b19/2-static-runtime/2.3.2-type-callable-aux.spectec:11`.

**Dependencies:** unique product constructor decomposition.

**CRC:** YES; sort decreasing, sufficient completeness, operational termination, and Church-Rosser prerequisites unverified.

Source clauses checked:

- `sweeps/remeasure-69145b19/spec-69145b19/2-static-runtime/2.3.2-type-callable-aux.spectec:11`: def $direction_of_parameterIR(_ direction _ _ _) = direction

<a id="rep-032"></a>

## rep-032: `$empty_callableTypeDefEnv`

**Verdict:** TRUE. **Scope:** source_ground_value_inputs. **Classification:** no_counterexample.

This nullary constructor has one source clause assembling fixed empty maps/records and fixed flags. It admits only that resulting value. On ground input values, the cited constructor/guard partition leaves at most one feasible source branch; its stated terminating deterministic dependencies make every such derivation join at the same result.

**Source:** `sweeps/remeasure-69145b19/spec-69145b19/5-typing/5.01-static-env.spectec:27`.

**Dependencies:** single-valued empty-map builtin and record construction.

**CRC:** YES; sort decreasing, sufficient completeness, operational termination, and Church-Rosser prerequisites unverified.

Source clauses checked:

- `sweeps/remeasure-69145b19/spec-69145b19/5-typing/5.01-static-env.spectec:27`: def $empty_callableTypeDefEnv = $empty_map<callableId, callableTypeDefIR> ;; Map from constructor identifiers to constructor type definitions

<a id="rep-033"></a>

## rep-033: `$empty_constructorTypeDefEnv`

**Verdict:** TRUE. **Scope:** source_ground_value_inputs. **Classification:** no_counterexample.

This nullary constructor has one source clause assembling fixed empty maps/records and fixed flags. It admits only that resulting value. On ground input values, the cited constructor/guard partition leaves at most one feasible source branch; its stated terminating deterministic dependencies make every such derivation join at the same result.

**Source:** `sweeps/remeasure-69145b19/spec-69145b19/5-typing/5.01-static-env.spectec:34`.

**Dependencies:** single-valued empty-map builtin and record construction.

**CRC:** YES; sort decreasing, sufficient completeness, operational termination, and Church-Rosser prerequisites unverified.

Source clauses checked:

- `sweeps/remeasure-69145b19/spec-69145b19/5-typing/5.01-static-env.spectec:34`: def $empty_constructorTypeDefEnv = $empty_map<constructorId, constructorTypeDefIR>

<a id="rep-034"></a>

## rep-034: `$empty_tableContext`

**Verdict:** TRUE. **Scope:** source_ground_value_inputs. **Classification:** no_counterexample.

This nullary constructor has one source clause assembling fixed empty maps/records and fixed flags. It admits only that resulting value. On ground input values, the cited constructor/guard partition leaves at most one feasible source branch; its stated terminating deterministic dependencies make every such derivation join at the same result.

**Source:** `sweeps/remeasure-69145b19/spec-69145b19/5-typing/5.02.2-typing-table-context.spectec:51`.

**Dependencies:** single-valued empty-map builtin and record construction.

**CRC:** YES; sort decreasing, sufficient completeness, operational termination, and Church-Rosser prerequisites unverified.

Source clauses checked:

- `sweeps/remeasure-69145b19/spec-69145b19/5-typing/5.02.2-typing-table-context.spectec:51`: def $empty_tableContext = { KEYS eps, ACTIONS eps, PRIORITIES matchPriority, ENTRIES matchEntries, MODE NONE } -- if matchPriority = { DELTA 1, LARGEST_WINS true }

<a id="rep-035"></a>

## rep-035: `$empty_typeDefEnv`

**Verdict:** TRUE. **Scope:** source_ground_value_inputs. **Classification:** no_counterexample.

This nullary constructor has one source clause assembling fixed empty maps/records and fixed flags. It admits only that resulting value. On ground input values, the cited constructor/guard partition leaves at most one feasible source branch; its stated terminating deterministic dependencies make every such derivation join at the same result.

**Source:** `sweeps/remeasure-69145b19/spec-69145b19/5-typing/5.01-static-env.spectec:20`.

**Dependencies:** single-valued empty-map builtin and record construction.

**CRC:** YES; sort decreasing, sufficient completeness, operational termination, and Church-Rosser prerequisites unverified.

Source clauses checked:

- `sweeps/remeasure-69145b19/spec-69145b19/5-typing/5.01-static-env.spectec:20`: def $empty_typeDefEnv = $empty_map<typeId, typeDefIR> ;; Map from callable identifiers to callable type definitions

<a id="rep-036"></a>

## rep-036: `$empty_typeFrame`

**Verdict:** TRUE. **Scope:** source_ground_value_inputs. **Classification:** no_counterexample.

This nullary constructor has one source clause assembling fixed empty maps/records and fixed flags. It admits only that resulting value. On ground input values, the cited constructor/guard partition leaves at most one feasible source branch; its stated terminating deterministic dependencies make every such derivation join at the same result.

**Source:** `sweeps/remeasure-69145b19/spec-69145b19/5-typing/5.01-static-env.spectec:13`.

**Dependencies:** single-valued empty-map builtin and record construction.

**CRC:** YES; sort decreasing, sufficient completeness, operational termination, and Church-Rosser prerequisites unverified.

Source clauses checked:

- `sweeps/remeasure-69145b19/spec-69145b19/5-typing/5.01-static-env.spectec:13`: def $empty_typeFrame = $empty_map<id, varTypeIR> ;; Map from type identifiers to type definitions

<a id="rep-037"></a>

## rep-037: `$empty_typingContext`

**Verdict:** TRUE. **Scope:** source_ground_value_inputs. **Classification:** no_counterexample.

This nullary constructor has one source clause assembling fixed empty maps/records and fixed flags. It admits only that resulting value. On ground input values, the cited constructor/guard partition leaves at most one feasible source branch; its stated terminating deterministic dependencies make every such derivation join at the same result.

**Source:** `sweeps/remeasure-69145b19/spec-69145b19/5-typing/5.02.1-typing-context.spectec:83`.

**Dependencies:** single-valued empty-map builtin and record construction.

**CRC:** YES; sort decreasing, sufficient completeness, operational termination, and Church-Rosser prerequisites unverified.

Source clauses checked:

- `sweeps/remeasure-69145b19/spec-69145b19/5-typing/5.02.1-typing-context.spectec:83`: def $empty_typingContext = TC -- if globalTypingLayer = { CONSTRUCTOR $empty_constructorTypeDefEnv, TYPE $empty_typeDefEnv, CALLABLE $empty_callableTypeDefEnv, FRAME $empty_typeFrame } -- if blockTypingLayer = { KIND _EMPTY, TYPE $empty_typeDefEnv,

<a id="rep-038"></a>

## rep-038: `$enter_loop_t`

**Verdict:** TRUE. **Scope:** source_ground_value_inputs. **Classification:** no_counterexample.

A single clause projects, joins, or updates one fixed context field; no source clause competes for the same input. On ground input values, the cited constructor/guard partition leaves at most one feasible source branch; its stated terminating deterministic dependencies make every such derivation join at the same result.

**Source:** `sweeps/remeasure-69145b19/spec-69145b19/5-typing/5.02.1-typing-context.spectec:150`.

**Dependencies:** functional record selection/update; deterministic called join/set helper if used.

**CRC:** YES; sort decreasing, sufficient completeness, operational termination, and Church-Rosser prerequisites unverified.

Source clauses checked:

- `sweeps/remeasure-69145b19/spec-69145b19/5-typing/5.02.1-typing-context.spectec:150`: def $enter_loop_t(TC) = TC [ .LOOP = IN ]

<a id="rep-039"></a>

## rep-039: `$enter_t`

**Verdict:** TRUE. **Scope:** source_ground_value_inputs. **Classification:** no_counterexample.

A single clause projects, joins, or updates one fixed context field; no source clause competes for the same input. On ground input values, the cited constructor/guard partition leaves at most one feasible source branch; its stated terminating deterministic dependencies make every such derivation join at the same result.

**Source:** `sweeps/remeasure-69145b19/spec-69145b19/5-typing/5.02.1-typing-context.spectec:124`.

**Dependencies:** functional record selection/update; deterministic called join/set helper if used.

**CRC:** YES; sort decreasing, sufficient completeness, operational termination, and Church-Rosser prerequisites unverified.

Source clauses checked:

- `sweeps/remeasure-69145b19/spec-69145b19/5-typing/5.02.1-typing-context.spectec:124`: def $enter_t(TC) = TC[ .LOCAL.FRAMES = $empty_typeFrame :: TC.LOCAL.FRAMES ]

<a id="rep-040"></a>

## rep-040: `$exit_t`

**Verdict:** TRUE. **Scope:** source_ground_value_inputs. **Classification:** no_counterexample.

One head/tail decomposition of the innermost frame list is possible; the empty-list input is simply undefined. On ground input values, the cited constructor/guard partition leaves at most one feasible source branch; its stated terminating deterministic dependencies make every such derivation join at the same result.

**Source:** `sweeps/remeasure-69145b19/spec-69145b19/5-typing/5.02.1-typing-context.spectec:129`.

**Dependencies:** functional record selection/update; deterministic called join/set helper if used.

**CRC:** MAYBE; sort decreasing, sufficient completeness, operational termination, and Church-Rosser prerequisites unverified.

Source clauses checked:

- `sweeps/remeasure-69145b19/spec-69145b19/5-typing/5.02.1-typing-context.spectec:129`: def $exit_t(TC) = TC [ .LOCAL.FRAMES = typeFrame_t* ] -- if typeFrame_h :: typeFrame_t* = TC.LOCAL.FRAMES ;; ;; Joining control flow ;;

<a id="rep-041"></a>

## rep-041: `$expression_as_lvalue`

**Verdict:** TRUE. **Scope:** source_ground_parsed_AST_values. **Classification:** no_counterexample.

Reference, member, index, colon slice, plus-colon slice, and parenthesized constructors are distinct in the parsed AST. Each recursive branch removes one outer lvalue/expression constructor and rebuilds the same uniquely selected shape; missing reverse mappings are undefined rather than conflicting. On ground input values, the cited constructor/guard partition leaves at most one feasible source branch; its stated terminating deterministic dependencies make every such derivation join at the same result.

**Source:** `sweeps/remeasure-69145b19/spec-69145b19/1-p4-surface/1-syntax.spectec:703`, `sweeps/remeasure-69145b19/spec-69145b19/1-p4-surface/1-syntax.spectec:704`, `sweeps/remeasure-69145b19/spec-69145b19/1-p4-surface/1-syntax.spectec:706`, `sweeps/remeasure-69145b19/spec-69145b19/1-p4-surface/1-syntax.spectec:709`, `sweeps/remeasure-69145b19/spec-69145b19/1-p4-surface/1-syntax.spectec:712`, `sweeps/remeasure-69145b19/spec-69145b19/1-p4-surface/1-syntax.spectec:715`.

**Dependencies:** unique parsed AST constructors; inductive single-valuedness on subexpression.

**CRC:** MAYBE; sort decreasing, sufficient completeness, operational termination, and Church-Rosser prerequisites unverified.

Source clauses checked:

- `sweeps/remeasure-69145b19/spec-69145b19/1-p4-surface/1-syntax.spectec:703`: def $expression_as_lvalue(referenceExpression) = referenceExpression

- `sweeps/remeasure-69145b19/spec-69145b19/1-p4-surface/1-syntax.spectec:704`: def $expression_as_lvalue(expression '.' member) = lvalue '.' member -- if lvalue = $expression_as_lvalue(expression)

- `sweeps/remeasure-69145b19/spec-69145b19/1-p4-surface/1-syntax.spectec:706`: def $expression_as_lvalue(expression_base `[ expression_index `]) = lvalue_base `[ expression_index `] -- if lvalue_base = $expression_as_lvalue(expression_base)

- `sweeps/remeasure-69145b19/spec-69145b19/1-p4-surface/1-syntax.spectec:709`: def $expression_as_lvalue(expression_base `[ expression_hi ':' expression_lo `]) = lvalue_base `[ expression_hi ':' expression_lo `] -- if lvalue_base = $expression_as_lvalue(expression_base)

- `sweeps/remeasure-69145b19/spec-69145b19/1-p4-surface/1-syntax.spectec:712`: def $expression_as_lvalue(expression_base `[ expression_hi '+:' expression_lo `]) = lvalue_base `[ expression_hi '+:' expression_lo `] -- if lvalue_base = $expression_as_lvalue(expression_base)

- `sweeps/remeasure-69145b19/spec-69145b19/1-p4-surface/1-syntax.spectec:715`: def $expression_as_lvalue(`( expression `)) = `( lvalue `) -- if lvalue = $expression_as_lvalue(expression) ;; ;; Statements ;; ;; ;;;; Empty statements

<a id="rep-042"></a>

## rep-042: `$find_action`

**Verdict:** TRUE. **Scope:** source_ground_value_inputs. **Classification:** no_counterexample.

Its only clause delegates to the action-list search for the same name. The source result is unique if the map/list search dependencies are single-valued. On ground input values, the cited constructor/guard partition leaves at most one feasible source branch; its stated terminating deterministic dependencies make every such derivation join at the same result.

**Source:** `sweeps/remeasure-69145b19/spec-69145b19/5-typing/5.02.2-typing-table-context.spectec:159`.

**Dependencies:** functional $find_map/$find_maps/$find_non_overloaded where used; unique-key maps; constructor-distinct optional lookup results.

**CRC:** MAYBE; sort decreasing, sufficient completeness, operational termination, and Church-Rosser prerequisites unverified.

Source clauses checked:

- `sweeps/remeasure-69145b19/spec-69145b19/5-typing/5.02.2-typing-table-context.spectec:159`: def $find_action(TBLC, prefixedNameIR) = $find_action'(TBLC.ACTIONS, prefixedNameIR)

<a id="rep-043"></a>

## rep-043: `$find_action_prime`

**Verdict:** TRUE. **Scope:** source_ground_value_inputs. **Classification:** no_counterexample.

The empty list returns eps; on a cons, matching name returns the head payload and unequal name recurses on the tail. Equality and inequality guards cannot both hold, so duplicate later names do not change the first-match result. The source result is unique if the map/list search dependencies are single-valued. On ground input values, the cited constructor/guard partition leaves at most one feasible source branch; its stated terminating deterministic dependencies make every such derivation join at the same result.

**Source:** `sweeps/remeasure-69145b19/spec-69145b19/5-typing/5.02.2-typing-table-context.spectec:161`, `sweeps/remeasure-69145b19/spec-69145b19/5-typing/5.02.2-typing-table-context.spectec:163`, `sweeps/remeasure-69145b19/spec-69145b19/5-typing/5.02.2-typing-table-context.spectec:167`.

**Dependencies:** functional $find_map/$find_maps/$find_non_overloaded where used; unique-key maps; constructor-distinct optional lookup results.

**CRC:** MAYBE; sort decreasing, sufficient completeness, operational termination, and Church-Rosser prerequisites unverified.

Source clauses checked:

- `sweeps/remeasure-69145b19/spec-69145b19/5-typing/5.02.2-typing-table-context.spectec:161`: def $find_action'(eps, prefixedNameIR) = eps

- `sweeps/remeasure-69145b19/spec-69145b19/5-typing/5.02.2-typing-table-context.spectec:163`: def $find_action'(matchAction_h :: matchAction_t*, prefixedNameIR) = (parameterIR*, argumentListIR) -- if prefixedNameIR `( parameterIR* '@' argumentListIR `) = matchAction_h

- `sweeps/remeasure-69145b19/spec-69145b19/5-typing/5.02.2-typing-table-context.spectec:167`: def $find_action'(matchAction_h :: matchAction_t*, prefixedNameIR) = $find_action'(matchAction_t*, prefixedNameIR) -- if prefixedNameIR_h `( _ '@' _ `) = matchAction_h -- if prefixedNameIR_h =/= prefixedNameIR ;; ;; Priority of entries ;;

<a id="rep-044"></a>

## rep-044: `$find_callableDef_non_overloaded_t`

**Verdict:** TRUE. **Scope:** source_ground_value_inputs. **Classification:** no_counterexample.

Qualified and bare names have distinct heads; BLOCK direct hit and fallback are separated by a nonempty versus eps lookup, and LOCAL delegates to BLOCK. The source result is unique if the map/list search dependencies are single-valued. On ground input values, the cited constructor/guard partition leaves at most one feasible source branch; its stated terminating deterministic dependencies make every such derivation join at the same result.

**Source:** `sweeps/remeasure-69145b19/spec-69145b19/5-typing/5.02.1-typing-context.spectec:464`, `sweeps/remeasure-69145b19/spec-69145b19/5-typing/5.02.1-typing-context.spectec:466`, `sweeps/remeasure-69145b19/spec-69145b19/5-typing/5.02.1-typing-context.spectec:468`, `sweeps/remeasure-69145b19/spec-69145b19/5-typing/5.02.1-typing-context.spectec:472`, `sweeps/remeasure-69145b19/spec-69145b19/5-typing/5.02.1-typing-context.spectec:476`, `sweeps/remeasure-69145b19/spec-69145b19/4-p4-ir/4.2-ir-call-overload.spectec:351`.

**Dependencies:** functional $find_map/$find_maps/$find_non_overloaded where used; unique-key maps; constructor-distinct optional lookup results.

**CRC:** MAYBE; sort decreasing, sufficient completeness, operational termination, and Church-Rosser prerequisites unverified.

Source clauses checked:

- `sweeps/remeasure-69145b19/spec-69145b19/5-typing/5.02.1-typing-context.spectec:464`: def $find_callableDef_non_overloaded_t(p, TC, '.' nameIR) = $find_non_overloaded<callableTypeDefIR>(TC.GLOBAL.CALLABLE, nameIR)

- `sweeps/remeasure-69145b19/spec-69145b19/5-typing/5.02.1-typing-context.spectec:466`: def $find_callableDef_non_overloaded_t(GLOBAL, TC, _BARE nameIR) = $find_non_overloaded<callableTypeDefIR>(TC.GLOBAL.CALLABLE, nameIR)

- `sweeps/remeasure-69145b19/spec-69145b19/5-typing/5.02.1-typing-context.spectec:468`: def $find_callableDef_non_overloaded_t(BLOCK, TC, _BARE nameIR) = (callableId, callableTypeDefIR) -- if (callableId, callableTypeDefIR) = $find_non_overloaded<callableTypeDefIR>(TC.BLOCK.CALLABLE, nameIR)

- `sweeps/remeasure-69145b19/spec-69145b19/5-typing/5.02.1-typing-context.spectec:472`: def $find_callableDef_non_overloaded_t(BLOCK, TC, _BARE nameIR) = $find_callableDef_non_overloaded_t(GLOBAL, TC, _BARE nameIR) -- if eps = $find_non_overloaded<callableTypeDefIR>(TC.BLOCK.CALLABLE, nameIR)

- `sweeps/remeasure-69145b19/spec-69145b19/5-typing/5.02.1-typing-context.spectec:476`: def $find_callableDef_non_overloaded_t(LOCAL, TC, _BARE nameIR) = $find_callableDef_non_overloaded_t(BLOCK, TC, _BARE nameIR) ;;; Finder for constructors

<a id="rep-045"></a>

## rep-045: `$find_typeDef_t`

**Verdict:** TRUE. **Scope:** source_ground_value_inputs. **Classification:** no_counterexample.

Qualified and bare names have distinct heads; among bare names, GLOBAL/BLOCK/LOCAL layers are selected by cursor, and each inner-layer hit versus fallback is split by a value versus eps lookup. The source result is unique if the map/list search dependencies are single-valued. On ground input values, the cited constructor/guard partition leaves at most one feasible source branch; its stated terminating deterministic dependencies make every such derivation join at the same result.

**Source:** `sweeps/remeasure-69145b19/spec-69145b19/5-typing/5.02.1-typing-context.spectec:400`, `sweeps/remeasure-69145b19/spec-69145b19/5-typing/5.02.1-typing-context.spectec:403`, `sweeps/remeasure-69145b19/spec-69145b19/5-typing/5.02.1-typing-context.spectec:406`, `sweeps/remeasure-69145b19/spec-69145b19/5-typing/5.02.1-typing-context.spectec:410`, `sweeps/remeasure-69145b19/spec-69145b19/5-typing/5.02.1-typing-context.spectec:414`, `sweeps/remeasure-69145b19/spec-69145b19/5-typing/5.02.1-typing-context.spectec:418`.

**Dependencies:** functional $find_map/$find_maps/$find_non_overloaded where used; unique-key maps; constructor-distinct optional lookup results.

**CRC:** MAYBE; sort decreasing, sufficient completeness, operational termination, and Church-Rosser prerequisites unverified.

Source clauses checked:

- `sweeps/remeasure-69145b19/spec-69145b19/5-typing/5.02.1-typing-context.spectec:400`: def $find_typeDef_t(p, TC, '.' typeId) = $find_map<typeId, typeDefIR>(typeDefEnv, typeId) -- if typeDefEnv = TC.GLOBAL.TYPE

- `sweeps/remeasure-69145b19/spec-69145b19/5-typing/5.02.1-typing-context.spectec:403`: def $find_typeDef_t(GLOBAL, TC, _BARE typeId) = $find_map<typeId, typeDefIR>(typeDefEnv, typeId) -- if typeDefEnv = TC.GLOBAL.TYPE

- `sweeps/remeasure-69145b19/spec-69145b19/5-typing/5.02.1-typing-context.spectec:406`: def $find_typeDef_t(BLOCK, TC, _BARE typeId) = typeDefIR -- if typeDefEnv = TC.BLOCK.TYPE -- if typeDefIR = $find_map<typeId, typeDefIR>(typeDefEnv, typeId)

- `sweeps/remeasure-69145b19/spec-69145b19/5-typing/5.02.1-typing-context.spectec:410`: def $find_typeDef_t(BLOCK, TC, _BARE typeId) = $find_typeDef_t(GLOBAL, TC, _BARE typeId) -- if typeDefEnv = TC.BLOCK.TYPE -- if eps = $find_map<typeId, typeDefIR>(typeDefEnv, typeId)

- `sweeps/remeasure-69145b19/spec-69145b19/5-typing/5.02.1-typing-context.spectec:414`: def $find_typeDef_t(LOCAL, TC, _BARE typeId) = typeDefIR -- if typeDefEnv* = TC.LOCAL.TYPE -- if typeDefIR = $find_maps<typeId, typeDefIR>(typeDefEnv*, typeId)

- `sweeps/remeasure-69145b19/spec-69145b19/5-typing/5.02.1-typing-context.spectec:418`: def $find_typeDef_t(LOCAL, TC, _BARE typeId) = $find_typeDef_t(BLOCK, TC, _BARE typeId) -- if typeDefEnv* = TC.LOCAL.TYPE -- if eps = $find_maps<typeId, typeDefIR>(typeDefEnv*, typeId) ;;; Finder for callables

<a id="rep-046"></a>

## rep-046: `$find_var_t`

**Verdict:** TRUE. **Scope:** source_ground_value_inputs. **Classification:** no_counterexample.

Qualified and bare names have distinct heads; among bare names, GLOBAL/BLOCK/LOCAL layers are selected by cursor, and each inner-layer hit versus fallback is split by a value versus eps lookup. The source result is unique if the map/list search dependencies are single-valued. On ground input values, the cited constructor/guard partition leaves at most one feasible source branch; its stated terminating deterministic dependencies make every such derivation join at the same result.

**Source:** `sweeps/remeasure-69145b19/spec-69145b19/5-typing/5.02.1-typing-context.spectec:368`, `sweeps/remeasure-69145b19/spec-69145b19/5-typing/5.02.1-typing-context.spectec:371`, `sweeps/remeasure-69145b19/spec-69145b19/5-typing/5.02.1-typing-context.spectec:374`, `sweeps/remeasure-69145b19/spec-69145b19/5-typing/5.02.1-typing-context.spectec:377`, `sweeps/remeasure-69145b19/spec-69145b19/5-typing/5.02.1-typing-context.spectec:380`, `sweeps/remeasure-69145b19/spec-69145b19/5-typing/5.02.1-typing-context.spectec:383`.

**Dependencies:** functional $find_map/$find_maps/$find_non_overloaded where used; unique-key maps; constructor-distinct optional lookup results.

**CRC:** MAYBE; sort decreasing, sufficient completeness, operational termination, and Church-Rosser prerequisites unverified.

Source clauses checked:

- `sweeps/remeasure-69145b19/spec-69145b19/5-typing/5.02.1-typing-context.spectec:368`: def $find_var_t('.' id, p, TC) = $find_map<id, varTypeIR>(typeFrame, id) -- if typeFrame = TC.GLOBAL.FRAME

- `sweeps/remeasure-69145b19/spec-69145b19/5-typing/5.02.1-typing-context.spectec:371`: def $find_var_t(_BARE id, GLOBAL, TC) = $find_map<id, varTypeIR>(typeFrame, id) -- if typeFrame = TC.GLOBAL.FRAME

- `sweeps/remeasure-69145b19/spec-69145b19/5-typing/5.02.1-typing-context.spectec:374`: def $find_var_t(_BARE id, BLOCK, TC) = varTypeIR -- if typeFrame = TC.BLOCK.FRAME -- if varTypeIR = $find_map<id, varTypeIR>(typeFrame, id)

- `sweeps/remeasure-69145b19/spec-69145b19/5-typing/5.02.1-typing-context.spectec:377`: def $find_var_t(_BARE id, BLOCK, TC) = $find_var_t(_BARE id, GLOBAL, TC) -- if typeFrame = TC.BLOCK.FRAME -- if eps = $find_map<id, varTypeIR>(typeFrame, id)

- `sweeps/remeasure-69145b19/spec-69145b19/5-typing/5.02.1-typing-context.spectec:380`: def $find_var_t(_BARE id, LOCAL, TC) = varTypeIR -- if typeFrame* = TC.LOCAL.FRAMES -- if varTypeIR = $find_maps<id, varTypeIR>(typeFrame*, id)

- `sweeps/remeasure-69145b19/spec-69145b19/5-typing/5.02.1-typing-context.spectec:383`: def $find_var_t(_BARE id, LOCAL, TC) = $find_var_t(_BARE id, BLOCK, TC) -- if typeFrame* = TC.LOCAL.FRAMES -- if eps = $find_maps<id, varTypeIR>(typeFrame*, id) ;;; Finder for values

<a id="rep-047"></a>

## rep-047: `$find_var_value_t`

**Verdict:** TRUE. **Scope:** source_ground_value_inputs. **Classification:** no_counterexample.

Its only clause extracts the value field from the uniquely found variable type, when one is present. The source result is unique if the map/list search dependencies are single-valued. On ground input values, the cited constructor/guard partition leaves at most one feasible source branch; its stated terminating deterministic dependencies make every such derivation join at the same result.

**Source:** `sweeps/remeasure-69145b19/spec-69145b19/5-typing/5.02.1-typing-context.spectec:392`.

**Dependencies:** functional $find_map/$find_maps/$find_non_overloaded where used; unique-key maps; constructor-distinct optional lookup results.

**CRC:** MAYBE; sort decreasing, sufficient completeness, operational termination, and Church-Rosser prerequisites unverified.

Source clauses checked:

- `sweeps/remeasure-69145b19/spec-69145b19/5-typing/5.02.1-typing-context.spectec:392`: def $find_var_value_t(prefixedNameIR, p, TC) = value -- if _ _ _ value = $find_var_t(prefixedNameIR, p, TC) ;;; Finder for types

<a id="rep-048"></a>

## rep-048: `$flatten_annotationList`

**Verdict:** TRUE. **Scope:** source_ground_parsed_AST_values. **Classification:** no_counterexample.

The source clauses separate empty (where present), singleton (where present), and recursive append constructors of this named grammar category. The recursive branch removes the outer list constructor and appends exactly the captured last element. This establishes a unique result for each derivable parsed AST, assuming that the declared grammar constructors retain their tags. On ground input values, the cited constructor/guard partition leaves at most one feasible source branch; its stated terminating deterministic dependencies make every such derivation join at the same result.

**Source:** `sweeps/remeasure-69145b19/spec-69145b19/1-p4-surface/1-syntax.spectec:1488`, `sweeps/remeasure-69145b19/spec-69145b19/1-p4-surface/1-syntax.spectec:1489`, `sweeps/remeasure-69145b19/spec-69145b19/1-p4-surface/1-syntax.spectec:1490`.

**Dependencies:** unique parsed AST constructor tags; deterministic list append; inductive single-valuedness of smaller list call.

**CRC:** YES; sort decreasing, sufficient completeness, operational termination, and Church-Rosser prerequisites unverified.

Source clauses checked:

- `sweeps/remeasure-69145b19/spec-69145b19/1-p4-surface/1-syntax.spectec:1488`: def $flatten_annotationList(_EMPTY) = eps

- `sweeps/remeasure-69145b19/spec-69145b19/1-p4-surface/1-syntax.spectec:1489`: def $flatten_annotationList(annotation) = annotation

- `sweeps/remeasure-69145b19/spec-69145b19/1-p4-surface/1-syntax.spectec:1490`: def $flatten_annotationList(annotationListNonEmpty annotation) = $flatten_annotationList(annotationListNonEmpty) ++ [ annotation ] ;; ;; P4 program ;;

<a id="rep-049"></a>

## rep-049: `$flatten_blockElementStatementList`

**Verdict:** TRUE. **Scope:** source_ground_parsed_AST_values. **Classification:** no_counterexample.

The source clauses separate empty (where present), singleton (where present), and recursive append constructors of this named grammar category. The recursive branch removes the outer list constructor and appends exactly the captured last element. This establishes a unique result for each derivable parsed AST, assuming that the declared grammar constructors retain their tags. On ground input values, the cited constructor/guard partition leaves at most one feasible source branch; its stated terminating deterministic dependencies make every such derivation join at the same result.

**Source:** `sweeps/remeasure-69145b19/spec-69145b19/1-p4-surface/1-syntax.spectec:945`, `sweeps/remeasure-69145b19/spec-69145b19/1-p4-surface/1-syntax.spectec:946`.

**Dependencies:** unique parsed AST constructor tags; deterministic list append; inductive single-valuedness of smaller list call.

**CRC:** YES; sort decreasing, sufficient completeness, operational termination, and Church-Rosser prerequisites unverified.

Source clauses checked:

- `sweeps/remeasure-69145b19/spec-69145b19/1-p4-surface/1-syntax.spectec:945`: def $flatten_blockElementStatementList(_EMPTY) = eps

- `sweeps/remeasure-69145b19/spec-69145b19/1-p4-surface/1-syntax.spectec:946`: def $flatten_blockElementStatementList( blockElementStatementList blockElementStatement) = $flatten_blockElementStatementList(blockElementStatementList) ++ [ blockElementStatement ] ;; ;;;; Function declarations ;;

<a id="rep-050"></a>

## rep-050: `$flatten_constOpt`

**Verdict:** TRUE. **Scope:** source_ground_parsed_AST_values. **Classification:** no_counterexample.

The empty and present constructors are disjoint; the present branch either returns its payload or delegates to a smaller list. This establishes a unique result for each derivable parsed AST, assuming that the declared grammar constructors retain their tags. On ground input values, the cited constructor/guard partition leaves at most one feasible source branch; its stated terminating deterministic dependencies make every such derivation join at the same result.

**Source:** `sweeps/remeasure-69145b19/spec-69145b19/1-p4-surface/1-syntax.spectec:1280`, `sweeps/remeasure-69145b19/spec-69145b19/1-p4-surface/1-syntax.spectec:1281`.

**Dependencies:** unique parsed AST constructor tags; deterministic list append; inductive single-valuedness of smaller list call.

**CRC:** YES; sort decreasing, sufficient completeness, operational termination, and Church-Rosser prerequisites unverified.

Source clauses checked:

- `sweeps/remeasure-69145b19/spec-69145b19/1-p4-surface/1-syntax.spectec:1280`: def $flatten_constOpt(_EMPTY) = eps

- `sweeps/remeasure-69145b19/spec-69145b19/1-p4-surface/1-syntax.spectec:1281`: def $flatten_constOpt(const) = const ;; ;;;;;;;; Table key property ;;

<a id="rep-051"></a>

## rep-051: `$flatten_constructorParameterListOpt`

**Verdict:** TRUE. **Scope:** source_ground_parsed_AST_values. **Classification:** no_counterexample.

The empty and present constructors are disjoint; the present branch either returns its payload or delegates to a smaller list. This establishes a unique result for each derivable parsed AST, assuming that the declared grammar constructors retain their tags. On ground input values, the cited constructor/guard partition leaves at most one feasible source branch; its stated terminating deterministic dependencies make every such derivation join at the same result.

**Source:** `sweeps/remeasure-69145b19/spec-69145b19/1-p4-surface/1-syntax.spectec:244`, `sweeps/remeasure-69145b19/spec-69145b19/1-p4-surface/1-syntax.spectec:245`.

**Dependencies:** unique parsed AST constructor tags; deterministic list append; inductive single-valuedness of smaller list call.

**CRC:** YES; sort decreasing, sufficient completeness, operational termination, and Church-Rosser prerequisites unverified.

Source clauses checked:

- `sweeps/remeasure-69145b19/spec-69145b19/1-p4-surface/1-syntax.spectec:244`: def $flatten_constructorParameterListOpt(_EMPTY) = eps

- `sweeps/remeasure-69145b19/spec-69145b19/1-p4-surface/1-syntax.spectec:245`: def $flatten_constructorParameterListOpt(`( parameterList `)) = $flatten_parameterList(parameterList) ;; ;; Expression key-value pairs ;;

<a id="rep-052"></a>

## rep-052: `$flatten_controlLocalDeclarationList`

**Verdict:** TRUE. **Scope:** source_ground_parsed_AST_values. **Classification:** no_counterexample.

The source clauses separate empty (where present), singleton (where present), and recursive append constructors of this named grammar category. The recursive branch removes the outer list constructor and appends exactly the captured last element. This establishes a unique result for each derivable parsed AST, assuming that the declared grammar constructors retain their tags. On ground input values, the cited constructor/guard partition leaves at most one feasible source branch; its stated terminating deterministic dependencies make every such derivation join at the same result.

**Source:** `sweeps/remeasure-69145b19/spec-69145b19/1-p4-surface/1-syntax.spectec:1391`, `sweeps/remeasure-69145b19/spec-69145b19/1-p4-surface/1-syntax.spectec:1392`.

**Dependencies:** unique parsed AST constructor tags; deterministic list append; inductive single-valuedness of smaller list call.

**CRC:** YES; sort decreasing, sufficient completeness, operational termination, and Church-Rosser prerequisites unverified.

Source clauses checked:

- `sweeps/remeasure-69145b19/spec-69145b19/1-p4-surface/1-syntax.spectec:1391`: def $flatten_controlLocalDeclarationList(_EMPTY) = eps

- `sweeps/remeasure-69145b19/spec-69145b19/1-p4-surface/1-syntax.spectec:1392`: def $flatten_controlLocalDeclarationList( controlLocalDeclarationList controlLocalDeclaration) = $flatten_controlLocalDeclarationList(controlLocalDeclarationList) ++ [ controlLocalDeclaration ]

<a id="rep-053"></a>

## rep-053: `$flatten_expressionList`

**Verdict:** TRUE. **Scope:** source_ground_parsed_AST_values. **Classification:** no_counterexample.

The source clauses separate empty (where present), singleton (where present), and recursive append constructors of this named grammar category. The recursive branch removes the outer list constructor and appends exactly the captured last element. This establishes a unique result for each derivable parsed AST, assuming that the declared grammar constructors retain their tags. On ground input values, the cited constructor/guard partition leaves at most one feasible source branch; its stated terminating deterministic dependencies make every such derivation join at the same result.

**Source:** `sweeps/remeasure-69145b19/spec-69145b19/1-p4-surface/1-syntax.spectec:429`, `sweeps/remeasure-69145b19/spec-69145b19/1-p4-surface/1-syntax.spectec:430`, `sweeps/remeasure-69145b19/spec-69145b19/1-p4-surface/1-syntax.spectec:431`.

**Dependencies:** unique parsed AST constructor tags; deterministic list append; inductive single-valuedness of smaller list call.

**CRC:** YES; sort decreasing, sufficient completeness, operational termination, and Church-Rosser prerequisites unverified.

Source clauses checked:

- `sweeps/remeasure-69145b19/spec-69145b19/1-p4-surface/1-syntax.spectec:429`: def $flatten_expressionList(_EMPTY) = eps

- `sweeps/remeasure-69145b19/spec-69145b19/1-p4-surface/1-syntax.spectec:430`: def $flatten_expressionList(expression) = expression

- `sweeps/remeasure-69145b19/spec-69145b19/1-p4-surface/1-syntax.spectec:431`: def $flatten_expressionList(expressionList ',' expression) = $flatten_expressionList(expressionList) ++ [ expression ]

<a id="rep-054"></a>

## rep-054: `$flatten_externConstructorOrMethodPrototypeList`

**Verdict:** TRUE. **Scope:** source_ground_parsed_AST_values. **Classification:** no_counterexample.

The source clauses separate empty (where present), singleton (where present), and recursive append constructors of this named grammar category. The recursive branch removes the outer list constructor and appends exactly the captured last element. This establishes a unique result for each derivable parsed AST, assuming that the declared grammar constructors retain their tags. On ground input values, the cited constructor/guard partition leaves at most one feasible source branch; its stated terminating deterministic dependencies make every such derivation join at the same result.

**Source:** `sweeps/remeasure-69145b19/spec-69145b19/1-p4-surface/1-syntax.spectec:1113`, `sweeps/remeasure-69145b19/spec-69145b19/1-p4-surface/1-syntax.spectec:1114`.

**Dependencies:** unique parsed AST constructor tags; deterministic list append; inductive single-valuedness of smaller list call.

**CRC:** YES; sort decreasing, sufficient completeness, operational termination, and Church-Rosser prerequisites unverified.

Source clauses checked:

- `sweeps/remeasure-69145b19/spec-69145b19/1-p4-surface/1-syntax.spectec:1113`: def $flatten_externConstructorOrMethodPrototypeList(_EMPTY) = eps

- `sweeps/remeasure-69145b19/spec-69145b19/1-p4-surface/1-syntax.spectec:1114`: def $flatten_externConstructorOrMethodPrototypeList( externConstructorOrMethodPrototypeList externConstructorOrMethodPrototype) = $flatten_externConstructorOrMethodPrototypeList( externConstructorOrMethodPrototypeList) ++ [ externConstructorOrMethodPrototype ]

<a id="rep-055"></a>

## rep-055: `$flatten_forInitStatementList`

**Verdict:** TRUE. **Scope:** source_ground_parsed_AST_values. **Classification:** no_counterexample.

The source clauses separate empty (where present), singleton (where present), and recursive append constructors of this named grammar category. The recursive branch removes the outer list constructor and appends exactly the captured last element. This establishes a unique result for each derivable parsed AST, assuming that the declared grammar constructors retain their tags. On ground input values, the cited constructor/guard partition leaves at most one feasible source branch; its stated terminating deterministic dependencies make every such derivation join at the same result.

**Source:** `sweeps/remeasure-69145b19/spec-69145b19/1-p4-surface/1-syntax.spectec:844`, `sweeps/remeasure-69145b19/spec-69145b19/1-p4-surface/1-syntax.spectec:845`, `sweeps/remeasure-69145b19/spec-69145b19/1-p4-surface/1-syntax.spectec:846`.

**Dependencies:** unique parsed AST constructor tags; deterministic list append; inductive single-valuedness of smaller list call.

**CRC:** YES; sort decreasing, sufficient completeness, operational termination, and Church-Rosser prerequisites unverified.

Source clauses checked:

- `sweeps/remeasure-69145b19/spec-69145b19/1-p4-surface/1-syntax.spectec:844`: def $flatten_forInitStatementList(_EMPTY) = eps

- `sweeps/remeasure-69145b19/spec-69145b19/1-p4-surface/1-syntax.spectec:845`: def $flatten_forInitStatementList(forInitStatement) = forInitStatement

- `sweeps/remeasure-69145b19/spec-69145b19/1-p4-surface/1-syntax.spectec:846`: def $flatten_forInitStatementList( forInitStatementListNonEmpty ',' forInitStatement) = $flatten_forInitStatementList(forInitStatementListNonEmpty) ++ [ forInitStatement ]

<a id="rep-056"></a>

## rep-056: `$flatten_forUpdateStatementList`

**Verdict:** TRUE. **Scope:** source_ground_parsed_AST_values. **Classification:** no_counterexample.

The source clauses separate empty (where present), singleton (where present), and recursive append constructors of this named grammar category. The recursive branch removes the outer list constructor and appends exactly the captured last element. This establishes a unique result for each derivable parsed AST, assuming that the declared grammar constructors retain their tags. On ground input values, the cited constructor/guard partition leaves at most one feasible source branch; its stated terminating deterministic dependencies make every such derivation join at the same result.

**Source:** `sweeps/remeasure-69145b19/spec-69145b19/1-p4-surface/1-syntax.spectec:823`, `sweeps/remeasure-69145b19/spec-69145b19/1-p4-surface/1-syntax.spectec:824`, `sweeps/remeasure-69145b19/spec-69145b19/1-p4-surface/1-syntax.spectec:826`.

**Dependencies:** unique parsed AST constructor tags; deterministic list append; inductive single-valuedness of smaller list call.

**CRC:** YES; sort decreasing, sufficient completeness, operational termination, and Church-Rosser prerequisites unverified.

Source clauses checked:

- `sweeps/remeasure-69145b19/spec-69145b19/1-p4-surface/1-syntax.spectec:823`: def $flatten_forUpdateStatementList(_EMPTY) = eps

- `sweeps/remeasure-69145b19/spec-69145b19/1-p4-surface/1-syntax.spectec:824`: def $flatten_forUpdateStatementList(forUpdateStatement) = forUpdateStatement

- `sweeps/remeasure-69145b19/spec-69145b19/1-p4-surface/1-syntax.spectec:826`: def $flatten_forUpdateStatementList( forUpdateStatementListNonEmpty ',' forUpdateStatement) = $flatten_forUpdateStatementList(forUpdateStatementListNonEmpty) ++ [ forUpdateStatement ]

<a id="rep-057"></a>

## rep-057: `$flatten_nameList`

**Verdict:** TRUE. **Scope:** source_ground_parsed_AST_values. **Classification:** no_counterexample.

The source clauses separate empty (where present), singleton (where present), and recursive append constructors of this named grammar category. The recursive branch removes the outer list constructor and appends exactly the captured last element. This establishes a unique result for each derivable parsed AST, assuming that the declared grammar constructors retain their tags. On ground input values, the cited constructor/guard partition leaves at most one feasible source branch; its stated terminating deterministic dependencies make every such derivation join at the same result.

**Source:** `sweeps/remeasure-69145b19/spec-69145b19/1-p4-surface/1-syntax.spectec:93`, `sweeps/remeasure-69145b19/spec-69145b19/1-p4-surface/1-syntax.spectec:94`.

**Dependencies:** unique parsed AST constructor tags; deterministic list append; inductive single-valuedness of smaller list call.

**CRC:** YES; sort decreasing, sufficient completeness, operational termination, and Church-Rosser prerequisites unverified.

Source clauses checked:

- `sweeps/remeasure-69145b19/spec-69145b19/1-p4-surface/1-syntax.spectec:93`: def $flatten_nameList(name) = name

- `sweeps/remeasure-69145b19/spec-69145b19/1-p4-surface/1-syntax.spectec:94`: def $flatten_nameList(nameList ',' name) = $flatten_nameList(nameList) ++ [ name ]

<a id="rep-058"></a>

## rep-058: `$flatten_namedExpressionList`

**Verdict:** TRUE. **Scope:** source_ground_parsed_AST_values. **Classification:** no_counterexample.

The source clauses separate empty (where present), singleton (where present), and recursive append constructors of this named grammar category. The recursive branch removes the outer list constructor and appends exactly the captured last element. This establishes a unique result for each derivable parsed AST, assuming that the declared grammar constructors retain their tags. On ground input values, the cited constructor/guard partition leaves at most one feasible source branch; its stated terminating deterministic dependencies make every such derivation join at the same result.

**Source:** `sweeps/remeasure-69145b19/spec-69145b19/1-p4-surface/1-syntax.spectec:260`, `sweeps/remeasure-69145b19/spec-69145b19/1-p4-surface/1-syntax.spectec:261`.

**Dependencies:** unique parsed AST constructor tags; deterministic list append; inductive single-valuedness of smaller list call.

**CRC:** YES; sort decreasing, sufficient completeness, operational termination, and Church-Rosser prerequisites unverified.

Source clauses checked:

- `sweeps/remeasure-69145b19/spec-69145b19/1-p4-surface/1-syntax.spectec:260`: def $flatten_namedExpressionList(namedExpression) = namedExpression

- `sweeps/remeasure-69145b19/spec-69145b19/1-p4-surface/1-syntax.spectec:261`: def $flatten_namedExpressionList(namedExpressionList ',' namedExpression) = $flatten_namedExpressionList(namedExpressionList) ++ [ namedExpression ] ;; ;; Expressions ;; ;; ;;;; Literal expressions

<a id="rep-059"></a>

## rep-059: `$flatten_objectDeclarationList`

**Verdict:** TRUE. **Scope:** source_ground_parsed_AST_values. **Classification:** no_counterexample.

The source clauses separate empty (where present), singleton (where present), and recursive append constructors of this named grammar category. The recursive branch removes the outer list constructor and appends exactly the captured last element. This establishes a unique result for each derivable parsed AST, assuming that the declared grammar constructors retain their tags. On ground input values, the cited constructor/guard partition leaves at most one feasible source branch; its stated terminating deterministic dependencies make every such derivation join at the same result.

**Source:** `sweeps/remeasure-69145b19/spec-69145b19/1-p4-surface/1-syntax.spectec:992`, `sweeps/remeasure-69145b19/spec-69145b19/1-p4-surface/1-syntax.spectec:993`.

**Dependencies:** unique parsed AST constructor tags; deterministic list append; inductive single-valuedness of smaller list call.

**CRC:** YES; sort decreasing, sufficient completeness, operational termination, and Church-Rosser prerequisites unverified.

Source clauses checked:

- `sweeps/remeasure-69145b19/spec-69145b19/1-p4-surface/1-syntax.spectec:992`: def $flatten_objectDeclarationList(_EMPTY) = eps

- `sweeps/remeasure-69145b19/spec-69145b19/1-p4-surface/1-syntax.spectec:993`: def $flatten_objectDeclarationList( objectDeclarationList objectDeclaration) = $flatten_objectDeclarationList(objectDeclarationList) ++ [ objectDeclaration ] ;; ;;;; Error declarations ;;

<a id="rep-060"></a>

## rep-060: `$flatten_p4program`

**Verdict:** TRUE. **Scope:** source_ground_parsed_AST_values. **Classification:** no_counterexample.

The empty, declaration-append, and semicolon-append constructors are distinct; each recursive call removes the final constructor and declaration append has one ordered result. This establishes a unique result for each derivable parsed AST, assuming that the declared grammar constructors retain their tags. On ground input values, the cited constructor/guard partition leaves at most one feasible source branch; its stated terminating deterministic dependencies make every such derivation join at the same result.

**Source:** `sweeps/remeasure-69145b19/spec-69145b19/1-p4-surface/1-syntax.spectec:1504`, `sweeps/remeasure-69145b19/spec-69145b19/1-p4-surface/1-syntax.spectec:1505`, `sweeps/remeasure-69145b19/spec-69145b19/1-p4-surface/1-syntax.spectec:1507`.

**Dependencies:** unique parsed AST constructor tags; deterministic list append; inductive single-valuedness of smaller list call.

**CRC:** YES; sort decreasing, sufficient completeness, operational termination, and Church-Rosser prerequisites unverified.

Source clauses checked:

- `sweeps/remeasure-69145b19/spec-69145b19/1-p4-surface/1-syntax.spectec:1504`: def $flatten_p4program(_EMPTY) = eps

- `sweeps/remeasure-69145b19/spec-69145b19/1-p4-surface/1-syntax.spectec:1505`: def $flatten_p4program(p4program declaration) = $flatten_p4program(p4program) ++ [ declaration ]

- `sweeps/remeasure-69145b19/spec-69145b19/1-p4-surface/1-syntax.spectec:1507`: def $flatten_p4program(p4program ';') = $flatten_p4program(p4program)

<a id="rep-061"></a>

## rep-061: `$flatten_parameterList`

**Verdict:** TRUE. **Scope:** source_ground_parsed_AST_values. **Classification:** no_counterexample.

The source clauses separate empty (where present), singleton (where present), and recursive append constructors of this named grammar category. The recursive branch removes the outer list constructor and appends exactly the captured last element. This establishes a unique result for each derivable parsed AST, assuming that the declared grammar constructors retain their tags. On ground input values, the cited constructor/guard partition leaves at most one feasible source branch; its stated terminating deterministic dependencies make every such derivation join at the same result.

**Source:** `sweeps/remeasure-69145b19/spec-69145b19/1-p4-surface/1-syntax.spectec:224`, `sweeps/remeasure-69145b19/spec-69145b19/1-p4-surface/1-syntax.spectec:225`, `sweeps/remeasure-69145b19/spec-69145b19/1-p4-surface/1-syntax.spectec:226`.

**Dependencies:** unique parsed AST constructor tags; deterministic list append; inductive single-valuedness of smaller list call.

**CRC:** YES; sort decreasing, sufficient completeness, operational termination, and Church-Rosser prerequisites unverified.

Source clauses checked:

- `sweeps/remeasure-69145b19/spec-69145b19/1-p4-surface/1-syntax.spectec:224`: def $flatten_parameterList(_EMPTY) = eps

- `sweeps/remeasure-69145b19/spec-69145b19/1-p4-surface/1-syntax.spectec:225`: def $flatten_parameterList(parameter) = parameter

- `sweeps/remeasure-69145b19/spec-69145b19/1-p4-surface/1-syntax.spectec:226`: def $flatten_parameterList(nonEmptyParameterList ',' parameter) = $flatten_parameterList(nonEmptyParameterList) ++ [ parameter ] ;; ;; Constructor parameters ;;

<a id="rep-062"></a>

## rep-062: `$flatten_parserBlockElementStatementList`

**Verdict:** TRUE. **Scope:** source_ground_parsed_AST_values. **Classification:** no_counterexample.

The source clauses separate empty (where present), singleton (where present), and recursive append constructors of this named grammar category. The recursive branch removes the outer list constructor and appends exactly the captured last element. This establishes a unique result for each derivable parsed AST, assuming that the declared grammar constructors retain their tags. On ground input values, the cited constructor/guard partition leaves at most one feasible source branch; its stated terminating deterministic dependencies make every such derivation join at the same result.

**Source:** `sweeps/remeasure-69145b19/spec-69145b19/1-p4-surface/1-syntax.spectec:1197`, `sweeps/remeasure-69145b19/spec-69145b19/1-p4-surface/1-syntax.spectec:1198`.

**Dependencies:** unique parsed AST constructor tags; deterministic list append; inductive single-valuedness of smaller list call.

**CRC:** YES; sort decreasing, sufficient completeness, operational termination, and Church-Rosser prerequisites unverified.

Source clauses checked:

- `sweeps/remeasure-69145b19/spec-69145b19/1-p4-surface/1-syntax.spectec:1197`: def $flatten_parserBlockElementStatementList(_EMPTY) = eps

- `sweeps/remeasure-69145b19/spec-69145b19/1-p4-surface/1-syntax.spectec:1198`: def $flatten_parserBlockElementStatementList( parserBlockElementStatementList parserBlockElementStatement ) = $flatten_parserBlockElementStatementList(parserBlockElementStatementList) ++ [ parserBlockElementStatement ]

<a id="rep-063"></a>

## rep-063: `$flatten_parserLocalDeclarationList`

**Verdict:** TRUE. **Scope:** source_ground_parsed_AST_values. **Classification:** no_counterexample.

The source clauses separate empty (where present), singleton (where present), and recursive append constructors of this named grammar category. The recursive branch removes the outer list constructor and appends exactly the captured last element. This establishes a unique result for each derivable parsed AST, assuming that the declared grammar constructors retain their tags. On ground input values, the cited constructor/guard partition leaves at most one feasible source branch; its stated terminating deterministic dependencies make every such derivation join at the same result.

**Source:** `sweeps/remeasure-69145b19/spec-69145b19/1-p4-surface/1-syntax.spectec:1253`, `sweeps/remeasure-69145b19/spec-69145b19/1-p4-surface/1-syntax.spectec:1254`.

**Dependencies:** unique parsed AST constructor tags; deterministic list append; inductive single-valuedness of smaller list call.

**CRC:** YES; sort decreasing, sufficient completeness, operational termination, and Church-Rosser prerequisites unverified.

Source clauses checked:

- `sweeps/remeasure-69145b19/spec-69145b19/1-p4-surface/1-syntax.spectec:1253`: def $flatten_parserLocalDeclarationList(_EMPTY) = eps

- `sweeps/remeasure-69145b19/spec-69145b19/1-p4-surface/1-syntax.spectec:1254`: def $flatten_parserLocalDeclarationList( parserLocalDeclarationList parserLocalDeclaration) = $flatten_parserLocalDeclarationList(parserLocalDeclarationList) ++ [ parserLocalDeclaration ]

<a id="rep-064"></a>

## rep-064: `$flatten_realTypeArgumentList`

**Verdict:** TRUE. **Scope:** source_ground_parsed_AST_values. **Classification:** no_counterexample.

The source clauses separate empty (where present), singleton (where present), and recursive append constructors of this named grammar category. The recursive branch removes the outer list constructor and appends exactly the captured last element. This establishes a unique result for each derivable parsed AST, assuming that the declared grammar constructors retain their tags. On ground input values, the cited constructor/guard partition leaves at most one feasible source branch; its stated terminating deterministic dependencies make every such derivation join at the same result.

**Source:** `sweeps/remeasure-69145b19/spec-69145b19/1-p4-surface/1-syntax.spectec:627`, `sweeps/remeasure-69145b19/spec-69145b19/1-p4-surface/1-syntax.spectec:628`.

**Dependencies:** unique parsed AST constructor tags; deterministic list append; inductive single-valuedness of smaller list call.

**CRC:** YES; sort decreasing, sufficient completeness, operational termination, and Church-Rosser prerequisites unverified.

Source clauses checked:

- `sweeps/remeasure-69145b19/spec-69145b19/1-p4-surface/1-syntax.spectec:627`: def $flatten_realTypeArgumentList(realTypeArgument) = realTypeArgument

- `sweeps/remeasure-69145b19/spec-69145b19/1-p4-surface/1-syntax.spectec:628`: def $flatten_realTypeArgumentList(realTypeArgumentList ',' realTypeArgument) = $flatten_realTypeArgumentList(realTypeArgumentList) ++ [ realTypeArgument ]

<a id="rep-065"></a>

## rep-065: `$flatten_selectCaseList`

**Verdict:** TRUE. **Scope:** source_ground_parsed_AST_values. **Classification:** no_counterexample.

The source clauses separate empty (where present), singleton (where present), and recursive append constructors of this named grammar category. The recursive branch removes the outer list constructor and appends exactly the captured last element. This establishes a unique result for each derivable parsed AST, assuming that the declared grammar constructors retain their tags. On ground input values, the cited constructor/guard partition leaves at most one feasible source branch; its stated terminating deterministic dependencies make every such derivation join at the same result.

**Source:** `sweeps/remeasure-69145b19/spec-69145b19/1-p4-surface/1-syntax.spectec:1145`, `sweeps/remeasure-69145b19/spec-69145b19/1-p4-surface/1-syntax.spectec:1146`.

**Dependencies:** unique parsed AST constructor tags; deterministic list append; inductive single-valuedness of smaller list call.

**CRC:** YES; sort decreasing, sufficient completeness, operational termination, and Church-Rosser prerequisites unverified.

Source clauses checked:

- `sweeps/remeasure-69145b19/spec-69145b19/1-p4-surface/1-syntax.spectec:1145`: def $flatten_selectCaseList(_EMPTY) = eps

- `sweeps/remeasure-69145b19/spec-69145b19/1-p4-surface/1-syntax.spectec:1146`: def $flatten_selectCaseList(selectCaseList selectCase) = $flatten_selectCaseList(selectCaseList) ++ [ selectCase ]

<a id="rep-066"></a>

## rep-066: `$flatten_simpleKeysetExpressionList`

**Verdict:** TRUE. **Scope:** source_ground_parsed_AST_values. **Classification:** no_counterexample.

The source clauses separate empty (where present), singleton (where present), and recursive append constructors of this named grammar category. The recursive branch removes the outer list constructor and appends exactly the captured last element. This establishes a unique result for each derivable parsed AST, assuming that the declared grammar constructors retain their tags. On ground input values, the cited constructor/guard partition leaves at most one feasible source branch; its stated terminating deterministic dependencies make every such derivation join at the same result.

**Source:** `sweeps/remeasure-69145b19/spec-69145b19/1-p4-surface/1-syntax.spectec:594`, `sweeps/remeasure-69145b19/spec-69145b19/1-p4-surface/1-syntax.spectec:596`.

**Dependencies:** unique parsed AST constructor tags; deterministic list append; inductive single-valuedness of smaller list call.

**CRC:** YES; sort decreasing, sufficient completeness, operational termination, and Church-Rosser prerequisites unverified.

Source clauses checked:

- `sweeps/remeasure-69145b19/spec-69145b19/1-p4-surface/1-syntax.spectec:594`: def $flatten_simpleKeysetExpressionList(simpleKeysetExpression) = simpleKeysetExpression

- `sweeps/remeasure-69145b19/spec-69145b19/1-p4-surface/1-syntax.spectec:596`: def $flatten_simpleKeysetExpressionList( simpleKeysetExpressionList ',' simpleKeysetExpression) = $flatten_simpleKeysetExpressionList(simpleKeysetExpressionList) ++ [ simpleKeysetExpression ]

<a id="rep-067"></a>

## rep-067: `$flatten_switchCaseList`

**Verdict:** TRUE. **Scope:** source_ground_parsed_AST_values. **Classification:** no_counterexample.

The source clauses separate empty (where present), singleton (where present), and recursive append constructors of this named grammar category. The recursive branch removes the outer list constructor and appends exactly the captured last element. This establishes a unique result for each derivable parsed AST, assuming that the declared grammar constructors retain their tags. On ground input values, the cited constructor/guard partition leaves at most one feasible source branch; its stated terminating deterministic dependencies make every such derivation join at the same result.

**Source:** `sweeps/remeasure-69145b19/spec-69145b19/1-p4-surface/1-syntax.spectec:881`, `sweeps/remeasure-69145b19/spec-69145b19/1-p4-surface/1-syntax.spectec:882`.

**Dependencies:** unique parsed AST constructor tags; deterministic list append; inductive single-valuedness of smaller list call.

**CRC:** YES; sort decreasing, sufficient completeness, operational termination, and Church-Rosser prerequisites unverified.

Source clauses checked:

- `sweeps/remeasure-69145b19/spec-69145b19/1-p4-surface/1-syntax.spectec:881`: def $flatten_switchCaseList(_EMPTY) = eps

- `sweeps/remeasure-69145b19/spec-69145b19/1-p4-surface/1-syntax.spectec:882`: def $flatten_switchCaseList(switchCaseList switchCase) = $flatten_switchCaseList(switchCaseList) ++ [ switchCase ]

<a id="rep-068"></a>

## rep-068: `$flatten_tableActionList`

**Verdict:** TRUE. **Scope:** source_ground_parsed_AST_values. **Classification:** no_counterexample.

The source clauses separate empty (where present), singleton (where present), and recursive append constructors of this named grammar category. The recursive branch removes the outer list constructor and appends exactly the captured last element. This establishes a unique result for each derivable parsed AST, assuming that the declared grammar constructors retain their tags. On ground input values, the cited constructor/guard partition leaves at most one feasible source branch; its stated terminating deterministic dependencies make every such derivation join at the same result.

**Source:** `sweeps/remeasure-69145b19/spec-69145b19/1-p4-surface/1-syntax.spectec:1315`, `sweeps/remeasure-69145b19/spec-69145b19/1-p4-surface/1-syntax.spectec:1316`.

**Dependencies:** unique parsed AST constructor tags; deterministic list append; inductive single-valuedness of smaller list call.

**CRC:** YES; sort decreasing, sufficient completeness, operational termination, and Church-Rosser prerequisites unverified.

Source clauses checked:

- `sweeps/remeasure-69145b19/spec-69145b19/1-p4-surface/1-syntax.spectec:1315`: def $flatten_tableActionList(_EMPTY) = eps

- `sweeps/remeasure-69145b19/spec-69145b19/1-p4-surface/1-syntax.spectec:1316`: def $flatten_tableActionList(tableActionList tableAction) = $flatten_tableActionList(tableActionList) ++ [ tableAction ] ;; ;;;;;;;; Table entry property ;;

<a id="rep-069"></a>

## rep-069: `$flatten_tableEntryList`

**Verdict:** TRUE. **Scope:** source_ground_parsed_AST_values. **Classification:** no_counterexample.

The source clauses separate empty (where present), singleton (where present), and recursive append constructors of this named grammar category. The recursive branch removes the outer list constructor and appends exactly the captured last element. This establishes a unique result for each derivable parsed AST, assuming that the declared grammar constructors retain their tags. On ground input values, the cited constructor/guard partition leaves at most one feasible source branch; its stated terminating deterministic dependencies make every such derivation join at the same result.

**Source:** `sweeps/remeasure-69145b19/spec-69145b19/1-p4-surface/1-syntax.spectec:1337`, `sweeps/remeasure-69145b19/spec-69145b19/1-p4-surface/1-syntax.spectec:1338`.

**Dependencies:** unique parsed AST constructor tags; deterministic list append; inductive single-valuedness of smaller list call.

**CRC:** YES; sort decreasing, sufficient completeness, operational termination, and Church-Rosser prerequisites unverified.

Source clauses checked:

- `sweeps/remeasure-69145b19/spec-69145b19/1-p4-surface/1-syntax.spectec:1337`: def $flatten_tableEntryList(_EMPTY) = eps

- `sweeps/remeasure-69145b19/spec-69145b19/1-p4-surface/1-syntax.spectec:1338`: def $flatten_tableEntryList(tableEntryList tableEntry) = $flatten_tableEntryList(tableEntryList) ++ [ tableEntry ] ;; ;;;;;;;; Table properties ;;

<a id="rep-070"></a>

## rep-070: `$flatten_tableKeyList`

**Verdict:** TRUE. **Scope:** source_ground_parsed_AST_values. **Classification:** no_counterexample.

The source clauses separate empty (where present), singleton (where present), and recursive append constructors of this named grammar category. The recursive branch removes the outer list constructor and appends exactly the captured last element. This establishes a unique result for each derivable parsed AST, assuming that the declared grammar constructors retain their tags. On ground input values, the cited constructor/guard partition leaves at most one feasible source branch; its stated terminating deterministic dependencies make every such derivation join at the same result.

**Source:** `sweeps/remeasure-69145b19/spec-69145b19/1-p4-surface/1-syntax.spectec:1295`, `sweeps/remeasure-69145b19/spec-69145b19/1-p4-surface/1-syntax.spectec:1296`.

**Dependencies:** unique parsed AST constructor tags; deterministic list append; inductive single-valuedness of smaller list call.

**CRC:** YES; sort decreasing, sufficient completeness, operational termination, and Church-Rosser prerequisites unverified.

Source clauses checked:

- `sweeps/remeasure-69145b19/spec-69145b19/1-p4-surface/1-syntax.spectec:1295`: def $flatten_tableKeyList(_EMPTY) = eps

- `sweeps/remeasure-69145b19/spec-69145b19/1-p4-surface/1-syntax.spectec:1296`: def $flatten_tableKeyList(tableKeyList tableKey) = $flatten_tableKeyList(tableKeyList) ++ [ tableKey ] ;; ;;;;;;;; Table actions property ;;

<a id="rep-071"></a>

## rep-071: `$flatten_tablePropertyList`

**Verdict:** TRUE. **Scope:** source_ground_parsed_AST_values. **Classification:** no_counterexample.

The source clauses separate empty (where present), singleton (where present), and recursive append constructors of this named grammar category. The recursive branch removes the outer list constructor and appends exactly the captured last element. This establishes a unique result for each derivable parsed AST, assuming that the declared grammar constructors retain their tags. On ground input values, the cited constructor/guard partition leaves at most one feasible source branch; its stated terminating deterministic dependencies make every such derivation join at the same result.

**Source:** `sweeps/remeasure-69145b19/spec-69145b19/1-p4-surface/1-syntax.spectec:1357`, `sweeps/remeasure-69145b19/spec-69145b19/1-p4-surface/1-syntax.spectec:1358`.

**Dependencies:** unique parsed AST constructor tags; deterministic list append; inductive single-valuedness of smaller list call.

**CRC:** YES; sort decreasing, sufficient completeness, operational termination, and Church-Rosser prerequisites unverified.

Source clauses checked:

- `sweeps/remeasure-69145b19/spec-69145b19/1-p4-surface/1-syntax.spectec:1357`: def $flatten_tablePropertyList(_EMPTY) = eps

- `sweeps/remeasure-69145b19/spec-69145b19/1-p4-surface/1-syntax.spectec:1358`: def $flatten_tablePropertyList(tablePropertyList tableProperty) = $flatten_tablePropertyList(tablePropertyList) ++ [ tableProperty ]

<a id="rep-072"></a>

## rep-072: `$flatten_typeArgumentList`

**Verdict:** TRUE. **Scope:** source_ground_parsed_AST_values. **Classification:** no_counterexample.

The source clauses separate empty (where present), singleton (where present), and recursive append constructors of this named grammar category. The recursive branch removes the outer list constructor and appends exactly the captured last element. This establishes a unique result for each derivable parsed AST, assuming that the declared grammar constructors retain their tags. On ground input values, the cited constructor/guard partition leaves at most one feasible source branch; its stated terminating deterministic dependencies make every such derivation join at the same result.

**Source:** `sweeps/remeasure-69145b19/spec-69145b19/1-p4-surface/1-syntax.spectec:642`, `sweeps/remeasure-69145b19/spec-69145b19/1-p4-surface/1-syntax.spectec:643`, `sweeps/remeasure-69145b19/spec-69145b19/1-p4-surface/1-syntax.spectec:644`.

**Dependencies:** unique parsed AST constructor tags; deterministic list append; inductive single-valuedness of smaller list call.

**CRC:** YES; sort decreasing, sufficient completeness, operational termination, and Church-Rosser prerequisites unverified.

Source clauses checked:

- `sweeps/remeasure-69145b19/spec-69145b19/1-p4-surface/1-syntax.spectec:642`: def $flatten_typeArgumentList(_EMPTY) = eps

- `sweeps/remeasure-69145b19/spec-69145b19/1-p4-surface/1-syntax.spectec:643`: def $flatten_typeArgumentList(typeArgument) = typeArgument

- `sweeps/remeasure-69145b19/spec-69145b19/1-p4-surface/1-syntax.spectec:644`: def $flatten_typeArgumentList(typeArgumentList ',' typeArgument) = $flatten_typeArgumentList(typeArgumentList) ++ [ typeArgument ] ;; ;; Arguments ;;

<a id="rep-073"></a>

## rep-073: `$flatten_typeFieldList`

**Verdict:** TRUE. **Scope:** source_ground_parsed_AST_values. **Classification:** no_counterexample.

The source clauses separate empty (where present), singleton (where present), and recursive append constructors of this named grammar category. The recursive branch removes the outer list constructor and appends exactly the captured last element. This establishes a unique result for each derivable parsed AST, assuming that the declared grammar constructors retain their tags. On ground input values, the cited constructor/guard partition leaves at most one feasible source branch; its stated terminating deterministic dependencies make every such derivation join at the same result.

**Source:** `sweeps/remeasure-69145b19/spec-69145b19/1-p4-surface/1-syntax.spectec:1034`, `sweeps/remeasure-69145b19/spec-69145b19/1-p4-surface/1-syntax.spectec:1035`.

**Dependencies:** unique parsed AST constructor tags; deterministic list append; inductive single-valuedness of smaller list call.

**CRC:** YES; sort decreasing, sufficient completeness, operational termination, and Church-Rosser prerequisites unverified.

Source clauses checked:

- `sweeps/remeasure-69145b19/spec-69145b19/1-p4-surface/1-syntax.spectec:1034`: def $flatten_typeFieldList(_EMPTY) = eps

- `sweeps/remeasure-69145b19/spec-69145b19/1-p4-surface/1-syntax.spectec:1035`: def $flatten_typeFieldList(typeFieldList typeField) = $flatten_typeFieldList(typeFieldList) ++ [ typeField ]

<a id="rep-074"></a>

## rep-074: `$flatten_typeParameterList`

**Verdict:** TRUE. **Scope:** source_ground_parsed_AST_values. **Classification:** no_counterexample.

The source clauses separate empty (where present), singleton (where present), and recursive append constructors of this named grammar category. The recursive branch removes the outer list constructor and appends exactly the captured last element. This establishes a unique result for each derivable parsed AST, assuming that the declared grammar constructors retain their tags. On ground input values, the cited constructor/guard partition leaves at most one feasible source branch; its stated terminating deterministic dependencies make every such derivation join at the same result.

**Source:** `sweeps/remeasure-69145b19/spec-69145b19/1-p4-surface/1-syntax.spectec:191`, `sweeps/remeasure-69145b19/spec-69145b19/1-p4-surface/1-syntax.spectec:192`.

**Dependencies:** unique parsed AST constructor tags; deterministic list append; inductive single-valuedness of smaller list call.

**CRC:** YES; sort decreasing, sufficient completeness, operational termination, and Church-Rosser prerequisites unverified.

Source clauses checked:

- `sweeps/remeasure-69145b19/spec-69145b19/1-p4-surface/1-syntax.spectec:191`: def $flatten_typeParameterList(typeParameter) = typeParameter

- `sweeps/remeasure-69145b19/spec-69145b19/1-p4-surface/1-syntax.spectec:192`: def $flatten_typeParameterList(typeParameterList ',' typeParameter) = $flatten_typeParameterList(typeParameterList) ++ [ typeParameter ]

<a id="rep-075"></a>

## rep-075: `$flatten_typeParameterListOpt`

**Verdict:** TRUE. **Scope:** source_ground_parsed_AST_values. **Classification:** no_counterexample.

The empty and present constructors are disjoint; the present branch either returns its payload or delegates to a smaller list. This establishes a unique result for each derivable parsed AST, assuming that the declared grammar constructors retain their tags. On ground input values, the cited constructor/guard partition leaves at most one feasible source branch; its stated terminating deterministic dependencies make every such derivation join at the same result.

**Source:** `sweeps/remeasure-69145b19/spec-69145b19/1-p4-surface/1-syntax.spectec:201`, `sweeps/remeasure-69145b19/spec-69145b19/1-p4-surface/1-syntax.spectec:202`.

**Dependencies:** unique parsed AST constructor tags; deterministic list append; inductive single-valuedness of smaller list call.

**CRC:** YES; sort decreasing, sufficient completeness, operational termination, and Church-Rosser prerequisites unverified.

Source clauses checked:

- `sweeps/remeasure-69145b19/spec-69145b19/1-p4-surface/1-syntax.spectec:201`: def $flatten_typeParameterListOpt(_EMPTY) = eps

- `sweeps/remeasure-69145b19/spec-69145b19/1-p4-surface/1-syntax.spectec:202`: def $flatten_typeParameterListOpt(`< typeParameterList `>) = $flatten_typeParameterList(typeParameterList) ;; ;; Parameters ;;

<a id="rep-076"></a>

## rep-076: `$get_tableEntryPriority`

**Verdict:** UNKNOWN. **Scope:** source_ground_value_inputs. **Classification:** unresolved.

The optional priority has disjoint eps and PRIORITY constructors; the latter converts one integer literal to nat. This root case analysis does not close the dependency on $nat_of_integerValue, whose signed bit-string conversion closure is unresolved in the source audit. Joinability for every declared entry literal remains unproved.

**Source:** `sweeps/remeasure-69145b19/spec-69145b19/8-dynamic/8.09.1-eval-control-table.spectec:84`, `sweeps/remeasure-69145b19/spec-69145b19/8-dynamic/8.09.1-eval-control-table.spectec:85`, `sweeps/remeasure-69145b19/spec-69145b19/2-static-runtime/2.1.2-value-aux.spectec:41`.

**Dependencies:** well-formed table entry/mode constructors; deterministic nat conversion and $ite where used; single-valued recursive priority setter; unresolved $nat_of_integerValue closure, including signed $bitstr_to_int.

**CRC:** MAYBE; sort decreasing, sufficient completeness, operational termination, and Church-Rosser prerequisites unverified.

Source clauses checked:

- `sweeps/remeasure-69145b19/spec-69145b19/8-dynamic/8.09.1-eval-control-table.spectec:84`: def $get_tableEntryPriority(eps) = eps

- `sweeps/remeasure-69145b19/spec-69145b19/8-dynamic/8.09.1-eval-control-table.spectec:85`: def $get_tableEntryPriority(PRIORITY '=' integerLiteral ':' ) = n -- if n = $nat_of_integerValue(integerLiteral)

<a id="rep-077"></a>

## rep-077: `$id_of_parameterIR`

**Verdict:** TRUE. **Scope:** source_ground_value_inputs. **Classification:** no_counterexample.

A single constructor-decomposition clause projects or rebuilds the specified component, with no competing source clause. On ground input values, the cited constructor/guard partition leaves at most one feasible source branch; its stated terminating deterministic dependencies make every such derivation join at the same result.

**Source:** `sweeps/remeasure-69145b19/spec-69145b19/2-static-runtime/2.3.2-type-callable-aux.spectec:7`.

**Dependencies:** unique product constructor decomposition.

**CRC:** YES; sort decreasing, sufficient completeness, operational termination, and Church-Rosser prerequisites unverified.

Source clauses checked:

- `sweeps/remeasure-69145b19/spec-69145b19/2-static-runtime/2.3.2-type-callable-aux.spectec:7`: def $id_of_parameterIR(_ _ _ id _) = id

<a id="rep-078"></a>

## rep-078: `$instantiable_extern`

**Verdict:** TRUE. **Scope:** source_ground_value_inputs. **Classification:** no_counterexample.

GLOBAL, BLOCK, and LOCAL cursor constructors are pairwise distinct. Each case returns a fixed Boolean or compares one fixed context-kind field. On ground input values, the cited constructor/guard partition leaves at most one feasible source branch; its stated terminating deterministic dependencies make every such derivation join at the same result.

**Source:** `sweeps/remeasure-69145b19/spec-69145b19/5-typing/5.15.3-typing-constructor-call.spectec:58`, `sweeps/remeasure-69145b19/spec-69145b19/5-typing/5.15.3-typing-constructor-call.spectec:59`, `sweeps/remeasure-69145b19/spec-69145b19/5-typing/5.15.3-typing-constructor-call.spectec:60`.

**Dependencies:** distinct cursor constructors; two-valued context-kind equality.

**CRC:** YES; sort decreasing, sufficient completeness, operational termination, and Church-Rosser prerequisites unverified.

Source clauses checked:

- `sweeps/remeasure-69145b19/spec-69145b19/5-typing/5.15.3-typing-constructor-call.spectec:58`: def $instantiable_extern(GLOBAL, TC, instctxt) = true

- `sweeps/remeasure-69145b19/spec-69145b19/5-typing/5.15.3-typing-constructor-call.spectec:59`: def $instantiable_extern(BLOCK, TC, instctxt) = true

- `sweeps/remeasure-69145b19/spec-69145b19/5-typing/5.15.3-typing-constructor-call.spectec:60`: def $instantiable_extern(LOCAL, TC, instctxt) = true

<a id="rep-079"></a>

## rep-079: `$instantiable_package`

**Verdict:** TRUE. **Scope:** source_ground_value_inputs. **Classification:** no_counterexample.

GLOBAL, BLOCK, and LOCAL cursor constructors are pairwise distinct. Each case returns a fixed Boolean or compares one fixed context-kind field. On ground input values, the cited constructor/guard partition leaves at most one feasible source branch; its stated terminating deterministic dependencies make every such derivation join at the same result.

**Source:** `sweeps/remeasure-69145b19/spec-69145b19/5-typing/5.15.3-typing-constructor-call.spectec:86`, `sweeps/remeasure-69145b19/spec-69145b19/5-typing/5.15.3-typing-constructor-call.spectec:87`, `sweeps/remeasure-69145b19/spec-69145b19/5-typing/5.15.3-typing-constructor-call.spectec:90`.

**Dependencies:** distinct cursor constructors; two-valued context-kind equality.

**CRC:** YES; sort decreasing, sufficient completeness, operational termination, and Church-Rosser prerequisites unverified.

Source clauses checked:

- `sweeps/remeasure-69145b19/spec-69145b19/5-typing/5.15.3-typing-constructor-call.spectec:86`: def $instantiable_package(GLOBAL, TC, instctxt) = true

- `sweeps/remeasure-69145b19/spec-69145b19/5-typing/5.15.3-typing-constructor-call.spectec:87`: def $instantiable_package(BLOCK, TC, instctxt) = blockKind = PACKAGE -- if blockKind = TC.BLOCK.KIND

- `sweeps/remeasure-69145b19/spec-69145b19/5-typing/5.15.3-typing-constructor-call.spectec:90`: def $instantiable_package(LOCAL, TC, instctxt) = false

<a id="rep-080"></a>

## rep-080: `$instantiable_table`

**Verdict:** TRUE. **Scope:** source_ground_value_inputs. **Classification:** no_counterexample.

GLOBAL, BLOCK, and LOCAL cursor constructors are pairwise distinct. Each case returns a fixed Boolean or compares one fixed context-kind field. On ground input values, the cited constructor/guard partition leaves at most one feasible source branch; its stated terminating deterministic dependencies make every such derivation join at the same result.

**Source:** `sweeps/remeasure-69145b19/spec-69145b19/5-typing/5.15.3-typing-constructor-call.spectec:94`, `sweeps/remeasure-69145b19/spec-69145b19/5-typing/5.15.3-typing-constructor-call.spectec:95`, `sweeps/remeasure-69145b19/spec-69145b19/5-typing/5.15.3-typing-constructor-call.spectec:98`.

**Dependencies:** distinct cursor constructors; two-valued context-kind equality.

**CRC:** YES; sort decreasing, sufficient completeness, operational termination, and Church-Rosser prerequisites unverified.

Source clauses checked:

- `sweeps/remeasure-69145b19/spec-69145b19/5-typing/5.15.3-typing-constructor-call.spectec:94`: def $instantiable_table(GLOBAL, TC, instctxt) = false

- `sweeps/remeasure-69145b19/spec-69145b19/5-typing/5.15.3-typing-constructor-call.spectec:95`: def $instantiable_table(BLOCK, TC, instctxt) = blockKind = CONTROL -- if blockKind = TC.BLOCK.KIND

- `sweeps/remeasure-69145b19/spec-69145b19/5-typing/5.15.3-typing-constructor-call.spectec:98`: def $instantiable_table(LOCAL, TC, instctxt) = false

<a id="rep-081"></a>

## rep-081: `$is_default_parameterIR`

**Verdict:** TRUE. **Scope:** source_ground_value_inputs. **Classification:** no_counterexample.

The positive case recognizes the stated constructor/name, while the negative case is guarded by otherwise; those alternatives are mutually exclusive. A delegating wrapper has a single clause. On ground input values, the cited constructor/guard partition leaves at most one feasible source branch; its stated terminating deterministic dependencies make every such derivation join at the same result.

**Source:** `sweeps/remeasure-69145b19/spec-69145b19/2-static-runtime/2.3.2-type-callable-aux.spectec:20`, `sweeps/remeasure-69145b19/spec-69145b19/2-static-runtime/2.3.2-type-callable-aux.spectec:21`.

**Dependencies:** two-valued name equality; otherwise excludes the positive case; deterministic delegated predicate where used.

**CRC:** YES; sort decreasing, sufficient completeness, operational termination, and Church-Rosser prerequisites unverified.

Source clauses checked:

- `sweeps/remeasure-69145b19/spec-69145b19/2-static-runtime/2.3.2-type-callable-aux.spectec:20`: def $is_default_parameterIR(_ _ _ _ eps) = false

- `sweeps/remeasure-69145b19/spec-69145b19/2-static-runtime/2.3.2-type-callable-aux.spectec:21`: def $is_default_parameterIR(_ _ _ _ _) = true -- otherwise ;; ;; Annotations and optionality of a parameter ;;

<a id="rep-082"></a>

## rep-082: `$is_externConstructorPrototype`

**Verdict:** TRUE. **Scope:** source_ground_value_inputs. **Classification:** no_counterexample.

The positive case recognizes the stated constructor/name, while the negative case is guarded by otherwise; those alternatives are mutually exclusive. A delegating wrapper has a single clause. On ground input values, the cited constructor/guard partition leaves at most one feasible source branch; its stated terminating deterministic dependencies make every such derivation join at the same result.

**Source:** `sweeps/remeasure-69145b19/spec-69145b19/1-p4-surface/1-syntax.spectec:1087`, `sweeps/remeasure-69145b19/spec-69145b19/1-p4-surface/1-syntax.spectec:1090`.

**Dependencies:** two-valued name equality; otherwise excludes the positive case; deterministic delegated predicate where used.

**CRC:** YES; sort decreasing, sufficient completeness, operational termination, and Church-Rosser prerequisites unverified.

Source clauses checked:

- `sweeps/remeasure-69145b19/spec-69145b19/1-p4-surface/1-syntax.spectec:1087`: def $is_externConstructorPrototype( externConstructorPrototype) = true

- `sweeps/remeasure-69145b19/spec-69145b19/1-p4-surface/1-syntax.spectec:1090`: def $is_externConstructorPrototype( externConstructorOrMethodPrototype) = false -- otherwise

<a id="rep-083"></a>

## rep-083: `$is_externMethodPrototype`

**Verdict:** TRUE. **Scope:** source_ground_parsed_AST_values. **Classification:** no_counterexample.

Its sole clause negates the constructor-prototype test. That test matches the constructor prototype AST and returns false otherwise, giving one Boolean for each parsed prototype. On ground input values, the cited constructor/guard partition leaves at most one feasible source branch; its stated terminating deterministic dependencies make every such derivation join at the same result.

**Source:** `sweeps/remeasure-69145b19/spec-69145b19/1-p4-surface/1-syntax.spectec:1099`.

**Dependencies:** constructor/method prototype AST disjointness; single-valued constructor-prototype test.

**CRC:** YES; sort decreasing, sufficient completeness, operational termination, and Church-Rosser prerequisites unverified.

Source clauses checked:

- `sweeps/remeasure-69145b19/spec-69145b19/1-p4-surface/1-syntax.spectec:1099`: def $is_externMethodPrototype( externConstructorOrMethodPrototype) = ~$is_externConstructorPrototype( externConstructorOrMethodPrototype)

<a id="rep-084"></a>

## rep-084: `$is_largest_priority_wins`

**Verdict:** TRUE. **Scope:** source_ground_value_inputs. **Classification:** no_counterexample.

The positive case recognizes the stated constructor/name, while the negative case is guarded by otherwise; those alternatives are mutually exclusive. A delegating wrapper has a single clause. On ground input values, the cited constructor/guard partition leaves at most one feasible source branch; its stated terminating deterministic dependencies make every such derivation join at the same result.

**Source:** `sweeps/remeasure-69145b19/spec-69145b19/8-dynamic/8.09.1-eval-control-table.spectec:207`, `sweeps/remeasure-69145b19/spec-69145b19/8-dynamic/8.09.1-eval-control-table.spectec:210`.

**Dependencies:** two-valued name equality; otherwise excludes the positive case; deterministic delegated predicate where used.

**CRC:** YES; sort decreasing, sufficient completeness, operational termination, and Church-Rosser prerequisites unverified.

Source clauses checked:

- `sweeps/remeasure-69145b19/spec-69145b19/8-dynamic/8.09.1-eval-control-table.spectec:207`: def $is_largest_priority_wins( _ _ CUSTOM_CONST "largest_priority_wins" _ ';') = true

- `sweeps/remeasure-69145b19/spec-69145b19/8-dynamic/8.09.1-eval-control-table.spectec:210`: def $is_largest_priority_wins(_) = false -- otherwise

<a id="rep-085"></a>

## rep-085: `$is_lpm_key`

**Verdict:** TRUE. **Scope:** source_ground_value_inputs. **Classification:** no_counterexample.

The wrapper extracts one match-kind name. The named helper compares that name to its finite special literals and uses an otherwise fallback, so special and fallback branches cannot fire together. On ground input values, the cited constructor/guard partition leaves at most one feasible source branch; its stated terminating deterministic dependencies make every such derivation join at the same result.

**Source:** `sweeps/remeasure-69145b19/spec-69145b19/5-typing/5.02.2-typing-table-context.spectec:97`.

**Dependencies:** literal name equality is two-valued; otherwise excludes prior matching clauses.

**CRC:** YES; sort decreasing, sufficient completeness, operational termination, and Church-Rosser prerequisites unverified.

Source clauses checked:

- `sweeps/remeasure-69145b19/spec-69145b19/5-typing/5.02.2-typing-table-context.spectec:97`: def $is_lpm_key(_ '#' _ ':' nameIR _ ';') = $is_lpm_key'(nameIR)

<a id="rep-086"></a>

## rep-086: `$is_lpm_key_prime`

**Verdict:** TRUE. **Scope:** source_ground_value_inputs. **Classification:** no_counterexample.

The wrapper extracts one match-kind name. The named helper compares that name to its finite special literals and uses an otherwise fallback, so special and fallback branches cannot fire together. On ground input values, the cited constructor/guard partition leaves at most one feasible source branch; its stated terminating deterministic dependencies make every such derivation join at the same result.

**Source:** `sweeps/remeasure-69145b19/spec-69145b19/5-typing/5.02.2-typing-table-context.spectec:99`, `sweeps/remeasure-69145b19/spec-69145b19/5-typing/5.02.2-typing-table-context.spectec:100`.

**Dependencies:** literal name equality is two-valued; otherwise excludes prior matching clauses.

**CRC:** YES; sort decreasing, sufficient completeness, operational termination, and Church-Rosser prerequisites unverified.

Source clauses checked:

- `sweeps/remeasure-69145b19/spec-69145b19/5-typing/5.02.2-typing-table-context.spectec:99`: def $is_lpm_key'("lpm") = true

- `sweeps/remeasure-69145b19/spec-69145b19/5-typing/5.02.2-typing-table-context.spectec:100`: def $is_lpm_key'(nameIR) = false -- otherwise ;;; Checker for keys that require a priority

<a id="rep-087"></a>

## rep-087: `$is_optional_parameterIR`

**Verdict:** TRUE. **Scope:** source_ground_value_inputs. **Classification:** no_counterexample.

Its sole clause delegates to the annotation-list optionality predicate. That predicate flattens a fixed list and tests whether any annotation is named optional; each inner positive case is excluded from its otherwise fallback. On ground input values, the cited constructor/guard partition leaves at most one feasible source branch; its stated terminating deterministic dependencies make every such derivation join at the same result.

**Source:** `sweeps/remeasure-69145b19/spec-69145b19/2-static-runtime/2.3.2-type-callable-aux.spectec:56`, `sweeps/remeasure-69145b19/spec-69145b19/2-static-runtime/2.0-domain.spectec:15`.

**Dependencies:** single-valued annotation flattening and $name; deterministic $exists_; otherwise excludes positive annotation case.

**CRC:** YES; sort decreasing, sufficient completeness, operational termination, and Church-Rosser prerequisites unverified.

Source clauses checked:

- `sweeps/remeasure-69145b19/spec-69145b19/2-static-runtime/2.3.2-type-callable-aux.spectec:56`: def $is_optional_parameterIR(parameterIR) = $optional_annotation_of_parameterIR(parameterIR)

<a id="rep-088"></a>

## rep-088: `$is_singleton_list_expression`

**Verdict:** TRUE. **Scope:** source_ground_parsed_AST_values. **Classification:** no_counterexample.

A singleton brace-list with an _EMPTY tail returns true; the otherwise clause covers every other expression AST and is excluded for that exact constructor. On ground input values, the cited constructor/guard partition leaves at most one feasible source branch; its stated terminating deterministic dependencies make every such derivation join at the same result.

**Source:** `sweeps/remeasure-69145b19/spec-69145b19/5-typing/5.14.1-typing-control-table.spectec:347`, `sweeps/remeasure-69145b19/spec-69145b19/5-typing/5.14.1-typing-control-table.spectec:349`.

**Dependencies:** unique parsed AST list constructor; otherwise excludes singleton.

**CRC:** MAYBE; sort decreasing, sufficient completeness, operational termination, and Church-Rosser prerequisites unverified.

Source clauses checked:

- `sweeps/remeasure-69145b19/spec-69145b19/5-typing/5.14.1-typing-control-table.spectec:347`: def $is_singleton_list_expression(expression) = true -- if expression = `{ expression_elem _EMPTY `}

- `sweeps/remeasure-69145b19/spec-69145b19/5-typing/5.14.1-typing-control-table.spectec:349`: def $is_singleton_list_expression(expression) = false -- otherwise

<a id="rep-089"></a>

## rep-089: `$is_tableActionsProperty`

**Verdict:** TRUE. **Scope:** source_ground_value_inputs. **Classification:** no_counterexample.

A positive property constructor or custom-name match returns true; an otherwise branch returns false only when the positive case cannot apply. On ground input values, the cited constructor/guard partition leaves at most one feasible source branch; its stated terminating deterministic dependencies make every such derivation join at the same result.

**Source:** `sweeps/remeasure-69145b19/spec-69145b19/5-typing/5.14.1-typing-control-table.spectec:959`, `sweeps/remeasure-69145b19/spec-69145b19/5-typing/5.14.1-typing-control-table.spectec:960`.

**Dependencies:** distinct property constructors/literal names; otherwise excludes positive case.

**CRC:** YES; sort decreasing, sufficient completeness, operational termination, and Church-Rosser prerequisites unverified.

Source clauses checked:

- `sweeps/remeasure-69145b19/spec-69145b19/5-typing/5.14.1-typing-control-table.spectec:959`: def $is_tableActionsProperty(ACTIONS '=' `{ _ `}) = true

- `sweeps/remeasure-69145b19/spec-69145b19/5-typing/5.14.1-typing-control-table.spectec:960`: def $is_tableActionsProperty(_) = false -- otherwise

<a id="rep-090"></a>

## rep-090: `$is_tableDefaultActionProperty`

**Verdict:** TRUE. **Scope:** source_ground_value_inputs. **Classification:** no_counterexample.

A positive property constructor or custom-name match returns true; an otherwise branch returns false only when the positive case cannot apply. On ground input values, the cited constructor/guard partition leaves at most one feasible source branch; its stated terminating deterministic dependencies make every such derivation join at the same result.

**Source:** `sweeps/remeasure-69145b19/spec-69145b19/5-typing/5.14.1-typing-control-table.spectec:964`, `sweeps/remeasure-69145b19/spec-69145b19/5-typing/5.14.1-typing-control-table.spectec:966`, `sweeps/remeasure-69145b19/spec-69145b19/2-static-runtime/2.0-domain.spectec:28`.

**Dependencies:** distinct property constructors/literal names; otherwise excludes positive case.

**CRC:** YES; sort decreasing, sufficient completeness, operational termination, and Church-Rosser prerequisites unverified.

Source clauses checked:

- `sweeps/remeasure-69145b19/spec-69145b19/5-typing/5.14.1-typing-control-table.spectec:964`: def $is_tableDefaultActionProperty(_ _ tableCustomName _ ';') = true -- if "default_action" = $tableCustomName(tableCustomName)

- `sweeps/remeasure-69145b19/spec-69145b19/5-typing/5.14.1-typing-control-table.spectec:966`: def $is_tableDefaultActionProperty(_) = false -- otherwise

<a id="rep-091"></a>

## rep-091: `$is_tableKeysProperty`

**Verdict:** TRUE. **Scope:** source_ground_value_inputs. **Classification:** no_counterexample.

A positive property constructor or custom-name match returns true; an otherwise branch returns false only when the positive case cannot apply. On ground input values, the cited constructor/guard partition leaves at most one feasible source branch; its stated terminating deterministic dependencies make every such derivation join at the same result.

**Source:** `sweeps/remeasure-69145b19/spec-69145b19/5-typing/5.14.1-typing-control-table.spectec:954`, `sweeps/remeasure-69145b19/spec-69145b19/5-typing/5.14.1-typing-control-table.spectec:955`.

**Dependencies:** distinct property constructors/literal names; otherwise excludes positive case.

**CRC:** YES; sort decreasing, sufficient completeness, operational termination, and Church-Rosser prerequisites unverified.

Source clauses checked:

- `sweeps/remeasure-69145b19/spec-69145b19/5-typing/5.14.1-typing-control-table.spectec:954`: def $is_tableKeysProperty(KEY '=' `{ _ `}) = true

- `sweeps/remeasure-69145b19/spec-69145b19/5-typing/5.14.1-typing-control-table.spectec:955`: def $is_tableKeysProperty(_) = false -- otherwise

<a id="rep-092"></a>

## rep-092: `$is_tableLargestPriorityWinsProperty`

**Verdict:** TRUE. **Scope:** source_ground_value_inputs. **Classification:** no_counterexample.

A positive property constructor or custom-name match returns true; an otherwise branch returns false only when the positive case cannot apply. On ground input values, the cited constructor/guard partition leaves at most one feasible source branch; its stated terminating deterministic dependencies make every such derivation join at the same result.

**Source:** `sweeps/remeasure-69145b19/spec-69145b19/5-typing/5.14.1-typing-control-table.spectec:970`, `sweeps/remeasure-69145b19/spec-69145b19/5-typing/5.14.1-typing-control-table.spectec:972`, `sweeps/remeasure-69145b19/spec-69145b19/2-static-runtime/2.0-domain.spectec:28`.

**Dependencies:** distinct property constructors/literal names; otherwise excludes positive case.

**CRC:** YES; sort decreasing, sufficient completeness, operational termination, and Church-Rosser prerequisites unverified.

Source clauses checked:

- `sweeps/remeasure-69145b19/spec-69145b19/5-typing/5.14.1-typing-control-table.spectec:970`: def $is_tableLargestPriorityWinsProperty(_ _ tableCustomName _ ';') = true -- if "largest_priority_wins" = $tableCustomName(tableCustomName)

- `sweeps/remeasure-69145b19/spec-69145b19/5-typing/5.14.1-typing-control-table.spectec:972`: def $is_tableLargestPriorityWinsProperty(_) = false -- otherwise

<a id="rep-093"></a>

## rep-093: `$join_control_t`

**Verdict:** TRUE. **Scope:** source_ground_value_inputs. **Classification:** no_counterexample.

A single clause projects, joins, or updates one fixed context field; no source clause competes for the same input. On ground input values, the cited constructor/guard partition leaves at most one feasible source branch; its stated terminating deterministic dependencies make every such derivation join at the same result.

**Source:** `sweeps/remeasure-69145b19/spec-69145b19/5-typing/5.02.1-typing-context.spectec:138`, `sweeps/remeasure-69145b19/spec-69145b19/5-typing/5.00.1-flow.spectec:11`.

**Dependencies:** functional record selection/update; deterministic called join/set helper if used.

**CRC:** YES; sort decreasing, sufficient completeness, operational termination, and Church-Rosser prerequisites unverified.

Source clauses checked:

- `sweeps/remeasure-69145b19/spec-69145b19/5-typing/5.02.1-typing-context.spectec:138`: def $join_control_t(TC_a, TC_b) = $join_flow(TC_a.CONTROL, TC_b.CONTROL)

<a id="rep-094"></a>

## rep-094: `$join_ctk`

**Verdict:** TRUE. **Scope:** source_ground_value_inputs. **Classification:** no_counterexample.

The four explicit LCTK/CTK pairs are distinct and return their fixed join; the DYN fallback is marked otherwise and excludes all four. On ground input values, the cited constructor/guard partition leaves at most one feasible source branch; its stated terminating deterministic dependencies make every such derivation join at the same result.

**Source:** `sweeps/remeasure-69145b19/spec-69145b19/2-static-runtime/2.7-compile-time-known.spectec:10`, `sweeps/remeasure-69145b19/spec-69145b19/2-static-runtime/2.7-compile-time-known.spectec:11`, `sweeps/remeasure-69145b19/spec-69145b19/2-static-runtime/2.7-compile-time-known.spectec:12`, `sweeps/remeasure-69145b19/spec-69145b19/2-static-runtime/2.7-compile-time-known.spectec:13`, `sweeps/remeasure-69145b19/spec-69145b19/2-static-runtime/2.7-compile-time-known.spectec:14`.

**Dependencies:** distinct ctk constructors; otherwise excludes earlier cases.

**CRC:** YES; sort decreasing, sufficient completeness, operational termination, and Church-Rosser prerequisites unverified.

Source clauses checked:

- `sweeps/remeasure-69145b19/spec-69145b19/2-static-runtime/2.7-compile-time-known.spectec:10`: def $join_ctk(LCTK, LCTK) = LCTK

- `sweeps/remeasure-69145b19/spec-69145b19/2-static-runtime/2.7-compile-time-known.spectec:11`: def $join_ctk(LCTK, CTK) = CTK

- `sweeps/remeasure-69145b19/spec-69145b19/2-static-runtime/2.7-compile-time-known.spectec:12`: def $join_ctk(CTK, LCTK) = CTK

- `sweeps/remeasure-69145b19/spec-69145b19/2-static-runtime/2.7-compile-time-known.spectec:13`: def $join_ctk(CTK, CTK) = CTK

- `sweeps/remeasure-69145b19/spec-69145b19/2-static-runtime/2.7-compile-time-known.spectec:14`: def $join_ctk(ctk_a, ctk_b) = DYN -- otherwise

<a id="rep-095"></a>

## rep-095: `$join_tableEntryState`

**Verdict:** TRUE. **Scope:** source_ground_value_inputs. **Classification:** no_counterexample.

The three defined cases NON_LPM/LPM, LPM/NON_LPM, and NON_LPM/NON_LPM have distinct pairs of constructors. LPM/LPM is uncovered, causing partiality but no conflicting results. On ground input values, the cited constructor/guard partition leaves at most one feasible source branch; its stated terminating deterministic dependencies make every such derivation join at the same result.

**Source:** `sweeps/remeasure-69145b19/spec-69145b19/5-typing/5.02.2-typing-table-context.spectec:291`, `sweeps/remeasure-69145b19/spec-69145b19/5-typing/5.02.2-typing-table-context.spectec:292`, `sweeps/remeasure-69145b19/spec-69145b19/5-typing/5.02.2-typing-table-context.spectec:293`.

**Dependencies:** well-formed table entry/mode constructors; deterministic nat conversion and $ite where used; single-valued recursive priority setter.

**CRC:** YES; sort decreasing, sufficient completeness, operational termination, and Church-Rosser prerequisites unverified.

Source clauses checked:

- `sweeps/remeasure-69145b19/spec-69145b19/5-typing/5.02.2-typing-table-context.spectec:291`: def $join_tableEntryState(NON_LPM, LPM n) = LPM n

- `sweeps/remeasure-69145b19/spec-69145b19/5-typing/5.02.2-typing-table-context.spectec:292`: def $join_tableEntryState(LPM n, NON_LPM) = LPM n

- `sweeps/remeasure-69145b19/spec-69145b19/5-typing/5.02.2-typing-table-context.spectec:293`: def $join_tableEntryState(NON_LPM, NON_LPM) = NON_LPM

<a id="rep-096"></a>

## rep-096: `$joins_ctk`

**Verdict:** TRUE. **Scope:** source_ground_value_inputs. **Classification:** no_counterexample.

The eps, singleton, two-element, and length-at-least-three cases split by list length. The last folds the first two into one join and recurses on a shorter list. On ground input values, the cited constructor/guard partition leaves at most one feasible source branch; its stated terminating deterministic dependencies make every such derivation join at the same result.

**Source:** `sweeps/remeasure-69145b19/spec-69145b19/2-static-runtime/2.7-compile-time-known.spectec:20`, `sweeps/remeasure-69145b19/spec-69145b19/2-static-runtime/2.7-compile-time-known.spectec:21`, `sweeps/remeasure-69145b19/spec-69145b19/2-static-runtime/2.7-compile-time-known.spectec:22`, `sweeps/remeasure-69145b19/spec-69145b19/2-static-runtime/2.7-compile-time-known.spectec:23`.

**Dependencies:** unique list decomposition; single-valued $join_ctk.

**CRC:** MAYBE; sort decreasing, sufficient completeness, operational termination, and Church-Rosser prerequisites unverified.

Source clauses checked:

- `sweeps/remeasure-69145b19/spec-69145b19/2-static-runtime/2.7-compile-time-known.spectec:20`: def $joins_ctk(eps) = LCTK

- `sweeps/remeasure-69145b19/spec-69145b19/2-static-runtime/2.7-compile-time-known.spectec:21`: def $joins_ctk(ctk) = ctk

- `sweeps/remeasure-69145b19/spec-69145b19/2-static-runtime/2.7-compile-time-known.spectec:22`: def $joins_ctk(ctk_a :: ctk_b) = $join_ctk(ctk_a, ctk_b)

- `sweeps/remeasure-69145b19/spec-69145b19/2-static-runtime/2.7-compile-time-known.spectec:23`: def $joins_ctk(ctk_a :: ctk_b :: ctk_c*) = $joins_ctk(ctk_d :: ctk_c*) -- if ctk_c* =/= eps -- if ctk_d = $join_ctk(ctk_a, ctk_b)

<a id="rep-097"></a>

## rep-097: `$largest_priority_wins`

**Verdict:** TRUE. **Scope:** source_ground_value_inputs. **Classification:** no_counterexample.

The two source clauses require respectively a singleton Boolean largest_priority_wins property and an empty filtered property list. Those patterns are disjoint. A longer filtered list has no derivation, so it creates neither an overlap nor a competing result. On a ground table value the filtering and Boolean extraction close to one value, and every feasible branch joins at that value. On ground input values, the cited constructor/guard partition leaves at most one feasible source branch; its stated terminating deterministic dependencies make every such derivation join at the same result.

**Source:** `sweeps/remeasure-69145b19/spec-69145b19/8-dynamic/8.09.1-eval-control-table.spectec:213`, `sweeps/remeasure-69145b19/spec-69145b19/8-dynamic/8.09.1-eval-control-table.spectec:219`, `sweeps/remeasure-69145b19/spec-69145b19/8-dynamic/8.09.1-eval-control-table.spectec:212`.

**Dependencies:** terminating deterministic $filter_ on equal-length lists; single-valued $is_largest_priority_wins predicate; parsed property constructors.

**CRC:** MAYBE; sort decreasing, sufficient completeness, operational termination, and Church-Rosser prerequisites unverified.

Source clauses checked:

- `sweeps/remeasure-69145b19/spec-69145b19/8-dynamic/8.09.1-eval-control-table.spectec:213`: def $largest_priority_wins(TBL) = b -- if tableCustomPropertyIR* = TBL.CUSTOMS -- if _ _ CUSTOM_CONST _ ('=' _VALUE (_B b)) ';' = $filter_<tableCustomPropertyIR>( tableCustomPropertyIR*, $is_largest_priority_wins(tableCustomPropertyIR)*)

- `sweeps/remeasure-69145b19/spec-69145b19/8-dynamic/8.09.1-eval-control-table.spectec:219`: def $largest_priority_wins(TBL) = true -- if tableCustomPropertyIR* = TBL.CUSTOMS -- if eps = $filter_<tableCustomPropertyIR>( tableCustomPropertyIR*, $is_largest_priority_wins(tableCustomPropertyIR)*)

<a id="rep-098"></a>

## rep-098: `$lvalue_as_expression`

**Verdict:** TRUE. **Scope:** source_ground_parsed_AST_values. **Classification:** no_counterexample.

Reference, member, index, colon slice, plus-colon slice, and parenthesized constructors are distinct in the parsed AST. Each recursive branch removes one outer lvalue/expression constructor and rebuilds the same uniquely selected shape; missing reverse mappings are undefined rather than conflicting. On ground input values, the cited constructor/guard partition leaves at most one feasible source branch; its stated terminating deterministic dependencies make every such derivation join at the same result.

**Source:** `sweeps/remeasure-69145b19/spec-69145b19/1-p4-surface/1-syntax.spectec:685`, `sweeps/remeasure-69145b19/spec-69145b19/1-p4-surface/1-syntax.spectec:686`, `sweeps/remeasure-69145b19/spec-69145b19/1-p4-surface/1-syntax.spectec:689`, `sweeps/remeasure-69145b19/spec-69145b19/1-p4-surface/1-syntax.spectec:692`, `sweeps/remeasure-69145b19/spec-69145b19/1-p4-surface/1-syntax.spectec:695`, `sweeps/remeasure-69145b19/spec-69145b19/1-p4-surface/1-syntax.spectec:698`.

**Dependencies:** unique parsed AST constructors; inductive single-valuedness on subexpression.

**CRC:** MAYBE; sort decreasing, sufficient completeness, operational termination, and Church-Rosser prerequisites unverified.

Source clauses checked:

- `sweeps/remeasure-69145b19/spec-69145b19/1-p4-surface/1-syntax.spectec:685`: def $lvalue_as_expression(referenceExpression) = referenceExpression

- `sweeps/remeasure-69145b19/spec-69145b19/1-p4-surface/1-syntax.spectec:686`: def $lvalue_as_expression(lvalue_base '.' member) = expression_base '.' member -- if expression_base = $lvalue_as_expression(lvalue_base)

- `sweeps/remeasure-69145b19/spec-69145b19/1-p4-surface/1-syntax.spectec:689`: def $lvalue_as_expression(lvalue_base `[ expression_index `]) = expression_base `[ expression_index `] -- if expression_base = $lvalue_as_expression(lvalue_base)

- `sweeps/remeasure-69145b19/spec-69145b19/1-p4-surface/1-syntax.spectec:692`: def $lvalue_as_expression(lvalue_base `[ expression_hi ':' expression_lo `]) = expression_base `[ expression_hi ':' expression_lo `] -- if expression_base = $lvalue_as_expression(lvalue_base)

- `sweeps/remeasure-69145b19/spec-69145b19/1-p4-surface/1-syntax.spectec:695`: def $lvalue_as_expression(lvalue_base `[ expression_hi '+:' expression_lo `]) = expression_base `[ expression_hi '+:' expression_lo `] -- if expression_base = $lvalue_as_expression(lvalue_base)

- `sweeps/remeasure-69145b19/spec-69145b19/1-p4-surface/1-syntax.spectec:698`: def $lvalue_as_expression(`( lvalue `)) = `( expression `) -- if expression = $lvalue_as_expression(lvalue)

<a id="rep-099"></a>

## rep-099: `$name_of_parserState`

**Verdict:** TRUE. **Scope:** source_ground_value_inputs. **Classification:** no_counterexample.

A single constructor-decomposition clause projects or rebuilds the specified component, with no competing source clause. On ground input values, the cited constructor/guard partition leaves at most one feasible source branch; its stated terminating deterministic dependencies make every such derivation join at the same result.

**Source:** `sweeps/remeasure-69145b19/spec-69145b19/1-p4-surface/1-syntax.spectec:1232`.

**Dependencies:** unique product constructor decomposition.

**CRC:** YES; sort decreasing, sufficient completeness, operational termination, and Church-Rosser prerequisites unverified.

Source clauses checked:

- `sweeps/remeasure-69145b19/spec-69145b19/1-p4-surface/1-syntax.spectec:1232`: def $name_of_parserState(_ STATE name `{ _ _ `}) = name

<a id="rep-100"></a>

## rep-100: `$name_sliceop`

**Verdict:** TRUE. **Scope:** source_ground_value_inputs. **Classification:** no_counterexample.

The two slice-operator literal cases colon and plus-colon are distinct and each returns its fixed textual name. On ground input values, the cited constructor/guard partition leaves at most one feasible source branch; its stated terminating deterministic dependencies make every such derivation join at the same result.

**Source:** `sweeps/remeasure-69145b19/spec-69145b19/5-typing/5.14.1-typing-control-table.spectec:50`, `sweeps/remeasure-69145b19/spec-69145b19/5-typing/5.14.1-typing-control-table.spectec:51`.

**Dependencies:** distinct slice-operator tokens.

**CRC:** YES; sort decreasing, sufficient completeness, operational termination, and Church-Rosser prerequisites unverified.

Source clauses checked:

- `sweeps/remeasure-69145b19/spec-69145b19/5-typing/5.14.1-typing-control-table.spectec:50`: def $name_sliceop(':') = ":"

- `sweeps/remeasure-69145b19/spec-69145b19/5-typing/5.14.1-typing-control-table.spectec:51`: def $name_sliceop('+:') = "+:"

<a id="rep-101"></a>

## rep-101: `$optional_annotation_of_parameterIR`

**Verdict:** TRUE. **Scope:** source_ground_value_inputs. **Classification:** no_counterexample.

The wrapper and list helper have one clause each; the element helper has a named optional-annotation case and an otherwise case. The list is flattened and tested with deterministic Boolean exists, yielding one Boolean. On ground input values, the cited constructor/guard partition leaves at most one feasible source branch; its stated terminating deterministic dependencies make every such derivation join at the same result.

**Source:** `sweeps/remeasure-69145b19/spec-69145b19/2-static-runtime/2.3.2-type-callable-aux.spectec:42`, `sweeps/remeasure-69145b19/spec-69145b19/2-static-runtime/2.0-domain.spectec:15`.

**Dependencies:** single-valued annotation flattening and $name; deterministic $exists_; otherwise excludes positive annotation case.

**CRC:** YES; sort decreasing, sufficient completeness, operational termination, and Church-Rosser prerequisites unverified.

Source clauses checked:

- `sweeps/remeasure-69145b19/spec-69145b19/2-static-runtime/2.3.2-type-callable-aux.spectec:42`: def $optional_annotation_of_parameterIR(parameterIR) = $optional_annotation_of_parameterIR'(annotationList) -- if annotationList = $annotationList_of_parameterIR(parameterIR)

<a id="rep-102"></a>

## rep-102: `$optional_annotation_of_parameterIR_prime`

**Verdict:** TRUE. **Scope:** source_ground_value_inputs. **Classification:** no_counterexample.

The wrapper and list helper have one clause each; the element helper has a named optional-annotation case and an otherwise case. The list is flattened and tested with deterministic Boolean exists, yielding one Boolean. On ground input values, the cited constructor/guard partition leaves at most one feasible source branch; its stated terminating deterministic dependencies make every such derivation join at the same result.

**Source:** `sweeps/remeasure-69145b19/spec-69145b19/2-static-runtime/2.3.2-type-callable-aux.spectec:45`, `sweeps/remeasure-69145b19/spec-69145b19/2-static-runtime/2.0-domain.spectec:15`.

**Dependencies:** single-valued annotation flattening and $name; deterministic $exists_; otherwise excludes positive annotation case.

**CRC:** YES; sort decreasing, sufficient completeness, operational termination, and Church-Rosser prerequisites unverified.

Source clauses checked:

- `sweeps/remeasure-69145b19/spec-69145b19/2-static-runtime/2.3.2-type-callable-aux.spectec:45`: def $optional_annotation_of_parameterIR'(annotationList) = $exists_(b*) -- if annotation* = $flatten_annotationList(annotationList) -- if (b = $optional_annotation_of_parameterIR''(annotation))*

<a id="rep-103"></a>

## rep-103: `$optional_annotation_of_parameterIR_prime_prime`

**Verdict:** TRUE. **Scope:** source_ground_value_inputs. **Classification:** no_counterexample.

The wrapper and list helper have one clause each; the element helper has a named optional-annotation case and an otherwise case. The list is flattened and tested with deterministic Boolean exists, yielding one Boolean. On ground input values, the cited constructor/guard partition leaves at most one feasible source branch; its stated terminating deterministic dependencies make every such derivation join at the same result.

**Source:** `sweeps/remeasure-69145b19/spec-69145b19/2-static-runtime/2.3.2-type-callable-aux.spectec:48`, `sweeps/remeasure-69145b19/spec-69145b19/2-static-runtime/2.3.2-type-callable-aux.spectec:50`, `sweeps/remeasure-69145b19/spec-69145b19/2-static-runtime/2.0-domain.spectec:15`.

**Dependencies:** single-valued annotation flattening and $name; deterministic $exists_; otherwise excludes positive annotation case.

**CRC:** YES; sort decreasing, sufficient completeness, operational termination, and Church-Rosser prerequisites unverified.

Source clauses checked:

- `sweeps/remeasure-69145b19/spec-69145b19/2-static-runtime/2.3.2-type-callable-aux.spectec:48`: def $optional_annotation_of_parameterIR''('@' name) = true -- if "optional" = $name(name)

- `sweeps/remeasure-69145b19/spec-69145b19/2-static-runtime/2.3.2-type-callable-aux.spectec:50`: def $optional_annotation_of_parameterIR''(annotation) = false -- otherwise

<a id="rep-104"></a>

## rep-104: `$partition_parameterListIR`

**Verdict:** UNKNOWN. **Scope:** raw_source_domain. **Classification:** unresolved.

The empty case is unique, but a nonempty parameter whose name occurs in both input name lists satisfies the default and optional cons guards. They construct distinct ordered triples. The original evaluator must confirm the two successful clauses; accepted typing excludes a defaulted optional parameter, while direct raw helper inputs are unconstrained.

**Source:** `sweeps/remeasure-69145b19/spec-69145b19/4-p4-ir/4.1-ir-call-helper.spectec:11`, `sweeps/remeasure-69145b19/spec-69145b19/4-p4-ir/4.1-ir-call-helper.spectec:13`, `sweeps/remeasure-69145b19/spec-69145b19/4-p4-ir/4.1-ir-call-helper.spectec:26`, `sweeps/remeasure-69145b19/spec-69145b19/4-p4-ir/4.1-ir-call-helper.spectec:39`, `sweeps/remeasure-69145b19/spec-69145b19/4-p4-ir/4.1-ir-call-helper.spectec:18`, `sweeps/remeasure-69145b19/spec-69145b19/4-p4-ir/4.1-ir-call-helper.spectec:31`, `sweeps/remeasure-69145b19/spec-69145b19/5-typing/5.03-typing-wellformed.spectec:492`, `sweeps/remeasure-69145b19/spec-69145b19/4-p4-ir/4.2-ir-call-overload.spectec:70`.

**Dependencies:** default/optional name-list disjointness in typed callers; raw witness needs executor validation.

**CRC:** MAYBE; sort decreasing, sufficient completeness, operational termination, and Church-Rosser prerequisites unverified.

Source clauses checked:

- `sweeps/remeasure-69145b19/spec-69145b19/4-p4-ir/4.1-ir-call-helper.spectec:11`: def $partition_parameterListIR(eps, _, _) = (eps, eps, eps)

- `sweeps/remeasure-69145b19/spec-69145b19/4-p4-ir/4.1-ir-call-helper.spectec:13`: def $partition_parameterListIR( parameterIR_h :: parameterIR_t*, nameIR_default*, nameIR_optional*) = (parameterIR_given*, parameterIR_h :: parameterIR_default*, parameterIR_optional*) -- if (parameterIR_given*, parameterIR_default*, parameterIR_optional*) = $partition_parameterListIR(

- `sweeps/remeasure-69145b19/spec-69145b19/4-p4-ir/4.1-ir-call-helper.spectec:26`: def $partition_parameterListIR( parameterIR_h :: parameterIR_t*, nameIR_default*, nameIR_optional*) = (parameterIR_given*, parameterIR_default*, parameterIR_h :: parameterIR_optional*) -- if (parameterIR_given*, parameterIR_default*, parameterIR_optional*) = $partition_parameterListIR(

- `sweeps/remeasure-69145b19/spec-69145b19/4-p4-ir/4.1-ir-call-helper.spectec:39`: def $partition_parameterListIR( parameterIR_h :: parameterIR_t*, nameIR_default*, nameIR_optional*) = (parameterIR_h :: parameterIR_given*, parameterIR_default*, parameterIR_optional*) -- if (parameterIR_given*, parameterIR_default*, parameterIR_optional*) = $partition_parameterListIR(

<a id="rep-105"></a>

## rep-105: `$requires_priority`

**Verdict:** TRUE. **Scope:** source_ground_value_inputs. **Classification:** no_counterexample.

The wrapper extracts one match-kind name. The named helper compares that name to its finite special literals and uses an otherwise fallback, so special and fallback branches cannot fire together. On ground input values, the cited constructor/guard partition leaves at most one feasible source branch; its stated terminating deterministic dependencies make every such derivation join at the same result.

**Source:** `sweeps/remeasure-69145b19/spec-69145b19/5-typing/5.02.2-typing-table-context.spectec:110`.

**Dependencies:** literal name equality is two-valued; otherwise excludes prior matching clauses.

**CRC:** YES; sort decreasing, sufficient completeness, operational termination, and Church-Rosser prerequisites unverified.

Source clauses checked:

- `sweeps/remeasure-69145b19/spec-69145b19/5-typing/5.02.2-typing-table-context.spectec:110`: def $requires_priority(_ '#' _ ':' nameIR _ ';') = $requires_priority'(nameIR)

<a id="rep-106"></a>

## rep-106: `$requires_priority_prime`

**Verdict:** TRUE. **Scope:** source_ground_value_inputs. **Classification:** no_counterexample.

The wrapper extracts one match-kind name. The named helper compares that name to its finite special literals and uses an otherwise fallback, so special and fallback branches cannot fire together. On ground input values, the cited constructor/guard partition leaves at most one feasible source branch; its stated terminating deterministic dependencies make every such derivation join at the same result.

**Source:** `sweeps/remeasure-69145b19/spec-69145b19/5-typing/5.02.2-typing-table-context.spectec:112`, `sweeps/remeasure-69145b19/spec-69145b19/5-typing/5.02.2-typing-table-context.spectec:113`, `sweeps/remeasure-69145b19/spec-69145b19/5-typing/5.02.2-typing-table-context.spectec:114`, `sweeps/remeasure-69145b19/spec-69145b19/5-typing/5.02.2-typing-table-context.spectec:115`.

**Dependencies:** literal name equality is two-valued; otherwise excludes prior matching clauses.

**CRC:** YES; sort decreasing, sufficient completeness, operational termination, and Church-Rosser prerequisites unverified.

Source clauses checked:

- `sweeps/remeasure-69145b19/spec-69145b19/5-typing/5.02.2-typing-table-context.spectec:112`: def $requires_priority'("range") = true

- `sweeps/remeasure-69145b19/spec-69145b19/5-typing/5.02.2-typing-table-context.spectec:113`: def $requires_priority'("ternary") = true

- `sweeps/remeasure-69145b19/spec-69145b19/5-typing/5.02.2-typing-table-context.spectec:114`: def $requires_priority'("optional") = true

- `sweeps/remeasure-69145b19/spec-69145b19/5-typing/5.02.2-typing-table-context.spectec:115`: def $requires_priority'(nameIR) = false -- otherwise ;; ;; Updaters ;; ;;; Updater for modes

<a id="rep-107"></a>

## rep-107: `$select_action`

**Verdict:** UNKNOWN. **Scope:** source_ground_defined_calls. **Classification:** unresolved.

The zero and singleton match cases are separated by list length, and the two multiple-match cases by the largest-wins Boolean. For multiple matches with equal priority, however, the source only calls builtin $sort_ by nat priority; its tie ordering is not specified here. Distinct action references at equal priority may yield an unresolved choice, so single-valuedness cannot be established from this source alone.

**Source:** `sweeps/remeasure-69145b19/spec-69145b19/8-dynamic/8.09.1-eval-control-table.spectec:230`, `sweeps/remeasure-69145b19/spec-69145b19/8-dynamic/8.09.1-eval-control-table.spectec:233`, `sweeps/remeasure-69145b19/spec-69145b19/8-dynamic/8.09.1-eval-control-table.spectec:235`, `sweeps/remeasure-69145b19/spec-69145b19/8-dynamic/8.09.1-eval-control-table.spectec:246`, `sweeps/remeasure-69145b19/spec-69145b19/0-aux/0.0-stdlib.spectec:210`.

**Dependencies:** deterministic, stable $sort_ ordering on equal nat keys or distinct priorities; $largest_priority_wins is single-valued.

**CRC:** MAYBE; sort decreasing, sufficient completeness, operational termination, and Church-Rosser prerequisites unverified.

Source clauses checked:

- `sweeps/remeasure-69145b19/spec-69145b19/8-dynamic/8.09.1-eval-control-table.spectec:230`: def $select_action(TBL, eps) = tableActionReferenceIR -- if _ _ DEFAULT_ACTION '=' tableActionReferenceIR ';' = TBL.DEFAULT_ACTION

- `sweeps/remeasure-69145b19/spec-69145b19/8-dynamic/8.09.1-eval-control-table.spectec:233`: def $select_action(TBL, tableMatch) = tableActionReferenceIR -- if _ ':' tableActionReferenceIR = tableMatch

- `sweeps/remeasure-69145b19/spec-69145b19/8-dynamic/8.09.1-eval-control-table.spectec:235`: def $select_action(TBL, tableMatch*) = tableActionReferenceIR_h -- if $(|tableMatch*| > 1) ---- ;; all priorities should be defined for tie-breaking -- if (n_priority ':' tableActionReferenceIR = tableMatch)* ---- ;; sort by ascending priority -- if (n_priority_sorted, tableActionReferenceIR_sorted)* = $sort_<tableActionReferenceIR>((n_priority,...

- `sweeps/remeasure-69145b19/spec-69145b19/8-dynamic/8.09.1-eval-control-table.spectec:246`: def $select_action(TBL, tableMatch*) = tableActionReferenceIR_h -- if $(|tableMatch*| > 1) ---- ;; all priorities should be defined for tie-breaking -- if (n_priority ':' tableActionReferenceIR = tableMatch)* ---- ;; sort by ascending priority -- if (n_priority_sorted, tableActionReferenceIR_sorted)* = $sort_<tableActionReferenceIR>((n_priority,...

<a id="rep-108"></a>

## rep-108: `$set_control_t`

**Verdict:** TRUE. **Scope:** source_ground_value_inputs. **Classification:** no_counterexample.

A single clause projects, joins, or updates one fixed context field; no source clause competes for the same input. On ground input values, the cited constructor/guard partition leaves at most one feasible source branch; its stated terminating deterministic dependencies make every such derivation join at the same result.

**Source:** `sweeps/remeasure-69145b19/spec-69145b19/5-typing/5.02.1-typing-context.spectec:142`.

**Dependencies:** functional record selection/update; deterministic called join/set helper if used.

**CRC:** YES; sort decreasing, sufficient completeness, operational termination, and Church-Rosser prerequisites unverified.

Source clauses checked:

- `sweeps/remeasure-69145b19/spec-69145b19/5-typing/5.02.1-typing-context.spectec:142`: def $set_control_t(TC, flow) = TC [ .CONTROL = flow ] ;; ;; Loop entry ;;

<a id="rep-109"></a>

## rep-109: `$set_loop_t`

**Verdict:** TRUE. **Scope:** source_ground_value_inputs. **Classification:** no_counterexample.

A single clause projects, joins, or updates one fixed context field; no source clause competes for the same input. On ground input values, the cited constructor/guard partition leaves at most one feasible source branch; its stated terminating deterministic dependencies make every such derivation join at the same result.

**Source:** `sweeps/remeasure-69145b19/spec-69145b19/5-typing/5.02.1-typing-context.spectec:154`.

**Dependencies:** functional record selection/update; deterministic called join/set helper if used.

**CRC:** YES; sort decreasing, sufficient completeness, operational termination, and Church-Rosser prerequisites unverified.

Source clauses checked:

- `sweeps/remeasure-69145b19/spec-69145b19/5-typing/5.02.1-typing-context.spectec:154`: def $set_loop_t(TC, loop) = TC [ .LOOP = loop ] ;; ;; Adders ;; ;;; Adder for variables

<a id="rep-110"></a>

## rep-110: `$set_priorities_of_tableEntryListIR`

**Verdict:** UNKNOWN. **Scope:** source_ground_value_inputs. **Classification:** unresolved.

NONE, LPM, and PRI modes are disjoint. Within PRI, empty versus cons and absent versus explicit head priority are disjoint. The recursor fixes each updated entry and uses one stateful priority value. This root case analysis does not close the dependency on $nat_of_integerValue, whose signed bit-string conversion closure is unresolved in the source audit. Joinability for every declared entry literal remains unproved.

**Source:** `sweeps/remeasure-69145b19/spec-69145b19/5-typing/5.02.2-typing-table-context.spectec:189`, `sweeps/remeasure-69145b19/spec-69145b19/5-typing/5.02.2-typing-table-context.spectec:196`, `sweeps/remeasure-69145b19/spec-69145b19/5-typing/5.02.2-typing-table-context.spectec:206`, `sweeps/remeasure-69145b19/spec-69145b19/5-typing/5.02.2-typing-table-context.spectec:210`, `sweeps/remeasure-69145b19/spec-69145b19/5-typing/5.02.2-typing-table-context.spectec:230`, `sweeps/remeasure-69145b19/spec-69145b19/2-static-runtime/2.1.2-value-aux.spectec:41`.

**Dependencies:** well-formed table entry/mode constructors; deterministic nat conversion and $ite where used; single-valued recursive priority setter; unresolved $nat_of_integerValue closure, including signed $bitstr_to_int.

**CRC:** MAYBE; sort decreasing, sufficient completeness, operational termination, and Church-Rosser prerequisites unverified.

Source clauses checked:

- `sweeps/remeasure-69145b19/spec-69145b19/5-typing/5.02.2-typing-table-context.spectec:189`: def $set_priorities_of_tableEntryListIR(TBLC, TBLS*, tableEntryIR*) = tableEntryIR* ---- ;; check match mode -- if TBLC.MODE = NONE ---- ;; priority should not be explicitly provided -- (if eps = $tableEntryPriorityOptIR_of_tableEntryIR(tableEntryIR))*

- `sweeps/remeasure-69145b19/spec-69145b19/5-typing/5.02.2-typing-table-context.spectec:196`: def $set_priorities_of_tableEntryListIR(TBLC, TBLS*, tableEntryIR*) = tableEntryIR_updated* ---- ;; check match mode -- if TBLC.MODE = LPM n -- (if LPM n_prefix = TBLS)* ---- ;; priority should not be explicitly provided -- (if eps = $tableEntryPriorityOptIR_of_tableEntryIR(tableEntryIR))* -- (if tableEntryIR_updated = $set_priority_of_tableEntr...

- `sweeps/remeasure-69145b19/spec-69145b19/5-typing/5.02.2-typing-table-context.spectec:206`: def $set_priorities_of_tableEntryListIR(TBLC, TBLS*, eps) = eps ---- ;; check match mode -- if TBLC.MODE = PRI

- `sweeps/remeasure-69145b19/spec-69145b19/5-typing/5.02.2-typing-table-context.spectec:210`: def $set_priorities_of_tableEntryListIR( TBLC, TBLS*, tableEntryIR_h :: tableEntryIR_t* ) = tableEntryIR_h_updated :: tableEntryIR_t_updated* ---- ;; check match mode -- if TBLC.MODE = PRI ---- ;; if no priority is explicitly provided -- if eps = $tableEntryPriorityOptIR_of_tableEntryIR(tableEntryIR_h) -- (if eps = $tableEntryPriorityOptIR_of_ta...

- `sweeps/remeasure-69145b19/spec-69145b19/5-typing/5.02.2-typing-table-context.spectec:230`: def $set_priorities_of_tableEntryListIR( TBLC, TBLS*, tableEntryIR_h :: tableEntryIR_t* ) = tableEntryIR_h_updated :: tableEntryIR_t_updated* ---- ;; check match mode -- if TBLC.MODE = PRI -- if ~TBLC.ENTRIES.CONST ---- ;; if at least one priority is explicitly provided -- if PRIORITY '=' integerLiteral ':' = $tableEntryPriorityOptIR_of_tableEnt...

<a id="rep-111"></a>

## rep-111: `$set_priorities_of_tableEntryListIR_prime`

**Verdict:** UNKNOWN. **Scope:** source_ground_value_inputs. **Classification:** unresolved.

The eps and cons cases are disjoint; on cons, absent versus explicit priority constructors are disjoint and each branch recurses on the tail with its uniquely determined last priority. This root case analysis does not close the dependency on $nat_of_integerValue, whose signed bit-string conversion closure is unresolved in the source audit. Joinability for every declared entry literal remains unproved.

**Source:** `sweeps/remeasure-69145b19/spec-69145b19/5-typing/5.02.2-typing-table-context.spectec:246`, `sweeps/remeasure-69145b19/spec-69145b19/5-typing/5.02.2-typing-table-context.spectec:248`, `sweeps/remeasure-69145b19/spec-69145b19/5-typing/5.02.2-typing-table-context.spectec:263`, `sweeps/remeasure-69145b19/spec-69145b19/2-static-runtime/2.1.2-value-aux.spectec:41`.

**Dependencies:** well-formed table entry/mode constructors; deterministic nat conversion and $ite where used; single-valued recursive priority setter; unresolved $nat_of_integerValue closure, including signed $bitstr_to_int.

**CRC:** MAYBE; sort decreasing, sufficient completeness, operational termination, and Church-Rosser prerequisites unverified.

Source clauses checked:

- `sweeps/remeasure-69145b19/spec-69145b19/5-typing/5.02.2-typing-table-context.spectec:246`: def $set_priorities_of_tableEntryListIR'(TBLC, n_last, eps) = eps

- `sweeps/remeasure-69145b19/spec-69145b19/5-typing/5.02.2-typing-table-context.spectec:248`: def $set_priorities_of_tableEntryListIR'( TBLC, n_last, tableEntryIR_h :: tableEntryIR_t* ) = tableEntryIR_h_updated :: tableEntryIR_t_updated* ---- ;; if no priority is explicitly provided -- if eps = $tableEntryPriorityOptIR_of_tableEntryIR(tableEntryIR_h) ---- ;; if largest wins -- if b_lw = TBLC.PRIORITIES.LARGEST_WINS ---- ;; infer the prio...

- `sweeps/remeasure-69145b19/spec-69145b19/5-typing/5.02.2-typing-table-context.spectec:263`: def $set_priorities_of_tableEntryListIR'( TBLC, n_last, tableEntryIR_h :: tableEntryIR_t* ) = tableEntryIR_h_updated :: tableEntryIR_t_updated* ---- ;; if the priority is explicitly provided -- if PRIORITY '=' integerLiteral ':' = $tableEntryPriorityOptIR_of_tableEntryIR(tableEntryIR_h) ---- ;; set the priority -- if n = $nat_of_integerValue(int...

<a id="rep-112"></a>

## rep-112: `$set_priority_of_tableEntryIR`

**Verdict:** TRUE. **Scope:** source_ground_value_inputs. **Classification:** no_counterexample.

One clause decomposes a table entry and replaces its optional priority with the supplied nat; the decomposition fixes all other fields. On ground input values, the cited constructor/guard partition leaves at most one feasible source branch; its stated terminating deterministic dependencies make every such derivation join at the same result.

**Source:** `sweeps/remeasure-69145b19/spec-69145b19/5-typing/5.02.2-typing-table-context.spectec:276`.

**Dependencies:** well-formed table entry/mode constructors; deterministic nat conversion and $ite where used; single-valued recursive priority setter.

**CRC:** YES; sort decreasing, sufficient completeness, operational termination, and Church-Rosser prerequisites unverified.

Source clauses checked:

- `sweeps/remeasure-69145b19/spec-69145b19/5-typing/5.02.2-typing-table-context.spectec:276`: def $set_priority_of_tableEntryIR(tableEntryIR, n) = tableEntryIR_updated -- if constOptIR _ keysetExpressionIR ':' tableActionReferenceIR annotationList ';' = tableEntryIR -- if tableEntryPriorityIR = PRIORITY '=' (D n) ':' -- if tableEntryIR_updated = constOptIR tableEntryPriorityIR keysetExpressionIR ':' tableActionReferenceIR annotationList ';'

<a id="rep-113"></a>

## rep-113: `$signature_of_builtinMethodTypeIR`

**Verdict:** TRUE. **Scope:** source_ground_value_inputs. **Classification:** no_counterexample.

The six builtin-method constructor tags IS_VALID, SET_VALID, SET_INVALID, PUSH_FRONT, POP_FRONT, and SIZE_OF are distinct, and each case returns one fixed parameter-list/return-type pair. On ground input values, the cited constructor/guard partition leaves at most one feasible source branch; its stated terminating deterministic dependencies make every such derivation join at the same result.

**Source:** `sweeps/remeasure-69145b19/spec-69145b19/2-static-runtime/2.3.1-type-callable.spectec:62`, `sweeps/remeasure-69145b19/spec-69145b19/2-static-runtime/2.3.1-type-callable.spectec:63`, `sweeps/remeasure-69145b19/spec-69145b19/2-static-runtime/2.3.1-type-callable.spectec:64`, `sweeps/remeasure-69145b19/spec-69145b19/2-static-runtime/2.3.1-type-callable.spectec:65`, `sweeps/remeasure-69145b19/spec-69145b19/2-static-runtime/2.3.1-type-callable.spectec:67`, `sweeps/remeasure-69145b19/spec-69145b19/2-static-runtime/2.3.1-type-callable.spectec:69`.

**Dependencies:** distinct builtin-method constructor tags.

**CRC:** YES; sort decreasing, sufficient completeness, operational termination, and Church-Rosser prerequisites unverified.

Source clauses checked:

- `sweeps/remeasure-69145b19/spec-69145b19/2-static-runtime/2.3.1-type-callable.spectec:62`: def $signature_of_builtinMethodTypeIR(BUILTIN_IS_VALID) = (eps, BOOL)

- `sweeps/remeasure-69145b19/spec-69145b19/2-static-runtime/2.3.1-type-callable.spectec:63`: def $signature_of_builtinMethodTypeIR(BUILTIN_SET_VALID) = (eps, VOID)

- `sweeps/remeasure-69145b19/spec-69145b19/2-static-runtime/2.3.1-type-callable.spectec:64`: def $signature_of_builtinMethodTypeIR(BUILTIN_SET_INVALID) = (eps, VOID)

- `sweeps/remeasure-69145b19/spec-69145b19/2-static-runtime/2.3.1-type-callable.spectec:65`: def $signature_of_builtinMethodTypeIR(BUILTIN_PUSH_FRONT) = ([ _EMPTY _EMPTY INT "count" eps ], VOID)

- `sweeps/remeasure-69145b19/spec-69145b19/2-static-runtime/2.3.1-type-callable.spectec:67`: def $signature_of_builtinMethodTypeIR(BUILTIN_POP_FRONT) = ([ _EMPTY _EMPTY INT "count" eps ], VOID)

- `sweeps/remeasure-69145b19/spec-69145b19/2-static-runtime/2.3.1-type-callable.spectec:69`: def $signature_of_builtinMethodTypeIR(BUILTIN_SIZE_OF) = (eps, INT)

<a id="rep-114"></a>

## rep-114: `$split_dataplane_parameters`

**Verdict:** TRUE. **Scope:** source_ground_value_inputs. **Classification:** no_counterexample.

The empty list is distinct from cons. On cons, _EMPTY versus nonempty direction guards are complementary, and each branch prepends the head to exactly one recursive output list. On ground input values, the cited constructor/guard partition leaves at most one feasible source branch; its stated terminating deterministic dependencies make every such derivation join at the same result.

**Source:** `sweeps/remeasure-69145b19/spec-69145b19/5-typing/5.14.1-typing-control-table.spectec:146`, `sweeps/remeasure-69145b19/spec-69145b19/5-typing/5.14.1-typing-control-table.spectec:147`, `sweeps/remeasure-69145b19/spec-69145b19/5-typing/5.14.1-typing-control-table.spectec:152`.

**Dependencies:** distinct direction constructors; inductive single-valuedness on tail.

**CRC:** MAYBE; sort decreasing, sufficient completeness, operational termination, and Church-Rosser prerequisites unverified.

Source clauses checked:

- `sweeps/remeasure-69145b19/spec-69145b19/5-typing/5.14.1-typing-control-table.spectec:146`: def $split_dataplane_parameters(eps) = (eps, eps)

- `sweeps/remeasure-69145b19/spec-69145b19/5-typing/5.14.1-typing-control-table.spectec:147`: def $split_dataplane_parameters(parameterIR_h :: parameterIR_t*) = (parameterIR_data*, parameterIR_h :: parameterIR_control*) -- if _ _EMPTY _ _ _ = parameterIR_h -- if (parameterIR_data*, parameterIR_control*) = $split_dataplane_parameters(parameterIR_t*)

- `sweeps/remeasure-69145b19/spec-69145b19/5-typing/5.14.1-typing-control-table.spectec:152`: def $split_dataplane_parameters(parameterIR_h :: parameterIR_t*) = (parameterIR_h :: parameterIR_data*, parameterIR_control*) -- if _ direction _ _ _ = parameterIR_h -- if direction =/= _EMPTY -- if (parameterIR_data*, parameterIR_control*) = $split_dataplane_parameters(parameterIR_t*) ;;; Detecting table apply expressions

<a id="rep-115"></a>

## rep-115: `$split_externConstructorOrMethodPrototypeList`

**Verdict:** TRUE. **Scope:** source_ground_parsed_AST_values. **Classification:** no_counterexample.

The sole clause flattens the source list, then filters it once for constructor prototypes and once for method prototypes. The two tests classify distinct grammar constructors, yielding a fixed ordered pair of sequences. On ground input values, the cited constructor/guard partition leaves at most one feasible source branch; its stated terminating deterministic dependencies make every such derivation join at the same result.

**Source:** `sweeps/remeasure-69145b19/spec-69145b19/5-typing/5.11-typing-declaration.spectec:557`.

**Dependencies:** single-valued flatten and filter; constructor/method AST disjointness.

**CRC:** MAYBE; sort decreasing, sufficient completeness, operational termination, and Church-Rosser prerequisites unverified.

Source clauses checked:

- `sweeps/remeasure-69145b19/spec-69145b19/5-typing/5.11-typing-declaration.spectec:557`: def $split_externConstructorOrMethodPrototypeList( externConstructorOrMethodPrototypeList) = (externConstructorPrototype* , externMethodPrototype*) -- if externConstructorOrMethodPrototype* = $flatten_externConstructorOrMethodPrototypeList( externConstructorOrMethodPrototypeList) -- if externConstructorPrototype* = $filter_<externConstructorOrMe...

<a id="rep-116"></a>

## rep-116: `$tableEntry_lpm_prefix`

**Verdict:** TRUE. **Scope:** source_ground_value_inputs. **Classification:** no_counterexample.

The wrapper calls the accumulator helper once with initial count zero. On ground input values, the cited constructor/guard partition leaves at most one feasible source branch; its stated terminating deterministic dependencies make every such derivation join at the same result.

**Source:** `sweeps/remeasure-69145b19/spec-69145b19/5-typing/5.02.2-typing-table-context.spectec:298`.

**Dependencies:** well-formed table entry/mode constructors; deterministic nat conversion and $ite where used; single-valued recursive priority setter.

**CRC:** YES; sort decreasing, sufficient completeness, operational termination, and Church-Rosser prerequisites unverified.

Source clauses checked:

- `sweeps/remeasure-69145b19/spec-69145b19/5-typing/5.02.2-typing-table-context.spectec:298`: def $tableEntry_lpm_prefix(value) = $tableEntry_lpm_prefix'(value, 0)

<a id="rep-117"></a>

## rep-117: `$tableEntry_lpm_prefix_prime`

**Verdict:** TRUE. **Scope:** source_ground_value_inputs. **Classification:** no_counterexample.

Width zero, positive-width odd payload, and positive-width even payload with zero count have disjoint guards. Each recursive call decreases the width, making the returned count unique where a derivation exists. On ground input values, the cited constructor/guard partition leaves at most one feasible source branch; its stated terminating deterministic dependencies make every such derivation join at the same result.

**Source:** `sweeps/remeasure-69145b19/spec-69145b19/5-typing/5.02.2-typing-table-context.spectec:299`, `sweeps/remeasure-69145b19/spec-69145b19/5-typing/5.02.2-typing-table-context.spectec:300`, `sweeps/remeasure-69145b19/spec-69145b19/5-typing/5.02.2-typing-table-context.spectec:307`.

**Dependencies:** well-formed table entry/mode constructors; deterministic nat conversion and $ite where used; single-valued recursive priority setter.

**CRC:** YES; sort decreasing, sufficient completeness, operational termination, and Church-Rosser prerequisites unverified.

Source clauses checked:

- `sweeps/remeasure-69145b19/spec-69145b19/5-typing/5.02.2-typing-table-context.spectec:299`: def $tableEntry_lpm_prefix'(0 W _, n_prefix) = n_prefix

- `sweeps/remeasure-69145b19/spec-69145b19/5-typing/5.02.2-typing-table-context.spectec:300`: def $tableEntry_lpm_prefix'(w W n, n_prefix) = $tableEntry_lpm_prefix'(value', $(n_prefix + 1)) -- if $(w > 0) -- if w' = $(w - 1) -- if $(n \ 2 =/= 0) -- if n' = $((n - 1) / 2) -- if value' = w' W n'

- `sweeps/remeasure-69145b19/spec-69145b19/5-typing/5.02.2-typing-table-context.spectec:307`: def $tableEntry_lpm_prefix'(w W n, 0) = $tableEntry_lpm_prefix'(value', 0) -- if $(w > 0) -- if w' = $(w - 1) -- if $(n \ 2 = 0) -- if value' = w' W $(n / 2)

<a id="rep-118"></a>

## rep-118: `$typeIR_of_parameterIR`

**Verdict:** TRUE. **Scope:** source_ground_value_inputs. **Classification:** no_counterexample.

A single constructor-decomposition clause projects or rebuilds the specified component, with no competing source clause. On ground input values, the cited constructor/guard partition leaves at most one feasible source branch; its stated terminating deterministic dependencies make every such derivation join at the same result.

**Source:** `sweeps/remeasure-69145b19/spec-69145b19/2-static-runtime/2.3.2-type-callable-aux.spectec:15`.

**Dependencies:** unique product constructor decomposition.

**CRC:** YES; sort decreasing, sufficient completeness, operational termination, and Church-Rosser prerequisites unverified.

Source clauses checked:

- `sweeps/remeasure-69145b19/spec-69145b19/2-static-runtime/2.3.2-type-callable-aux.spectec:15`: def $typeIR_of_parameterIR(_ _ typeIR _ _) = typeIR

<a id="rep-119"></a>

## rep-119: `$un_bnot`

**Verdict:** UNKNOWN. **Scope:** source_ground_value_inputs. **Classification:** unresolved.

The unary clauses split by Boolean or D/W/S value constructors; the chosen branch has one fixed expression and one fixed conversion sequence. Thus every defined call has one result under deterministic builtins. The source branch partition rules out a direct root conflict, but the W/S branch closure uses unproved bit-string conversion or bitwise builtins. Without their termination and unique-result contract, feasible reductions below the root are not yet proved joinable; the D-only case does not settle the whole declared domain.

**Source:** `sweeps/remeasure-69145b19/spec-69145b19/3-operations/3-operations.spectec:43`, `sweeps/remeasure-69145b19/spec-69145b19/3-operations/3-operations.spectec:47`.

**Dependencies:** distinct operator/value constructors; deterministic arithmetic and conversion builtins; unverified terminating single-valued $bitstr_to_int/$int_to_bitstr or bitwise builtin closure.

**CRC:** YES; sort decreasing, sufficient completeness, operational termination, and Church-Rosser prerequisites unverified.

Source clauses checked:

- `sweeps/remeasure-69145b19/spec-69145b19/3-operations/3-operations.spectec:43`: def $un_bnot(w W i) = w W i'' -- if i' = $bneg(i) -- if i'' = $ite<int>($(i' >= 0), i', $($pow2(w) + i'))

- `sweeps/remeasure-69145b19/spec-69145b19/3-operations/3-operations.spectec:47`: def $un_bnot(w S i) = w S i'' -- if i' = $bneg(i) -- if i'' = $ite<int>($(i' >= 0), i', $($pow2(w) + i'))

<a id="rep-120"></a>

## rep-120: `$un_lnot`

**Verdict:** TRUE. **Scope:** source_ground_value_inputs. **Classification:** no_counterexample.

The unary clauses split by Boolean or D/W/S value constructors; the chosen branch has one fixed expression and one fixed conversion sequence. Thus every defined call has one result under deterministic builtins. On ground input values, the cited constructor/guard partition leaves at most one feasible source branch; its stated terminating deterministic dependencies make every such derivation join at the same result.

**Source:** `sweeps/remeasure-69145b19/spec-69145b19/3-operations/3-operations.spectec:59`.

**Dependencies:** distinct operator/value constructors; deterministic arithmetic and conversion builtins.

**CRC:** YES; sort decreasing, sufficient completeness, operational termination, and Church-Rosser prerequisites unverified.

Source clauses checked:

- `sweeps/remeasure-69145b19/spec-69145b19/3-operations/3-operations.spectec:59`: def $un_lnot(_B b) = _B (~b)

<a id="rep-121"></a>

## rep-121: `$un_minus`

**Verdict:** UNKNOWN. **Scope:** source_ground_value_inputs. **Classification:** unresolved.

The unary clauses split by Boolean or D/W/S value constructors; the chosen branch has one fixed expression and one fixed conversion sequence. Thus every defined call has one result under deterministic builtins. The source branch partition rules out a direct root conflict, but the W/S branch closure uses unproved bit-string conversion or bitwise builtins. Without their termination and unique-result contract, feasible reductions below the root are not yet proved joinable; the D-only case does not settle the whole declared domain.

**Source:** `sweeps/remeasure-69145b19/spec-69145b19/3-operations/3-operations.spectec:81`, `sweeps/remeasure-69145b19/spec-69145b19/3-operations/3-operations.spectec:82`, `sweeps/remeasure-69145b19/spec-69145b19/3-operations/3-operations.spectec:84`.

**Dependencies:** distinct operator/value constructors; deterministic arithmetic and conversion builtins; unverified terminating single-valued $bitstr_to_int/$int_to_bitstr or bitwise builtin closure.

**CRC:** MAYBE; sort decreasing, sufficient completeness, operational termination, and Church-Rosser prerequisites unverified.

Source clauses checked:

- `sweeps/remeasure-69145b19/spec-69145b19/3-operations/3-operations.spectec:81`: def $un_minus(D i) = D $(-i)

- `sweeps/remeasure-69145b19/spec-69145b19/3-operations/3-operations.spectec:82`: def $un_minus(w W i) = w W i' -- if i' = $int_to_bitstr(w, $($pow2(w) - i))

- `sweeps/remeasure-69145b19/spec-69145b19/3-operations/3-operations.spectec:84`: def $un_minus(w S i) = w S i' -- if i' = $int_to_bitstr(w, $bitstr_to_int(w, $(-i)))

<a id="rep-122"></a>

## rep-122: `$un_op`

**Verdict:** UNKNOWN. **Scope:** source_ground_value_inputs. **Classification:** unresolved.

$un_op dispatches on the four distinct operator tokens ~, !, + and -; each delegates to its named unary helper. Thus every defined call has one result under deterministic builtins. The source branch partition rules out a direct root conflict, but the W/S branch closure uses unproved bit-string conversion or bitwise builtins. Without their termination and unique-result contract, feasible reductions below the root are not yet proved joinable; the D-only case does not settle the whole declared domain.

**Source:** `sweeps/remeasure-69145b19/spec-69145b19/3-operations/3-operations.spectec:51`, `sweeps/remeasure-69145b19/spec-69145b19/3-operations/3-operations.spectec:61`, `sweeps/remeasure-69145b19/spec-69145b19/3-operations/3-operations.spectec:73`, `sweeps/remeasure-69145b19/spec-69145b19/3-operations/3-operations.spectec:87`.

**Dependencies:** distinct operator/value constructors; deterministic arithmetic and conversion builtins; unverified terminating single-valued $bitstr_to_int/$int_to_bitstr or bitwise builtin closure.

**CRC:** MAYBE; sort decreasing, sufficient completeness, operational termination, and Church-Rosser prerequisites unverified.

Source clauses checked:

- `sweeps/remeasure-69145b19/spec-69145b19/3-operations/3-operations.spectec:51`: def $un_op('~', value) = $un_bnot(value) ;;; Unary logical not

- `sweeps/remeasure-69145b19/spec-69145b19/3-operations/3-operations.spectec:61`: def $un_op('!', value) = $un_lnot(value) ;;; Unary plus

- `sweeps/remeasure-69145b19/spec-69145b19/3-operations/3-operations.spectec:73`: def $un_op('+', value) = $un_plus(value) ;;; Unary minus

- `sweeps/remeasure-69145b19/spec-69145b19/3-operations/3-operations.spectec:87`: def $un_op('-', value) = $un_minus(value) ;; ;; Binary operation ;;

<a id="rep-123"></a>

## rep-123: `$un_plus`

**Verdict:** TRUE. **Scope:** source_ground_value_inputs. **Classification:** no_counterexample.

The unary clauses split by Boolean or D/W/S value constructors; the chosen branch has one fixed expression and one fixed conversion sequence. Thus every defined call has one result under deterministic builtins. On ground input values, the cited constructor/guard partition leaves at most one feasible source branch; its stated terminating deterministic dependencies make every such derivation join at the same result.

**Source:** `sweeps/remeasure-69145b19/spec-69145b19/3-operations/3-operations.spectec:69`, `sweeps/remeasure-69145b19/spec-69145b19/3-operations/3-operations.spectec:70`, `sweeps/remeasure-69145b19/spec-69145b19/3-operations/3-operations.spectec:71`.

**Dependencies:** distinct operator/value constructors; deterministic arithmetic and conversion builtins.

**CRC:** YES; sort decreasing, sufficient completeness, operational termination, and Church-Rosser prerequisites unverified.

Source clauses checked:

- `sweeps/remeasure-69145b19/spec-69145b19/3-operations/3-operations.spectec:69`: def $un_plus(D i) = D i

- `sweeps/remeasure-69145b19/spec-69145b19/3-operations/3-operations.spectec:70`: def $un_plus(w W i) = w W i

- `sweeps/remeasure-69145b19/spec-69145b19/3-operations/3-operations.spectec:71`: def $un_plus(w S i) = w S i

<a id="rep-124"></a>

## rep-124: `ActionDecl_inst`

**Verdict:** TRUE. **Scope:** source_ground_value_judgments. **Classification:** no_counterexample.

There is one source inference rule for this declaration constructor. Its premises compute one key/value or environment update; no second rule has the same relation input head. On ground input values, the cited constructor/guard partition leaves at most one feasible source branch; its stated terminating deterministic dependencies make every such derivation join at the same result.

**Source:** `sweeps/remeasure-69145b19/spec-69145b19/7-instantiation/7.03-inst-relation.spectec:246`, `sweeps/remeasure-69145b19/spec-69145b19/7-instantiation/7.07-inst-declaration.spectec:202`, `sweeps/remeasure-69145b19/spec-69145b19/6-dynamic-runtime/6.0-domain.spectec:5`, `sweeps/remeasure-69145b19/spec-69145b19/7-instantiation/7.02-inst-context.spectec:177`.

**Dependencies:** single-valued context add/lookup and expression helper premises; well-formed IR constructor tags; inductive uniqueness for list relation where used.

**CRC:** YES; sort decreasing, sufficient completeness, operational termination, and Church-Rosser prerequisites unverified.

Source clauses checked:

- `sweeps/remeasure-69145b19/spec-69145b19/7-instantiation/7.07-inst-declaration.spectec:202`: rule ActionDecl_inst: p IC_0 |- annotationList ACTION nameIR `( parameterListIR `) blockStatementIR : IC_1 ---- ;; bind action definition to callable environment -- if callableId = $callableId_IR(nameIR, parameterListIR) -- if actionDef = annotationList ACTION nameIR `( parameterListIR `) blockStatementIR -- if IC_1 = $add_callableDef_non_overlo...

<a id="rep-125"></a>

## rep-125: `ConstDecl_eval`

**Verdict:** TRUE. **Scope:** source_ground_value_judgments. **Classification:** no_counterexample.

There is one source inference rule for this declaration constructor. Its premises compute one key/value or environment update; no second rule has the same relation input head. On ground input values, the cited constructor/guard partition leaves at most one feasible source branch; its stated terminating deterministic dependencies make every such derivation join at the same result.

**Source:** `sweeps/remeasure-69145b19/spec-69145b19/8-dynamic/8.02-evaluation-relation.spectec:328`, `sweeps/remeasure-69145b19/spec-69145b19/8-dynamic/8.07-eval-declaration.spectec:44`, `sweeps/remeasure-69145b19/spec-69145b19/8-dynamic/8.01.1-eval-context.spectec:85`.

**Dependencies:** single-valued context add/lookup and expression helper premises; well-formed IR constructor tags; inductive uniqueness for list relation where used.

**CRC:** MAYBE; sort decreasing, sufficient completeness, operational termination, and Church-Rosser prerequisites unverified.

Source clauses checked:

- `sweeps/remeasure-69145b19/spec-69145b19/8-dynamic/8.07-eval-declaration.spectec:44`: rule ConstDecl_eval: p EC_0 |- annotationList CONST typeIR nameIR ('=' _VALUE value) ';' : EC_1 -- if EC_1 = $add_var_e(p, EC_0, _BARE nameIR, value)

<a id="rep-126"></a>

## rep-126: `ConstDecl_inst`

**Verdict:** TRUE. **Scope:** source_ground_value_judgments. **Classification:** no_counterexample.

There is one source inference rule for this declaration constructor. Its premises compute one key/value or environment update; no second rule has the same relation input head. On ground input values, the cited constructor/guard partition leaves at most one feasible source branch; its stated terminating deterministic dependencies make every such derivation join at the same result.

**Source:** `sweeps/remeasure-69145b19/spec-69145b19/7-instantiation/7.03-inst-relation.spectec:224`, `sweeps/remeasure-69145b19/spec-69145b19/7-instantiation/7.07-inst-declaration.spectec:11`, `sweeps/remeasure-69145b19/spec-69145b19/7-instantiation/7.02-inst-context.spectec:116`.

**Dependencies:** single-valued context add/lookup and expression helper premises; well-formed IR constructor tags; inductive uniqueness for list relation where used.

**CRC:** MAYBE; sort decreasing, sufficient completeness, operational termination, and Church-Rosser prerequisites unverified.

Source clauses checked:

- `sweeps/remeasure-69145b19/spec-69145b19/7-instantiation/7.07-inst-declaration.spectec:11`: rule ConstDecl_inst: p IC_0 |- annotationList CONST typeIR nameIR ('=' _VALUE value) ';' : IC_1 -- if IC_1 = $add_var_i(p, IC_0, nameIR, value)

<a id="rep-127"></a>

## rep-127: `ExternMethod_inst`

**Verdict:** TRUE. **Scope:** source_ground_value_judgments. **Classification:** no_counterexample.

The non-abstract and ABSTRACT prototype heads are distinct. Each derives a single callable key and adds one resulting method definition to the block environment. On ground input values, the cited constructor/guard partition leaves at most one feasible source branch; its stated terminating deterministic dependencies make every such derivation join at the same result.

**Source:** `sweeps/remeasure-69145b19/spec-69145b19/7-instantiation/7.03-inst-relation.spectec:81`, `sweeps/remeasure-69145b19/spec-69145b19/7-instantiation/7.08-inst-extern-method.spectec:11`, `sweeps/remeasure-69145b19/spec-69145b19/7-instantiation/7.08-inst-extern-method.spectec:24`, `sweeps/remeasure-69145b19/spec-69145b19/6-dynamic-runtime/6.0-domain.spectec:5`, `sweeps/remeasure-69145b19/spec-69145b19/7-instantiation/7.02-inst-context.spectec:177`.

**Dependencies:** single-valued context add/lookup and expression helper premises; well-formed IR constructor tags; inductive uniqueness for list relation where used.

**CRC:** YES; sort decreasing, sufficient completeness, operational termination, and Church-Rosser prerequisites unverified.

Source clauses checked:

- `sweeps/remeasure-69145b19/spec-69145b19/7-instantiation/7.08-inst-extern-method.spectec:11`: rule ExternMethod_inst/non-abstract: IC_0 |- annotationList (typeIR nameIR `< typeParameterListIR ',' typeParameterListIR_inferred `> `( parameterListIR `)) ';' : IC_1 ---- ;; bind extern method definition to environment -- if callableId = $callableId_IR(nameIR, parameterListIR) -- if externMethodDef = EXTERN_METHOD nameIR `< typeParameterListIR...

- `sweeps/remeasure-69145b19/spec-69145b19/7-instantiation/7.08-inst-extern-method.spectec:24`: rule ExternMethod_inst/abstract: IC_0 |- annotationList ABSTRACT (typeIR nameIR `< typeParameterListIR ',' typeParameterListIR_inferred `> `( parameterListIR `)) ';' : IC_1 ---- ;; bind extern abstract method definition to environment -- if callableId = $callableId_IR(nameIR, parameterListIR) -- if externMethodDef = EXTERN_METHOD ABSTRACT nameIR...

<a id="rep-128"></a>

## rep-128: `ExternMethods_inst`

**Verdict:** TRUE. **Scope:** source_ground_value_judgments. **Classification:** no_counterexample.

The nil and cons list heads are disjoint; cons instantiates the head then the shorter tail in sequence. On ground input values, the cited constructor/guard partition leaves at most one feasible source branch; its stated terminating deterministic dependencies make every such derivation join at the same result.

**Source:** `sweeps/remeasure-69145b19/spec-69145b19/7-instantiation/7.03-inst-relation.spectec:85`, `sweeps/remeasure-69145b19/spec-69145b19/7-instantiation/7.08-inst-extern-method.spectec:45`, `sweeps/remeasure-69145b19/spec-69145b19/7-instantiation/7.08-inst-extern-method.spectec:48`.

**Dependencies:** single-valued context add/lookup and expression helper premises; well-formed IR constructor tags; inductive uniqueness for list relation where used.

**CRC:** YES; sort decreasing, sufficient completeness, operational termination, and Church-Rosser prerequisites unverified.

Source clauses checked:

- `sweeps/remeasure-69145b19/spec-69145b19/7-instantiation/7.08-inst-extern-method.spectec:45`: rule ExternMethods_inst/nil: IC |- eps : IC

- `sweeps/remeasure-69145b19/spec-69145b19/7-instantiation/7.08-inst-extern-method.spectec:48`: rule ExternMethods_inst/cons: IC_0 |- externMethodPrototypeIR_h :: externMethodPrototypeIR_t* : IC_2 -- ExternMethod_inst: IC_0 |- externMethodPrototypeIR_h : IC_1 -- ExternMethods_inst: IC_1 |- externMethodPrototypeIR_t* : IC_2

<a id="rep-129"></a>

## rep-129: `FuncDecl_inst`

**Verdict:** TRUE. **Scope:** source_ground_value_judgments. **Classification:** no_counterexample.

There is one source inference rule for this declaration constructor. Its premises compute one key/value or environment update; no second rule has the same relation input head. On ground input values, the cited constructor/guard partition leaves at most one feasible source branch; its stated terminating deterministic dependencies make every such derivation join at the same result.

**Source:** `sweeps/remeasure-69145b19/spec-69145b19/7-instantiation/7.03-inst-relation.spectec:239`, `sweeps/remeasure-69145b19/spec-69145b19/7-instantiation/7.07-inst-declaration.spectec:178`, `sweeps/remeasure-69145b19/spec-69145b19/6-dynamic-runtime/6.0-domain.spectec:5`, `sweeps/remeasure-69145b19/spec-69145b19/7-instantiation/7.02-inst-context.spectec:177`.

**Dependencies:** single-valued context add/lookup and expression helper premises; well-formed IR constructor tags; inductive uniqueness for list relation where used.

**CRC:** YES; sort decreasing, sufficient completeness, operational termination, and Church-Rosser prerequisites unverified.

Source clauses checked:

- `sweeps/remeasure-69145b19/spec-69145b19/7-instantiation/7.07-inst-declaration.spectec:178`: rule FuncDecl_inst: p IC_0 |- annotationList (typeIR nameIR (`< typeParameterListIR_expl ',' typeParameterListIR_impl `>) `( parameterListIR `)) blockStatementIR : IC_1 ---- ;; bind function definition to callable environment -- if callableId = $callableId_IR(nameIR, parameterListIR) -- if typeParameterListIR = typeParameterListIR_expl ++ typePa...

<a id="rep-130"></a>

## rep-130: `SwitchLabel_table_ok`

**Verdict:** TRUE. **Scope:** source_ground_value_judgments. **Classification:** no_counterexample.

DEFAULT and prefixed non-type name label constructors are disjoint. The name branch has a fixed lookup and fixed typed-label construction. On ground input values, the cited constructor/guard partition leaves at most one feasible source branch; its stated terminating deterministic dependencies make every such derivation join at the same result.

**Source:** `sweeps/remeasure-69145b19/spec-69145b19/5-typing/5.10-typing-statement.spectec:576`, `sweeps/remeasure-69145b19/spec-69145b19/5-typing/5.10-typing-statement.spectec:587`, `sweeps/remeasure-69145b19/spec-69145b19/5-typing/5.10-typing-statement.spectec:590`.

**Dependencies:** single-valued context add/lookup and expression helper premises; well-formed IR constructor tags; inductive uniqueness for list relation where used.

**CRC:** MAYBE; sort decreasing, sufficient completeness, operational termination, and Church-Rosser prerequisites unverified.

Source clauses checked:

- `sweeps/remeasure-69145b19/spec-69145b19/5-typing/5.10-typing-statement.spectec:587`: rule SwitchLabel_table_ok/default: TC typeId_table |- DEFAULT : DEFAULT

- `sweeps/remeasure-69145b19/spec-69145b19/5-typing/5.10-typing-statement.spectec:590`: rule SwitchLabel_table_ok/expressionNonBrace-prefixedNonTypeName: TC typeId_table |- prefixedNonTypeName : typedExpressionIR_label ---- ;; check that the label is a valid table action reference -- if _BARE nameIR_label = $prefixedNonTypeName(prefixedNonTypeName) -- if typeId_table_enum = $concat_text([ "action_list(", typeId_table, ")" ]) -- if ...

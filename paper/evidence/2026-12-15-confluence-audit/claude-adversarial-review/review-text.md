I'll start with the README and the group-results file, then work through the evidence.

I'm partway through batch-01's results (92 of 132). Next I'll finish batch-01, then batches 02 and 03, checking risky TRUE rows against the original source.

The partition FALSE witness checks out against the source (4.1-ir-call-helper.spectec:13-37) and the saved IL/SL logs. Next: the extern whole-program controls, then batches 02 and 03.

Extern controls confirmed: `extern-both` fails at the ParameterType_wf/default line-501 premise in both IL and SL, and the other three variants are accepted. Moving on to batch-02.

Batch-02 rows 1–95 reviewed. Next: rows 96–131, then batch-03 (which holds the numeric/`$bin_eq` rows and the 7 relations).

Batch-02 complete (131 rows). Now batch-03, the largest risk area (numeric ops, `$bin_eq`, relations, priority helpers).

I'm in the full-coverage pass. Batch-03 rows 55–105 are now read; rows 106–131 come next, then I'll check how the partition row went from UNKNOWN to FALSE.

Long lines are truncated. I'll pull only the symbol, tool, and verdict columns with only-matching output.

I'm in the final source checks: the remaining parsed-AST helpers, then I'll write up the C-numbered findings.

Checking how the README links `sources.json` and the other files absent from the snapshot. Then I'll write the report.

Before writing up, I'm re-reading the `$contains'` and `$replace_text'` sources. A raw call with start index above the length might not terminate.

# Adversarial review: confluence audit of 2026-12-15 (398 definitions, 394 representatives)

**Bottom line:** I could not refute any of the 317 TRUE / 1 FALSE / 80 UNKNOWN verdicts. The counts and the 398→394 mapping reproduce exactly, and the FALSE counterexample holds up. The table is defensible in its stated source ground-call scope only after the corrections in C01–C04. It is not evidence of global CTRS confluence.

I only read files, all inside the snapshot. I ran nothing and modified nothing. "Verified" below means I checked it against the snapshot files; everything else is labelled as a finding, a residual, or not reviewed.

## 1. Coverage

### 1.1 What I verified

- **398 definition rows.** I listed every row of `results.tsv`. There are no missing or duplicate symbols, and the tool column (YES/MAYBE) matches `paper/data/evaluation-2026-12-15/confluence/definition-outcomes.tsv`, which I read in full.
- **Definition counts:** 317 TRUE / 1 FALSE / 80 UNKNOWN.
  - YES rows: 302 (275 TRUE, 27 UNKNOWN).
  - MAYBE rows: 96 (42 TRUE, 1 FALSE, 53 UNKNOWN).
- **Representative counts**, rebuilt from the three batch `results.jsonl` files plus `overrides.json` and the runtime FALSE:

  | Batch | TRUE | UNKNOWN | FALSE |
  |---|---|---|---|
  | batch-01 | 114 | 18 | 0 |
  | batch-02 | 111 | 20 | 0 |
  | batch-03 | 91 | 39 | 1 |
  | **Total** | **316** | **77** | **1** |

  This matches `summary.json`.
- **How the batch outputs became the final table:**
  - `overrides.json` has 22 entries:
    - 17 change TRUE→UNKNOWN (10 `_t` context helpers and 7 relations, all batch-03).
    - 1 changes UNKNOWN→TRUE (`$match_switchLabelIR_general`, batch-01).
    - 4 re-affirm TRUE with no change (`$un_lnot`, `$un_plus`, `$bin_eq`, `$bin_ne`).
  - `$partition_parameterListIR` goes from the subagent's UNKNOWN to FALSE through the runtime evidence, not through `overrides.json`.
- **Group expansion (394 → 398).** Only two multi-member groups exist:
  - `$invalidate_headerUnion` also covers `$invalidate_value` (TRUE). The reason text names the separate HEADER and HEADER_UNION clauses (2.1.2:112-118, which I did not open).
  - `$write_value_field_from_bits_prime` also covers the fields, from_bits_prime and values variants (all UNKNOWN). The batch-02 reason says each of the four was checked separately.

  Neither group pushes a TRUE onto a member whose source differs. I checked this against the group column of `definition-outcomes.tsv`; I did not read `groups.json`.

### 1.2 Representatives reviewed at reason/dependency level (all 394)

**batch-01 (132):**
- `$add_object_e`, `$add_store`, `$add_var_e`, `$add_vars_e`
- `$callableId`, `$callableId_of_externConstructorPrototypeIR`, `$callableId_of_externMethodPrototype`, `$callableId_of_externMethodPrototypeIR`, `$callableId_prime`, `$callable_externMethod`
- `$constructorId`, `$constructorId_of_externConstructorPrototype`, `$constructor_of_externConstructorPrototypeIR`
- `$copy_e`, `$directionless_trailing`, `$directionless_trailing_prime`, `$eBPF_setup_headers_argument`, `$empty_store`, `$enter_e`, `$exit_e`
- `$find_archState_e`, `$find_objectState_e`, `$find_object_e`, `$find_object_qualified_e`, `$find_parserState_e`, `$find_store`, `$find_typeDef_e`, `$find_type_e`, `$find_var_e`
- `$fresh_typeIds`, `$inherit_e`, `$is_non_fallthrough_switchCaseIR`, `$join_flow`
- `$lift_{baseTypeIR, breakStatementIR, constOptIR, constantInitializerIR_as_initializer, constantInitializerOptIR_as_initializerOpt, continueStatementIR, defaultExpressionIR, emptyStatementIR, errorAccessExpressionIR, errorDeclarationIR, exitStatementIR, literalExpressionIR, matchKindDeclarationIR, nameIR_as_identifier, nameIR_as_member, nameIR_as_nonTypeName, nameIR_as_tableCustomName, nameIR_as_typeIdentifier, nameIR_as_typeName, nameListIR_as_nonTypeNameList, nameTypeIR, namedValueIR, namedValueListIR, prefixedNameIR_as_prefixedNonTypeName, prefixedNameIR_as_prefixedTypeName, referenceExpressionIR, tableEntryPriorityIR, typeParameterIR, typeParameterListIR, value}`
- `$match_switchLabelIR_general`, `$merge_frames`, `$name`, `$objectId_ends_with`
- `$parameterListIR_of_{actionDef, constructorTypeDefIR, controlApplyMethodDef, definedFunctionDef, externFunctionDef, externMethodDef, parserApplyMethodDef, tableApplyMethodDef}`
- `$tableCustomName`, `$type_of_externMethodPrototypeIR`
- `$unflatten_{argumentList, argumentListNonEmpty, argumentListNonEmpty_prime, parameterList, typeParameterListOpt}`
- `$unflatten_X` and `$unflatten_X_prime` for each X in: blockElementStatementList, controlLocalDeclarationList, expressionList, externConstructorOrMethodPrototypeList, nameList, namedExpressionList, nonEmptyParameterList, objectDeclarationList, p4program, parserBlockElementStatementList, parserLocalDeclarationList, parserStateList, realTypeArgumentList, selectCaseList, simpleKeysetExpressionList, switchCaseList, tableActionList, tableEntryList, tableKeyList, tablePropertyList, typeArgumentList, typeFieldList, typeParameterList
- `$update_archState_e`, `$update_objectState_e`, `$update_object_unqualified_e`, `$update_var_e`

**batch-02 (131):**
- `$add_annotationList`, `$add_callableDef_non_overload_i`, `$add_callableDef_overload_i`, `$add_constructorDef_i`, `$add_constructorDefs_i`, `$add_parserState_i`, `$add_typeDef_i`, `$add_type_i`, `$add_types_i`, `$add_var_i`, `$add_vars_i`
- `$apply_cast`, `$callableId_IR`, `$chain_casts_prime`, `$codom_map`, `$concat_text`, `$contains`, `$contains_prime`, `$ctk_of_typedExpressionIR`
- `$dom_map_{callableId_callableDef, callableId_callableTypeDefIR, callableId_constructorTypeDefIR, id_value, id_varTypeIR, nameIR_parserStateIR, typeId_infer, typeId_typeDefIR}`
- `$empty_callableDefEnv`, `$empty_constraint`, `$empty_constructorDefEnv`, `$empty_frame`, `$empty_instContext`
- `$empty_map_{callableId_callableDef, callableId_callableTypeDefIR, callableId_constructorDef, constructorId_constructorTypeDefIR, id_parserStateIR, id_value, id_varTypeIR, objectId_object, typeId_typeDefIR, typeId_typeIR}`
- `$empty_set`, `$empty_stateEnv`, `$empty_strictness`, `$empty_theta`, `$ends_with`, `$enter_i`, `$enter_path_i`, `$exists_`, `$exit_i`, `$extend_map_typeId_typeIR`
- `$filter__{externConstructorOrMethodPrototype, fieldValue, id, objectId_quest, object_quest, switchCaseIR, tableCustomPropertyIR, tableKeyIR, tableProperty, tablePropertyIR}`
- `$find_callableDef_non_overload_i`, `$find_name_annotation_opt`
- `$find_non_overloaded_{callableDef, callableTypeDefIR, externMethodTypeDefIR}`, `$find_non_overloadeds_{callableDef, callableTypeDefIR, externMethodTypeDefIR}`
- `$find_typeDef_i`, `$find_var_i`, `$flatten_objectInitializerOptIR`, `$flatten_prefixedNameIR`, `$forall_`
- `$in_set_{callableId, id, nameIR, typeId}`, `$inherit_i`, `$init_`, `$int_of_integerValue`
- `$invalidate_header`, `$invalidate_headerUnion`, `$isValid_header`, `$is_concrete_extern_object_prime_prime`, `$is_some_`
- `$ite_{boolValue, callTargetMatch, controlPlaneNameIR, int, objectId_quest, object_quest, text}`
- `$join_text`, `$modulo`, `$modulo_42`, `$name_annotation_opt`, `$nat_of_integerValue`, `$opt_as_seq__{nameIR, tableMatch}`
- `$parameterListIR_of_{actionTypeDefIR, controlApplyMethodTypeIR, definedFunctionTypeDefIR, externFunctionTypeDefIR, externMethodTypeDefIR, parserApplyMethodTypeIR, tableApplyMethodTypeDefIR}`
- `$prefixedNonTypeName`, `$prefixedTypeName`, `$repeat__strict`, `$repeat__value`
- `$replace_text`, `$replace_text_except`, `$replace_text_except_prime`, `$replace_text_prime`
- `$resolve_constraint`, `$starts_with`, `$strip_prefix_rec`, `$strip_suffix_rec`
- `$switchLabelIR_of_switchCaseIR`, `$tableActionReferenceIR_of_tableActionIR`, `$tableEntryPriorityOptIR_of_tableEntryIR`
- `$type_of_typedExpressionIR`, `$type_of_typedLvalueIR`, `$typedLvalueIR_as_typedExpressionIR`
- `$update_fieldValue`, `$update_headerUnion`, `$width_of_integerTypeIR`, `$write_value_field_from_bits_prime`, `$write_value_from_bits`

**batch-03 (131):**
- `$add_action_tbl`, `$add_callableDef_non_overload_t`, `$add_callableDef_overload_t`, `$add_constructorDef_non_overload_t`, `$add_constructorDef_t`, `$add_constructorDefs_t`, `$add_key_tbl`, `$add_typeDef_t`, `$add_typeDefs_t`
- `$annotationList_of_parameterIR`, `$assignop_as_binop`
- `$bin_{band, bor, bxor, concat, div, eq, ge, gt, le, lt, minus, mod, mul, ne, plus, satminus, satplus}`
- `$bound`, `$cast_string`, `$constructorTypeDef_of_externConstructorPrototypeIR`, `$direction_of_parameterIR`
- `$empty_{callableTypeDefEnv, constructorTypeDefEnv, tableContext, typeDefEnv, typeFrame, typingContext}`
- `$enter_loop_t`, `$enter_t`, `$exit_t`, `$expression_as_lvalue`
- `$find_action`, `$find_action_prime`, `$find_callableDef_non_overloaded_t`, `$find_typeDef_t`, `$find_var_t`, `$find_var_value_t`
- `$flatten_{annotationList, blockElementStatementList, constOpt, constructorParameterListOpt, controlLocalDeclarationList, expressionList, externConstructorOrMethodPrototypeList, forInitStatementList, forUpdateStatementList, nameList, namedExpressionList, objectDeclarationList, p4program, parameterList, parserBlockElementStatementList, parserLocalDeclarationList, realTypeArgumentList, selectCaseList, simpleKeysetExpressionList, switchCaseList, tableActionList, tableEntryList, tableKeyList, tablePropertyList, typeArgumentList, typeFieldList, typeParameterList, typeParameterListOpt}`
- `$get_tableEntryPriority`, `$id_of_parameterIR`, `$instantiable_{extern, package, table}`
- `$is_default_parameterIR`, `$is_externConstructorPrototype`, `$is_externMethodPrototype`, `$is_largest_priority_wins`, `$is_lpm_key`, `$is_lpm_key_prime`, `$is_optional_parameterIR`, `$is_singleton_list_expression`
- `$is_table{ActionsProperty, DefaultActionProperty, KeysProperty, LargestPriorityWinsProperty}`
- `$join_control_t`, `$join_ctk`, `$join_tableEntryState`, `$joins_ctk`, `$largest_priority_wins`, `$lvalue_as_expression`, `$name_of_parserState`, `$name_sliceop`
- `$optional_annotation_of_parameterIR{,_prime,_prime_prime}`, `$partition_parameterListIR`
- `$requires_priority`, `$requires_priority_prime`, `$select_action`, `$set_control_t`, `$set_loop_t`
- `$set_priorities_of_tableEntryListIR{,_prime}`, `$set_priority_of_tableEntryIR`, `$signature_of_builtinMethodTypeIR`
- `$split_dataplane_parameters`, `$split_externConstructorOrMethodPrototypeList`, `$tableEntry_lpm_prefix{,_prime}`, `$typeIR_of_parameterIR`
- `$un_{bnot, lnot, minus, op, plus}`
- `ActionDecl_inst`, `ConstDecl_eval`, `ConstDecl_inst`, `ExternMethod_inst`, `ExternMethods_inst`, `FuncDecl_inst`, `SwitchLabel_table_ok`

### 1.3 Representatives I also checked against source myself

Everything else in §1.2 was judged from the audit's own reasons and dependencies, not re-derived from source.

- **Partition:** `$partition_parameterListIR`
- **List and map lookups:**
  - `$find_non_overloaded*`, `$find_non_overloadeds*`
  - `$find_callableDef_non_overload_i`, `$find_callableDef_non_overloaded_t`
  - `$find_var_t`, `$find_var_value_t`, `$find_typeDef_t`, `$find_action`, `$find_action_prime`
- **Table priorities:**
  - `$set_priorities*`, `$set_priority_of_tableEntryIR`, `$requires_priority*`, `$get_tableEntryPriority`
  - `$is_largest_priority_wins`, `$largest_priority_wins`, `$select_action`
- **Other typing/control helpers:** `$split_dataplane_parameters`, `$callable_externMethod`, `$directionless_trailing*`
- **Instantiation context:** `$empty_instContext`, `$enter_i`, `$exit_i`, `$enter_path_i`, `$inherit_i`, `$add_*_i`
- **Operators:** `$un_{bnot, lnot, plus, minus}`, `$bin_plus`, `$bin_eq`, `$bin_ne`
- **stdlib helpers:**
  - `$ite_*`, `$concat_text`, `$join_text`, `$replace_text*`, `$starts_with`, `$ends_with`, `$strip_*_rec`, `$contains*`
  - `$is_some_`, `$opt_as_seq_*`, `$exists_`, `$forall_`, `$init_`, `$repeat__*`, `$filter__*`
  - `$in_set_*`, `$dom_map_*`, `$codom_map`, `$empty_map_*`, `$extend_map_*`
- **Names and IDs:** `$name`, `$tableCustomName`, `$fresh_typeIds`, `$callableId{,_prime}`, `$constructorId`, `$objectId_ends_with`
- **Typing context:** `$empty_typingContext`, `$bound`, `$enter_t`, `$exit_t`, `$join_control_t`, `$set_control_t`, `$enter_loop_t`, `$set_loop_t`
- **Eval context and relations:** `$add_var_e`, `ConstDecl_eval`, `SwitchLabel_table_ok`
- **LPM state:** `$join_tableEntryState`, `$tableEntry_lpm_prefix{,_prime}`
- **Parsed-AST helpers:**
  - `$is_singleton_list_expression`, `$lvalue_as_expression`
  - `$flatten_{nameList, typeParameterList, typeParameterListOpt, parameterList, constructorParameterListOpt, expressionList, simpleKeysetExpressionList, forUpdateStatementList, forInitStatementList, constOpt, annotationList, p4program}`
- **Small record/list adders and casts:** `$add_key_tbl`, `$add_action_tbl`, `$find_archState_e`, `$update_archState_e`, `$apply_cast`, `$cast_string`, `$modulo`

### 1.4 Not reviewed

- Every `batches/*/evidence.md`, so no `evidence.md#rep-NNN` anchor was checked.
- `summary.md` (313.9 KB) and `groups.json`.
- `crc-records.json`, `source-hashes.json`, `provenance.json`, `targets.json`, `assignment.json`, `provisional-results.jsonl`.
- `runtime/partition-results.json` and `runtime/verification.json`.
- The individual entries of `results.json` (I only counted its 398 scope entries).
- The scripts `validate.py`, `assemble.py`, `inspect_crc.py`, `verify.py`, `run_partition.py`.
- The `.spectec` source of `$match_switchLabelIR_general`, `$is_lpm_key`, the duplicate-name guard at 5.09:105-112, and 2.1.2:112-118.
- `payload-manifest.json`: my snapshot glob did not find it, so I could not compare the snapshot against it.

## 2. Verified facts

- **CRC vs. confluence.**
  - `global_ctrs_verdict` is UNKNOWN on every row.
  - All 301 CRC YES groups say "locally confluent"; none says "confluent" or "Church-Rosser".
  - 66 of the YES groups have no sort-decreasing record.
  - The ChC caveat is kept separate from the CRC caveats.
  - 27 YES rows ended UNKNOWN, so YES was not turned into TRUE automatically.
  - Every TRUE carries its own source argument; none rests on CRC alone.
- **The FALSE counterexample (`$partition_parameterListIR`) is sound.**
  - **Input:** the same declared-type input (`[in bool x None]` with `x` in both name lists) passes `INPUT_TYPECHECK`.
  - **Both rules fire:** the IL log reports "applies through both clause 1 and clause 2", and the SL log reports the second alternative at 4.1-ir-call-helper.spectec:24.
  - **Two distinct normal forms:** `([], [in bool x None], [])` vs `([], [], [in bool x None])`. Both are constructor-only, so irreducible.
  - **Branch selection is disclosed honestly:** the run keeps clauses {0, selected} in memory. Clause 0 is the empty-list case and cannot match this input. `runtime/README.md:19` explicitly declines to call these "unmodified whole-spec runs".
- **The `raw_input_only` classification is supported for the main route:**
  - `ParameterType_wf/default` (5.03:491-501) rejects a parameter that has both a default and `@optional`.
  - The whole-program run with both annotations is rejected at 5.03:501 in IL and SL.
- **The 17 TRUE→UNKNOWN overrides follow the source.**
  - `ConstDecl_eval` → `$add_var_e` → `$add_map` (8.07:44-47; 8.01.1:89-97).
  - `SwitchLabel_table_ok` → `$find_var_t` → `$find_map` (5.10:596-597; 5.02.1:368-385).
  - The five `_inst` relations go through 7.02 map adders, which are themselves UNKNOWN in batch-02.
  - L05's count of 10 helpers + 7 relations matches `overrides.json`.
- **The L07 TRUE confirmations hold.**
  - `$bin_eq`, `$bin_ne`, `$un_lnot` and `$un_plus` use no conversion builtin.
  - `$bin_eq`'s list, tuple and struct cases use complementary guards.
- **Termination measures exist for the 11 TRUE rows where the tool's termination column is `no`.**
  - `$contains'`, `$replace_text'` and `$replace_text_except'` are guarded by `n < n_len` and decrease `n_len − n`.
  - `$init_` and `$repeat_` are guarded by `n ≠ 0` and decrease `n`.
  - `$tableEntry_lpm_prefix'` is guarded by `w > 0` and decreases `w`.

## 3. Findings

**C01 — Medium — Inconsistent domain: 33 TRUE rows are proved only on parsed ASTs**
- **Affected (33):**
  - `$expression_as_lvalue`, `$is_externMethodPrototype`, `$is_singleton_list_expression`, `$lvalue_as_expression`, `$split_externConstructorOrMethodPrototypeList`
  - `$flatten_{annotationList, blockElementStatementList, constOpt, constructorParameterListOpt, controlLocalDeclarationList, expressionList, externConstructorOrMethodPrototypeList, forInitStatementList, forUpdateStatementList, nameList, namedExpressionList, objectDeclarationList, p4program, parameterList, parserBlockElementStatementList, parserLocalDeclarationList, realTypeArgumentList, selectCaseList, simpleKeysetExpressionList, switchCaseList, tableActionList, tableEntryList, tableKeyList, tablePropertyList, typeArgumentList, typeFieldList, typeParameterList, typeParameterListOpt}`
- **Anchor:** `group-results.json`, e.g. lines 7140-8164, 8393, 8533, 8824 and 9330 (`"scope": "source_ground_parsed_AST_values"`). The reason text says "assuming that the declared grammar constructors retain their tags".
- **Objection:**
  - The README claims finite ground values of the declared types. These rows prove less: only parsed ASTs.
  - The domain moves in opposite directions: the FALSE is shown on raw inputs, but these TRUEs only on parsed ones.
  - Several rows use subtype-injection patterns such as `$flatten_nameList(name) = name` (1-syntax:93). Whether they are disjoint from `nameList ',' name` depends on how the interpreter checks subtypes at run time. The audit never argues that point.
  - Scope labels vary across batches: batch-01 free text, batch-02 long text, batch-03 tokens, plus a separate FALSE-specific string.
- **My check:** for 14 of the 33 I checked the mixops in source: `%,%`, `%%`, `%;`, `_EMPTY`, the bracket forms, and the `':'`/`'+:'` literals. All were distinct, so I found no counterexample.
- **Correction:** either prove disjointness for raw values of the declared types, including how subtype injections are matched, or report these 33 as a separately scoped subset in the counts. Use one scope vocabulary throughout.
- **Status:** open (scope and evidence). The verdicts are not refuted.

**C02 — Medium — `$bound` is TRUE despite depending on a builtin**
- **Affected:** `$bound`.
- **Anchor:** 5.02.1-typing-context.spectec:114 (`$union_set`); 0.0-stdlib.spectec:232 (`builtin dec $union_set`); `group-results.json:6796-6808`. The dependency is only "deterministic called join/set helper if used".
- **Objection:** the audit downgrades rows that depend on unverified builtins: `$find_map`/`$add_map`/`$adds_map`, `$sort_`, `$strip_prefix`/`$strip_suffix`, `$bitstr_to_int`. `$bound` relies on the builtin `$union_set` over sets that may contain duplicates. That builtin's output order and duplicate handling, and so the normal form it produces, is exactly the kind of contract treated as unresolved elsewhere. `$objectId_ends_with`, by contrast, explicitly discharges `$rev_`.
- **Correction:** state and check a `$union_set` contract on raw syntactic sets, or downgrade to UNKNOWN. Also sweep every TRUE row for builtin calls.
- **Status:** open. The verdict is unsupported by the audit's own standard.

**C03 — Low — Stale or unrelated dependency text on rows whose verdicts hold**
- **Affected and anchors:**
  - `$find_action`, `$find_action_prime`, `$find_callableDef_non_overloaded_t` (`group-results.json:7172-7246`): they list "functional $find_map/$find_maps…" and "unique-key maps", and the reason says the result is unique "if the map/list search dependencies are single-valued". Source shows list recursion or `$find_non_overloaded` only (5.02.1:464-477; 5.02.2 `$find_action'`), with no `$find_map`.
  - `$join_tableEntryState`, `$tableEntry_lpm_prefix`, `$tableEntry_lpm_prefix_prime`, `$set_priority_of_tableEntryIR`: they list "deterministic nat conversion" and "single-valued recursive priority setter". Neither appears in their source (5.02.2:289-312).
  - `$bin_eq`, `$bin_ne`: the "conversion builtins" dependency is irrelevant to their source.
  - `$init_`, `$repeat__strict`, `$repeat__value`: the batch-02 normalization text cites "strict finite list tail", but the real measure is the `nat` argument.
- **Correction:** replace with dependencies actually discharged, citing the TRUE rows for `$find_non_overloaded*`.
- **Status:** open (editorial). The verdicts stand.

**C04 — Low — `$empty_typingContext` was flagged by the cross-review but never dispositioned**
- **Affected:** `$empty_typingContext`.
- **Anchor:** `local-review/cross-review-01.md` lists it among the map-using `_t` helpers. It appears neither in `dispositions.md` nor in `overrides.json`. Source: 5.02.1:80-103.
- **Objection:** the source has one clause that binds records built from the `$empty_*` constructors, all of which are TRUE, so TRUE is supported. But the flag was silently dropped, and the dependency text "single-valued empty-map builtin" is wrong: `$empty_map` is a source rule.
- **Correction:** add an explicit disposition and fix the dependency text.
- **Status:** open (process).

**C05 — Low — Stale text on the FALSE row**
- **Affected:** `$partition_parameterListIR`.
- **Anchor:** `group-results.json:8997-9015`.
- **Objection:** the FALSE row keeps the pre-runtime wording: "The original evaluator must confirm…" and the dependency "raw witness needs executor validation". Its evidence still points to `batch-03/evidence.md#rep-104`, and `counterexample-partition.md` cites `sweeps/remeasure-69145b19/...` paths.
- **Correction:** rewrite the reason to cite the runtime logs and the `INPUT_TYPECHECK` result.
- **Status:** open (editorial).

**C06 — Low — "Raw input only" is shown for the main route, not proved for every route**
- **Affected:** `$partition_parameterListIR` (classification).
- **Anchor:** `local-review/runtime-review.md`; 4.2-ir-call-overload.spectec:40-109.
- **Objection:** the overlap also appears when two different parameters share a name, one with a default and one `@optional`, even though no single parameter has both. Excluding that relies on the `$add_var_t` duplicate-name guard (5.09:105-112, which I did not open). That guard has to be shown to cover every parameter-list producer: actions, extern methods, constructors, control/parser apply, and abstract methods.
- **Correction:** enumerate the producers and cite the guard for each; or keep the label but state "no accepted-P4 defect found", not "excluded".
- **Status:** open.

**C07 — Low — `$replace_text` family: partial, but not non-confluent**
- **Affected:** `$replace_text`, `$replace_text_prime`, `$replace_text_except`, `$replace_text_except_prime`.
- **Anchor:** 0.0-stdlib.spectec:72-89.
- **Objection:** `n_len` is fixed at `|t|`, but `t[[n]=t_new]` can shorten `t`. Both arguments of `$ite` are evaluated eagerly.
  - Example (assuming out-of-range text indexing is undefined): `$replace_text("ab","a","")`. At `n=0` the text becomes `"b"`. At `n=1` the guard `1<2` still holds, so `t[1]` is evaluated and the call has no derivation.
  - This is partiality, not two different results, so TRUE ("unique where defined") is not refuted.
- **Correction:** state the partiality and the eager-evaluation assumption in the reasons.
- **Status:** open (documentation).

**C08 — Info — Evidence links that cannot be checked in this snapshot**
- **Missing files:**
  - `logs/progress.jsonl`, `logs/crc-inspection.log`, `logs/partition-runner.jsonl`, `logs/p4-extern-runner.jsonl` (README.md:45; runtime/README.md:22).
  - `runtime/preflight-arity/README.txt` (runtime/README.md:22).
  - `claude-adversarial-review/{prompt.txt, status.json, findings.json}` (README.md:47). These are outputs of this review, so their absence is expected.
- **Correction to my earlier draft:** `inputs/sources.json` exists, at `paper/data/evaluation-2026-12-15/inputs/sources.json`.
- **Other limits:**
  - All batch-02/03 `source_refs` use `sweeps/remeasure-69145b19/spec-69145b19/` paths. Their identity with `spectec/specs` rests on `source-hashes.json`, which I did not read.
  - `verification.json` covers integrity only, and `verify.py` rewrites it when run.
- **Status:** open (provenance).

**C09 — Info — SL observer logs do not record the original clause index**
- **Affected:** the runtime SL logs `Audit_overlap-SL-{1,2}-false.log`.
- **Objection:** the outer call reports `CLAUSE_EXIT 0`. Only the result values tie each run to the default or optional branch. That is sufficient, but it is weaker than the IL logs.
- **Status:** accepted with caveat.

## 4. Residual uncertainties

- No `evidence.md` anchor was checked, so the batch-level evidence prose is unaudited.
- How the interpreter matches subtype-injection patterns on raw values (C01) is unverified.
- The builtin contracts for `$union_set`, `$rev_`, `$sort_`, the map builtins and text indexing are taken as stated; I did not read the builtin code in this pass.
- I did not open the source of `$match_switchLabelIR_general` (restored to TRUE by L07) or of `$is_lpm_key`.
- I did not verify that the snapshot matches `payload-manifest.json`, because I could not find that file.
- `$lift_value`, which maps every value to `eps`, is single-valued but loses information. That is not a confluence issue.

## 5. Is the table defensible in its source ground-call scope?

**Conditionally yes.** Coverage, counts and group expansion check out, and the single FALSE is correctly evidenced and conservatively classified. I found no TRUE that has two distinct derivable normal forms.

Four things should change before the table is cited as claimed:
- **C01:** separately scope or re-prove the 33 parsed-AST rows.
- **C02:** justify `$bound`'s builtin dependency or downgrade it.
- **C03–C05:** fix the stale dependency text.
- **C06:** soften "raw input only" unless the duplicate-name guard is shown for every parameter-list producer.

Even after these fixes the table supports only per-call joinability of the closed source calls in its stated scope. It does not establish global CTRS confluence, Church-Rosser properties of the translated system, operational termination, or that the translation preserves meaning.

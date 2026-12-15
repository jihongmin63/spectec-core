# C01 independent verification: parsed AST versus declared raw ground values

**Disposition:** C01 identifies a real gap in the wording of the earlier evidence, but I find no justified TRUE-to-UNKNOWN override among its exact 33 representatives. The source proof extends to every finite ground value that passes the original interpreter's declared input-type check for these functions. Parser provenance is unnecessary. This is a source-level result for feasible ground-value branches, not a proof of arbitrary global CTRS confluence or the CRC tool's separate side conditions.

## Raw-value and subtype lemma

The original IL input path checks function arguments against their declared types before invocation (`spectec/lib/interp/eval_il/interp.ml:427-436`; SL likewise `spectec/lib/interp/eval_sl/interp.ml:380`). The checker follows plain aliases, accepts a variant only as `CaseV` with a case whose **mixop is equal**, and recursively checks every constructor argument (`spectec/lib/interp/value_typecheck/value_typecheck.ml:21-53`). Thus a fabricated, well-typed raw value need not have been parsed, but it still has a valid structural constructor and valid children. Source category aliases do not erase the tag.

The elaborator expands a subtype case such as `| name` into the enclosing variant's cases (`spectec/lib/pass/elaborate/elaborate.ml:336-349`) and rejects any duplicate mixop *after* expansion (`:404-441`). Literal atoms and argument positions determine a mixop (`spectec/lib/lang/il/mixfix.ml:10-41`; notation elaboration `spectec/lib/pass/elaborate/elaborate.ml:264-297`). Hence a subtype base and its enclosing list's recursive comma case cannot denote the same checked `CaseV`. In particular, `nameList = name | nameList ',' name` has imported `name` cases and a separate `%,%` case (`spectec/specs/p4/1-p4-surface/1-syntax.spectec:82-95`). The same argument applies to the other subtype base cases below, including aliases through `nonEmpty...` categories.

For source pattern execution, partial binding emits an exact `CaseP` guard for non-singleton variant cases and emits a subtype `SubE` guard when a smaller category is injected into a larger one (`spectec/lib/pass/algo/partialbind.ml:105-160,241-262`). Runtime `CaseP` compares mixops exactly; runtime subtype matching checks a `CaseV` against the target variant's mixops and argument types, following plain aliases (`spectec/lib/interp/runtime/expression.ml:154-165,260-288`). There is a permissive default arm for other `VarT` shapes at `expression.ml:288`; it is **not used** for these subtype tests because their targets are variant categories or plain aliases to variants, and the checked parent inputs are `CaseV`. The matcher skips an explicit `CaseP` for a singleton variant (`partialbind.ml:12-25,253-257`), but the subtype guard still distinguishes its one tag from the other cases of the enclosing category. The binder's `CaseE` assignment itself does not compare tags (`expression.ml:69-83`), so the generated guards are essential to this conclusion.

For a typed parent variant, the expanded cases are pairwise tag-distinct. All source clauses below either match different outer tags, or (for the two slice cases) different nested literal tags, or use `otherwise` only after a failed ordinary clause. A successful clause is therefore unique at each recursive node. Every recursive call strips an outer list constructor or one expression/lvalue constructor. Its argument is a proper finite subvalue, so induction on constructor count proves termination of the listed recursive helpers and joinability of every feasible evaluation order. List concatenation is the deterministic finite `values_l @ values_r` operation (`spectec/lib/interp/runtime/expression.ml:489-497`). This proves a common normal result for competing source evaluation orders, not merely uniqueness among already-successful executions. It does not claim every `expression` admits an lvalue conversion: an unmatched input is partial/stuck, not a second result.

Here `S` means `spectec/specs/p4/1-p4-surface/1-syntax.spectec`, `T` means `spectec/specs/p4/5-typing/5.14.1-typing-control-table.spectec`, and `D` means `spectec/specs/p4/5-typing/5.11-typing-declaration.spectec`. Each `S:line` below is a source-file-and-line citation using that full path. The named constructor cases are checked in the source grammar and original clauses, not inferred from parser output.

## Exact 33 representatives

| Representative | Raw typed-value branch partition and finite measure | Source |
|---|---|
| `$flatten_nameList` | Imported `name` tags versus comma-recursive `%,%`; recursion removes the comma node. | S:82-95 |
| `$flatten_typeParameterList` | Imported `typeParameter`/`name` tags versus `%,%`; comma-node count falls. | S:183-193 |
| `$flatten_typeParameterListOpt` | `_EMPTY` versus angle-bracket case; the latter calls the smaller list helper above. | S:195-203 |
| `$flatten_parameterList` | `_EMPTY`, imported singleton `parameter` through `nonEmptyParameterList`, versus `%,%`; comma-node count falls. | S:211-227 |
| `$flatten_constructorParameterListOpt` | `_EMPTY` versus parenthesized parameter-list case; nested helper terminates by its list measure. | S:233-246 |
| `$flatten_namedExpressionList` | Imported singleton `namedExpression` versus `%,%`; comma-node count falls. | S:252-262 |
| `$flatten_expressionList` | `_EMPTY`, imported singleton `expression`, versus `%,%`; comma-node count falls. | S:408-432 |
| `$flatten_simpleKeysetExpressionList` | Imported singleton `simpleKeysetExpression` versus `%,%`; comma-node count falls. | S:580-599 |
| `$flatten_realTypeArgumentList` | Imported singleton `realTypeArgument` versus `%,%`; comma-node count falls. | S:616-629 |
| `$flatten_typeArgumentList` | `_EMPTY`, imported singleton `typeArgument`, versus `%,%`; comma-node count falls. | S:631-645 |
| `$flatten_forUpdateStatementList` | `_EMPTY`, imported singleton `forUpdateStatement`, versus `%,%`; comma-node count falls. | S:808-829 |
| `$flatten_forInitStatementList` | `_EMPTY`, imported singleton `forInitStatement`, versus `%,%`; comma-node count falls. | S:831-849 |
| `$flatten_switchCaseList` | `_EMPTY` versus list-plus-`switchCase` append; outer list-node count falls. | S:871-883 |
| `$flatten_blockElementStatementList` | `_EMPTY` versus list-plus-`blockElementStatement`; outer list-node count falls. | S:933-949 |
| `$flatten_objectDeclarationList` | `_EMPTY` versus list-plus-`objectDeclaration`; outer list-node count falls. | S:981-996 |
| `$flatten_typeFieldList` | `_EMPTY` versus list-plus-`typeField`; outer list-node count falls. | S:1026-1036 |
| `$flatten_externConstructorOrMethodPrototypeList` | `_EMPTY` versus list-plus-prototype; outer list-node count falls. | S:1104-1119 |
| `$flatten_selectCaseList` | `_EMPTY` versus list-plus-`selectCase`; outer list-node count falls. | S:1137-1147 |
| `$flatten_parserBlockElementStatementList` | `_EMPTY` versus list-plus-parser statement; outer list-node count falls. | S:1188-1202 |
| `$flatten_parserLocalDeclarationList` | `_EMPTY` versus list-plus-parser declaration; outer list-node count falls. | S:1240-1257 |
| `$flatten_constOpt` | `_EMPTY` versus imported `CONST` tag; no recursion. | S:1272-1281 |
| `$flatten_tableKeyList` | `_EMPTY` versus list-plus-`tableKey`; outer list-node count falls. | S:1287-1297 |
| `$flatten_tableActionList` | `_EMPTY` versus list-plus-`tableAction`; outer list-node count falls. | S:1307-1317 |
| `$flatten_tableEntryList` | `_EMPTY` versus list-plus-`tableEntry`; outer list-node count falls. | S:1327-1339 |
| `$flatten_tablePropertyList` | `_EMPTY` versus list-plus-`tableProperty`; outer list-node count falls. | S:1345-1359 |
| `$flatten_controlLocalDeclarationList` | `_EMPTY` versus list-plus-control declaration; outer list-node count falls. | S:1377-1395 |
| `$flatten_annotationList` | `_EMPTY`, imported singleton `annotation` via `annotationListNonEmpty`, versus recursive juxtaposition `%%`; outer list-node count falls. | S:1468-1491 |
| `$flatten_p4program` | `_EMPTY`, append-declaration `%%`, versus append-semicolon `% ;`; the two append tags differ by the terminal semicolon and both remove an outer node. | S:1497-1508 |
| `$lvalue_as_expression` | Reference, member, index, colon slice, plus-colon slice, and parentheses are distinct checked patterns. In the slice cases `:` and `+:` are different nested `sliceop` tags. Each recursive premise consumes a proper lvalue subvalue. | S:281-283,342-362,676-699 |
| `$expression_as_lvalue` | The same six distinct patterns; recursion consumes a proper expression subvalue. Other expression constructors have no applicable clause, which does not produce a rival result. | S:408-420,676-682,701-716 |
| `$is_externMethodPrototype` | Its sole clause negates `$is_externConstructorPrototype`. The latter has a constructor subtype clause and a fallback only if it fails; the two checked prototype variants are distinct. No recursion. | S:1072-1102 |
| `$is_singleton_list_expression` | The true clause tests one exact brace-list shape with `_EMPTY` tail. The false `otherwise` clause fires only when that test fails; both are terminal Boolean outputs. | T:343-350 |
| `$split_externConstructorOrMethodPrototypeList` | One clause only. Its flatten helper above decreases list nodes. Each of the two filters consumes one element per step with complementary Boolean premises, and the predicates classify disjoint constructor/method tags. | D:552-571; S:1072-1119; `spectec/specs/p4/0-aux/0.0-stdlib.spectec:197-205` |

The 28 flatten rows and five other rows above exhaust C01's exact 33. This proof supports a normalized input scope such as `finite_ground_declared_typed_values` for them; retaining the earlier `source_ground_parsed_AST_values` as a historical worker label is reasonable, but it underspecifies the proved domain. No changed verdict follows from C01. All 33 still have the usual scope limit: they do not establish confluence for arbitrary untranslated terms, a different value representation, or unverified global CRC premises.

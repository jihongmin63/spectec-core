# Independent review of maps partition (39 representatives)

Reviewer: other partition. I checked every assigned result against its cited original source clause, validated that all cited files exist, and compared the seven cited sweep source files byte-for-byte with `spectec/specs/p4`. I also traced the raw map conversion and all fallback/list cases. Verdict: 39 accepted, 0 changes requested.

The common premise is sound for original source calls: a fixed finite raw map has one ordered pair list; `Arg.map` then `VMap.of_list` deterministically uses the last duplicate binding. `$dom_map` instead reads that fixed raw list, also deterministically. The generated CTRS first-match helper is different, so the review accepts only the stated original-source claim. In the six paired-list recursors, mismatched lengths stop without a competing rule. In layered lookups and updates, present/absent map tests or `otherwise` separate the branches. For `$update_object_unqualified_e`, multiple suffix hits can make its sole clause fail, but cannot select two outputs.

| Representative | Disposition | Independent branch/helper check |
|---|---|---|
| <a id="rep-001"></a>`$add_callableDef_non_overload_i` | accepted | GLOBAL/BLOCK partition; raw callable-name guard and insertion are fixed. |
| <a id="rep-002"></a>`$add_callableDef_non_overload_t` | accepted | GLOBAL/BLOCK partition; raw name-domain guard gives one update or stuck. |
| <a id="rep-003"></a>`$add_callableDef_overload_i` | accepted | GLOBAL/BLOCK partition; full callable-key guard is complementary to insertion. |
| <a id="rep-004"></a>`$add_callableDef_overload_t` | accepted | GLOBAL/BLOCK partition; selected context field and map insertion are fixed. |
| <a id="rep-005"></a>`$add_constructorDef_i` | accepted | Single GLOBAL constructor insertion has one canonical output. |
| <a id="rep-006"></a>`$add_constructorDef_non_overload_t` | accepted | Single name guard and constructor insertion; duplicate names only block. |
| <a id="rep-007"></a>`$add_constructorDef_t` | accepted | Single full-key guard and insertion; no competing clause. |
| <a id="rep-008"></a>`$add_constructorDefs_i` | accepted | Nil/cons induction; mismatched paired lengths uniformly block. |
| <a id="rep-009"></a>`$add_constructorDefs_t` | accepted | Nil/cons induction over aligned lists; failed head or tail has no alternative. |
| <a id="rep-010"></a>`$add_object_e` | accepted | Single ARCH.STORE insertion, including raw duplicate-object keys. |
| <a id="rep-011"></a>`$add_parserState_i` | accepted | Single BLOCK.STATE raw-domain guard and insertion. |
| <a id="rep-012"></a>`$add_store` | accepted | Single add_map wrapper; output serialization is deterministic. |
| <a id="rep-013"></a>`$add_typeDef_i` | accepted | Single GLOBAL.TYPE insertion and field replacement. |
| <a id="rep-014"></a>`$add_typeDef_t` | accepted | Cursor partition and raw-domain absence guard; LOCAL also selects one field. |
| <a id="rep-015"></a>`$add_typeDefs_t` | accepted | Nil/cons induction; unequal lengths yield one stuck residual. |
| <a id="rep-016"></a>`$add_type_i` | accepted | BLOCK/LOCAL partition; GLOBAL is uniformly stuck. |
| <a id="rep-017"></a>`$add_types_i` | accepted | Nil/cons induction; shorter tails and mismatched-length failure covered. |
| <a id="rep-018"></a>`$add_var_e` | accepted | Dotted/bare GLOBAL and BLOCK/LOCAL constructors separate every write. |
| <a id="rep-019"></a>`$add_var_i` | accepted | Cursor partition, unique LOCAL head split, and raw-domain guard. |
| <a id="rep-020"></a>`$add_vars_e` | accepted | Nil/cons induction composing one head update and strict tail. |
| <a id="rep-021"></a>`$add_vars_i` | accepted | Nil/cons induction; guarded head failure cannot fork. |
| <a id="rep-022"></a>`$extend_map_typeId_typeIR` | accepted | One raw-pair decomposition feeds aligned key/value lists to adds_map. |
| <a id="rep-023"></a>`$find_objectState_e` | accepted | Unique object lookup; ordinary EXTERN match and otherwise are exclusive. |
| <a id="rep-024"></a>`$find_object_e` | accepted | Single last-wins lookup on fixed raw ARCH.STORE. |
| <a id="rep-025"></a>`$find_object_qualified_e` | accepted | Single wrapper of the reviewed object lookup. |
| <a id="rep-026"></a>`$find_parserState_e` | accepted | Single last-wins lookup on BLOCK.STATE. |
| <a id="rep-027"></a>`$find_store` | accepted | Single present-option match; absent option uniformly blocks. |
| <a id="rep-028"></a>`$find_typeDef_e` | accepted | Bare/dotted partition and one global map lookup. |
| <a id="rep-029"></a>`$find_typeDef_i` | accepted | Bare/dotted partition and one global map lookup. |
| <a id="rep-030"></a>`$find_typeDef_t` | accepted | LOCAL/BLOCK/GLOBAL fallback depth decreases; hit/absence tests are exclusive. |
| <a id="rep-031"></a>`$find_type_e` | accepted | LOCAL hit versus eps fallback exclusive; GLOBAL has no rule. |
| <a id="rep-032"></a>`$find_var_e` | accepted | Qualified/bare and cursor partition; layer hit/eps fallback exclusive. |
| <a id="rep-033"></a>`$find_var_i` | accepted | Qualified/bare and cursor partition; layer fallback decreases depth. |
| <a id="rep-034"></a>`$find_var_t` | accepted | Qualified/bare and cursor partition; same option controls exclusive fallback. |
| <a id="rep-035"></a>`$find_var_value_t` | accepted | One finder result and one value-field projection or stuck. |
| <a id="rep-036"></a>`$merge_frames` | accepted | Second frame gives aligned pairs; ordered adds_map fold fixes result. |
| <a id="rep-037"></a>`$update_objectState_e` | accepted | Unique object lookup and insertion; otherwise excludes ordinary success. |
| <a id="rep-038"></a>`$update_object_unqualified_e` | accepted | Single clause; fixed suffix-test/filter list can yield zero/one/many but no branch choice. |
| <a id="rep-039"></a>`$update_var_e` | accepted | Complementary membership guards and strictly shrinking LOCAL frame recursion. |

This review does not make any global-CTRS confluence or source/translation-preservation claim. The four IL/SL duplicate-map runs corroborate the last-wins implementation but are not substituted for the finite-list proof.

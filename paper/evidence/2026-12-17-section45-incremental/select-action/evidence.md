# Incremental source-call audit: `$select_action`

Verdict: **TRUE**, replacing the prior **UNKNOWN**, for the current measured builtin contract. This is a confluence judgment for calls on finite ground values at the declared input types, including their premise and RHS helpers. It is not totality, an accepted-P4 reachability restriction, a P4 language guarantee about ties, or a global translated-CTRS theorem. No FALSE witness is claimed.

## Snapshot and change from the old judgment

The evaluation pointer is `paper/data/evaluation-2026-12-15-builtin-rules/inputs/sources.json`; its translator manifest points to `sweeps/builtin-rules-20261215/postpatch/manifest.json` (frozen 2026-12-15T06:45:27.880599+00:00). The measured `$select_action` feed is index 393, `postpatch/slices/0393.ctrs`, SHA-256 `5dd5e5da7d7374b69da8f0c5bb40007769506ba72c9fdedfa419d6f46e15db45`, with 103 rules. This audit does not change that feed or infer a global result from its checker status.

`2026-12-15-confluence-unknown-reanalysis/{combined-results.json,group-results.json}` and `batches/other/evidence.md:30-42` correctly left the old source call UNKNOWN: `$sort_` lacked a registered implementation and an equal-key contract. The source table-evaluation file itself is byte-identical to the old mapped `sweeps/remeasure-69145b19/spec-69145b19` file. The newly measured implementation supplies the missing contract; the old judgment is not relabeled as a proof about that old implementation.

The adopted contract is stable ascending natural-key sorting, preserving the original pair payloads. Its provenance and limitations are recorded in `2026-12-15-builtin-rule-contract-review/report.md:14`, `sort/findings.md`, and `implementation/review-text-sort.md`. The later upstream evidence was already pinned and adopted in that review; no new external source or semantic assumption is introduced here.

[Source manifest](source-manifest.json) records complete SHA-256 hashes, line ranges, measured/live source identity for all implementation files cited below, hashes of the prior evidence, the measured slice, and the freshly built runtime archives. Key hashes:

| File relative to `sweeps/builtin-rules-20261215/postpatch/` | SHA-256 |
| --- | --- |
| `spec/8-dynamic/8.09.1-eval-control-table.spectec` | `b0a774e4bc02a557deba3762bb243ad1589f9162352be68ffea841d01389bff7` |
| `spec/0-aux/0.0-stdlib.spectec` | `ec0f5bc5da2be9ba638a97695928bfaaded71cf51cd9c6d630f8e2a34f473e48` |
| `source/spectec/targets/p4/builtins/lists.ml` | `fd011306850e0caade06b4eaeeead84dec7b1a4e90acb433b2bb41673c08bd60` |
| `source/spectec/lib/rewrite/translate/builtin_text_sort.ml` | `3d073fb4ef7a0679ed70f58b821d8eb23f827dd5baa19c88cc0933ca5d3758ee` |

All source references in the proof below use that measured `postpatch/` prefix.

## Source clauses, helper closure, and joinability

1. **Root partition.** `spec/8-dynamic/8.09.1-eval-control-table.spectec:226-255` has four clauses. The first applies only to the empty list; it projects the default action from the fixed record. The second applies only to a singleton; it returns that match's action independently of the optional priority. The remaining clauses both require length greater than one. Length zero, one, and greater than one are disjoint, so those root families cannot compete. The declared table object is a record (`spec/6-dynamic-runtime/6.4.1-object.spectec:64-72`), not an association map; record projection has a single field value. Action references are fixed typed data (`spec/4-p4-ir/4.0-ir-syntax.spectec:763-764`), whose arguments are copied rather than evaluated by this function.

2. **All declared custom-property lists.** The helper `$is_largest_priority_wins` (`8.09.1:205-211`) recognizes exactly `CUSTOM_CONST "largest_priority_wins"`, with its catch-all explicitly guarded by `otherwise`. The two clauses therefore cannot return competing Booleans. In particular a nonconstant CUSTOM of that name falls into the otherwise case. Mapping this helper over the finite CUSTOMS list gives one fixed Boolean list of the same length. `$filter_` (`spec/0-aux/0.0-stdlib.spectec:197-205`) has disjoint empty/cons and true/false cases, recurses on strict tails, and preserves order. Induction on list length therefore establishes termination and a unique filtered list, without a property-uniqueness or accepted-P4 assumption.

3. **Largest-wins helper partition, including partial inputs.** `$largest_priority_wins` (`8.09.1:213-224`) returns `true` for an empty filtered list, or the stored Boolean for exactly one filtered property with initializer `= _VALUE (_B b)`. These list shapes are disjoint. Two or more retained entries, even identical duplicates, satisfy neither clause. A sole retained property containing another declared value constructor also satisfies neither clause. Such cases are stuck at this helper; they cannot yield both true and false. Unrelated duplicate properties filter away. Raw maps, including duplicate keys, need no well-formedness restriction: no map lookup is called in this dependency closure, and arbitrary typed data inside action payloads is merely carried unchanged.

4. **Priority extraction and sorting.** Both multiple-match clauses require every optional priority to be present (`8.09.1:238,249`). If any is absent, both clauses fail the same pattern premise; no alternative result is enabled. Otherwise the clauses construct the identical finite list of `(nat, tableActionReferenceIR)` pairs in the identical input order and invoke the same `$sort_`.

   The registered companion `source/spectec/targets/p4/builtins/lists.ml:59-85` decodes pairs and natural keys and uses `List.stable_sort` with `Bigint.compare`, preserving each original pair. Registration is present in the list module and included by `builtins_p4.ml:5-18`. The argument decoder (`source/spectec/lib/interp/builtins/arg.ml:34-38,50-67`) can reject nonpairs or nonnatural keys, but these are excluded by the *declared* sort-input type; no finite typed pair list is rejected. Natural keys are arbitrary precision, with no machine-integer conversion or width cap in this code.

   The measured rewrite rule implementation independently closes potential sort branch overlaps: `source/spectec/lib/rewrite/translate/builtin_text_sort.ml:13-31` has one entry rule; `go(nil)` and `go(cons(pair,...))` are disjoint; insertion into nil and cons is disjoint; the two cons-insertion branches require the same `k <= k2` to be true and false respectively. Natural comparison has one truth value (structural binary comparison uses disjoint constructor cases in `source/spectec/lib/rewrite/translate/prelude.ml:374-415`; Native uses the corresponding scalar comparison). By induction on the finite input tail, `go` sorts that tail uniquely; by induction on the sorted tail consumed by insertion, insertion terminates uniquely. Its `<=` branch puts the earlier input head before equal keys in its sorted tail. Thus every sorting reduction reaches the same stable ascending list. These inductions also cover reductions of nested tail-sorting calls before or during insertion: exposed constructed heads and ground keys cannot subsequently change; independent tail reductions commute. This is a local typed-ground helper argument, not confluence inferred merely from OCaml execution.

5. **The two multiple-match root clauses cannot overlap successfully.** They use the same uniquely determined `$largest_priority_wins(TBL)` in positive and negative guards (`8.09.1:243,254`). When it returns true, only the positive clause succeeds. When false, only the negative clause succeeds. When partial, neither guard provides a successful clause. The positive clause reverses the uniquely sorted action list and selects its head; the negative clause selects the original sorted head. Reversal is fixed by `List.rev` (`lists.ml:7-9`) and by strict-tail accumulator rules (`source/spectec/lib/rewrite/translate/builtin.ml:179-187`). A multiple-match sorted list remains nonempty, so head extraction has one result. Every successful source reduction therefore has the same result and all its helpers normalize uniquely; partial premises admit no competing root reduct.

The resulting tie policy is concrete: largest-wins chooses the **last input** action among entries at the maximum priority, because reversal also reverses stable equal-key runs. Smallest-wins chooses the **first input** action among entries at the minimum priority. Distinct tied action payloads are retained; tie uniqueness is not assumed. All helper recursions above decrease finite list tails or natural representations, so helper divergence does not hide an unjoinable source-call path.

## Targeted runtime observations

`runtime/checks.spectec` adds typed observation wrappers without changing a measured source clause. The harness derives its input types from the full measured elaborated specification and checks actual inputs using `Interp.Value_typecheck`. It retains **all** source clauses and enables `check_determinism=true` in both IL and SL modes. Its instrumentation records actual selected clause and returned action where execution succeeds. On helper errors the interpreter can stop before trying another root clause; the proof above, rather than a claim that every failing branch was observed, establishes that those inputs have no competing successful source result.

The harness is a freshly linked companion against the measured full `postpatch/spec`, not the frozen CLI executable. Relevant libraries were rebuilt with the focused command in [linked-library-build.json](runtime/linked-library-build.json), status 0, before recompiling and rerunning the harness. All cited live implementation files are byte-identical to their measured snapshot copies. The build command/log, harness compile command/log, exact invocation per case, statuses, and complete outputs are retained under `runtime/`. Reproduce with `python3 paper/evidence/2026-12-17-section45-incremental/select-action/runtime/run-checks.py` from the repository root.

[Runtime results](runtime/results.json): **30/30 observations matched expectations** (15 cases in each of IL and SL). Every case logged one successful actual-input typecheck. Process status is 0 even for recorded evaluation errors, so the driver checks the recorded semantic result as well as process status.

| Cases | Expected observation in both modes |
| --- | --- |
| Empty matches; singleton without priority | Default action; singleton action |
| Equal priorities under absent or explicit true property | Last tied input action |
| Equal priorities under explicit false property | First tied input action |
| Unsorted maximum and minimum ties | Last maximum; first minimum |
| Natural key `9223372036854775809` | Larger natural selected without narrowing |
| Duplicate unrelated properties | Filtered away, default true tie policy |
| Duplicate true properties; conflicting true/false properties | Evaluation error, no selected action |
| Sole non-Boolean largest-wins property | Evaluation error, no selected action |
| Multiple matches with one absent priority | Evaluation error, no selected action |
| Empty or singleton with malformed/duplicate largest-wins properties | Returns directly without consulting those properties |

The existing independent text/sort contract review is reused: `implementation/text-sort/independent-validation.log` records 42 initial checks, 42 paired parser cases, and 5 companion checks, including stable-sort behavior. The new observations exercise the actual `$select_action` source call. Neither those finite observations nor the old contract tests are presented as an exhaustive confluence proof; the source partition and helper induction supply the proof.

## Assumptions and remaining scope

The only semantic contracts used are the current adopted stable ascending sort, deterministic natural comparison/Boolean operations, declared record/list/option constructors and pattern matching including `otherwise`, and fixed list reversal. Inputs are finite ground *declared typed* source values, not necessarily values reachable from a well-typed P4 program. Partial paths and raw duplicate data are retained. There is no need for a unique-priority or property-uniqueness premise. Remaining obligations for this source-call judgment: none. Arbitrary global CTRS confluence remains outside this audit and is not promoted to TRUE.

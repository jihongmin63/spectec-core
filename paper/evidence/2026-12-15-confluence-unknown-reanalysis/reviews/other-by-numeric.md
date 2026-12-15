# Independent numeric review of the other partition

I checked the 14 results against the original P4 clauses and the original interpreter helper implementations. The review concerns source-call confluence on finite ground declared-typed inputs. A TRUE proof must account for failing premises and partial helpers; a runtime error is not a second value. These findings do not decide global generated CTRS confluence.

## ebpf-setup-headers-argument

**Accepted.** `9.B-ebpf.spectec:70-76` has one clause. Its two lookups pass through `find_object_e` and `find_map`; the original `Arg.map` converts a fixed ordered raw pair list to one `VMap` (`lib/interp/builtins/arg.ml:93-106`), and `targets/p4/builtins/maps.ml:45-75` produces one lookup outcome. Missing or malformed projections only block the sole clause.

## fresh-typeids

**Accepted UNKNOWN.** `2.0-domain.spectec:49-57` has zero and positive nat cases, but `fresh_typeId` uses a hidden provider (`targets/p4/builtins/fresh.ml:9-30`). Fixed-state runs show one sequence under interpreter order; the signature itself does not specify the state/path comparison. The other batch correctly avoids treating different starting counters as a same-input FALSE witness.

## get-tableentrypriority

**Accepted; initial finding resolved.** I initially questioned the claim that negative conversion to `eps` blocks the present PRIORITY clause, since the getter returns `nat?`. The original global declaration is `var n : nat` (`0.0-stdlib.spectec:9`), and the present clause binds that `n` from `$nat_of_integerValue` (`8.09.1-eval-control-table.spectec:82-87`). Thus `eps` cannot bind `n`; there is no competing result. An isolated, typed wrapper with `D $(-1)` as the priority input typechecked in both original IL and SL modes and returned an evaluation error for the getter (`batches/numeric/review-probe-attempts/priority-typed-{IL,SL}.log`). The earlier nested-literal wrapper failed during elaboration (`batches/numeric/review-probe-attempts/get_negative-{IL,SL}.log`), so it was not evidence about getter behavior. The TRUE verdict and revised proof are accepted.

## resolve-constraint

**Accepted.** The empty, KNOWN-head, and UNKNOWN-head clauses at `5.15.2-typing-call-inference.spectec:297-309` are disjoint. For a fixed raw strictness map, `find_map` has one result; the cons cases recurse on the strict tail. A failed LAX test blocks only the UNKNOWN clause.

## select-action

**Accepted UNKNOWN.** The zero/singleton/multiple-match root partition is real (`8.09.1-eval-control-table.spectec:226-255`). Multiple matches depend on `$sort_<tableActionReferenceIR>`, declared at `0.0-stdlib.spectec:210`; the other batch's original IL/SL generic sort probe reports no P4 builtin implementation. Equal-priority tie order and any intended source result remain unspecified. No FALSE witness is claimed.

## set-priorities-of-tableentrylistir

**Accepted.** MODE NONE/LPM/PRI and PRI empty/cons heads separate the clauses (`5.02.2-typing-table-context.spectec:176-245`). Within PRI cons, all-absent priorities and an explicit head are disjoint. `nat_of_integerValue` is single-valued even on negative/signed/zero-width inputs; failed nat bindings, eager arithmetic, and malformed state projections cannot select another root clause. Recursive primed helper is on a strict tail.

## set-priorities-of-tableentrylistir-prime

**Accepted.** Empty and cons separate, and the two cons clauses split absent and explicit priority (`5.02.2-typing-table-context.spectec:246-282`). Computation and `set_priority_of_tableEntryIR` are fixed, then the recursive list is strictly shorter. Partial arithmetic or conversion leaves no alternate clause.

## actiondecl-inst

**Accepted.** One ACTION relation rule (`7.07-inst-declaration.spectec:202-211`); `callableId_IR` derives its list of parameter IDs through a single projection (`6.0-domain.spectec:5-10`, `2.3.2-type-callable-aux.spectec:5-7`). GLOBAL/BLOCK insertion clauses are disjoint and use a deterministic fixed raw-map conversion/update (`7.02-inst-context.spectec:196-210`).

## constdecl-eval

**Accepted.** One relation rule and four `add_var_e` cursor/name-head cases (`8.01.1-eval-context.spectec:85-99`). The GLOBAL dotted/bare heads are disjoint; map update is single-valued for a fixed raw map. Empty LOCAL frame blocks the sole applicable case.

## constdecl-inst

**Accepted.** One relation rule; `add_var_i` has disjoint GLOBAL/BLOCK/LOCAL heads (`7.02-inst-context.spectec:116-131`). Raw-domain membership on a fixed ordered pair list and the subsequent map update are deterministic. Duplicate raw keys cannot create two results for the same input.

## externmethod-inst

**Accepted.** ABSTRACT and non-ABSTRACT prototype heads are disjoint (`7.08-inst-extern-method.spectec:11-39`). Both use the same deterministic callable-key projection and BLOCK insertion; collision blocks the only selected branch.

## externmethods-inst

**Accepted.** Nil and cons rules are disjoint (`7.08-inst-extern-method.spectec:45-51`). The cons premise runs the independently checked head relation, then recurses on the strictly shorter tail in its fixed output context.

## funcdecl-inst

**Accepted.** One relation rule (`7.07-inst-declaration.spectec:178-195`); parameter ID projection and list concatenation are deterministic, and GLOBAL/BLOCK overloaded insertion is split by cursor (`7.02-inst-context.spectec:181-194`). Duplicate-key guard failure provides no competing rule.

## switchlabel-table-ok

**Accepted.** DEFAULT and prefixed-name heads are distinct (`5.10-typing-statement.spectec:576-602`). In the name branch, `find_var_t` BLOCK/LOCAL primary and fallback cases split on present versus absent lookup (`5.02.1-typing-context.spectec:365-386`); final TABLE_ENUM shape checking only succeeds or blocks.

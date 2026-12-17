# `$fresh_typeIds`: operational proof and scope-sensitive confluence result

**Implemented operational determinism: TRUE. Original audit-table judgment: UNKNOWN because its state/scheduling contract is unsettled. Unrestricted stateful RHS rewriting: FALSE under the explicitly defined model below.** The implementation is complete for fresh generation; further experiment runs are not needed to distinguish these properties. No interpreter, builtin, specification, checker input or equality is changed.

The operational theorem compares executions of the same call from the same initial runtime configuration, using SpecTecX's expression evaluation rules, while considering all feasible source clauses. The configuration includes the installed target provider, counter and cache. It does **not** claim that a stateful call is a pure function of its explicit `nat` argument across different surrounding histories, or that an unrestricted stateful rewrite relation is confluent. Exact returned names and final state are compared; no alpha-equivalence is introduced. This theorem is recorded separately, not substituted for the original audit-table property.

## Scope and independent review

`paper/sections/background.tex` defines ordered premise execution and successful-output determinism, but does not explicitly settle RHS scheduling for the original audit's source-call reduction relation. The initial audit README also requires joining of paths, not merely uniqueness of successful values. Therefore interpreter order alone does not establish that the older table excluded every other RHS schedule. `global_ctrs_verdict` remains UNKNOWN separately.

The earlier `decision-options.md` already stated the fixed-state induction and explicitly treated it as supplementary. Independent review accepted the operational proof but rejected the draft's claim that promoting it into the old table was scope-preserving. That rejected draft is retained under `rejected-table-promotion/`; see `independent-review.md`. The final report preserves the table's scope and makes both concrete semantic results explicit. No user authorization for changing the original theorem is inferred from the request to reconsider it.

## Implemented contracts

- `spectec/specs/p4/2-static-runtime/2.0-domain.spectec:49-57`: `$fresh_typeId()` is a builtin; `$fresh_typeIds(0)` returns `eps`; the other clause has `n =/= 0`, binds `n' = n - 1`, and returns `$fresh_typeId() :: $fresh_typeIds(n')`.
- `spectec/targets/p4/builtins/fresh.ml:9-30`: the provider is installed by `with_provider`, restored by `Fun.protect`, and the builtin is registered as `fresh_typeId`. The P4 target installs its concrete provider; the module's uninstalled default is not the target used in this audit.
- `spectec/targets/p4/p4.ml:74-95`: entering target state resets the counter to zero, installs a provider returning `FRESH__` followed by the current counter and then incrementing it, and restores the prior counter on exit. Within an already active target, a call starts from that target's current state, not an invented per-recursive-call reset.
- `spectec/lib/interp/target/target.ml:18-21` and `spectec/lib/interp/interp.ml:19-31`: target-state initialization/restoration is part of the interpreter interface, not an extra semantic convention selected by this review.
- `spectec/lib/interp/runtime/expression.ml:482-488`: cons evaluation first evaluates `exp_h`, then `exp_t`, and finally constructs the list. Both IL (`eval_il/interp.ml:39-43`) and SL (`eval_sl/interp.ml:25-26`) call this shared evaluator. There is no tail-before-head alternative for this expression.
- `spectec/lib/interp/eval_il/interp.ml:306-384`: a clause's premises succeed before its output expression is evaluated. Failed pattern/guard attempts do not run the fresh-producing output. Checking every clause therefore does not introduce a second fresh allocation from an ineligible clause.

The fresh-related specification and implementation files match both the prior recorded audit hashes and the frozen current measured sources. `validation.json` gives exact hashes and confirms the old runtime observations still refer to these contracts.

## Inductive source argument

Let `S` be a fixed initial P4 runtime configuration. The installed fresh provider is a deterministic transition: from a given counter it yields one literal name and one successor counter. Let `F(n,S)` denote the successful source-call result and resulting state, with the evaluator's existing head-before-tail order.

**Base, `n = 0`.** Only the zero clause is feasible. The other clause fails its `n =/= 0` guard before evaluating its RHS. The result is the empty sequence and no fresh allocation occurs. There is no competing feasible clause or differing side effect.

**Step, `n > 0`.** The zero pattern fails, and the nonzero clause is the only feasible clause. Its pure guard and subtraction uniquely determine `n-1`. The RHS head must be evaluated first, producing one name `a` and one next state `S1`. By the induction hypothesis, the recursive tail on `n-1` from `S1` has at most one successful result `L` and final state `S2`. Thus the only successful outer result is `a :: L` with state `S2`. The argument covers every natural input and every fixed admissible initial target state; it does not select a favorable counter or quotient names.

All recursive source calls decrease `n`. A failed evaluation or implementation resource failure is not a second successful result. Ordinary clause ordering and exhaustive clause eligibility give the same result here because only one clause can reach its RHS. This is stronger evidence than observing that the ordinary interpreter picks its first successful clause: no alternative clause can produce a competing result even when considered independently from the same starting state.

For a fresh context and counter `c`, the uncached recurrence is `L(0,c)=[]` and `L(n+1,c)=name(c)::L(n,succ(c))`. Under the target reset it starts at `c=0`. The familiar sequence `FRESH__0, FRESH__1, ...` applies before machine-counter wrap. The proof only needs deterministic `name` and `succ`; it does not assume an unbounded OCaml integer or claim unlimited global name uniqueness.

## Cache and state details

`spectec/lib/interp/runtime/cache.ml:35-69` creates empty caches with a context and uses deterministic lookup and insertion. Neither `fresh_typeId` nor `fresh_typeIds` is in the target's unconditional-cache allowlist. A single fresh allocation changes the counter, so the primitive itself is not cached by the purity guard. Zero-length calls can be cached harmlessly. For ordinary positive calls, counter change prevents storing the result. It would be too strong to infer absence of effects solely from equality of a finite machine counter: sufficiently many increments can wrap. No such assertion is needed here.

For a warm context, fix the cache as well as the counter when comparing executions. A cache hit returns one fixed stored result; a miss follows the unique computation above and performs one fixed update. Even a wrap-sensitive cache decision cannot create two choices from one fixed configuration. The cold-cache closed-form recurrence is not asserted for arbitrary warm caches. This keeps the source determinism claim precise without claiming purity, freshness correctness across all histories, or cache correctness for other functions.

## Exact counterexample for unrestricted stateful RHS reduction

For this supplementary model only, use configurations `(term,counter)`, the same literal-name generator, the two source clauses and their pure guards, and permit a rewrite at either RHS subterm. Use an empty cache and compare exact names. Start from `(fresh_typeIds(2),0)`. Expanding the outer source clause gives `fresh_typeId() :: fresh_typeIds(1)`.

1. Head first: allocate `FRESH__0`, then expand the recursive call and allocate `FRESH__1`. The final configuration is `([FRESH__0,FRESH__1],2)`.
2. Tail first: expand and evaluate `fresh_typeIds(1)` first, allocating `FRESH__0` for the tail; then allocate `FRESH__1` for the outer head. The final configuration is `([FRESH__1,FRESH__0],2)`.

Both lists are constructor normal forms and differ literally, so they cannot join. This is a static counterexample for the specified unrestricted stateful relation, not an execution trace or a FALSE verdict for the implemented evaluator. Both paths start with the **same** counter, so it does not use the invalid different-initial-counter argument. It also does not change equality to alpha-equivalence. The tail-first transition is absent from actual IL/SL execution.

## Reused observations and impact

The existing four observations at `paper/evidence/2026-12-15-confluence-unknown-reanalysis/batches/other/runtime/fresh-{IL,SL}-{1,2}.log` return `[FRESH__0,FRESH__1,FRESH__2]` from reset state with actual input typechecks. The repeat pair in each mode is byte-identical. These runs used `determinism=false`, so they are corroboration only; branch exclusion and the induction above establish the universal operational-determinism theorem. No new runtime execution is presented as a proof.

The old explicit source dependency graph identifies `$fresh_typeIds` as the only fresh-provider-dependent definition among the 398 audited CRC definitions. The graph is a scope cross-check, not a proof about implicit effects in arbitrary source programs. Existing proofs and all other judgments are retained. The current CRC result is still YES, the feed hash is unchanged, and no remeasurement is needed.

The source table remains **396 TRUE, 1 FALSE, 1 UNKNOWN**, with **308 TRUE / 1 UNKNOWN under CRC YES** and **88 TRUE / 1 FALSE under CRC MAYBE**. The remaining UNKNOWN denotes the unresolved contract of the original table, not an unimplemented function or an empirical question. The operational property is now documented as TRUE and the explicit unrestricted model as FALSE. The previous aggregate and manuscript are preserved under `baseline/`; older audit directories remain untouched. No new checker or interpreter execution was performed.

# Sorted external confluence — approved direction, 2026-11-25 KST

## Authorization and scope

**2026-11-28 amendment (explicit user approval):** reject MFE success when
its output warns that a variable is used before it is bound. The new witnessed
JOIN counterexample establishes a false CRC local-confluence claim. Keep the
emitted MFE module and JOIN conditions unchanged; only verdict acceptance is
amended. Apply to single and batch runs. See
`docs/research/2026-11-28-mfe-binder-soundness.md`.

The user approved proceeding after discussing injection and join semantics, and explicitly requested a detached tmux Codex worker using gpt-6-sol with xhigh reasoning because they will disconnect. Implement autonomously within the approved scope; do not wait for another design approval. Do not commit, stage unrelated files, push, merge, or modify the primary checkout. Korean communication and KST timestamps (TZ=Asia/Seoul).

Build a sort-semantics-preserving translation of rewrite's current order-sorted ANALYSIS system to an external JOIN CTRS confluence tool. Keep the MFE route and its behavior/output intact. No plain sort erasure, reuse of termination Unravel, condition removal, arithmetic abstraction, CRC normalization ladder on the external route, large sweeps, or AProVE measurements. Scope is spectec/lib/rewrite plus its CLI/tests/docs as necessary.

## Current source of truth
HEAD 2b913d6c032afd066f09c42a76ef9a21396b4b58 (new-rewrite). Read docs/research/2026-11-08-confluence-external-tools.md, its injection-cost.py, spectec/lib/rewrite/todo.md and CORE_LOGIC.md, pipeline.ml, maude/maude_sorts.ml/.mli, maude/to_mfe.ml/.mli, solver.mli, subproc.ml/.mli and lib/cli/rewrite/confluence_command.ml. Current entry is Rewrite.compile ~target:Analysis returning {spec; system}; AGENTS includes older APIs. Solver.problem is plain TRS and termination-specific.

The structural Rewrite_system has no sorts. To_mfe recovers signatures, subsort edges, rule-local variable sorts and predicate domains using the WHOLE system's sig_rules, even for slices. Keep that exact baseline signature and variable typing, including List<Text, implicit all-sort<Val edges, constructor declarations, and existing pruning policy. Current MFE analysis emits s = t JOIN conditions, not execution :=/=>. Conditions may introduce variables. No silent re-inference from only a slice, silent fallback widening/narrowing or rewriting source semantics to make an export pass.

## Chosen approach
Injection encoding is preferred over sort predicates. Keep sort constraints as term structure. Baseline conceptual encoding: comparable S<T gains inj_S_T; applications insert coercions to their expected argument sorts, and sort-decreasing RHSs are raised to the LHS result sort. Specialize variable substitutions across relevant subsorts consistently across LHS/RHS/ALL conditions to preserve narrow-variable matching (not per occurrence). Diamond paths must agree; a direct-pair reference can normalize inj_B_T(inj_A_B(x)) to inj_A_T(x). Path-based compact representation is a possible optimization, not an approved assumption of correctness. The research note's x3.0 and x58.3 are historical cost estimates, NOT verified encoders. Use small slices and explicit expansion limits rather than massive expansion.

Keep original join conditions and multiplicity/variable identity. Translate both sides into compatible ambient representations; preserve joinability including differing endpoint sorts. Do not label the problem ORIENTED or SEMI-EQUATIONAL. ARI has (format CTRS join) and (rule l r (= s t)...); older tool versions might require COPS (CONDITIONTYPE JOIN). Only use a tool/version that actually understands the selected format and join semantics.

## Soundness obligations — unresolved, must be resolved or gated honestly
Show source reduction simulation and target joinability reflection on represented source terms (including substitutions, contexts, coercion normalization and condition-only variables), hence target confluence YES implies source ANALYSIS confluence. Do not infer this merely from unsorted over-approximation or the unconditional many-sorted persistence theorem. External YES and source YES are distinct until the applicable preconditions are established and checked. NO needs a decoded well-sorted source witness; MAYBE/TIMEOUT are unproven.

The research note's assertion that well-sorted terms automatically remain closed after erasure fails for unrestricted join-condition extra variables. Witness: disjoint A,B; a,c:A; p:B->B; p(Z:B)->Z; a->Y:A if c downarrow Y. Erasure allows Y=p(c), since p(c)->c, so a rewrites to ill-sorted p(c). This witnesses a gap in that closure argument, not by itself a false-confluence-YES counterexample. Do not claim constructor-pattern binders or a join header automatically repair it. Establish a correct treatment or explicit supported fragment with proof-backed validation; reject unsupported cases without dropping rules or manufacturing source YES. Aim to support real condition binders, not quietly narrow the objective to unconditional systems. Document exact remaining coverage if mathematical obstacles persist.

Check well-formed signatures/arity, subsort cycles, overloads, all variable positions, sort-decreasingness, semantic attributes and supported rules. Historical 116 apparent sort-increases need inspecting on selected slices; do not automatically repair Maude signatures or add retracts. New source-level fixes would alter the baseline and need a separately justified change. On unsupported inputs produce useful rule/sort diagnostics.

## External tool recon (2026-11-25 KST)
- CONFident HTTP http://zenon.dsic.upv.es/confident/ responds, explicitly supports join/oriented/semi-equational, old homepage v1.0 accepts COPS. HTTPS connection refused. No public local distribution link found yet. Preferred first adapter IF obtainable; do not claim installed.
- CO3 supports join since v2.2 per https://project-coco.uibk.ac.at/2024/participants/papers/CO3.pdf . https://www.lctrs.jp/tools/co3/ responds but old v2.0 page lacks download. Alternative if a public distribution is found.
- ACP v0.74 public source https://www.nue.ie.niigata-u.ac.jp/tools/acp/acp-v0.74.tgz inspected in memory: src/commands/tpdb.grm:148-152 explicitly rejects non-ORIENTED. Excluded; do not convert join into oriented merely to use it.
- No co3/confident/acp on PATH. Local maude exists at PRIMARY/spectec/tools/maude/maude; MFE under PRIMARY/spectec/tools/mfe. These ignored tools won't necessarily exist in a new worktree. Use explicit absolute tool paths, read-only. Reuse tools but do NOT share build directories or modify primary tool installations. Public tool download/local setup within isolated worktree is authorized as necessary; no contacting authors, messages, or uploads to web checking services.
- Local execution remains unverified. Find accessible legitimate public artifacts if possible; version/fingerprint the chosen build, validate with a known join problem. If unobtainable, finish all independent encoding/export/adapter tests, retain a truthful BLOCKED note for real integration. Mock runner tests are not evidence of real tool integration.

## Verification and completion
First establish a targeted clean baseline in the new worktree. Use installed opam switch spectecx. Dune root is repository root; source paths in old AGENTS build snippets may be stale. Build only main.exe/rewrite tests as required, not all project targets. Format touched files appropriately; do not modify unrelated goldens. Heavy runs serially one at a time, bounded timeouts, no measurement sweeps.

Tests: original Nat/Bool<Val counterexample (a->f(b), a->c, f(X:Nat)->c) must retain its nonjoinable source fork after encoding; lower-subsort matching; diamond both branches and coercion composition; sort-decreasing result; variables shared/nonlinear in heads/conditions/RHS; introduced condition variables incl ill-sorted witness; nonconstructor terms; fresh symbol/variable naming collisions; unsupported attributes/sort increase; join versus oriented discriminator b->d<-c. Finite exploration is a regression oracle, not a general proof. Representative small slices: impty/base, P4 $join_text, and a measured-small narrow-binder/multiple-inheritance slice. Compare source/encoded matching, reductions and joins where meaningful. Keep existing MFE output byte-identical for representative/golden fixtures and run relevant rewrite/CLI tests.

Runtime must record complete input, stdout/stderr, final verdict, tool identity/version and wall timeout. Avoid historical first-subproof-YES parsing mistakes. CLI should default to existing MFE; add explicit external selection/export without a broad termination-solver refactor. A missing tool yields a clear unavailable/error, not success. User gets concise Korean final report: branch/worktree, changed files, exact test evidence, support limits, real tool status, no commits.

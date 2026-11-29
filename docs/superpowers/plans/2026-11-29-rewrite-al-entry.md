# Rewrite AL entry implementation plan

> **For agentic workers:** Use superpowers:executing-plans in the current checkout. No commits or new worktrees.

**Goal:** Import spectecx upstream #153 and make rewrite consume its real AL while preserving generated problems and execution results.

**Architecture:** Import `3662f95f9cb0c1069035623febe6298cce1f74ca` relative to its first parent `864a17ee`. Use `Spectec.elaborate_and_algorithmize` at the CLI boundary and `Lang.Al.spec` throughout rewrite's spec consumers. Retain IL's shared expression/type/value vocabulary and all CTRS/backend algorithms.

**Tech Stack:** OCaml, Dune/opam switch spectecx, Maude/MFE, existing termination exporters.

**Spec:** User-approved upstream #153 migration; `spectec/lib/rewrite/CORE_LOGIC.md` §1.1.

## Global constraints

- Work in `/root/spectec-core`, branch `rewrite_paper`; do not create commits or worktrees.
- Preserve pre-existing changes and the running IL termination sweep.
- Use KST in logs and run measurements serially. Do not launch another budgeted prover sweep.
- Do not claim equivalence to metasq operational semantics; record debug/negation/fresh limitations separately.
- Preserve rule multiplicity, condition ordering, symbols, slices, signatures and outputs; first compare bytes without normalization.

## Review focus

- Actual AL consumption: manually change an AL rule's result/condition and observe changed CTRS.
- Specialization: prepared AL identities and renamed definitions must agree across both targets and all emitters.
- Binding: iterated outputs, otherwise and relation assertions must survive the stage split.
- Runtime: native and structural P4 execution, dynamic frontend callback and result decoder must use the matching AL.
- Evaluation coverage: debug operands and failed/unused binders must retain their existing documented status; semantic changes require reporting, not silent normalization.

## Tasks

1. [x] Freeze current IL source, tool identities, inputs, raw systems/modules, symbol/slice/termination artifacts and execution results under `_test/al-entry-20261129/il`.
   Add a reusable test-only snapshot executable that compiles once per target and records exact systems, all slice identities, unique slice TRS and every unique analysis slice's signature. Build against the unchanged IL implementation first.
2. [x] Import upstream #153 as an uncommitted patch. Its supplied stage tests must distinguish raw IL from algorithmized AL. Adapt rewrite spec/definition/premise consumers and the P4 frontend boundary to AL, retaining shared IL expressions/types/values. Keep the analysis algorithms unchanged.
3. [x] Add a direct-AL regression in `spectec/test/rewrite/test_al_entry.ml`, first demonstrate the old API cannot consume the upstream AL, then verify changed AL bodies/conditions affect CTRS. Run rewrite, stage, algo/elab and related CLI tests.
4. [x] Recapture the same snapshots under `al`, compare every artifact byte-for-byte and rerun the same serial execution panel. Record any pre-existing gaps separately. Run relevant upstream tests; format only touched OCaml files.
5. [x] Update CORE_LOGIC/todo with exact scope and evidence, preserve previous experimental claims as IL-only, and conduct one fresh review of the changed files. Verify pre-existing files and the running experiment remain intact.

## Evidence and progress

See `_test/al-entry-20261129/progress.md` and its manifests/logs. The pre-existing diff is saved before any implementation change. Approval to execute was given in the conversation; no additional plan approval is pending.

Completed: 6,864 artifact files identical without normalization; 1,349 analysis
TRS exports identical, no export errors. Four execution panels retain exact
stdout/stderr/exit status (P4 native/structural 4 MATCH each; existing P4-old
failures preserved). Ten tiny execution results and three confluence results
match. Targeted suite and fresh code review passed. See
`spectec/lib/rewrite/al-entry.md` for supported scope and remaining semantic gaps.

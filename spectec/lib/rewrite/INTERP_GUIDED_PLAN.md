# Interpreter-guided 구현 계획

2026-12-03 KST. 사용자가 설계를 승인하고 구현 및 case study를 지시했다.

**Goal:** 한 interpreter 성공 기록에서 독립적인 Analysis CTRS / exact raw TRS
증인을 구성하고 별도 replay하거나 재현 가능한 미해결 의무를 저장한다.

**Architecture:** opt-in evaluator observation → transactional success archive →
compiler provenance → two target builders → persisted certificates → independent
replay and final-value comparison. Source observations only guide search.

**Tech Stack:** existing OCaml libraries and Python experiment drivers; no package
installation, new target equations, or interpreter dependency in rewrite core.

**Spec:** [INTERP_GUIDED_DESIGN.md](INTERP_GUIDED_DESIGN.md).

## Global Constraints

- Work only in the designated worktree/branch; preserve prior commits/artifacts.
- Sorted = pure Analysis, raw = `Termination.prepare(slice).input.rules` exactly.
- Raw intermediate terms are never canonicalized or replaced by observed values.
- Failed candidate rollback retains archived successful cache children and actual
  gensym effects; no timeout/failure memoization as impossibility.
- Existing jobs remain running. Builds/experiments are serial and use KST.
- Missing target semantics/provenance is an explicit obligation, not an axiom.
- Commit meaningful tested units; no reset/amend/rebase.

## Review Focus

Cache entries populated inside failed branches; recursive and zero-length
iterations; type/function arguments; source IDs for anonymous candidates;
exception cleanup; effectful cache bypass; unchanged compilation with observation
enabled; duplicate rule identities; source-to-specialized clone mapping; condition
reordering and nested raw positions; zero-step consumer; loaded certificate input,
rules, sorts, constructor-normal-form and digest validation; bounded construction
must not be reported as rejection. P4 pure Analysis stuck guard is expected to
remain unresolved and does not suppress the raw experiment.

### Task 1: Detailed successful interpreter record

- [x] Add opt-in detailed observation and transactional collector under
  instrumentation/interp; stable candidate indices, full args, iteration paths,
  binding snapshots, completion/error, state versions, real cache references.
- [x] Connect observed evaluation through the P4 rewrite frontend.
- [x] Tests demonstrate failed branch rollback, cache archive reuse, anonymous
  identity, iterations, exceptions and observation-off behavior.
- [x] Run relevant interpreter tests and commit collector/API changes.

### Task 2: Compilation provenance

- [x] Add opt-in provenance for specialization and target-producing passes, with
  generated-rule origins and full/slice/proof/unravel indices kept distinct.
- [x] Verify traced/untraced compilation has identical ordered rule output;
  exercise duplicate candidates, warm compilation, folding and reordering.
- [x] Run affected rewrite tests and commit provenance changes.

### Task 3: Independent target builders and replay

- [x] Add stable success-record serialization and derivation guide indexing.
- [x] Build raw proof paths using exact rules, transactional alternatives,
  zero/intermediate consumer matching, nested positions and proof-path cache.
- [x] Build/replay pure sorted join certificates with known signature and sort
  checking. Preserve unsupported constructs as ground obligations.
- [x] Test nonempty tiny-spec dual success, nested conditions, rollback, cache,
  tampering and rejection of out-of-system steps; commit tested implementation.

### Task 4: Experiment integration and replacement

- [x] Export one observed run, both target bundles, values and manifests;
  independently replay saved certificates and compare decoded final values.
- [x] Replace old sorted-guided-only drivers after migrating useful safety tests;
  retain generic Trs_run/Trs_trace/Unravel APIs and all old raw artifacts.
- [x] Record separate timings, first witness, lengths, search, RSS, first full
  ground obligation in a fresh directory and TSV; commit integration tests.

### Task 5: Case study and review

- [x] Run empty → typedef → action → routing → parser → init-entries serially.
- [x] Compare routing Decls_ok search work against preserved old artifacts.
- [x] Run saved-artifact replay/tamper audits and relevant regression suite.
- [x] Report observed outcomes and limitations; fresh code review, fix material
  findings, update CORE_LOGIC/todo/TRS_GUIDED and commit report.

Final evidence: [INTERP_GUIDED.md](INTERP_GUIDED.md), measured implementation
`43b31ecb`, `_test/interp-guided-final-20261203-190027/` (19 rows and 10/10 audit).
P4 dual success remains unmet on pure Analysis. The guide orders call candidates;
full premise/iteration scheduling, complete composite condition provenance,
frontier checkpoints and explicit collection settings/include-content manifest
remain limitations, not completed implementation claims. CORE_LOGIC/todo are
ignored local orientation files; this tracked report preserves their new findings.

Each task records actual commands and outcomes in the implementation ledger.
Expected verification outcomes: tests exit 0 after an observed failing regression;
case-study success has independently verified constructor value, otherwise an
explicit UNRESOLVED/TIME_LIMIT/ERROR (never inferred rejection).

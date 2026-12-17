# SDD ledger — plan: paper/evidence/2026-12-15-builtin-rule-contract-review/implementation-plan.md

Base: d36f570ff94994dcf600cc75b7027e08d6823e3f, branch new-rewrite-paper. User explicitly requested this checkout; worktree creation skipped per user preference.

Completed: read A report/rewrite/impact/all 50 inventory and 47 affected list; independent sort/opaque/provenance audits; baseline 13 discovered paper tests, A/B audit validators, 32 recorded observations, separate PDF build; 31 new original numeric/text observations with linked-library hashes. Parallel production implementation in progress (numeric, text/sort, opaque); root integrates dispatch and Native numeric delegation. No completion claim yet.

User decisions: int_to_bits cap 2048 with over-cap error approved; split_text text* corrected return type approved after explanation. Both retain original broad input population.

Preflight:
| Tasks | Shared interface/file | Resolution |
|---|---|---|
| 1/2/3 vs 4 | builtin dispatch | Separate modules with same optional-rule API; root alone edits builtin.ml |
| 1/2/3 vs 4 | test registration | Root owns dune; individual test files unique |
| 2/3 vs 4 | Native encoder/delegations | No concurrent to_maude edits; coordinate sections with root |
| 1 | numeric tests vs rules | Empty min from later upstream, empty max from fixed local; explicitly distinct |
| 2 | text tests vs rules | split metadata correction approved; machine parser pinned to runtime 63-bit OCaml 5.1.1 |
| 3 | opaque tests vs rules | Exact local eBPF state/callback semantics; no opaque contract blocker found |
| 4 | pre/post evidence | Pre-patch build must be frozen before source edits; all 868 feed comparison required |
| 5 | old snapshot writers | New run/snapshot paths; never run old assemblers in place |

Ruling: independent owned-file implementation may run in parallel, as the user explicitly requested nonduplicated independent work. Shared integration is sequential under root ownership. No commits by workers while sharing the checkout.
Ruling: current upstream is contract evidence for six missing implementations, not a substitute oracle for existing local functions.

Baseline feed reconciliation: all 868 CRC slice hashes and all 868 termination TRS hashes match the selected published input chain; prepatch groups = 766. See sweeps/builtin-rules-20261215/prepatch/published-feed-comparison.json.

Numeric test harness correction: initial direct builtin starts incorrectly used relation-only meta_start_app and therefore produced dollar-prefixed undeclared names. These observations are harness-invalid, not semantic RED. Corrected starts use Maude_ident.id directly; a separate baseline module is emitted by the frozen prepatch binary for honest RED evidence.

Implementation and independent review are complete for the fifteen builtin rules and six missing native registrations. The final integration run passed at 2026-12-15T06:43:45Z: build, full rewrite suite, paper tests, diff check, and all-fifty declaration/registry/rule inventory with actual Analysis reachability anchors for the fifteen additions. See integration/verification.json for exact commands, exit codes, logs, source hashes and binary hash. Test anchors are excluded from the 103 measured specification files.

The first integration attempt encountered a concurrent Dune lock; the second passed the rewrite suite but its inventory fixture omitted the otherwise unused text_to_int anchor. Both attempts are retained under integration/attempt-*/. The corrected final run passed. These harness failures do not represent builtin semantic counterexamples.

The postpatch binary and unchanged specification were frozen under sweeps/builtin-rules-20261215/postpatch. Full 868-definition export started in tmux builtin-postexport-20261215 after the integration pass. Measurement queues will use the changed-input union and all intersecting regenerated CRC groups. No additional semantic test expansion is a prerequisite for starting those queues.

Renderer generalization was independently implemented and reviewed while export ran. It preserves published output bytes and accepts new NO/error/memory outcomes without inventing scatter times. Historical source-call audits remain historical; the new checker snapshot cannot silently change their conclusions.

Full export completed with no TRS errors. Actual changed set: 72 definitions (29 functions, 43 relations), all original 47 plus 21 struct-alias and four opaque subtype/equality dependents. All 72 change both feeds. CRC partition remains 766 with no splits/merges; affected representatives = 40. Scope remains 868 and all original source-name aliases reconcile. See postpatch/impact-summary.json and validation-approved.json.

Measurement started at 2026-12-15T06:55:50Z in tmux builtin-measurements-20261215: 432 termination jobs followed by 40 CRC jobs, with unchanged 796 definitions reused. All six checker workers were observed running. No completion or new outcome totals claimed while this queue runs.

The paper now reads snapshot-generated numerical macros, and its build target is a separate PDF directory. A temporary-copy template build using historical data passed (publication/template-build.json); this is not a new-results PDF. The post-measurement publication watcher checks frozen preparation hashes before merging and building the actual new-results PDF.

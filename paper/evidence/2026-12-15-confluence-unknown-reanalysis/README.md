# UNKNOWN confluence reanalysis

All 80 starting UNKNOWN definitions / 77 representative groups were reanalysed and independently cross-reviewed. **78 definitions (75 groups) are now TRUE; 2 remain UNKNOWN.** The original 398-definition population is retained: **TRUE 395, FALSE 1, UNKNOWN 2**. Resolving all 80 to TRUE/FALSE has not been achieved. No scope, state, or equality change was applied.

## Results and evidence

- [Summary](summary.json), [80 definition results](results.json), [77 group results](group-results.json), [all 398 results](combined-results.json), and [tabular evidence index](results.tsv).
- Every group links its source references, natural-language proof or remaining obligations, prior-reason comparison, and an independent accepted review. Assignments are disjoint: maps 39 groups, numeric 24 groups / 27 definitions, other 14 groups.
- [Map proofs](batches/maps/evidence.md), [numeric proofs](batches/numeric/evidence.md), [other proofs](batches/other/evidence.md), and [reviews](reviews/).
- [Coverage, preservation, and paper verification](verification.json); [original IL/SL runtime verification](runtime-verification.json). Execution corroborates contracts and partiality; it is not the proof of universal confluence. Failed wrapper elaboration is distinguished from execution. The first failed map-wrapper log was overwritten before preservation; that limitation is recorded in the map evidence.
- [Prior TRUE impact analysis](shared/prior-true-impact.md): no justified verdict change identified. The syntactic dependency check is not a fresh proof of all 317 prior TRUE rows.
- [Paper diff](paper-update/case-study.diff), [PDF build status](paper-update/build-status.json), and `paper/build/main.pdf`. Termination text and existing FALSE explanation/attribution are preserved.

## Unresolved obligations

`$fresh_typeIds`: the bare source signature hides a mutable fresh counter. Fixed-state, fixed-order execution has a conditional deterministic argument; the source-call state and scheduling contract remains unsettled. Different initial states are not same-input counterexamples, and alpha-equivalence is not assumed.

`$select_action`: multiple-match paths call the declared `$sort_`, absent from the audited original target registry. The ascending-order comment does not settle equal-priority order. This is not a FALSE witness. See [implementation history](shared/sort-implementation-history.md).

[Concrete alternatives](decision-options.md) are prepared. The paper currently retains both UNKNOWN rows. A changed state theorem or restricted population requires the user's decision; neither is applied.

## Preserved baseline and scope

`baseline/start-state.tar.gz` preserves starting modified and untracked files, including the prior paper update, with hashes and tracked diff. Original audit, measurements, specifications, and interpreter files are unchanged. The user confirmed concurrent cleanup of ten old untracked files and a `.gitignore` edit; [that acknowledgement](user-acknowledged-workspace-changes.json) is kept separate from our changes and the cleanup is preserved.

The domain remains finite ground values of declared source types, including premise and RHS helper reductions. Raw duplicate maps, zero widths, and out-of-range numeric payloads remain in scope. No accepted-P4 restriction or alpha quotient is assumed. All generated-CTRS judgments remain UNKNOWN; source builtin contracts do not prove rewrite translation preservation. Resource limits and partial errors are not FALSE witnesses.

`dependency-graph.json` includes source clauses and explicit function/labelled relation edges, not every implicit operator or dynamic dispatch. All 103 current P4 specification files match the measurement snapshot. Inputs and 88 implementation-file hashes are verified.

Subagents were explicitly configured as `gpt-6-sol` / `high`. The coordinator's requested `gpt-6-sol` / `xhigh` is not exposed for verification or change in-session. Agent reasoning uses the collaboration service; long local executions use tmux and retained logs. No new Claude transfer was performed.

The existing FALSE `$partition_parameterListIR` reproduces KunJeong's upstream issue 480. No new discovery attribution or normal-P4 defect claim is made.

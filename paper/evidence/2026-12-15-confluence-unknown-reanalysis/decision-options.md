# Remaining semantic decisions — no scope change applied

Independent cross-review accepted all 77 group judgments. The completed reanalysis resolves 78 of 80 definitions as TRUE and leaves two UNKNOWN; the 398-definition total is TRUE 395, FALSE 1, UNKNOWN 2 (`summary.json`). Alternative A has been reflected in the paper under the existing scope. No decision authorizing B or C has been received.

1. `$fresh_typeIds(nat)`: original IL and SL share head-before-tail expression evaluation; the P4 target supplies a hidden mutable fresh-ID counter. An induction can prove a fixed-initial-state, fixed-strategy operational result. The current source-call judgment does not explicitly say how that hidden state and arbitrary RHS reduction scheduling enter equality/path comparison. Comparing different initial counters is not a counterexample, and quotienting results by alpha-equivalence is not authorized.
2. `$select_action(tableObjectProperty, tableMatch*)`: empty and singleton cases are fixed; the multiple-match case depends on `$sort_`. The original specification declares this builtin but the located original P4 implementation does not register it. In particular, equal-priority ordering is not supplied. Missing runtime implementation must not be converted into a vacuous TRUE or FALSE.

## Concrete alternatives

**A — Preserve the current audit scope and all 398 definitions.** Integrate every supported new judgment and retain exactly the unresolved rows in the table, explaining their individual obligations. This preserves the original denominator, input domain, and equality. It gives a complete reanalysis record but does not claim that all 80 former UNKNOWNs have become TRUE/FALSE.

**B — Add a separate state-explicit operational theorem, retaining the original table.** For fresh IDs, define configurations `(n,counter)` and the original head-before-tail evaluation strategy, and prove the exact generated sequence and final counter by induction. Label this as a different, supplementary theorem; it does not replace the original bare-input judgment. For sort, obtain an authoritative intended contract or implementation, including ties, then analyze it as a separate version until source identity/provenance are settled. No replacement implementation or alpha quotient is chosen here.

**C — Explicitly restrict the reported audit population.** Exclude precisely `$fresh_typeIds` and `$select_action` because their external state/builtin contracts are not complete for this analysis, and report 396 definitions / 392 groups with the exclusion list and selection rule. Retain both unresolved rows in evidence. This would change the published denominator and requires the user's decision; it is not currently applied.

The user's instruction is the reason for waiting before B/C changes: “80개를 확정하지 못해 논문 범위 축소나 상태·동치 정의 변경이 필요하면 구체적 대안을 작성해 사용자 결정을 기다린다.” No scope restriction or changed equivalence is necessary for A.

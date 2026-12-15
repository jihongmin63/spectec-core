# Partition counterexample recheck

The original SpecTec IL and SL interpreters were re-run in tmux, preserving the previous audit evidence. Fourteen runs completed; every new log is byte-identical to its previously verified counterpart. Original interpreter/harness hashes still match.

Input: `p = _EMPTY IN BOOL "x" eps`, arguments `([p], ["x"], ["x"])`.

The full original rule set with determinism checking reports clauses 1 and 2 both applicable. Selecting each original clause in memory (retaining its body and premises plus the base clause) observes `(eps,[p],eps)` and `(eps,eps,[p])`, respectively. The default whole-spec interpreter selects the first successful clause. The two branch observations must not be described as two unrestricted whole-spec executions.

The input passes the original declared-type value check. The two results contain no reducible calls and differ structurally. This establishes raw helper source non-confluence; accepted-P4 reachability is not established.

Commands and outcomes: [results](partition-results.json). Checks: [verification](verification.json). Full-rule overlap: [IL](logs/Audit_overlap-IL-all-true.log), [SL](logs/Audit_overlap-SL-all-true.log). Branch outputs: [default](logs/Audit_overlap-IL-1-false.log), [optional](logs/Audit_overlap-IL-2-false.log).

# User-requested section 4.5 addition

After the confluence audit was completed, the user requested adding its current results to section 4.5 and checking whether the partition witness was already shared upstream. The paper now includes the 398-definition table, scoped TRUE/FALSE/UNKNOWN interpretation, the raw helper witness and original-interpreter observation method, and the P4 reachability limit.

Issue #480 is the same witness up to renaming `a` to `x`. It was authored by KunJeong on 2026-11-23 and closed on 2026-11-24. The maintainer discussed the caller disjointness invariant and stated an intention to add an explicit exclusion. This lookup does not independently establish the current upstream code fix. The user's clarification is respected: the paper attributes the existing report to KunJeong and describes the present audit as reproducing it, without attributing discovery to the user.

`case-study.before.tex` preserves the exact pre-edit file. Removing only the new insertion reproduces it byte for byte. `case-study.diff` records the addition. `verification.json` verifies the counts, prior text preservation, all 32 other preexisting tracked modifications, and a clean PDF build. The historical audit's initial-preservation baseline predates this newly authorized paper edit; it was not overwritten. This follow-up verification records the before/after hash of the intentionally changed paper file.

`issue-search.json` records all-state retrieval of 201 issue titles/bodies and a comments-inclusive exact-symbol search. `issue-480.json` preserves the matched issue and maintainer comment. `build-status.json` and `latexmk.log` record the tmux build. The rendered paper is `paper/build/main.pdf`.

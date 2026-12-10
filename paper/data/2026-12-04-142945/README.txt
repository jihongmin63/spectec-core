Reporting snapshot: 2026-12-04T14:29:45+09:00 (KST).
Source run: sweeps/termination-full-30m-20261125-153402
Progress publication: 2026-12-04T14:29:33+09:00. State: running.
Recorded: 5622/6120; unrecorded: 498.
termination.tsv is an intact copy of the consolidated results.tsv.
Progress counters agree per tool and outcome; the result bytes were stable around capture.
The archived definitions, manifest, tool artifacts, translator, and specification hashes were verified.
No experiment was launched, stopped, resumed, or changed. Earlier snapshots remain intact.
NO is not inferred from TIMEOUT or MAYBE. No source-definition regrouping is performed.
Figs. 3--6 and their tables use this same cutoff. Figs. 1--2 contain no sweep measurements.
Fig. 3 uses checker seconds; Fig. 5 uses the shortest wall_seconds for the selected best verdict.
Recorded YES values beyond the checker limit stay in verdict counts but not earlier-time curves.
Fig. 5 combines all definitions with priority YES > NO > MAYBE > TIMEOUT > RESOURCE_LIMIT > ERROR > DEGENERATE.
Each definition has one point; its selected tool and duration remain in best-outcome.tsv.
Fig. 6 uses every recorded wall_seconds value in six checker panels, combining functions and relations.
Missing pairs are omitted, not assigned a timeout or a duration. All observed outcomes remain distinct.
tool-proof-differences.json records set comparisons; proof-membership.tsv retains each definition's YES membership.
An exclusive YES means no other recorded YES at this cutoff; four checker sweeps remain incomplete.
Size is the dependency-inclusive CTRS slice rule count before unraveling.
The 30-minute CRC experiment has no new result set in this sweep; its paper placeholders are retained.
Regenerate all derived figures and tables (from the repository root):
  TZ=Asia/Seoul python3 paper/scripts/render_measurements.py --data paper/data/2026-12-04-142945
  TZ=Asia/Seoul python3 paper/scripts/render_verdict_matrix.py --data paper/data/2026-12-04-142945
  TZ=Asia/Seoul python3 paper/scripts/render_best_outcome.py --data paper/data/2026-12-04-142945
  TZ=Asia/Seoul python3 paper/scripts/render_tool_outcomes.py --data paper/data/2026-12-04-142945
  make -C paper

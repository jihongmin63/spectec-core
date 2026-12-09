Section 4.3 reporting snapshot (2026-12-04, KST)

Source: sweeps/termination-full-30m-20261125-153402/
Cutoff: 2026-12-04T10:21:19+09:00.
Progress publication: 2026-12-04T10:21:06+09:00.
termination.tsv is an intact copy of the consolidated results.tsv:
5,462 recorded outcomes out of 6,120 definition/checker pairs (89.2%).
Functions: 4,124/4,770; relations: 1,338/1,350; unrecorded: 658.
The run was active at capture. This update did not launch, stop, or change it.
No standalone reruns or results from other experiments were merged.
All Section 4.3 termination tables, curves, and verdict figures use this cutoff.
The earlier December 2 and December 3 snapshots are retained unchanged.

Outcomes: YES 3,135; MAYBE 731; TIMEOUT 1,437; RESOURCE_LIMIT 146;
ERROR 7; DEGENERATE 6; NO 0; HARNESS_TIMEOUT 0.
NaTT++ and NTI have records for all 1,020 definitions; the other tools
remain incomplete. Union deduplicates definitions: 690/795 functions and
28/225 relations, or 718/1,020 overall. These prove the exported TRSs;
the correspondence obligation with current AL exports remains unresolved.
The current 30-minute CRC experiment has not run.

definitions.tsv retains every configured definition, its kind, and its
archived CTRS slice size before unraveling. Its order and sizes were checked
against the source config.json and symbols.tsv. metadata.json carries the
manifest revision, specification and executable hashes, and input digests.
The source manifest, specification files, and executable artifacts were
verified against these hashes at capture. progress.json is the matching
published progress record; live status after the cutoff belongs to the sweep.

Timing boundary:
Mint / $find_constructorDef_i is recorded as YES with seconds=1800.079.
Its raw.tsv and result.json agree; the archived checker stdout starts with
the global YES verdict. The elapsed time is not a timestamp of that line.
Outcome counts retain the result, while curves through 1,800 seconds exclude
it using the measured time, without clamping. Another checker proves this
definition within the limit, so the union remains 718. See the record at:
  tools/mint/jobs/0825/attempt-1796284486499733695/
under the source sweep. metadata.json records this exception explicitly.
Curves use checker elapsed time, excluding CLI preprocessing; they are not
independent shorter-budget runs. Union permits each tool its own budget.

Regenerate tables and curves from the repository root:
  TZ=Asia/Seoul python3 paper/scripts/render_measurements.py --data paper/data/2026-12-04

Verdict figures:
symbol-verdicts.tsv retains exact verdicts for every definition and checker;
the literal 미측정 means an unrecorded pair. verdict-counts.tsv separates
functions and relations. tool-counts.tsv aggregates both kinds for the
existing plot renderer. matrix-order.tsv records the shared column order.
figure-metadata.json records the figure and source-table hashes.
The figures group all recorded non-YES/MAYBE/NO outcomes, including TIMEOUT,
as Other; the termination table instead has a separate TIMEOUT column.

Recreate the plot renderer's input from this frozen data:
TZ=Asia/Seoul python3 - <<'PY'
import json, shutil
from pathlib import Path
data = Path('paper/data/2026-12-04')
stage = Path('scratchpad/termination-paper-20261204/snapshot')
(stage / 'input').mkdir(parents=True, exist_ok=True)
meta = json.loads((data / 'metadata.json').read_text())
(stage / 'input/snapshot.json').write_text(json.dumps({'snapshot_kst': meta['cutoff']}) + '\n')
shutil.copyfile(data / 'symbol-verdicts.tsv', stage / 'symbols.tsv')
shutil.copyfile(data / 'tool-counts.tsv', stage / 'tool-counts.tsv')
PY
  TZ=Asia/Seoul python3 scratchpad/termination-analysis-20261203/plot_results.py --snapshot scratchpad/termination-paper-20261204/snapshot --out scratchpad/termination-paper-20261204/figures

The generated termination-figures.pdf is copied to
paper/figures/termination-verdicts-20261204.pdf (page 1: distributions;
page 2: all 6,120 definition/checker cells). Its rendered content is fixed;
PDF regeneration can change embedded timestamps and hence the byte digest.
The archived PDF remains available for comparison. The paper now builds
from native TikZ figures and frozen tables without scratchpad:
  make -C paper

The main text retains the proof-time curves (Fig. 3) and verdict distribution
(Fig. 4). Fig. 4 uses native TikZ bars; YES is teal, MAYBE ochre, Other gray,
and Pending white. NO is absent. Regenerate its bars and the archived matrix
from the frozen tables:
  TZ=Asia/Seoul python3 paper/scripts/render_verdict_matrix.py --data paper/data/2026-12-04
The renderer verifies source-table hashes, all cells against exact verdicts,
and per-checker counts before writing. The archived matrix retains all 6,120
cells, but is no longer included in the manuscript. The archived PDF and its hash in
figure-metadata.json describe the original rendering and remain unchanged.

Fig. 5 in Appendix A is now a native PGFPlots scatter combining all 795 functions
and 225 relations. Each definition contributes its best recorded result, selected
with priority YES > NO > MAYBE > TIMEOUT > RESOURCE_LIMIT > ERROR > DEGENERATE.
Within the selected verdict, the shortest wall_seconds determines the plotted
time and selected_tool. MAYBE and TIMEOUT both leave termination unproved;
the priority is only a display rule. Conflicting YES/NO records are rejected.
The selected counts are YES 718, MAYBE 289, TIMEOUT 12, DEGENERATE 1, NO 0.
Every definition has at least one record; 658 checker/definition pairs are pending.

The x coordinate is log10(1 + dependency-inclusive CTRS slice rule count before
unraveling), retaining the zero-size empty input. The y axis uses wall_seconds
on a log scale, including preprocessing, for the selected run. It is not the
checker-only seconds used by Fig. 3 or the combined cost of all six tools.
Colors and shapes distinguish verdicts, with no split by checker or definition kind.
Exact overlaps retain one plotted coordinate per definition, without jitter or binning.

Regenerate Fig. 5's auditable selections and coordinates:
  TZ=Asia/Seoul python3 paper/scripts/render_best_outcome.py --data paper/data/2026-12-04
The renderer verifies the definitions.tsv and termination.tsv hashes and writes
best-outcome.tsv (including the selected checker and time) and best-outcome-points.tex.
Its layout is paper/figures/termination-best-outcome.tex. Both current figures reuse
pipeline-hierarchy-style.tex's palette and build without running Python.

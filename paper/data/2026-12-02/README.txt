Chapter 4 reporting snapshot (2026-12-02, KST)

Source: sweeps/termination-full-30m-20261125-153402/
Reporting cutoff: 2026-12-02T16:13:40+09:00 (consolidated report).
termination.tsv is an intact copy of results.tsv: 4,436 rows out of 6,120
configured definition/checker pairs. It is an incomplete experiment.
definitions.tsv contains every configured definition, its kind, and the
archived symbols.tsv CTRS slice size. No new checker execution was performed.

The reporting boundary is the consolidated TSV; raw files from other attempts
are not merged into it. Unrecorded pairs are neither TIMEOUT nor ERROR. Disk
exhaustion interrupted the experiment around 15:47 KST. It resumed independently
during preparation of this paper update; the snapshot captures its subsequent
consolidated state at 16:13 KST. This update did not launch or modify the sweep.

metadata.json records source hashes, the run manifest's repository revision,
checker and translator artifact hashes, and the archived specification's
file hashes. The specification digest hashes sorted relative file names and
their SHA-256 hashes as documented there. The November 14 translator predates
the AL entry migration; equivalence with the current AL exports is unresolved
for this particular snapshot.

Regenerate tables and curves from the repository root:
  TZ=Asia/Seoul python3 paper/scripts/render_measurements.py
Then build the paper:
  make -C paper

The renderer checks input hashes, unique definition/checker pairs, the fixed
population, the cutoff, outcome categories, and the successful timing range.
Tables use counts over the complete function/relation populations, and Union
deduplicates definitions. Curves use seconds (checker elapsed time, excluding
CLI preprocessing), cumulative proof completions, and each definition's
earliest successful time for Union. They are not independent shorter runs.
Sizes are CTRS rule counts before unraveling, not solver-input TRS sizes.

Historical confluence counts come from the tracked verification.md:
262/650 recorded, CRC YES 225, TIMEOUT 37, unmeasured 388; effective budget
approximately 300 seconds, older specification. They are separate from the
current 1,020-definition population and are not side-condition-qualified
confluence proofs. There are no current 30-minute CRC results.

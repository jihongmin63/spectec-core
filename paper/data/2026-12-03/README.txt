Chapter 4 supplementary figure snapshot (2026-12-03, KST)

Cutoff: 2026-12-03T16:29:51+09:00.
Source: sweeps/termination-full-30m-20261125-153402/.
The selected consolidated results contain 4,765 of 6,120 pairs.
No checker, Maude execution, or experiment rerun was performed.

This is a later snapshot than data/2026-12-02/. The existing tables and
proof-time curves still use December 2; the two added verdict figures use
December 3 and explicitly state this boundary in the text and captions.

symbol-verdicts.tsv: all 1,020 definitions and all six selected verdicts.
verdict-counts.tsv: twelve kind/checker distributions.
matrix-order.tsv: the matrix column index for each definition within its kind.
figure-metadata.json: source cutoff, counts, interpretation, and hashes.
The copied TSVs use LF line endings; symbol-verdicts.tsv quotes its fields
to preserve empty fields without trailing whitespace. Parsed values are
identical to the frozen source tables.

figures/termination-verdicts-20261203.pdf has two pages:
  1. Verdict distributions over the full function/relation populations.
  2. All 6,120 definition/checker cells, with one definition per column.
Other combines every recorded result except YES/MAYBE/NO, including TIMEOUT.
Pending means no selected published result; it is not a checker verdict.
The earlier December 2 table uses a separate TIMEOUT column, so its Other
category must not be compared directly without regrouping.

The original SVG/PNG figures and offline symbol browser are retained in
scratchpad/termination-analysis-20261203/figures/.
Recreate them with:
  TZ=Asia/Seoul python3 scratchpad/termination-analysis-20261203/plot_results.py
The renderer reads the fixed scratchpad snapshot and does not write to the
sweep. The paper embeds the copied PDF and needs no scratchpad at build time.

Build from the repository root:
  make -C paper

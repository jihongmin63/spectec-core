Historical MFE CRC results for Section 4.3.2
===========================================

This is a separate experiment from data/2026-12-05-143657's termination run.
The source notes identify measurement revision 43ed519d. The results were
archived in commit 068ce8c7 on 2026-08-11. Full hashes are in metadata.json.

Raw inputs (copied byte-for-byte from the repository root):
- crc_after_cap.tsv: 262 rows, no header; symbol, CRC, coherence, elapsed.
  CRC counts: YES 225, TIMEOUT 37. No MAYBE or NO in this selected run.
- sizes.tsv: historical list of 650 definitions, no header; rule count, symbol.
  Only symbol names are used here. Its earlier rule counts are not used to
  describe the later measurement surface. All names match verification.md.

Selection: union of 225 earlier CRC YES definitions and 40 affected definitions,
giving 262 unique targets. This is a regression-oriented selection, not a random
sample. Results from crc_sweep.tsv or crc_normalized.tsv are not merged into it.
The unrecorded 388 definitions have no result in this selected measurement.

The historical command used --timeout 60, but the then-current single deadline
also included 240 seconds of MFE load allowance: effective total about 300 s.
The later bccc26d9 revision separated loading and checking. The source notes
also document workload effects on the elapsed times. These times are preserved
in the raw input but not used for coverage curves or size--time plots.

Sources: verification.md (confluence measurement basis and summary), and
sweeps/RESULTS-2026-08-07.md, sections "CRC 262개" and "2026-08-12".
CRC YES is reported as a checker outcome, not as a completed confluence proof:
side conditions and correspondence with the current AL pipeline remain open.

Regenerate from paper/:
  TZ=Asia/Seoul python3 scripts/render_confluence_figures.py

Generated files:
- definition-outcomes.tsv: all 650 names, kind, and CRC verdict / Unrecorded.
  A leading $ identifies a function (498); other names are relations (152).
- outcome-summary.json: exact counts by kind, with explicit zero MAYBE and NO.
- outcome-data.tex: stacked-bar inputs for figures/confluence-outcomes.tex.

Each bar's denominator is the full population of its kind. In total 225/650
(34.6%) have CRC YES; measured-only success (225/262) is not reported as full
coverage. Functions: 219 YES, 33 TIMEOUT, 246 unrecorded. Relations: 6 YES,
4 TIMEOUT, 142 unrecorded. No checker or new measurement is run by this script.

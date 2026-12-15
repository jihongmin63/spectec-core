P4 evaluation reporting snapshot, 2026-12-14 (KST).

Rebuild from the repository root:
  python3 -B paper/scripts/assemble_evaluation.py
  make -C paper
  python3 -m unittest discover -s paper/scripts -p 'test_*.py'

The assembler reads frozen inputs/ copies on subsequent executions. It does
not refresh them from running experiments. inputs/sources.json records each
source path and SHA-256. Original historical snapshots and running experiments
are unchanged. The paper uses termination/ and confluence/ from this directory.

Termination: 6120 unique definition/checker pairs; reporting scope 868
definitions, 5208 pairs. The 672 changed-input pairs supersede their historical
rows (Part A source commit a67b6f905aa099e7d6ab83468e01d17876413d31 plus Part B).
Definition sizes come from changeset.tsv's slice_rules_new. One completed
unchanged-input repair is also included; the other 13 repairs were pending
at capture. Completion of that supplementary set does not automatically change
this snapshot. inputs/repair-status.txt records the capture state.
NaTT in Part A was rebuilt from provenance source (e007995e rather than
historical da1e2caa); all 67 verdicts agree. This provenance is retained in
inputs/comparison-summary.json and termination/metadata.json.

Confluence: 766 distinct direct CRC checks covering 868 definitions. The
selection retains 376 unchanged checks and 390 corrected checks. Extern-dependent
members and the empty relation are excluded before reporting. Corrected job
records were checked against their CLI rows and memory-monitor records.
inputs/crc-pending-pairs.tsv preserves the 303 pending pairs printed by MFE for
93 MAYBE checks, including source log hashes; no manual nonconfluence diagnosis
is inferred from these pairs.

Reporting rule: peak RSS >= 32 * 2**30 bytes is MEMORY_LIMIT, taking precedence
over the checker outcome. A recorded memory-monitor cancellation is also
MEMORY_LIMIT, including early host-memory cancellations below that threshold.
Raw records retain their original RESOURCE_LIMIT labels; reported records
retain them in recorded_verdict. This is an outcome classification, not a claim
that every process was stopped exactly at 32 GiB. Seconds are the recorded
checker time, not a reconstructed time of crossing the memory threshold.

Frozen reported scope: termination YES 3564, MAYBE 536, TIMEOUT 1014,
MEMORY_LIMIT 90, ERROR 4 (5208 pairs). Union proof coverage is 716/868.
CRC: YES 302, MAYBE 96, TIMEOUT 465, MEMORY_LIMIT 5 (868 definitions).
CRC successes do not by themselves establish global confluence.

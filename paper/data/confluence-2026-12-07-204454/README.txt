MFE CRC snapshot for Section 4.3.2: 2026-12-07T20:44:54+09:00 (KST).
Source run: sweeps/confluence-full-30m-20261205-153147 (started 2026-12-06T13:45:05+09:00, state running).
Progress publication: 2026-12-07T20:44:43+09:00.
Recorded: 228/828 distinct slices, covering 357/1020 definitions.
The population, specification, and translator equal the termination snapshot paper/data/2026-12-06-134552 (hashes checked); every manifest hash was checked.
Definitions with byte-identical analysis slices share one check (groups.json);
each recorded job was checked against its CLI rows: one measured row, the others copies.
confluence.tsv, progress.json, groups.json, config.json are intact copies from the run;
jobs.tsv adds each job's normalization strategy, ChC verdict, and group size from result.json.
Jobs requeued by the memory monitor have no verdict and remain pending.
The capture did not launch, stop, resume, or change any experiment.
Regenerate the figure inputs (from the repository root):
  TZ=Asia/Seoul python3 paper/scripts/render_confluence_figures.py --data paper/data/confluence-2026-12-07-204454
original-recheck/: the original-slice CRC verdict (MAYBE) of the one retried YES,
re-measured on 2026-12-07 at 20:58 KST; render_confluence_figures.py uses it (decision D3).

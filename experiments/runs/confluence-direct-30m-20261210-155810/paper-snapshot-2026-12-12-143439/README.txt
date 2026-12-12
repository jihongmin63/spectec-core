MFE CRC snapshot for Section 4.3.2: 2026-12-12T14:34:39+09:00 (KST).
Source run: sweeps/confluence-direct-30m-20261210-155810 (started 2026-12-10T16:27:32+09:00, state complete).
Progress publication: 2026-12-12T07:25:04+09:00.
Recorded: 828/828 distinct slices, covering 1020/1020 definitions.
The population and specification equal the termination snapshot paper/data/2026-12-06-134552 (hashes checked); every manifest hash was checked.
Translator e97b44fc8aea differs from the termination run's 146fa693e0a0 (metadata.json).
Normalization: direct -- none: each distinct slice is checked once by CRC and ChC as translated (direct CRC); no normalization retries.
Definitions with byte-identical analysis slices share one check (groups.json);
each recorded job was checked against its CLI rows: one measured row, the others copies.
confluence.tsv, progress.json, groups.json, config.json are intact copies from the run;
jobs.tsv adds each job's normalization strategy, ChC verdict, and group size from result.json.
Jobs requeued by the memory monitor have no verdict and remain pending.
The capture did not launch, stop, resume, or change any experiment.
Regenerate the figure inputs (from the repository root):
  TZ=Asia/Seoul python3 paper/scripts/render_confluence_figures.py --data paper/data/confluence-2026-12-12-143439

# Independent Claude translation-gap audit

Requested by the user on 2026-12-15 to find additional missing or incorrect translations, beyond the fifteen builtin additions. This explicit request authorizes sending the selected source/evidence copy to Claude for this review; it supersedes the earlier no-Claude-transfer instruction only for this audit.

- tmux: `translation-audit-opus55-20261215`
- Started: 2026-12-15 16:04:43 KST (07:04:43 UTC).
- Model requested and observed in the live session: `claude-opus-5-5`.
- Effort option: `--effort max`, accepted by Claude Code 2.1.346. This records configuration, not an independently observable amount of internal reasoning.
- Tools observed in session initialization: `Glob`, `Grep`, `Read` only; permission mode `dontAsk`, restricted/safe modes, no MCP servers, no subagents.
- Input: isolated `input/` copy, 598 source/evidence files, including untracked new implementations and pinned upstream contract excerpts. Exact paths and hashes are in `input-manifest.json`.
- Scope: source-to-rewrite translation, helper coverage, type/alias/opaque handling, specialization and dependency slices, Analysis/Native semantics, downstream Maude and termination encodings, and meaningful regression checks.

The current termination/CRC measurement queues continue separately. Claude cannot edit their inputs or the original checkout. This pass performs static inspection; proposed runtime reproductions must be marked NOT RUN. It must distinguish known issues, new defects, patch regressions and unresolved contracts.

## Files

- `prompt.md`: complete review request and evidence standards.
- `command.json`: exact Claude invocation.
- `status.json`: live state, observed model and tool-call count.
- `driver.log`, `stderr.log`, `events.jsonl`: execution and public response/tool events; thinking blocks are filtered from the saved stream.
- `report.md`: final report, created only when Claude returns a non-error result.
- `result.json`: final CLI result metadata, when available.
- `probe.json`: successful model availability probe, performed before any code transfer.

Attach while running with `tmux attach -t translation-audit-opus55-20261215`. All logs remain when the tmux session exits. A successful CLI result means the reviewer finished its report; it does not establish that findings have been reproduced, fixed, or accepted.

#!/usr/bin/env python3
"""Read the completed sweep; write separate diagnosis artifacts, never sweep rows.

Run from any directory: TZ=Asia/Seoul python3 path/to/audit.py
No checker is invoked. Only the attempt selected by each result.json is audited.
"""
import collections
import csv
import datetime
import gzip
import hashlib
import json
from pathlib import Path
from zoneinfo import ZoneInfo

DEST = Path(__file__).resolve().parent
ROOT = DEST.parents[2]
SNAPSHOT = ROOT / "paper/data/2026-12-06-134552"
META = json.loads((SNAPSHOT / "metadata.json").read_text())
RUN = ROOT / META["run"]


def sha(path):
    return hashlib.sha256(path.read_bytes()).hexdigest()


def tsv(path):
    with path.open() as stream:
        return list(csv.DictReader(stream, delimiter="\t"))


def write_tsv(name, fields, rows):
    with (DEST / name).open("w") as stream:
        writer = csv.DictWriter(stream, fieldnames=fields, delimiter="\t")
        writer.writeheader()
        writer.writerows(rows)


rows = tsv(SNAPSHOT / "termination.tsv")
definitions = tsv(SNAPSHOT / "definitions.tsv")
assert sha(SNAPSHOT / "termination.tsv") == META["results_sha256"]
assert sha(SNAPSHOT / "definitions.tsv") == META["definitions_sha256"]
assert sha(RUN / "results.tsv") == META["results_sha256"]
assert len(rows) == len({(r["symbol"], r["tool"]) for r in rows}) == 6120
assert len(definitions) == len({d["symbol"] for d in definitions}) == 1020
for entry in META["spec_files"]:
    assert sha(RUN / "spec" / entry["path"]) == entry["sha256"]
assert sha(ROOT / META["artifacts"]["translator"]["path"]) == META["artifacts"]["translator"]["sha256"]

yes = {r["symbol"] for r in rows if r["verdict"] == "YES"}
eligible = [d for d in definitions if d["symbol"] not in yes and int(d["ctrs_rules"]) > 0]
selected = sorted((d for d in eligible if d["kind"] == "function"),
                  key=lambda d: (int(d["ctrs_rules"]), d["symbol"]))[:14]
selected_names = {d["symbol"] for d in selected}
write_tsv("selected-definitions.tsv", list(definitions[0]), selected)
write_tsv("selected-outcomes.tsv", list(rows[0]),
          [r for r in rows if r["symbol"] in selected_names])
write_tsv("remaining-definitions.tsv", list(definitions[0]),
          [d for d in eligible if d["symbol"] not in selected_names])

index = {(r["symbol"], r["tool"]): r for r in rows}
audit = []
errors = []
matched = set()
for result_path in sorted((RUN / "tools").glob("*/jobs/*/result.json")):
    result = json.loads(result_path.read_text())
    key = (result["symbol"], result["tool"])
    if key not in index:
        continue
    assert result["verdict"] == index[key]["verdict"], key
    if result["seconds"] is None:
        assert index[key]["seconds"] == "None", key
    else:
        assert float(result["seconds"]) == float(index[key]["seconds"]), key
    assert key not in matched, key
    matched.add(key)
    flags = set()
    evidence = []
    for logfile in sorted((RUN / result["attempt"] / "proofs").rglob("*.stderr*")):
        opener = gzip.open if logfile.suffix == ".gz" else open
        with opener(logfile, "rt", errors="replace") as stream:
            text = stream.read()
        hits = []
        for flag, needle in [("missing_yices", 'Cannot run program "yices"'),
                             ("java_heap_or_other_oom", "OutOfMemory"),
                             ("stack_overflow", "StackOverflow")]:
            if needle in text:
                flags.add(flag)
                hits.append(next(line for line in text.splitlines() if needle in line))
        if hits:
            evidence.append({"path": str(logfile.relative_to(ROOT)), "lines": hits})
    if flags:
        audit.append({"symbol": key[0], "tool": key[1], "verdict": result["verdict"],
                      "flags": sorted(flags), "evidence": evidence,
                      "result": str(result_path.relative_to(ROOT))})
    if result["verdict"] == "ERROR":
        errors.append({"symbol": key[0], "tool": key[1], "detail": result["detail"],
                       "result": str(result_path.relative_to(ROOT))})
assert len(matched) == 6120, len(matched)

warnings = collections.defaultdict(collections.Counter)
for entry in audit:
    for flag in entry["flags"]:
        warnings[entry["tool"] + ":" + flag][entry["verdict"]] += 1

summary = {
    "generated_at": datetime.datetime.now(ZoneInfo("Asia/Seoul")).isoformat(timespec="seconds"),
    "snapshot": str(SNAPSHOT.relative_to(ROOT)), "run": str(RUN.relative_to(ROOT)),
    "results_sha256": META["results_sha256"],
    "rows": len(rows), "definitions": len(definitions), "matched_job_results": len(matched),
    "outcomes": dict(collections.Counter(r["verdict"] for r in rows)),
    "union_yes": len(yes),
    "union_yes_by_kind": dict(collections.Counter(d["kind"] for d in definitions if d["symbol"] in yes)),
    "nonempty_unproved_by_kind": dict(collections.Counter(d["kind"] for d in eligible)),
    "selected": len(selected), "remaining_nonempty": len(eligible) - len(selected),
    "log_flags_by_tool_and_verdict": {k: dict(v) for k, v in warnings.items()},
    "log_flagged_runs": len(audit),
    "error_records": errors,
    "notes": ["Log flags overlap and do not replace recorded checker outcomes.",
              "No correction of coverage is inferred from a missing solver or internal OOM.",
              "The 14 selected entries include two instances of source repeat_, hence 13 source definitions."]
}
(DEST / "summary.json").write_text(json.dumps(summary, ensure_ascii=False, indent=2) + "\n")
(DEST / "log-audit.json").write_text(json.dumps(audit, ensure_ascii=False, indent=2) + "\n")
print(json.dumps(summary, ensure_ascii=False, indent=2))

#!/usr/bin/env python3
"""Audit the complete recorded verdict matrix without invoking a checker.

Run with TZ=Asia/Seoul. Population tables are selection evidence, not
source-level diagnoses or evidence of a specification defect.
"""

import collections
import csv
import datetime
import hashlib
import json
from pathlib import Path
from zoneinfo import ZoneInfo

DEST = Path(__file__).resolve().parent
ROOT = DEST.parents[2]
SNAPSHOT = ROOT / "paper/data/2026-12-06-134552"
TOOLS = ("aprove", "natt", "nattpp", "muterm", "nti", "mint")


def sha(path):
    return hashlib.sha256(path.read_bytes()).hexdigest()


def read_tsv(path):
    with path.open() as stream:
        return list(csv.DictReader(stream, delimiter="\t"))


metadata = json.loads((SNAPSHOT / "metadata.json").read_text())
run = ROOT / metadata["run"]
assert sha(SNAPSHOT / "termination.tsv") == metadata["results_sha256"]
assert sha(SNAPSHOT / "definitions.tsv") == metadata["definitions_sha256"]
assert sha(run / "results.tsv") == metadata["results_sha256"]
rows = read_tsv(SNAPSHOT / "termination.tsv")
definitions = read_tsv(SNAPSHOT / "definitions.tsv")
matrix = {d["symbol"]: {} for d in definitions}
assert len(matrix) == len(definitions) == 1020
index = {}
for row in rows:
    key = (row["symbol"], row["tool"])
    assert key not in index, key
    index[key] = row
    matrix[row["symbol"]][row["tool"]] = row["verdict"]
assert len(index) == len(rows) == 6120
assert all(set(values) == set(TOOLS) for values in matrix.values())

matched = set()
for path in sorted((run / "tools").glob("*/jobs/*/result.json")):
    result = json.loads(path.read_text())
    key = (result["symbol"], result["tool"])
    if key not in index:
        continue
    assert key not in matched, key
    assert result["verdict"] == index[key]["verdict"], key
    recorded = index[key]["seconds"]
    assert (recorded == "None" if result["seconds"] is None
            else float(recorded) == float(result["seconds"])), key
    matched.add(key)
assert matched == set(index)

criteria = {
    "all_six_maybe": lambda v: all(x == "MAYBE" for x in v.values()),
    "five_maybe_muterm_timeout": lambda v: v["muterm"] == "TIMEOUT"
        and all(v[t] == "MAYBE" for t in TOOLS if t != "muterm"),
    "no_yes_with_maybe": lambda v: "YES" not in v.values()
        and "MAYBE" in v.values(),
    "any_maybe": lambda v: "MAYBE" in v.values(),
}
populations = {}
for name, predicate in criteria.items():
    selected = sorted(
        (d for d in definitions if predicate(matrix[d["symbol"]])),
        key=lambda d: (int(d["ctrs_rules"]), d["symbol"]),
    )
    fields = list(definitions[0]) + list(TOOLS)
    with (DEST / f"{name}.tsv").open("w") as stream:
        writer = csv.DictWriter(stream, fieldnames=fields, delimiter="\t")
        writer.writeheader()
        for definition in selected:
            writer.writerow({**definition, **matrix[definition["symbol"]]})
    populations[name] = {
        "definitions": len(selected),
        "by_kind": dict(collections.Counter(d["kind"] for d in selected)),
        "table": f"{name}.tsv",
    }

summary = {
    "generated_at": datetime.datetime.now(ZoneInfo("Asia/Seoul")).isoformat(timespec="seconds"),
    "snapshot": str(SNAPSHOT.relative_to(ROOT)),
    "results_sha256": metadata["results_sha256"],
    "definitions_sha256": metadata["definitions_sha256"],
    "definitions": len(matrix),
    "rows": len(rows),
    "matched_final_job_results": len(matched),
    "per_tool": {
        tool: dict(collections.Counter(v[tool] for v in matrix.values()))
        for tool in TOOLS
    },
    "populations": populations,
    "notes": [
        "MAYBE is a recorded checker verdict; TIMEOUT and execution failures remain distinct.",
        "All-six-MAYBE selection is empty because MU-TERM recorded no MAYBE verdict.",
        "These population audits do not constitute source-level diagnosis of the nonempty alternatives.",
        "No historical defect or patch is counted as a discovery of this measurement.",
    ],
}
(DEST / "summary.json").write_text(json.dumps(summary, indent=2) + "\n")
print(json.dumps(summary, indent=2))

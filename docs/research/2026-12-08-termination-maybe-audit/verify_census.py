#!/usr/bin/env python3
"""Check complete source-clause coverage and assemble the 289-definition ledger.

Anchors and clause counts are checked mechanically. The recorded source
arguments remain manual reviews, not machine-checked termination proofs.
"""
import collections
import csv
import datetime
import hashlib
import json
from pathlib import Path
import re
from zoneinfo import ZoneInfo

DEST = Path(__file__).resolve().parent
ROOT = DEST.parents[2]
SNAPSHOT = ROOT / "paper/data/2026-12-06-134552"
metadata = json.loads((SNAPSHOT / "metadata.json").read_text())
source = ROOT / metadata["run"] / "spec"
assert hashlib.sha256((SNAPSHOT / "termination.tsv").read_bytes()).hexdigest() == metadata["results_sha256"]
for entry in metadata["spec_files"]:
    assert hashlib.sha256((source / entry["path"]).read_bytes()).hexdigest() == entry["sha256"]

with (DEST / "no_yes_with_maybe.tsv").open() as stream:
    selected = {r["symbol"]: r for r in csv.DictReader(stream, delimiter="\t")}
tools = ("aprove", "natt", "nattpp", "muterm", "nti", "mint")
with (SNAPSHOT / "termination.tsv").open() as stream:
    raw = list(csv.DictReader(stream, delimiter="\t"))
verdicts = collections.defaultdict(dict)
for row in raw:
    verdicts[row["symbol"]][row["tool"]] = row["verdict"]
expected = {symbol for symbol, v in verdicts.items()
            if "YES" not in v.values() and "MAYBE" in v.values()}
assert set(selected) == expected and len(expected) == 289
for symbol, entry in selected.items():
    assert all(entry[tool] == verdicts[symbol][tool] for tool in tools)

clauses = collections.defaultdict(set)
source_lines = {}
for path in sorted(source.rglob("*.spectec")):
    relative = str(path.relative_to(ROOT))
    lines = path.read_text().splitlines()
    source_lines[relative] = lines
    for number, line in enumerate(lines, 1):
        match = (re.match(r"^\s*def\s+(\$[^\s(<]+)", line)
                 or re.match(r"^\s*rule\s+([^/\s:]+)", line))
        if match:
            clauses[match[1]].add(f"{relative}:{number}")

entries = []
findings = json.loads((DEST / "findings.json").read_text())
confirmed = collections.defaultdict(list)
for finding in findings["findings"]:
    for symbol in finding["symbols"]:
        assert finding["verdicts"][symbol] == verdicts[symbol]
        confirmed[symbol].append(finding["id"])
for check in findings["current_source_checks"]:
    for key in ("frozen", "current"):
        assert hashlib.sha256((ROOT / check[key]).read_bytes()).hexdigest() == check["sha256"]
for filename in ("functions.json", "static-relations.json", "runtime-relations.json"):
    entries.extend(json.loads((DEST / filename).read_text()))
assert len(entries) == len({e["symbol"] for e in entries}) == len(expected)
assert {e["symbol"] for e in entries} == expected
for entry in entries:
    symbol = entry.get("source_symbol", entry["symbol"])
    assert entry["inspected_clauses"] == len(clauses[symbol]), entry["symbol"]
    assert clauses[symbol] <= set(entry["source_locations"]), entry["symbol"]
    for anchor in entry["source_locations"]:
        path, number = anchor.rsplit(":", 1)
        assert 1 <= int(number) <= len(source_lines[path]), anchor
    assert entry["diagnosis"] and entry["limitations"], entry["symbol"]
    entry["kind"] = selected[entry["symbol"]]["kind"]
    entry["ctrs_rules"] = int(selected[entry["symbol"]]["ctrs_rules"])
    entry["verdicts"] = verdicts[entry["symbol"]]
    entry["confirmed_findings"] = confirmed.get(entry["symbol"], [])
    if entry["confirmed_findings"]:
        entry["initial_review_classification"] = entry["classification"]
        entry["classification"] = "confirmed_source_clause_defect"
        entry["patch_status"] = "Unpatched in frozen and current local source; upstream status not checked."

entries.sort(key=lambda e: (e["ctrs_rules"], e["symbol"]))
record = {
    "generated_at": datetime.datetime.now(ZoneInfo("Asia/Seoul")).isoformat(timespec="seconds"),
    "selection": "No checker YES and at least one checker MAYBE in the final frozen matrix.",
    "results_sha256": metadata["results_sha256"],
    "source_files_hash_verified": len(metadata["spec_files"]),
    "definitions": len(entries),
    "by_kind": dict(collections.Counter(e["kind"] for e in entries)),
    "source_clause_instances": sum(e["inspected_clauses"] for e in entries),
    "source_definitions": len({e.get("source_symbol", e["symbol"]) for e in entries}),
    "review_classifications": dict(collections.Counter(e["classification"] for e in entries)),
    "notes": [
        "Classification describes the inspected root, not an all-input proof for its dependency closure.",
        "finite_composition does not assert that every called function terminates or is correct.",
        "Potential defects are separated from confirmed witnesses in findings.json.",
        "No-witness observations and domain-dependent arguments do not prove absence of bugs.",
    ],
    "entries": entries,
}
(DEST / "census.json").write_text(json.dumps(record, ensure_ascii=False, indent=2) + "\n")
fields = ("symbol", "kind", "ctrs_rules", "inspected_clauses", "classification",
          "diagnosis", "confirmed_findings", "patch_status", "source_locations")
with (DEST / "census.tsv").open("w") as stream:
    writer = csv.DictWriter(stream, fieldnames=list(fields) + list(tools), delimiter="\t")
    writer.writeheader()
    for entry in entries:
        row = {key: entry[key] for key in fields}
        row["source_locations"] = "; ".join(row["source_locations"])
        row["confirmed_findings"] = "; ".join(row["confirmed_findings"])
        writer.writerow({**row, **entry["verdicts"]})
print(json.dumps({k: v for k, v in record.items() if k != "entries"}, ensure_ascii=False, indent=2))

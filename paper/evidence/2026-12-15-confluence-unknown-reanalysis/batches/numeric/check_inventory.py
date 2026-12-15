#!/usr/bin/env python3
"""Reproducible source-map, clause, and dependency inventory for numeric batch."""
import hashlib
import json
import pathlib
import re

root = pathlib.Path(__file__).resolve().parents[5]
base = pathlib.Path(__file__).resolve().parent
outer = base.parents[1]
assignment = json.loads((outer / "assignments/numeric.json").read_text())
old = {r["representative"]: r for r in json.loads(
    (root / "paper/evidence/2026-12-15-confluence-audit/group-results.json").read_text())}
graph = json.loads((outer / "dependency-graph.json").read_text())
closure = {r["representative"]: r for r in graph["targets"]}
rows = []
for group in assignment:
    members = []
    for member in group["members"]:
        sym = member["symbol"]
        source = group["source_maps"][sym]
        path = root / source["source"]["path"]
        line = source["source"]["line"]
        text = path.read_text().splitlines()
        declared = source["source_symbol"]
        candidates = [(i + 1, t) for i, t in enumerate(text)
                      if re.match(r"^def\s+" + re.escape(declared) + r"\s*\(", t)]
        assert candidates and any(i == line for i, _ in candidates), (sym, line, candidates)
        assert member["representative"] == group["representative"]
        members.append({"symbol": sym, "source_symbol": declared,
                        "source": f"{path.relative_to(root)}:{line}",
                        "definition_starts": [i for i, _ in candidates],
                        "source_sha256": hashlib.sha256(path.read_bytes()).hexdigest(),
                        "mapping_verified": True})
    deps = closure[group["representative"]]
    rows.append({"representative": group["representative"], "members": members,
                 "builtin_paths": deps["builtin_paths"],
                 "reachable_symbols": deps["reachable_symbols"],
                 "prior_verdict": old[group["representative"]]["verdict"],
                 "prior_reason": old[group["representative"]]["reason"]})
assert len(rows) == 24 and sum(map(lambda r: len(r["members"]), rows)) == 27
(base / "inventory.json").write_text(json.dumps(rows, indent=2) + "\n")
print(f"validated {len(rows)} groups and {sum(len(r['members']) for r in rows)} member mappings")
print("all source maps point to actual original definition starts")

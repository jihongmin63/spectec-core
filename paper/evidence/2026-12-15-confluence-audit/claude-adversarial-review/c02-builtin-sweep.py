#!/usr/bin/env python3
"""Audit explicit source-function builtin closure of every assembled TRUE group."""
import json
import re
from collections import defaultdict, deque
from pathlib import Path

HERE = Path(__file__).resolve().parent
ROOT = HERE.parents[3]
SPEC = ROOT / "sweeps/remeasure-69145b19/spec-69145b19"
ASSIGN = ROOT / "paper/evidence/2026-12-15-confluence-audit/batches"
ROWS = ROOT / "paper/evidence/2026-12-15-confluence-audit/group-results.json"
CALL = re.compile(r"\$[A-Za-z][A-Za-z0-9_']*")
DEF = re.compile(r"^def\s+(\$[A-Za-z][A-Za-z0-9_']*)")
BUILTIN = re.compile(r"^builtin\s+dec\s+(\$[A-Za-z][A-Za-z0-9_']*)")
BOUNDARY = re.compile(r"^(?:def|dec|builtin\s+dec|syntax|rule|;;)")

defs, builtins = defaultdict(set), set()
for path in SPEC.rglob("*.spectec"):
    lines = path.read_text().splitlines()
    for i, line in enumerate(lines):
        if m := BUILTIN.match(line):
            builtins.add(m.group(1))
        if not (m := DEF.match(line)):
            continue
        j = i + 1
        while j < len(lines) and not BOUNDARY.match(lines[j]):
            j += 1
        calls = set(CALL.findall(" ".join(lines[i:j])))
        calls.discard(m.group(1))
        defs[m.group(1)].update(calls)

assign = {}
for path in ASSIGN.glob("batch-*/assignment.json"):
    for group in json.loads(path.read_text()):
        assign[group["representative"]] = sorted({
            member["source_symbol"] for member in group["source_maps"].values()
        })

result = []
for row in json.loads(ROWS.read_text()):
    if row["verdict"] != "TRUE":
        continue
    rep = row["representative"]
    roots = assign[rep]
    queue = deque((root, [root]) for root in roots)
    seen, reached, missing = set(), {}, set()
    while queue:
        symbol, path = queue.popleft()
        if symbol in seen:
            continue
        seen.add(symbol)
        if symbol not in defs:
            missing.add(symbol)
            continue
        for callee in sorted(defs[symbol]):
            if callee in builtins:
                reached.setdefault(callee, path + [callee])
            elif callee in defs:
                queue.append((callee, path + [callee]))
            else:
                missing.add(callee)
    result.append({"representative": rep, "roots": roots,
                   "reachable_builtins": reached,
                   "unclassified_called_symbols": sorted(missing)})

assert len(result) == sum(r["verdict"] == "TRUE" for r in json.loads(ROWS.read_text()))
assert not any(r["unclassified_called_symbols"] for r in result)
out = {"scope": "Explicit $function calls in original source definitions, recursively followed from every assembled TRUE representative; primitive expression operations are checked separately in C07.",
       "true_roots": len(result),
       "roots_with_reachable_builtins": sum(bool(r["reachable_builtins"]) for r in result),
       "rows": result}
(HERE / "c02-builtin-sweep.json").write_text(json.dumps(out, indent=2) + "\n")
print(f"{out['true_roots']} TRUE roots; {out['roots_with_reachable_builtins']} with explicit builtin dependencies")
for row in result:
    if row["reachable_builtins"]:
        print(row["representative"], row["reachable_builtins"])

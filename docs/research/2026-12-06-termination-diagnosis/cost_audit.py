#!/usr/bin/env python3
"""Summarize recorded costs and exported slices, without running checkers.

Times are the selected final attempts' reported checker seconds. Their sum
is neither CPU time nor sweep wall time and excludes discarded attempts.
The symbol graph below is a syntactic call graph, NOT a dependency-pair graph.
"""
import collections
import csv
import datetime
import hashlib
import json
import math
import re
import statistics
from pathlib import Path
from zoneinfo import ZoneInfo

DEST = Path(__file__).resolve().parent
ROOT = DEST.parents[2]
SNAPSHOT = ROOT / "paper/data/2026-12-06-134552"


def tsv(path):
    with path.open() as stream:
        return list(csv.DictReader(stream, delimiter="\t"))


def stats(values):
    values = sorted(values)
    return {
        "count": len(values),
        "median_seconds": statistics.median(values) if values else None,
        "p90_seconds_nearest_rank": values[math.ceil(len(values) * .9) - 1] if values else None,
        "sum_reported_seconds": sum(values),
    }


def slice_stats(path):
    text = path.read_text()
    rules = [line.strip().split(" -> ") for line in text.splitlines() if " -> " in line]
    assert all(len(rule) == 2 for rule in rules)
    token = re.compile(r"[^\s(),]+")
    head = lambda term: token.match(term).group(0)
    defined = {head(lhs) for lhs, _ in rules}
    graph = {symbol: set() for symbol in defined}
    reverse = {symbol: set() for symbol in defined}
    for lhs, rhs in rules:
        graph[head(lhs)].update(set(token.findall(rhs)) & defined)
    for source, targets in graph.items():
        for target in targets:
            reverse[target].add(source)
    # Iterative Kosaraju avoids dependence on Python's recursion limit.
    seen, order = set(), []
    for root in sorted(graph):
        if root in seen:
            continue
        seen.add(root)
        stack = [(root, iter(graph[root]))]
        while stack:
            node, children = stack[-1]
            child = next(children, None)
            if child is None:
                order.append(node)
                stack.pop()
            elif child not in seen:
                seen.add(child)
                stack.append((child, iter(graph[child])))
    seen, components = set(), []
    for root in reversed(order):
        if root in seen:
            continue
        todo, component = [root], set()
        seen.add(root)
        while todo:
            node = todo.pop()
            component.add(node)
            for child in reverse[node] - seen:
                seen.add(child)
                todo.append(child)
        components.append(component)
    cyclic = [c for c in components if len(c) > 1 or next(iter(c)) in graph[next(iter(c))]]
    largest = max(cyclic, key=len, default=set())
    return {
        "path": str(path.relative_to(ROOT)),
        "sha256": hashlib.sha256(path.read_bytes()).hexdigest(),
        "bytes": path.stat().st_size,
        "rules": len(rules), "defined_heads": len(defined),
        "auxiliary_heads": sum(bool(re.fullmatch(r"u_\d+", s)) for s in defined),
        "cyclic_call_graph_components": len(cyclic),
        "largest_cyclic_component_heads": len(largest),
        "largest_component_non_auxiliary_heads": sorted(s for s in largest if not re.fullmatch(r"u_\d+", s)),
    }


rows = tsv(SNAPSHOT / "termination.tsv")
definitions = tsv(SNAPSHOT / "definitions.tsv")
metadata = json.loads((SNAPSHOT / "metadata.json").read_text())
assert hashlib.sha256((SNAPSHOT / "termination.tsv").read_bytes()).hexdigest() == metadata["results_sha256"]
assert hashlib.sha256((SNAPSHOT / "definitions.tsv").read_bytes()).hexdigest() == metadata["definitions_sha256"]
assert len(rows) == 6120 and len(definitions) == 1020
yes = {r["symbol"] for r in rows if r["verdict"] == "YES"}
maybe = {r["symbol"] for r in rows if r["verdict"] == "MAYBE"}
nonempty_unproved = {d["symbol"] for d in definitions if int(d["ctrs_rules"]) and d["symbol"] not in yes}
groups = collections.defaultdict(list)
totals = collections.defaultdict(list)
for row in rows:
    if row["seconds"] == "None":
        continue
    seconds = float(row["seconds"])
    groups[(row["tool"], row["verdict"])].append(seconds)
    totals[row["verdict"]].append(seconds)
summary = {
    "generated_at": datetime.datetime.now(ZoneInfo("Asia/Seoul")).isoformat(timespec="seconds"),
    "results_sha256": metadata["results_sha256"],
    "maybe_definitions": len(maybe),
    "maybe_with_another_yes": len(maybe & yes),
    "maybe_without_yes": len(maybe - yes),
    "nonempty_unproved_without_maybe": len(nonempty_unproved - maybe),
    "by_tool_and_verdict": {f"{tool}:{verdict}": stats(v) for (tool, verdict), v in sorted(groups.items())},
    "by_verdict": {verdict: stats(v) for verdict, v in sorted(totals.items())},
    "call_graph_warning": "Syntactic symbol graph only, not AProVE's dependency-pair graph or a causal proof-search profile.",
    "slices": [slice_stats(p) for p in [DEST / "init.trs", DEST / "strip_prefix_rec.trs", *sorted((DEST / "slices").glob("*.trs"))]],
}
children = tsv(ROOT / "sweeps/program_ok_children_0902.tsv")
summary["historical_children_20260902"] = {
    "outcomes": dict(collections.Counter(r["verdict"] for r in children)),
    "yes_times": stats([float(r["secs"]) for r in children if r["verdict"] == "YES"]),
    "warning": "Historical revision, not the current 1020-definition experiment.",
}
(DEST / "cost-summary.json").write_text(json.dumps(summary, indent=2) + "\n")
print(json.dumps({k: v for k, v in summary.items() if k != "slices"}, indent=2))
print(json.dumps([{k: v for k, v in s.items() if k != "largest_component_non_auxiliary_heads"} for s in summary["slices"]], indent=2))

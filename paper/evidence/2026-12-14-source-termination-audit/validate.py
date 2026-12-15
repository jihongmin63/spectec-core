#!/usr/bin/env python3
"""Verify the fixed target set, four-column outputs, and evidence links."""

import collections
import csv
import hashlib
import json
import re
from pathlib import Path


ROOT = Path(__file__).resolve().parents[3]
OUT = Path(__file__).resolve().parent
TARGETS = json.loads((ROOT / "sweeps/source-termination-audit-20261214/targets.json").read_text())
SOURCE_MAP = {x["symbol"]: x for x in json.loads((OUT / "source-map.json").read_text())}
DATA = ROOT / "paper/data/evaluation-2026-12-14/termination"
HEADER = ["정의", "도구 최선 결과", "검토 판정", "근거"]


def sha256(path):
    return hashlib.sha256(path.read_bytes()).hexdigest()


def assert_link(link):
    path = (OUT / link.split("#", 1)[0]).resolve()
    assert path.is_file(), link
    if "#L" in link:
        line = int(link.rsplit("#L", 1)[1])
        assert 1 <= line <= len(path.read_text().splitlines()), link


def split_markdown_row(line):
    assert line.startswith("|") and line.endswith("|"), line
    return re.split(r"(?<!\\)\|", line)[1:-1]


def main():
    assert len(TARGETS) == 856
    assert len({x["symbol"] for x in TARGETS}) == 856
    assert collections.Counter(x["best"] for x in TARGETS) == {"YES": 716, "MAYBE": 140}
    metadata = json.loads((DATA / "metadata.json").read_text())
    assert sha256(DATA / "definitions.tsv") == metadata["definitions_sha256"]
    assert sha256(DATA / "termination.tsv") == metadata["results_sha256"]
    provenance = json.loads((OUT / "provenance-check.json").read_text())
    assert provenance["spec_hash_matches"]
    assert all(x["candidate_matches"] and x["current_matches"] for x in provenance["files"])
    matrix = {x["symbol"]: x for x in csv.DictReader((DATA / "proof-matrix-order.tsv").open(), delimiter="\t")}
    assert len(matrix) == 868
    termination_pairs = {(x["symbol"], x["tool"]): x["verdict"] for x in csv.DictReader((DATA / "termination.tsv").open(), delimiter="\t")}
    assert len(termination_pairs) == 6120
    for target in TARGETS:
        x = matrix[target["symbol"]]
        verdicts = [x[k] for k in ("aprove", "natt", "nattpp", "muterm", "nti", "mint")]
        for tool in ("aprove", "natt", "nattpp", "muterm", "nti", "mint"):
            assert termination_pairs[target["symbol"], tool] == x[tool]
        best = "YES" if "YES" in verdicts else "MAYBE" if "MAYBE" in verdicts else None
        assert best == target["best"]
    rows = list(csv.reader((OUT / "results.tsv").open(), delimiter="\t"))
    assert rows[0] == HEADER
    assert len(rows) == 857, len(rows)
    assert all(len(row) == 4 for row in rows)
    assert [row[0] for row in rows[1:]] == [x["symbol"] for x in TARGETS]
    counts = collections.Counter()
    target_by_symbol = {x["symbol"]: x for x in TARGETS}
    for row in rows[1:]:
        symbol, best, verdict, evidence = row
        assert best == target_by_symbol[symbol]["best"]
        assert verdict in {"TRUE", "FALSE", "UNKNOWN"}
        assert len(evidence) >= 50
        links = re.findall(r"\]\(([^)]+)\)", evidence)
        assert links
        for link in links:
            if link.startswith(("../../../", "counterexamples/", "runtime/")):
                assert_link(link)
        source = SOURCE_MAP[symbol]["source"]
        assert f"../../../{source['path']}#L{source['line']}" in links
        if verdict == "FALSE":
            assert any(link.startswith("counterexamples/") for link in links)
            if "원본 IL·SL 실행에서 반복 재현" in evidence:
                runtime = json.loads((OUT / "runtime/verification.json").read_text())
                assert symbol in runtime["reproduced_symbols"]
                assert runtime["individual_runs"] == 68
                assert f"runtime/logs/{symbol}-IL-32.log" in links
                assert f"runtime/logs/{symbol}-SL-32.log" in links
            else:
                assert "실행 미확인" in evidence
        counts[verdict] += 1
    lines = (OUT / "summary.md").read_text().splitlines()
    assert len(lines) == 858, len(lines)
    assert len(split_markdown_row(lines[0])) == 4
    assert len(split_markdown_row(lines[1])) == 4
    for target, line in zip(TARGETS, lines[2:]):
        fields = split_markdown_row(line)
        assert len(fields) == 4, (target["symbol"], fields)
        symbol = target["symbol"]
        source = SOURCE_MAP[symbol]["source"]
        assert fields[0].strip() == f"[{symbol}](../../../{source['path']}#L{source['line']})"
        assert fields[1].strip() == target["best"]
        assert fields[2].strip() in {"TRUE", "FALSE", "UNKNOWN"}
        if fields[2].strip() == "FALSE":
            assert "[반례](counterexamples/" in fields[3]
    progress = json.loads((OUT / "progress.json").read_text())
    assert progress["total"] == 856 and progress["reviewed"] == 856
    assert sum(progress[v] for v in ("TRUE", "FALSE", "UNKNOWN")) == 856
    assert progress["TRUE"] == counts["TRUE"] and progress["FALSE"] == counts["FALSE"] and progress["UNKNOWN"] == counts["UNKNOWN"]
    assert not progress["active_batches"]
    print(json.dumps({"validated": 856, "verdicts": counts, "source_files": len(provenance["files"]), "counterexample_rows": counts["FALSE"]}, ensure_ascii=False))


if __name__ == "__main__":
    main()

#!/usr/bin/env python3
"""Assemble only directly reviewed source-termination audit rows."""

import collections
import csv
import datetime
import json
import os
from pathlib import Path


ROOT = Path(__file__).resolve().parents[3]
OUT = Path(__file__).resolve().parent
TARGETS = json.loads((ROOT / "sweeps/source-termination-audit-20261214/targets.json").read_text())
TARGET_BY_SYMBOL = {item["symbol"]: item for item in TARGETS}
SOURCE_BY_SYMBOL = {item["symbol"]: item for item in json.loads((OUT / "source-map.json").read_text())}


def atomic_text(path, value):
    temp = path.with_name(path.name + ".tmp")
    temp.write_text(value)
    os.replace(temp, path)


def clean_text(value):
    return " ".join(str(value).split())


def load_rows():
    rows = {}
    batch_counts = {}
    errors = []
    for assignment in sorted((OUT / "batches").glob("batch-*/assignment.json")):
        batch = assignment.parent.name
        expected = {item["symbol"] for item in json.loads(assignment.read_text())}
        path = assignment.parent / "results.jsonl"
        count = 0
        if not path.exists():
            batch_counts[batch] = 0
            continue
        for line_no, line in enumerate(path.read_text().splitlines(), 1):
            try:
                item = json.loads(line)
            except json.JSONDecodeError:
                errors.append(f"{batch}:{line_no}: invalid JSON")
                continue
            symbol = item.get("symbol")
            if symbol not in expected:
                errors.append(f"{batch}:{line_no}: unassigned symbol {symbol!r}")
                continue
            if symbol in rows:
                errors.append(f"{batch}:{line_no}: duplicate symbol {symbol!r}")
                continue
            target = TARGET_BY_SYMBOL[symbol]
            if item.get("best") != target["best"] or item.get("verdict") not in {"TRUE", "FALSE", "UNKNOWN"}:
                errors.append(f"{batch}:{line_no}: invalid best/verdict for {symbol}")
                continue
            evidence = clean_text(item.get("evidence", ""))
            direct_review = item.get("direct_review")
            reviewed = direct_review is True or (isinstance(direct_review, str) and len(clean_text(direct_review)) >= 15)
            if len(evidence) < 50 or not reviewed:
                errors.append(f"{batch}:{line_no}: insufficient review text for {symbol}")
                continue
            source = SOURCE_BY_SYMBOL[symbol]["source"]
            if not source or not (ROOT / source["path"]).is_file():
                errors.append(f"{batch}:{line_no}: invalid source for {symbol}")
                continue
            if item["verdict"] == "FALSE":
                counterexample = item.get("counterexample")
                if not isinstance(counterexample, str) or not counterexample.startswith("counterexamples/") or not (OUT / counterexample).is_file():
                    errors.append(f"{batch}:{line_no}: missing counterexample for {symbol}")
                    continue
            rows[symbol] = item
            count += 1
        batch_counts[batch] = count
    return rows, batch_counts, errors


def main():
    rows, batch_counts, errors = load_rows()
    runtime_path = OUT / "runtime/verification.json"
    runtime_verified = set(json.loads(runtime_path.read_text())["reproduced_symbols"]) if runtime_path.exists() else set()
    if errors:
        atomic_text(OUT / "assembly-errors.json", json.dumps(errors, ensure_ascii=False, indent=2) + "\n")
    elif (OUT / "assembly-errors.json").exists():
        (OUT / "assembly-errors.json").unlink()
    counts = collections.Counter(item["verdict"] for item in rows.values())
    tsv_lines = ["정의\t도구 최선 결과\t검토 판정\t근거"]
    markdown_lines = ["| 정의 | 도구 최선 결과 | 검토 판정 | 근거 |", "|---|---|---|---|"]
    for target in TARGETS:
        symbol = target["symbol"]
        if symbol not in rows:
            continue
        item = rows[symbol]
        source = SOURCE_BY_SYMBOL[symbol]["source"]
        source_url = f"../../../{source['path']}#L{source['line']}"
        source_link = f"[원본]({source_url})"
        evidence = clean_text(item["evidence"]).replace("../../../../sweeps/", "../../../sweeps/")
        if item["verdict"] == "FALSE":
            evidence += f" [반례]({item['counterexample']})"
            if symbol in runtime_verified:
                evidence += (f" (원본 IL·SL 실행에서 반복 재현; 각 32회 진입 후 계측 중단. "
                             f"[IL 로그](runtime/logs/{symbol}-IL-32.log), "
                             f"[SL 로그](runtime/logs/{symbol}-SL-32.log), "
                             f"[실행 분기 보정·검증 범위](runtime/README.md))")
            else:
                evidence += " (반복 경로 구성; 원본 인터프리터 실행 미확인)"
        tsv_evidence = f"{evidence} {source_link}"
        if "\t" in tsv_evidence or "\n" in tsv_evidence:
            raise AssertionError("TSV evidence contains a row delimiter")
        tsv_lines.append("\t".join([symbol, target["best"], item["verdict"], tsv_evidence]))
        md_symbol = symbol.replace("|", "\\|")
        md_evidence = evidence.replace("|", "\\|")
        markdown_lines.append(f"| [{md_symbol}]({source_url}) | {target['best']} | {item['verdict']} | {md_evidence} |")
    atomic_text(OUT / "results.tsv", "\n".join(tsv_lines) + "\n")
    atomic_text(OUT / "summary.md", "\n".join(markdown_lines) + "\n")
    progress = json.loads((OUT / "progress.json").read_text())
    progress.update({"reviewed": len(rows), "total": len(TARGETS), "TRUE": counts["TRUE"], "FALSE": counts["FALSE"], "UNKNOWN": counts["UNKNOWN"], "active_batches": [name for name, count in batch_counts.items() if count < progress["assignments"][name]["count"]], "completed_batches": [name for name, count in batch_counts.items() if count == progress["assignments"][name]["count"]], "updated_at": datetime.datetime.now(datetime.timezone.utc).isoformat()})
    for name, count in batch_counts.items():
        progress["assignments"][name]["reviewed"] = count
        progress["assignments"][name]["state"] = "complete" if name in progress["completed_batches"] else "active"
    atomic_text(OUT / "progress.json", json.dumps(progress, ensure_ascii=False, indent=2) + "\n")
    print(json.dumps({"reviewed": len(rows), "TRUE": counts["TRUE"], "FALSE": counts["FALSE"], "UNKNOWN": counts["UNKNOWN"], "errors": len(errors), "batch_counts": batch_counts}, ensure_ascii=False))


if __name__ == "__main__":
    main()

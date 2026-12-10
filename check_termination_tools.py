#!/usr/bin/env python3
"""Serial, resumable three-tool termination sweep. All times use KST."""
import argparse
import collections
import datetime as dt
import gzip
import hashlib
import json
import os
from pathlib import Path
import re
import signal
import shutil
import subprocess
import sys
import tempfile
import time

os.environ["TZ"] = "Asia/Seoul"
if hasattr(time, "tzset"):
    time.tzset()
ROOT = Path(__file__).resolve().parent
GROUPS = ("impty/base", "impty/closure", "impty/recursion", "p4", "p4-old")
TOOLS = ("aprove", "ttt2", "nattpp")


def now():
    return dt.datetime.now(dt.timezone(dt.timedelta(hours=9))).isoformat()


def digest(path):
    h = hashlib.sha256()
    with open(path, "rb") as stream:
        for chunk in iter(lambda: stream.read(1024 * 1024), b""):
            h.update(chunk)
    return h.hexdigest()


def binary(tool):
    env_name = {"aprove": "SPECTEC_APROVE_BIN", "ttt2": "SPECTEC_TTT2_BIN", "nattpp": "SPECTEC_NATTPP_BIN"}[tool]
    default = {"aprove": ROOT / "spectec/tools/aprove/runme", "ttt2": ROOT / "spectec/tools/ttt2/ttt2-wrapper", "nattpp": ROOT / "spectec/tools/nattpp/natt++"}[tool]
    return Path(os.environ.get(env_name, str(default))).resolve()


def dependency_identity(tool, path):
    programs = ("java", "z3") if tool == "aprove" else (("z3",) if tool == "nattpp" else ())
    executables = {}
    for name in programs:
        found = shutil.which(name)
        executables[name] = {"path": found, "sha256": digest(found) if found else None}
    libraries = {}
    unresolved = []
    if path.is_file():
        with path.open("rb") as stream:
            elf = stream.read(4) == b"\x7fELF"
    else:
        elf = False
    if elf:
        result = subprocess.run(["ldd", str(path)], capture_output=True, text=True)
        if result.returncode != 0:
            raise RuntimeError(f"cannot fingerprint dynamic libraries for {path}: {result.stderr[:200]}")
        for line in result.stdout.splitlines():
            if "not found" in line:
                unresolved.append(line.strip())
            for match in re.findall(r"(?:^|\s)(/[^\s()]+)", line):
                library = Path(match)
                libraries[str(library)] = digest(library) if library.is_file() else None
    return {"programs": executables, "libraries": libraries,
            "unresolved": sorted(unresolved),
            "environment": {name: os.environ.get(name, "") for name in
                            ("LD_LIBRARY_PATH", "LD_PRELOAD", "JAVA_HOME")}}


def run(argv, wall):
    start = time.monotonic()
    proc = subprocess.Popen([str(x) for x in argv], stdout=subprocess.PIPE,
                            stderr=subprocess.PIPE, start_new_session=True,
                            env={**os.environ, "TZ": "Asia/Seoul"})
    try:
        out, err = proc.communicate(timeout=wall)
        return proc.returncode, False, out, err, time.monotonic() - start
    except subprocess.TimeoutExpired:
        # The OCaml runner launches its tool in a separate session. Stopping
        # the CLI first freezes new launches while /proc still retains the
        # parent links, then every descendant process group is killed.
        try:
            os.killpg(proc.pid, signal.SIGSTOP)
        except ProcessLookupError:
            pass
        parents = {}
        for entry in Path("/proc").iterdir():
            if not entry.name.isdigit():
                continue
            try:
                status = (entry / "status").read_text()
                parent = int(re.search(r"^PPid:\s*(\d+)", status, re.M).group(1))
                parents[int(entry.name)] = parent
            except (OSError, AttributeError, ValueError):
                continue
        descendants = {proc.pid}
        while True:
            found = descendants | {pid for pid, parent in parents.items() if parent in descendants}
            if found == descendants:
                break
            descendants = found
        groups = {proc.pid}
        for pid in descendants:
            try:
                groups.add(os.getpgid(pid))
            except ProcessLookupError:
                pass
        for group in groups:
            try:
                os.killpg(group, signal.SIGKILL)
            except ProcessLookupError:
                pass
        out, err = proc.communicate()
        return proc.returncode, True, out, err, time.monotonic() - start


def store_gzip(path, data):
    path.parent.mkdir(parents=True, exist_ok=True)
    with gzip.open(path, "wb", compresslevel=6) as stream:
        stream.write(data)
    return str(path)


def spec_files(group):
    directory = ROOT / "spectec/specs" / group
    if group.startswith("impty/"):
        paths = sorted(directory.glob("*.spectec"))
    else:
        paths = sorted(directory.rglob("*.spectec"))
    if not paths:
        raise RuntimeError(f"no .spectec files for {group}: {directory}")
    return paths


def symbols(exe, files, wall):
    code, timeout, out, err, _ = run([exe, "rewrite", "--list-symbols", *files], wall)
    if timeout or code != 0:
        raise RuntimeError(f"--list-symbols failed: timeout={timeout}, exit={code}, stderr={err[:300]!r}")
    result = []
    for line in out.decode("utf-8", "replace").splitlines():
        fields = line.split("\t")
        if len(fields) < 2 or not fields[0]:
            raise RuntimeError(f"malformed --list-symbols row: {line!r}")
        result.append(fields[0])
    if not result or len(result) != len(set(result)):
        raise RuntimeError("empty or duplicate --list-symbols output")
    return result


def sample_preflight(tool, path, budget, wall, out_dir):
    """Use TPDB SK90/2.11, NaTT++ add, and published CoCo COPS #1."""
    sample_dir = out_dir / "preflight"
    sample_dir.mkdir(parents=True, exist_ok=True)
    if tool == "nattpp":
        official = ROOT / "spectec/tools/nattpp/samples/add.ari"
        negative = sample_dir / "COPS-1.ari"
        negative.write_text("(format TRS)\n(fun f 2)\n(fun g 1)\n(fun h 1)\n(fun F 2)\n"
                            "(rule (f x y) x)\n(rule (f x y) (f x (g y)))\n"
                            "(rule (g x) (h x))\n(rule (F (g x) x) (F x (g x)))\n"
                            "(rule (F (h x) x) (F x (h x)))\n")
        # NaTT++ has no general loop search and honestly returns MAYBE here.
        cases = [(official, {"YES"}), (negative, {"NO", "MAYBE"})]
    else:
        # TPDB SK90/2.11: https://github.com/philzook58/TPDB/blob/master/TRS_Standard/SK90/2.11.trs
        official = sample_dir / "SK90-2.11.trs"
        official.write_text("(VAR x y)\n(RULES\n +(0,y) -> y\n +(s(x),y) -> s(+(x,y))\n -(0,y) -> 0\n -(x,0) -> x\n -(s(x),s(y)) -> -(x,y)\n)\n")
        # COPS #1 is reproduced from the CoCo 2019 system description,
        # https://jnagele.net/publications/Middeldorp-Nagele-Shintani-TACAS19.pdf
        negative = sample_dir / "COPS-1.trs"
        negative.write_text("(VAR x y)\n(RULES\n"
                            "f(x,y) -> x\nf(x,y) -> f(x,g(y))\ng(x) -> h(x)\n"
                            "F(g(x),x) -> F(x,g(x))\nF(h(x),x) -> F(x,h(x))\n)\n")
        cases = [(official, {"YES"}), (negative, {"NO"})]
    for source, expected in cases:
        argv = [path, source]
        if tool in ("aprove", "ttt2"):
            argv.append(str(max(5, min(budget, 30))))
        if tool == "nattpp":
            argv.insert(1, "-q")
        code, timeout, out, err, seconds = run(argv, min(wall, 60))
        first = out.decode("utf-8", "replace").splitlines()
        actual = first[0].strip() if first else ""
        if timeout or code != 0 or actual not in expected:
            return f"sample {source.name}: expected {sorted(expected)}, got {actual!r}, exit={code}, timeout={timeout}, stderr={err[:200]!r}"
        print(f"[{now()}] preflight {tool} {source.name}: {actual} ({seconds:.2f}s)", flush=True)
    return None


def parse_row(output, symbol):
    lines = output.decode("utf-8", "replace").splitlines()
    candidates = [line.split("\t") for line in lines if line.startswith(symbol + "\t")]
    if len(candidates) != 1 or len(candidates[0]) < 5:
        raise ValueError(f"expected one TSV row for {symbol!r}, got {len(candidates)}")
    verdict = candidates[0][1]
    if verdict not in ("YES", "NO", "MAYBE", "TIMEOUT", "DEGENERATE") and not verdict.startswith("ERROR:"):
        raise ValueError(f"invalid verdict {verdict!r}")
    return verdict, candidates[0]


def summary(out_dir, identity, pairs, records, list_errors):
    latest = {(r["spec"], r["tool"], r["symbol"]): r for r in records}
    missing = sorted(set(pairs) - set(latest))
    counts = collections.defaultdict(lambda: collections.defaultdict(lambda: collections.Counter()))
    for key in pairs:
        row = latest.get(key)
        if row:
            counts[key[1]][key[0]][row["verdict"]] += 1
    errors = sum(bool(r["infra_error"]) for r in latest.values()) + len(list_errors)
    result = {"time_kst": now(), "complete": not missing and not list_errors,
              "infra_errors": errors, "expected_rows": len(pairs),
              "visited_rows": len(set(pairs) & set(latest)),
              "missing_rows": [{"spec": s, "tool": t, "symbol": y} for s, t, y in missing],
              "list_errors": list_errors, "counts": {t: {s: dict(c) for s, c in v.items()} for t, v in counts.items()},
              "run_identity": identity,
              "interpretation_ko": "YES는 unravel된 TRS의 종료성 증명입니다. NO는 원본 CTRS의 비종료성 증명이 아닙니다. TIMEOUT/MAYBE는 미증명입니다."}
    (out_dir / "summary.json").write_text(json.dumps(result, ensure_ascii=False, indent=2) + "\n")
    return result


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--exe", type=Path, required=True)
    parser.add_argument("--out-dir", type=Path, required=True)
    parser.add_argument("--budget", type=int, default=300)
    parser.add_argument("--wall-timeout", type=int, default=1800)
    parser.add_argument("--tools", nargs="+", choices=TOOLS, default=list(TOOLS))
    parser.add_argument("--spec", action="append", choices=GROUPS)
    args = parser.parse_args()
    if args.budget <= 0 or args.wall_timeout <= 0:
        parser.error("budget and wall-timeout must be positive")
    exe = args.exe.resolve()
    out_dir = args.out_dir.resolve()
    out_dir.mkdir(parents=True, exist_ok=True)
    selected = list(dict.fromkeys(args.tools))
    groups = list(dict.fromkeys(args.spec or GROUPS))
    file_map = {}
    list_errors = {}
    for group in groups:
        try:
            file_map[group] = spec_files(group)
        except Exception as ex:
            list_errors[group] = str(ex)
    identity = {"schema": 1, "exe": {"path": str(exe), "sha256": digest(exe) if exe.is_file() else None},
                "script_sha256": digest(__file__), "tools": {t: {"path": str(binary(t)), "sha256": digest(binary(t)) if binary(t).is_file() else None} for t in selected},
                "dependencies": {
                    "aprove_jar": digest(binary("aprove").parent / "aprove.jar") if "aprove" in selected and (binary("aprove").parent / "aprove.jar").is_file() else None,
                    "runtime": {t: dependency_identity(t, binary(t)) for t in selected},
                },
                "specs": {g: {str(p): digest(p) for p in files} for g, files in file_map.items()},
                "budget": args.budget, "wall_timeout": args.wall_timeout,
                "selection": {"tools": selected, "specs": groups}, "format": {"aprove": "TPDB-WST", "ttt2": "TPDB-WST", "nattpp": "ARI-TRS"}}
    identity_file = out_dir / "identity.json"
    if identity_file.exists():
        if json.loads(identity_file.read_text()) != identity:
            raise RuntimeError("resume identity mismatch; use a new --out-dir")
    elif (out_dir / "records.jsonl").exists():
        raise RuntimeError("records.jsonl lacks identity.json; use a new --out-dir")
    else:
        identity_file.write_text(json.dumps(identity, ensure_ascii=False, indent=2) + "\n")
    records_file = out_dir / "records.jsonl"
    records = [json.loads(line) for line in records_file.read_text().splitlines()] if records_file.exists() else []
    done = {(r["spec"], r["tool"], r["symbol"]) for r in records}
    if len(done) != len(records):
        raise RuntimeError("duplicate records.jsonl row; use a new --out-dir")
    tool_errors = {}
    for tool in selected:
        path = binary(tool)
        if not path.is_file() or not os.access(path, os.X_OK):
            tool_errors[tool] = f"missing or non-executable binary: {path}"
        else:
            tool_errors[tool] = sample_preflight(tool, path, args.budget, args.wall_timeout, out_dir)
    symbol_map = {}
    for group, files in file_map.items():
        try:
            symbol_map[group] = symbols(exe, files, min(args.wall_timeout, 300))
        except Exception as ex:
            list_errors[group] = str(ex)
    pairs = [(group, tool, symbol) for group in groups for tool in selected for symbol in symbol_map.get(group, [])]
    unexpected = done - set(pairs)
    if unexpected:
        raise RuntimeError(f"records.jsonl contains unexpected rows: {sorted(unexpected)[:3]}")
    summary(out_dir, identity, pairs, records, list_errors)
    for group, tool, symbol in pairs:
        if (group, tool, symbol) in done:
            continue
        start = now()
        reason = tool_errors[tool]
        stdout = b""
        stderr = b""
        seconds = 0.0
        paths = {}
        verdict = "ERROR: preflight" if reason else ""
        infra = bool(reason)
        if not reason:
            files = file_map[group]
            proof_dir = out_dir / "artifacts" / group / tool / hashlib.sha256(symbol.encode()).hexdigest()[:16]
            if proof_dir.exists():
                shutil.rmtree(proof_dir)
            argv = [exe, "termination", "--tool", tool, "--budget", str(args.budget), "--symbol", symbol,
                    "--proof-dir", proof_dir, *files]
            try:
                code, timeout, stdout, stderr, seconds = run(argv, args.wall_timeout)
                if timeout:
                    verdict, reason = "TIMEOUT", "outer wall deadline"
                else:
                    verdict, fields = parse_row(stdout, symbol)
                    if verdict.startswith("ERROR: UNSUPPORTED:"):
                        verdict, reason = "UNSUPPORTED", verdict[7:].strip()
                    elif verdict.startswith("ERROR:"):
                        infra, reason = True, verdict[7:].strip()
                    elif code not in (0, 1):
                        infra, reason = True, f"CLI exit {code}"
                    elif code == 1 and verdict in ("YES", "DEGENERATE"):
                        infra, reason = True, "CLI nonzero on proved result"
                    elif verdict == "NO":
                        reason = "TRS overapproximation nonterminating; source conclusion unavailable"
                    elif verdict in ("MAYBE", "TIMEOUT"):
                        reason = "unproved"
                    else:
                        reason = ""
            except Exception as ex:
                verdict, infra, reason = "ERROR: invocation", True, str(ex)
            for file in sorted(proof_dir.rglob("*")) if proof_dir.exists() else []:
                if file.is_file():
                    if tool == "aprove" and file.parent == proof_dir and file.suffix == ".proof":
                        file.unlink()  # compatibility copy; the tool-specific proof is below
                        continue
                    data = file.read_bytes()
                    if file.suffix in (".trs", ".ari"):
                        object_path = out_dir / "objects" / (hashlib.sha256(data).hexdigest() + file.suffix + ".gz")
                        if not object_path.exists():
                            store_gzip(object_path, data)
                        paths[file.suffix[1:]] = str(object_path)
                    else:
                        paths[file.suffix[1:]] = store_gzip(file.with_name(file.name + ".gz"), data)
                    file.unlink()
        rowid = hashlib.sha256(f"{group}\0{tool}\0{symbol}".encode()).hexdigest()[:20]
        paths["cli_stdout"] = store_gzip(out_dir / "artifacts" / "cli" / (rowid + ".stdout.gz"), stdout)
        paths["cli_stderr"] = store_gzip(out_dir / "artifacts" / "cli" / (rowid + ".stderr.gz"), stderr)
        row = {"time_kst": start, "spec": group, "tool": tool, "symbol": symbol,
               "verdict": verdict, "infra_error": infra, "reason": reason,
               "timings": {"wall_seconds": round(seconds, 3), "budget_seconds": args.budget,
                           "outer_wall_seconds": args.wall_timeout}, "artifacts": paths}
        with records_file.open("a") as stream:
            stream.write(json.dumps(row, ensure_ascii=False) + "\n")
            stream.flush()
            os.fsync(stream.fileno())
        records.append(row)
        done.add((group, tool, symbol))
        summary(out_dir, identity, pairs, records, list_errors)
        print(f"[{now()}] {group} {tool} {symbol}: {verdict} ({seconds:.1f}s) {reason}", flush=True)
    result = summary(out_dir, identity, pairs, records, list_errors)
    print(f"완료={result['complete']} 인프라 오류={result['infra_errors']} 방문={result['visited_rows']}/{result['expected_rows']}")
    return 0 if result["complete"] and result["infra_errors"] == 0 else 1


if __name__ == "__main__":
    try:
        sys.exit(main())
    except (OSError, ValueError, RuntimeError) as ex:
        print(f"infrastructure error: {ex}", file=sys.stderr)
        sys.exit(2)

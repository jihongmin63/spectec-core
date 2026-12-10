#!/usr/bin/env python3
"""Serial, immutable-cohort representation experiments. Linux; Python standard library only."""
import argparse
from collections import Counter
import csv
import ctypes
from datetime import datetime, timedelta, timezone
import fcntl
import hashlib
import io
import json
import math
import os
from pathlib import Path
import re
import shutil
import signal
import subprocess
import sys
import time

BASELINE = Path("/root/spectec-rewrite-cleanup-20260930")
LOCK = Path("/tmp/spectec-rewrite-experiments.lock")
KST = timezone(timedelta(hours=9))
GROUPS = ["crc", "carry", "equality", "models"]


def stamp():
    return datetime.now(KST).isoformat(timespec="seconds")


def digest(data):
    return hashlib.sha256(data).hexdigest()


def fingerprint(path):
    path = Path(path).resolve(strict=True)
    files = sorted(p for p in path.rglob("*") if p.is_file()) if path.is_dir() else [path]
    return {str(p): digest(p.read_bytes()) for p in files}


def encoded(value):
    return json.dumps(value, sort_keys=True, ensure_ascii=False, indent=2) + "\n"


def atomic(path, value):
    path = Path(path)
    tmp = path.with_suffix(path.suffix + ".tmp")
    with tmp.open("w") as f:
        f.write(value)
        f.flush()
        os.fsync(f.fileno())
    tmp.replace(path)


def positive(text):
    number = float(text)
    if not math.isfinite(number) or number <= 0:
        raise argparse.ArgumentTypeError("must be finite and positive")
    return number


def arguments():
    parser = argparse.ArgumentParser(description=__doc__)
    sub = parser.add_subparsers(dest="mode", required=True)
    for mode in ("plan", "run"):
        p = sub.add_parser(mode, help="plan only translates symbol listing; run executes serially")
        for name in ("repo", "exe", "out", "maude-bin", "mfe-dir", "aprove-bin"):
            p.add_argument("--" + name, required=True, type=Path)
        p.add_argument("--spec", type=Path, action="append", required=True,
                       help="file or directory; directories expand recursively to sorted *.spectec")
        p.add_argument("--group", choices=GROUPS, action="append")
        p.add_argument("--symbol", action="append", default=[])
        p.add_argument("--crc-budget", type=int, default=60)
        p.add_argument("--term-budget", type=int, default=20)
        p.add_argument("--outer-timeout", type=positive, default=300,
                       help="per process wall limit, including translation (default 300s)")
        p.add_argument("--resume", action="store_true")
        p.add_argument("--wait-for-baseline-dir", type=Path,
                       help="wait for measurement-exit.tsv and timeout-retry/exit.tsv, both exit 0")
    p = sub.add_parser("summarize", help="rebuild aggregate files from completed atomic records")
    p.add_argument("--out", type=Path, required=True)
    return parser.parse_args()


def file_state(path):
    stat = Path(path).stat()
    return stat.st_size, stat.st_mtime_ns, stat.st_ctime_ns, stat.st_ino


def check_frozen(frozen):
    for entry in frozen:
        path, sha256, state = entry
        current = file_state(path)
        if current != state:
            if digest(Path(path).read_bytes()) != sha256:
                raise ValueError(f"frozen input changed during experiment: {path}")
            entry[2] = current


def descendants(live_only=False):
    parents, states = {}, {}
    for path in Path("/proc").glob("[0-9]*/stat"):
        try:
            fields = path.read_text().rsplit(")", 1)[1].split()
            pid = int(path.parent.name)
            parents[pid], states[pid] = int(fields[1]), fields[0]
        except (FileNotFoundError, ProcessLookupError):
            pass
    found, frontier = set(), {os.getpid()}
    while frontier:
        frontier = {pid for pid, parent in parents.items() if parent in frontier} - found
        found.update(frontier)
    return {pid for pid in found if states[pid] not in ("Z", "X")} if live_only else found


def kill_descendants(child):
    # Subproc.ml starts new sessions. Stop the whole tree before killing it;
    # child-subreaper mode keeps even double-forked orphans under this driver.
    stopped = set()
    while True:
        fresh = descendants() - stopped
        if not fresh:
            break
        for pid in fresh:
            try:
                os.kill(pid, signal.SIGSTOP)
            except ProcessLookupError:
                pass
        stopped.update(fresh)
    for pid in stopped:
        try:
            os.kill(pid, signal.SIGKILL)
        except ProcessLookupError:
            pass
    child.wait(timeout=3)
    deadline = time.monotonic() + 3
    while True:
        try:
            while os.waitpid(-1, os.WNOHANG)[0]:
                pass
        except ChildProcessError:
            pass
        if not descendants():
            return
        if time.monotonic() >= deadline:
            raise ValueError("descendant cleanup failed; aborting instead of starting another job")
        time.sleep(0.01)


def interrupted(_signum, _frame):
    raise KeyboardInterrupt


def process(command, repo, timeout, prefix, frozen=()):
    check_frozen(frozen)
    prefix.parent.mkdir(parents=True, exist_ok=True)
    atomic(prefix.with_suffix(".command.json"), encoded(command))
    start = time.monotonic()
    result = {"started_kst": stamp(), "timed_out": False, "returncode": None}
    with prefix.with_suffix(".stdout").open("wb") as stdout, prefix.with_suffix(".stderr").open("wb") as stderr:
        try:
            child = subprocess.Popen(command, cwd=repo, stdout=stdout, stderr=stderr,
                                     start_new_session=True, env={**os.environ, "TZ": "Asia/Seoul"})
        except OSError as error:
            stderr.write(str(error).encode())
        else:
            unexpected = False
            try:
                child.wait(timeout=timeout)
            except subprocess.TimeoutExpired:
                result["timed_out"] = True
            finally:
                if descendants():
                    unexpected = child.poll() is not None and not result["timed_out"] and bool(descendants(live_only=True))
                    kill_descendants(child)
            if unexpected:
                raise ValueError("process exited leaving descendants; cleaned up and aborting")
            result["returncode"] = child.returncode
    check_frozen(frozen)
    result["wall_seconds"] = time.monotonic() - start
    result["stdout"] = prefix.with_suffix(".stdout").read_text(errors="replace")
    result["stderr"] = prefix.with_suffix(".stderr").read_text(errors="replace")
    return result


def baseline_gate(path, wait):
    if path is None:
        return
    while True:
        pending = []
        for name in ("measurement-exit.tsv", "timeout-retry/exit.tsv"):
            file = path / name
            if not file.exists():
                pending.append(name)
            elif file.read_text().strip().split("\t")[-1] != "0":
                raise ValueError(f"baseline failed or malformed: {file}")
        if not pending:
            return
        if not wait:
            raise ValueError(f"baseline not complete: {path}; use --wait-for-baseline-dir to wait")
        print(f"{stamp()} baseline pending: {', '.join(pending)}", flush=True)
        time.sleep(30)


def configuration(args):
    groups = args.group or GROUPS
    if len(set(groups)) != len(groups) or len(set(args.symbol)) != len(args.symbol):
        raise ValueError("duplicate group or symbol")
    if min(args.crc_budget, args.term_budget) <= 0:
        raise ValueError("budgets must be positive")
    repo = args.repo.resolve(strict=True)
    out = args.out.resolve()
    if out == repo or repo in out.parents:
        raise ValueError("output directory must be outside the repository")
    specs = []
    for path in args.spec:
        path = path.resolve(strict=True)
        specs.extend(sorted(path.rglob("*.spectec")) if path.is_dir() else [path])
    if not specs or len(set(specs)) != len(specs):
        raise ValueError("empty or duplicate spec file list")
    baseline = args.wait_for_baseline_dir
    if baseline is None and BASELINE.exists():
        baseline = BASELINE
    config = {"repo": str(repo), "specs": list(map(str, specs)), "groups": groups,
              "symbols": args.symbol, "crc_budget": args.crc_budget,
              "term_budget": args.term_budget, "outer_timeout": args.outer_timeout,
              "baseline": str(baseline.resolve()) if baseline else None,
              "timezone": "Asia/Seoul"}
    for name in ("exe", "maude_bin", "mfe_dir", "aprove_bin"):
        config[name] = str(getattr(args, name).resolve(strict=True))
    inputs = {"driver": fingerprint(__file__), "executable": fingerprint(config["exe"]),
              "specs": {str(p): digest(p.read_bytes()) for p in specs},
              "maude": fingerprint(config["maude_bin"]), "mfe": fingerprint(config["mfe_dir"]),
              "aprove": fingerprint(config["aprove_bin"])}
    jars = sorted(Path(config["aprove_bin"]).parent.rglob("*.jar"))
    if not jars:
        raise ValueError("no AProVE jar beside --aprove-bin; tool identity cannot be frozen")
    inputs["aprove_jars"] = {str(p): digest(p.read_bytes()) for p in jars}
    java = shutil.which("java")
    if java is None:
        raise ValueError("java is missing from PATH")
    inputs["java"] = fingerprint(java)
    z3 = Path(config["aprove_bin"]).parent.parent / "z3" / "z3"
    if not z3.is_file():
        z3 = shutil.which("z3")
    if z3 is None:
        raise ValueError("z3 missing from AProVE's ../z3 and PATH")
    inputs["z3"] = fingerprint(z3)
    inputs["maude_libraries"] = {str(p): digest(p.read_bytes())
                                  for p in sorted(Path(config["maude_bin"]).parent.glob("*.maude"))}
    git_head = subprocess.run(["git", "-C", str(repo), "rev-parse", "HEAD"], capture_output=True)
    if git_head.returncode == 0:
        diff = subprocess.run(["git", "-C", str(repo), "diff", "--binary", "HEAD"], capture_output=True, check=True)
        inputs["source"] = {"head": git_head.stdout.decode().strip(), "diff_sha256": digest(diff.stdout)}
    frozen = [[path, sha, file_state(path)] for section, files in inputs.items()
              if section != "source" for path, sha in files.items()]
    return out, config, {"schema": 1, "config": config, "inputs": inputs}, frozen


def variants(groups):
    rows = []
    for group in groups:
        if group == "crc":
            rows += [(group, "confluence", s, "adaptive", s, "flat", "plain")
                     for s in ("base", "inline", "unravel", "unravel-bare", "rebind")]
        elif group == "carry":
            rows += [(group, "termination", s, "adaptive", "base", s, "plain") for s in ("flat", "wrapped")]
        elif group == "equality":
            rows += [(group, checker, eq, eq, "base", "flat", "plain")
                     for checker in ("confluence", "termination") for eq in ("adaptive", "pairwise")]
        else:
            rows += [(group, "termination", s, "adaptive", "base", "flat", s)
                     for s in ("plain", "integer", "lengths")]
    return rows


def make_jobs(config, symbols):
    jobs = []
    for size, symbol in symbols:
        for group, checker, variant, equality, strategy, carry, surface in variants(config["groups"]):
            scope = ("analysis_ctrs_confluence" if checker == "confluence" else
                     {"plain": "analysis_ctrs_operational_termination", "integer": "integer_model", "lengths": "length_model"}[surface])
            command = [config["exe"], checker, "--symbol", symbol, "--equality-encoding", equality]
            if checker == "confluence":
                command += ["--crc-strategy", strategy, "--timeout", str(config["crc_budget"]),
                            "--maude-bin", config["maude_bin"], "--mfe-dir", config["mfe_dir"]]
            else:
                command += ["--unravel-carry", carry, "--budget", str(config["term_budget"]),
                            "--budget-from", str(config["term_budget"]), "--no-child-split",
                            "--no-integer-retry", "--aprove-bin", config["aprove_bin"]]
                command += {"plain": [], "integer": ["--itrs"], "lengths": ["--itrs-lengths"]}[surface]
            job = {"group": group, "checker": checker, "variant": variant, "symbol": symbol,
                   "proof_scope": scope, "reference_slice_rules": size,
                   "solver_budget": config["crc_budget" if checker == "confluence" else "term_budget"],
                   "outer_timeout": config["outer_timeout"], "command": command + config["specs"],
                   "emit_command": command + ["--emit"] + config["specs"]}
            job["id"] = digest(encoded(job).encode())[:20]
            jobs.append(job)
    return jobs


def prepare(args, out, config, manifest, frozen):
    if out.exists():
        if not args.resume:
            raise ValueError("output already exists; use --resume with an identical manifest")
        plan_bytes = (out / "plan.json").read_bytes()
        if json.loads((out / "manifest.json").read_text()) != {**manifest, "plan_sha256": digest(plan_bytes)}:
            raise ValueError("manifest mismatch; use a fresh output directory for the entire cohort")
        return json.loads(plan_bytes)["jobs"]
    if args.resume:
        raise ValueError("--resume needs an existing manifest")
    out.mkdir(parents=True)
    command = [config["exe"], "rewrite", "--list-symbols", "--sizes", "--equality-encoding", "adaptive"] + config["specs"]
    listing = process(command, config["repo"], config["outer_timeout"], out / "discovery", frozen)
    if listing["returncode"] != 0 or listing["timed_out"]:
        raise ValueError("symbol discovery failed; see discovery.stderr")
    symbols = []
    for line in listing["stdout"].splitlines():
        match = re.fullmatch(r"(\d+)\t([^\t]+)", line)
        if not match:
            raise ValueError("malformed symbol listing")
        symbols.append((int(match[1]), match[2]))
    names = [s for _, s in symbols]
    if not names or len(set(names)) != len(names):
        raise ValueError("empty or duplicate symbol listing")
    if set(config["symbols"]) - set(names):
        raise ValueError("unknown requested symbol")
    symbols = sorted((size, s) for size, s in symbols if not config["symbols"] or s in config["symbols"])
    jobs = make_jobs(config, symbols)
    plan_text = encoded({"created_kst": stamp(), "symbols": symbols, "jobs": jobs})
    atomic(out / "plan.json", plan_text)
    atomic(out / "manifest.json", encoded({**manifest, "plan_sha256": digest(plan_text.encode())}))
    return jobs


def verdict(text):
    if text.startswith("ERROR:"):
        return "ERROR"
    if text not in ("YES", "NO", "MAYBE", "TIMEOUT", "DEGENERATE", "NOT_APPLICABLE", "-"):
        raise ValueError("unknown verdict")
    return text


def parse_result(job, result):
    if result["timed_out"]:
        return {"verdict": "TIMEOUT", "reason": "outer_timeout", "solver_reported_seconds": None}
    lines = result["stdout"].splitlines()
    if result["returncode"] not in (0, 1) or len(lines) != 1:
        raise ValueError("abnormal exit or missing/duplicate result row")
    fields = lines[0].split("\t")
    crc = job["checker"] == "confluence"
    if len(fields) != (4 if crc else 5) or fields[0] != job["symbol"]:
        raise ValueError("malformed or wrong-symbol result row")
    status = verdict(fields[1])
    if status == "-" or (not crc and status == "NOT_APPLICABLE"):
        raise ValueError("unexpected verdict for checker")
    seconds = None if fields[3] == "-" else float(fields[3])
    if seconds is not None and (not math.isfinite(seconds) or seconds < 0):
        raise ValueError("invalid reported seconds")
    coherence = verdict(fields[2]) if crc else None
    if crc and coherence in ("DEGENERATE", "NOT_APPLICABLE"):
        raise ValueError("unexpected coherence verdict")
    success = status == coherence == "YES" if crc else status in ("YES", "DEGENERATE")
    if result["returncode"] != (0 if success else 1):
        raise ValueError("exit status contradicts result row")
    return {"verdict": status, "reason": fields[1] if status == "ERROR" else "",
            "solver_reported_seconds": seconds, "raw_row": lines[0],
            "coherence": fields[2] if crc else None, "paths": None if crc else fields[4]}


def run_job(job, config, folder, frozen):
    folder.mkdir(parents=True, exist_ok=True)
    start = time.monotonic()
    record = {**job, "started_kst": stamp(), "verdict": "ERROR", "reason": "",
              "wall_seconds": 0, "solver_reported_seconds": None,
              "input_sha256": None, "input_bytes": None}
    emitted = process(job["emit_command"], config["repo"], config["outer_timeout"], folder / "emit", frozen)
    record["emit_wall_seconds"] = emitted["wall_seconds"]
    if emitted["timed_out"]:
        record.update(verdict="TIMEOUT", reason="export_outer_timeout")
    elif emitted["returncode"] != 0 or not emitted["stdout"].strip():
        crc_na = job["checker"] == "confluence" and "NOT_APPLICABLE" in emitted["stderr"]
        model_na = job["proof_scope"] in ("integer_model", "length_model") and any(
            "unravel: " + reason in emitted["stderr"] for reason in
            ("list-length lift:", "open scalar magnitude(s) the integer encoding cannot express:"))
        na = emitted["returncode"] == 1 and (crc_na or model_na)
        record.update(verdict="NOT_APPLICABLE" if na else "ERROR", reason=emitted["stderr"].strip() or "empty export")
    else:
        data = (folder / "emit.stdout").read_bytes()
        record.update(input_sha256=digest(data), input_bytes=len(data),
                      input_stats={k: int(v) for k, v in re.findall(r"\b(\w+)=(\d+)", emitted["stderr"])})
        result = process(job["command"], config["repo"], config["outer_timeout"], folder / "solve", frozen)
        record.update(wall_seconds=result["wall_seconds"], returncode=result["returncode"])
        try:
            record.update(parse_result(job, result))
        except ValueError as error:
            record.update(verdict="ERROR", reason=str(error))
    record.update(total_wall_seconds=time.monotonic() - start, finished_kst=stamp())
    atomic(folder / "record.json", encoded(record))
    return record


def summarize(out):
    plan_bytes = (out / "plan.json").read_bytes()
    if json.loads((out / "manifest.json").read_text())["plan_sha256"] != digest(plan_bytes):
        raise ValueError("plan no longer matches frozen manifest")
    jobs = json.loads(plan_bytes)["jobs"]
    records = []
    for job in jobs:
        path = out / "jobs" / job["id"] / "record.json"
        if path.exists():
            record = json.loads(path.read_text())
            if any(record.get(key) != value for key, value in job.items()):
                raise ValueError(f"record does not match planned job: {path}")
            records.append(record)
    columns = ["group", "checker", "variant", "symbol", "proof_scope", "verdict", "reason",
               "wall_seconds", "solver_reported_seconds", "total_wall_seconds", "solver_budget",
               "outer_timeout", "reference_slice_rules", "input_sha256", "input_bytes", "started_kst", "id"]
    table = io.StringIO()
    writer = csv.writer(table, delimiter="\t", lineterminator="\n")
    writer.writerow(columns)
    for r in records:
        writer.writerow([str(r[c] if r.get(c) is not None else "").replace("\n", " ").replace("\t", " ") for c in columns])
    atomic(out / "results.tsv", table.getvalue())
    variants_summary, comparisons = [], []
    buckets = {}
    for job in jobs:
        key = (job["group"], job["checker"], job["variant"], job["proof_scope"])
        buckets.setdefault(key, [])
    for r in records:
        buckets[(r["group"], r["checker"], r["variant"], r["proof_scope"])].append(r)
    for (group, checker, variant, scope), rows in buckets.items():
        variants_summary.append({"group": group, "checker": checker, "variant": variant, "proof_scope": scope,
                                 "counts": dict(Counter(r["verdict"] for r in rows)),
                                 "success": sorted(r["symbol"] for r in rows if r["verdict"] == "YES"),
                                 "total_wall_seconds": sum(r["total_wall_seconds"] for r in rows),
                                 "unique_input_hashes": len({r["input_sha256"] for r in rows if r["input_sha256"]})})
    for group, checker in sorted({(k[0], k[1]) for k in buckets}):
        related = [v for v in variants_summary if (v["group"], v["checker"]) == (group, checker)]
        if len(related) < 2:
            continue
        successes = {v["variant"]: set(v["success"]) for v in related}
        scopes = {v["variant"]: v["proof_scope"] for v in related}
        common = set.intersection(*successes.values())
        comparisons.append({"group": group, "checker": checker, "proof_scopes": scopes,
                            "common_success": sorted(common),
                            "exclusive_success": {v: sorted(s - set().union(*(other for name, other in successes.items() if name != v))) for v, s in successes.items()},
                            "common_success_wall_seconds": {v: sum(r["wall_seconds"] for r in buckets[(group, checker, v, scopes[v])] if r["symbol"] in common) for v in successes}})
    summary = {"updated_kst": stamp(), "planned": len(jobs), "completed": len(records),
               "variants": variants_summary, "comparisons": comparisons,
               "notes": ["TIMEOUT/MAYBE mean unproved. Model YES is not an analysis CTRS proof.",
                         "Analysis CTRS conclusions need translation assumptions to apply to the source spec.",
                         "solver_reported_seconds is CLI-reported checker time, not CPU time.",
                         "Input hashes identify emitted problems; equal hashes are not independent samples.",
                         "TRS NO does not establish source nontermination."]}
    atomic(out / "summary.json", encoded(summary))
    return records


def main():
    args = arguments()
    if sys.platform != "linux" or ctypes.CDLL(None, use_errno=True).prctl(36, 1, 0, 0, 0) != 0:
        raise ValueError("Linux child-subreaper support is required for serial solver cleanup")
    signal.signal(signal.SIGTERM, interrupted)
    with LOCK.open("a") as lock:
        try:
            fcntl.flock(lock, fcntl.LOCK_EX | fcntl.LOCK_NB)
        except BlockingIOError:
            raise ValueError("another experiment driver holds the global lock")
        if args.mode == "summarize":
            records = summarize(args.out.resolve())
            print(f"{stamp()} summarized {len(records)} completed jobs")
            return 0
        out, config, manifest, frozen = configuration(args)
        if args.mode == "run":
            baseline_gate(Path(config["baseline"]) if config["baseline"] else None,
                          wait=args.wait_for_baseline_dir is not None)
        jobs = prepare(args, out, config, manifest, frozen)
        if args.mode == "plan":
            print(f"{stamp()} planned {len(jobs)} jobs: {out / 'plan.json'}")
            return 0
        summarize(out)
        for index, job in enumerate(jobs, 1):
            folder = out / "jobs" / job["id"]
            if not (folder / "record.json").exists():
                row = run_job(job, config, folder, frozen)
                summarize(out)
                print(f"{stamp()} {index}/{len(jobs)} {job['group']}/{job['variant']} {job['symbol']}: {row['verdict']}", flush=True)
        return int(any(r["verdict"] == "ERROR" for r in summarize(out)))


if __name__ == "__main__":
    try:
        sys.exit(main())
    except (ValueError, OSError, subprocess.SubprocessError) as error:
        print(f"{stamp()} error: {error}", file=sys.stderr)
        sys.exit(2)
    except KeyboardInterrupt:
        print(f"{stamp()} interrupted; active descendants cleaned up", file=sys.stderr)
        sys.exit(130)

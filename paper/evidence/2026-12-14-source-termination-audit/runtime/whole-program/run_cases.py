"""Run bounded whole-program P4 checks using the existing launcher."""

import json
import subprocess
import time
from pathlib import Path


HERE = Path(__file__).resolve().parent
ROOT = HERE.parents[4]
CASES = [
    ("acyclic-typecheck-sl", "acyclic-control.p4", "typecheck", "--sl"),
    ("self-typecheck-sl", "self-control.p4", "typecheck", "--sl"),
    ("acyclic-switch-typecheck-sl", "acyclic-switch-control.p4", "typecheck", "--sl"),
    ("self-switch-typecheck-sl", "self-switch-control.p4", "typecheck", "--sl"),
    ("acyclic-instantiate-sl", "acyclic-control.p4", "instantiate", "--sl"),
    ("self-instantiate-sl", "self-control.p4", "instantiate", "--sl"),
    ("acyclic-typecheck-il", "acyclic-control.p4", "typecheck", ""),
    ("self-typecheck-il", "self-control.p4", "typecheck", ""),
]


def run(name, program, task, interpreter):
    command = ["./spectecx", "p4", task, "-p", str(HERE / program)]
    if interpreter:
        command.append(interpreter)
    start = time.monotonic()
    try:
        result = subprocess.run(
            command, cwd=ROOT, capture_output=True, text=True, timeout=15
        )
        status = {"kind": "exit", "code": result.returncode}
        stdout, stderr = result.stdout, result.stderr
    except subprocess.TimeoutExpired as exc:
        status = {"kind": "timeout", "seconds": 15}
        stdout = (exc.stdout or b"").decode(errors="replace")
        stderr = (exc.stderr or b"").decode(errors="replace")
    elapsed = round(time.monotonic() - start, 3)
    (HERE / f"{name}.stdout.txt").write_text(stdout)
    (HERE / f"{name}.stderr.txt").write_text(stderr)
    lines = stderr.splitlines()
    first_error = next((i for i, line in enumerate(lines) if line.startswith("error:")), None)
    error_excerpt = lines[first_error:first_error + 8] if first_error is not None else []
    return {
        "case": name,
        "command": command,
        "status": status,
        "elapsed_seconds": elapsed,
        "error_excerpt": error_excerpt,
        "stdout_tail": stdout.splitlines()[-5:],
    }


if __name__ == "__main__":
    results = [run(*case) for case in CASES]
    (HERE / "results.json").write_text(json.dumps(results, indent=2) + "\n")
    print(json.dumps(results, indent=2))

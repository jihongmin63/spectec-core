"""Run four edge witnesses against the frozen P4 spec with bounded resources."""

import json
import resource
import subprocess
import time
from pathlib import Path


HERE = Path(__file__).resolve().parent
RUNTIME = HERE.parent
ROOT = RUNTIME.parents[3]
FROZEN = ROOT / "sweeps/remeasure-69145b19/spec-69145b19"
COMBINED = HERE / "edge-combined.spectec"
NAMES = (
    "Extern_init",
    "EBPF_init_packet_in",
    "SwitchCase_inst",
    "SwitchCases_inst",
)


def limit_memory():
    resource.setrlimit(resource.RLIMIT_AS, (4 * 1024**3, 4 * 1024**3))


if __name__ == "__main__":
    COMBINED.write_text(
        (HERE / "witnesses.spectec").read_text()
        + "\n"
        + (HERE / "edge-witnesses.spectec").read_text()
    )
    results = []
    for name in NAMES:
        command = [
            str(RUNTIME / "harness/run.exe"),
            str(FROZEN),
            str(COMBINED),
            f"Audit_run_{name}",
            name,
            "IL",
            "16",
        ]
        start = time.monotonic()
        try:
            process = subprocess.run(
                command, cwd=ROOT, capture_output=True, text=True,
                timeout=30, preexec_fn=limit_memory,
            )
            status = {"kind": "exit", "code": process.returncode}
            stdout, stderr = process.stdout, process.stderr
        except subprocess.TimeoutExpired as exc:
            status = {"kind": "timeout", "seconds": 30}
            stdout = (exc.stdout or b"").decode(errors="replace")
            stderr = (exc.stderr or b"").decode(errors="replace")
        elapsed = round(time.monotonic() - start, 3)
        (HERE / f"edge-{name}.stdout.log").write_text(stdout)
        (HERE / f"edge-{name}.stderr.log").write_text(stderr)
        summary = {
            "name": name,
            "status": status,
            "elapsed_seconds": elapsed,
            "constructor_entries": sum(line.startswith("CONSTRUCTOR\t") for line in stdout.splitlines()),
            "constructor_exits": sum(line.startswith("REL_EXIT\tConstructor_call") for line in stdout.splitlines()),
            "result_lines": [line for line in stdout.splitlines() if line.startswith("RESULT\t")],
            "stderr_tail": stderr.splitlines()[-12:],
        }
        results.append(summary)
        print(json.dumps(summary), flush=True)
    (HERE / "edge-results.json").write_text(json.dumps(results, indent=2) + "\n")

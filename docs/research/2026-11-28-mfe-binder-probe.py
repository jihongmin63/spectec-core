#!/usr/bin/env python3
"""Serial, bounded reproduction of CRC's non-executable equality hazard.

This diagnoses the installed MFE; it is not a confluence checker. No upload,
installation changes, or result-table updates are performed.
"""
import argparse
from datetime import datetime
import hashlib
import json
import os
from pathlib import Path
import selectors
import signal
import subprocess
import time
from zoneinfo import ZoneInfo


def run(maude, feed, timeout, *, loop):
    env = dict(os.environ, TZ="Asia/Seoul", MAUDE_LIB=str(maude.parent))
    started = time.monotonic()
    proc = subprocess.Popen(
        [str(maude), "-no-banner"], stdin=subprocess.PIPE,
        stdout=subprocess.PIPE, stderr=subprocess.STDOUT,
        env=env, start_new_session=True,
    )
    raw = bytearray()
    completed = False
    selector = selectors.DefaultSelector()
    try:
        proc.stdin.write(feed.encode())
        proc.stdin.close()
        selector.register(proc.stdout, selectors.EVENT_READ)
        while time.monotonic() - started < timeout:
            for key, _ in selector.select(0.05):
                chunk = os.read(key.fd, 65536)
                if not chunk:
                    completed = not loop
                    break
                raw.extend(chunk)
            if completed:
                break
            if loop:
                norm = b" ".join(raw.split())
                if b"Error:" in norm:
                    break
                if (b"These are all the critical pairs:" in norm
                        and norm.endswith(b"MFE>")):
                    completed = True
                    break
        return bytes(raw), completed, time.monotonic() - started
    finally:
        if proc.poll() is None:
            os.killpg(proc.pid, signal.SIGKILL)
        proc.wait()
        selector.close()
        proc.stdout.close()


def digest(path):
    return hashlib.sha256(path.read_bytes()).hexdigest()


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--maude", type=Path, required=True)
    parser.add_argument("--mfe-dir", type=Path, required=True)
    parser.add_argument("--out", type=Path, required=True)
    parser.add_argument("--timeout", type=float, default=20)
    args = parser.parse_args()
    if args.timeout <= 0:
        parser.error("--timeout must be positive")
    maude, mfe = args.maude.resolve(), args.mfe_dir.resolve()
    files = [maude, mfe / "src/mfe.maude", mfe / "src/CRChC/crchc3u.maude",
             mfe / "src/FM/full-maude351.maude"]
    for path in files:
        if not path.is_file():
            parser.error(f"missing file: {path}")
    if args.out.exists() and (not args.out.is_dir() or any(args.out.iterdir())):
        parser.error("--out must be a new or empty directory")
    args.out.mkdir(parents=True, exist_ok=True)
    metadata = {
        "started_kst": datetime.now(ZoneInfo("Asia/Seoul")).isoformat(),
        "timeout_per_process": args.timeout,
        "files_sha256": {str(p): digest(p) for p in files},
        "cases": {},
    }
    variants = {
        "extra-equality": "ceq b = d if c = Y .",
        "match-control": "ceq b = d if Y := c .",
        "unconditional-control": "eq b = d .",
        "deleted-control": "",
    }
    warning = "is used before it is bound"
    yes = "The specification is locally-confluent."
    pending = "The following critical pairs must be proved joinable"
    for name, rule in variants.items():
        module = f"""set include BOOL off .
(mod SPEC is
sort V .
ops a b c d p q : -> V .
var Y : V .
{rule}
ceq a = p if b = d .
eq a = q .
endm)
"""
        feed = (f"load {mfe / 'src/mfe.maude'}\n" + module
                + "(select tool CRC .)\n(check Church-Rosser SPEC .)\n"
                + "(show all critical pairs .)\n")
        (args.out / f"{name}.maude").write_text(feed)
        raw, complete, seconds = run(maude, feed, args.timeout, loop=True)
        (args.out / f"{name}.out").write_bytes(raw)
        norm = " ".join(raw.decode(errors="replace").split())
        expected = yes if name in ("extra-equality", "deleted-control") else pending
        reproduced = complete and expected in norm
        if name == "extra-equality":
            reproduced = reproduced and warning in norm and "unfeasible" in norm
        else:
            reproduced = reproduced and warning not in norm
        result = {"complete": complete, "seconds": seconds,
                  "warning": warning in norm, "local_confluence_claim": yes in norm,
                  "pending_pairs": pending in norm, "reproduced": reproduced}
        metadata["cases"][name] = result
        (args.out / "metadata.json").write_text(json.dumps(metadata, indent=2) + "\n")
        print(f"{name}: {json.dumps(result)}", flush=True)
    return 0 if all(r["reproduced"] for r in metadata["cases"].values()) else 1


if __name__ == "__main__":
    raise SystemExit(main())

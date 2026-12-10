#!/usr/bin/env python3
"""Lossless, ordered proof-rule projection from an existing export (no execution)."""
import argparse
import hashlib
import json
import os
import time
from datetime import datetime
from pathlib import Path

os.environ["TZ"] = "Asia/Seoul"
time.tzset()


def project(bundle, output):
    started = time.monotonic()
    manifest = json.loads((bundle / "manifest.json").read_text())
    expected = dict(manifest["files"])
    origin_bytes = (bundle / "origins.json").read_bytes()
    if hashlib.md5(origin_bytes).hexdigest() != expected["origins.json"]:
        raise ValueError("origins digest differs from export manifest")
    order = json.loads(origin_bytes)["proof_outputs"]
    wanted, found = set(order), {}
    sha, md5 = hashlib.sha256(), hashlib.md5()
    with (bundle / "provenance.jsonl").open("rb") as source:
        for line in source:
            sha.update(line)
            md5.update(line)
            if not line.startswith(b'{"id":'):
                raise ValueError("unexpected provenance record format")
            identifier = int(line[6 : line.index(b",")])
            if identifier in wanted:
                if identifier in found:
                    raise ValueError("duplicate provenance id")
                found[identifier] = line
    if md5.hexdigest() != expected["provenance.jsonl"]:
        raise ValueError("provenance digest differs from export manifest")
    if set(found) != wanted:
        raise ValueError("missing proof rule")
    output.mkdir(parents=True, exist_ok=False)
    destination = output / "proof-rules.jsonl"
    with destination.open("xb") as target:
        for identifier in order:
            target.write(found[identifier])
    content = destination.read_bytes()
    report = {
        "time_kst": datetime.now().astimezone().isoformat(),
        "bundle": str(bundle.resolve()),
        "source_sha256": sha.hexdigest(),
        "source_md5": md5.hexdigest(),
        "projected_sha256": hashlib.sha256(content).hexdigest(),
        "projected_md5": hashlib.md5(content).hexdigest(),
        "proof_rules": len(order),
        "unique_ids": len(wanted),
        "seconds": time.monotonic() - started,
    }
    (output / "projection.json").write_text(json.dumps(report, indent=2) + "\n")
    print(json.dumps(report))


if __name__ == "__main__":
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("bundle", type=Path)
    parser.add_argument("fresh_output", type=Path)
    args = parser.parse_args()
    project(args.bundle, args.fresh_output)

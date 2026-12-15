#!/bin/bash
set -uo pipefail
cd /root/spectec-core
out=paper/evidence/2026-12-15-confluence-unknown-reanalysis/batches/numeric
python3 "$out/write_results.py" > "$out/results-run.log" 2>&1
status=$?
printf '%s\n' "$status" > "$out/results-run.exit"
exit "$status"

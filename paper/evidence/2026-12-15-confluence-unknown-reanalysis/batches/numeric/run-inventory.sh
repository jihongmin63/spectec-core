#!/bin/bash
set -uo pipefail
cd /root/spectec-core
out=paper/evidence/2026-12-15-confluence-unknown-reanalysis/batches/numeric
python3 "$out/check_inventory.py" > "$out/inventory.log" 2>&1
status=$?
printf '%s\n' "$status" > "$out/inventory.exit"
exit "$status"

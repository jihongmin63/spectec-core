#!/bin/bash
set -uo pipefail
cd /root/spectec-core
out=paper/evidence/2026-12-15-confluence-unknown-reanalysis/batches/numeric
spec=sweeps/remeasure-69145b19/spec-69145b19
mkdir -p "$out/edge-logs"
: > "$out/edge-status.tsv"
printf 'case\tmode\tselected\texit\n' > "$out/edge-status.tsv"
for item in 'sat_s0 bin_satplus' 'sat_w0 bin_satplus' 'satminus_s0 bin_satminus' 'nat_negative nat_of_integerValue' 'nat_s0 nat_of_integerValue' 'div_zero bin_div' 'div_nonexact bin_div' 'div_exact bin_div' 'write_s0 write_value_from_bits'"'" 'write_w0 write_value_from_bits'"'"; do
  read -r case_name selected <<< "$item"
  for mode in IL SL; do
    printf 'RUN %s %s %s\n' "$case_name" "$mode" "$selected"
    timeout 75s "$out/numeric-harness.exe" "$spec" "$out/edge-cases.spectec" "Audit_$case_name" "$mode" all false "$selected" > "$out/edge-logs/$case_name-$mode.log" 2>&1
    status=$?
    printf '%s\t%s\t%s\t%s\n' "$case_name" "$mode" "$selected" "$status" >> "$out/edge-status.tsv"
    printf 'EXIT %s %s %s\n' "$case_name" "$mode" "$status"
  done
done

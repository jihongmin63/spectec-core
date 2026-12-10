#!/bin/bash
# Emit every symbol's CTRS slice and plain TRS with both frozen binaries.
set -u
here=/work/runs/remeasure-69145b19/changeset
B=/work/runs/remeasure-69145b19/bin
cd "$here"
for kind in slice trs; do for n in 69145b19 d3c94122; do
  seq 0 1019 | sed "s|^|$n $B/spectec-$n $kind |"
done; done | xargs -P 14 -L 1 "$here/emit_one.sh"
TZ=Asia/Seoul date '+%FT%T%:z' > "$here/finished_at.txt"

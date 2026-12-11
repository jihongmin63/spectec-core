#!/bin/bash
# Emit the 112 changed symbols' CTRS slice and plain TRS, pinned to the monitor CPUs
# (6,7,14,15,22,23,30,31) at nice 19 while another sweep holds the measurement slots.
set -u
here=/root/spectec-core/sweeps/remeasure-69145b19/inputcheck
cd "$here"
TZ=Asia/Seoul date '+%FT%T%:z' > started_at.txt
n=$(wc -l < termination-symbols.txt)
for kind in slice trs; do seq 0 $((n-1)) | sed "s|^|$kind |"; done |
  taskset -c 6,7,14,15,22,23,30,31 nice -n 19 xargs -P 8 -L 1 "$here/scripts/emit_one.sh"
TZ=Asia/Seoul date '+%FT%T%:z' > finished_at.txt

#!/bin/bash
# Execution validation (check_diff_p4.sh, harness d0171415) with the frozen 69145b19 build.
set -u
V=/work/runs/remeasure-69145b19/validation-20261210-193700
export EXE=/work/runs/remeasure-69145b19/bin/spectecx-69145b19 BIN=/work/runs/remeasure-69145b19/bin/spectec-69145b19 OUT_DIR=$V
export SPECTEC_MAUDE_BIN=/work/wt-nr69/spectec/tools/maude/maude
TZ=Asia/Seoul date '+%FT%T%:z' > $V/started_at.txt
env | grep -E '^(EXE|BIN|OUT_DIR|SPECTEC_MAUDE_BIN|ITIMEOUT|BATCH_TIMEOUT|CHUNK|RESCHUNK)=' | sort > $V/env.txt
bash /work/wt-nrp/eval/validation/check_diff_p4.sh
echo $? > $V/exit_code.txt
TZ=Asia/Seoul date '+%FT%T%:z' > $V/finished_at.txt

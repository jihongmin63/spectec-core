#!/bin/bash
# Execution validation (eval/validation/check_diff_p4.sh) with the frozen build used by
# the builtin-rules-20261215 termination/confluence measurements.
set -u
V=/root/spectec-core/sweeps/validation-builtin-rules-20261217
export EXE=$V/bin/spectecx BIN=$V/bin/spectec OUT_DIR=$V
export SPECTEC_MAUDE_BIN=/root/spectec-core/spectec/tools/maude/maude
TZ=Asia/Seoul date '+%FT%T%:z' > $V/started_at.txt
env | grep -E '^(EXE|BIN|OUT_DIR|SPECTEC_MAUDE_BIN|ITIMEOUT|BATCH_TIMEOUT|CHUNK|RESCHUNK)=' | sort > $V/env.txt
bash /root/spectec-core/eval/validation/check_diff_p4.sh > $V/run.log 2>&1
echo $? > $V/exit_code.txt
TZ=Asia/Seoul date '+%FT%T%:z' > $V/finished_at.txt

#!/bin/sh
# Control (original inputs, same 94 short jobs), then the 15 long jobs with fixed inputs.
cd "$(dirname "$0")/.." || exit 1
taskset -c 30,31 nice -n 19 python3 -B code/run_recheck.py --inputs inputs --out original-short --variant original --max-source-seconds 60 > original-short.out 2>&1
taskset -c 30,31 nice -n 19 python3 -B code/run_recheck.py --inputs inputs --out fixed-long --variant fixed --min-source-seconds 60.0001 > fixed-long.out 2>&1

#!/bin/bash
# Exit when the termination run ends, a new ERROR/HARNESS_TIMEOUT verdict appears, or the supervisor disappears.
T=$1; seen=${2:-0}
while true; do
  state=$(python3 -c "import json;print(json.load(open('$T/progress.json'))['state'])")
  case $state in complete|deadline_reached|interrupted|stopped) echo "STATE $state"; break;; esac
  bad=$(awk -F'\t' 'NR>1 && ($3=="ERROR" || $3=="HARNESS_TIMEOUT")' $T/results.tsv | wc -l)
  if [ "$bad" -gt "$seen" ]; then echo "BAD $bad"; awk -F'\t' 'NR>1 && ($3=="ERROR" || $3=="HARNESS_TIMEOUT")' $T/results.tsv; break; fi
  pgrep -f "$T/code/termination_full.py $T" > /dev/null || { echo "SUPERVISOR GONE (state $state)"; break; }
  sleep 120
done
TZ=Asia/Seoul date '+%FT%T%:z'; grep -E '결과 기록|상태' $T/STATUS.txt | head -3; cat $T/summary.tsv

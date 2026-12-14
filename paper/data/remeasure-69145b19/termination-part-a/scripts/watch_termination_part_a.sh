#!/bin/bash
# Watch a termination_full.py run. Exit when the run reaches a terminal state, when the number of
# rows whose verdict is ERROR, HARNESS_TIMEOUT, YES or NO exceeds SEEN, or when the supervisor disappears.
# usage: watch_termination_part_a.sh RUN [SEEN]
# Runs pinned to the run's monitor CPUs so that it adds no load to the measurement slots.
T=$1; seen=${2:-0}
cpus=$(python3 -I -c "import json,sys;print(','.join(map(str,json.load(open(sys.argv[1]+'/config.json'))['monitor_cpus'])))" "$T")
[ -z "$WATCH_PINNED" ] && exec env WATCH_PINNED=1 taskset -c "$cpus" "$0" "$@"
flagged() { awk -F'\t' 'NR>1 && ($3=="ERROR" || $3=="HARNESS_TIMEOUT" || $3=="YES" || $3=="NO")' "$T/results.tsv"; }
while true; do
  state=$(python3 -I -c "import json,sys;print(json.load(open(sys.argv[1]+'/progress.json'))['state'])" "$T")
  case $state in complete|deadline_reached|interrupted|stopped) echo "STATE $state"; break;; esac
  n=$(flagged | wc -l)
  if [ "$n" -gt "$seen" ]; then echo "FLAGGED $n (was $seen)"; flagged; break; fi
  pgrep -f "$T/code/termination_full.py $T\$" > /dev/null || { echo "SUPERVISOR GONE (state $state)"; break; }
  sleep 300
done
TZ=Asia/Seoul date '+%FT%T%:z'; grep -E '결과 기록|상태' "$T/STATUS.txt" | head -3; cat "$T/summary.tsv"

#!/bin/bash
# Wait for both termination part B and confluence-matching-fix (390 jobs) to finish,
# then run the 14 unchanged-symbol termination jobs solo under a 32 GiB per-job RSS limit.
# Cancel before start: touch /root/spectec-core/sweeps/termination-32g-reruns/stop.request
set -u
export TZ=Asia/Seoul
ROOT=/root/spectec-core/sweeps/termination-32g-reruns
CONF=/root/spectec-core/sweeps/confluence-matching-fix
PARTB=/root/spectec-core/sweeps/remeasure-69145b19/termination-30m-part-b-20261212-133033
POLL=${POLL:-120}
STATUS=$ROOT/WAITER-STATUS.txt
LOG=$ROOT/waiter.log
exec 9>"$ROOT/waiter.lock"
flock -n 9 || exit 0

log() { printf '[%s] %s\n' "$(date '+%FT%T%:z')" "$*" >> "$LOG"; }
status() { printf 'P4 종료성 32GiB 단독 재측정 (14작업) 대기\n갱신: %s\n%s\n' "$(date '+%FT%T%:z')" "$*" > "$STATUS"; }

log "waiter start pid $$"
while true; do
  [ -e "$ROOT/stop.request" ] && { log "stop.request present; not starting"; status '상태: stopped'; exit 1; }
  partb_alive=0
  pgrep -f "$PARTB/code/termination_full.py $PARTB" > /dev/null && partb_alive=1
  conf_waiter_alive=0
  pgrep -f "$CONF/code/start_after_part_b.sh" > /dev/null && conf_waiter_alive=1
  conf_sup_alive=0
  pgrep -f "$CONF/confluence-direct-30m-.*/code/termination_full.py" > /dev/null && conf_sup_alive=1
  conf_state=$(grep '^상태:' "$CONF/WAITER-STATUS.txt" 2>/dev/null | head -n 1 || echo 'unknown')
  if [ "$partb_alive" = 0 ] && [ "$conf_waiter_alive" = 0 ] && [ "$conf_sup_alive" = 0 ]; then
    case "$conf_state" in
      "상태: ended"*) log "confluence-matching-fix ended ($conf_state); proceeding to 14-job rerun"; break;;
      "상태: stopped"*|"상태: not_started"*) log "confluence waiter stopped ($conf_state); not starting"; status "상태: not_started ($conf_state)"; exit 1;;
    esac
  fi
  status "상태: waiting
종료성 B: $([ $partb_alive = 1 ] && echo 실행 중 || echo 종료)
합류성 재측정: $conf_state (대기/감독 $([ $conf_waiter_alive = 1 -o $conf_sup_alive = 1 ] && echo 실행 중 || echo 종료))
합류성 재측정 종료 후 14작업(조기 RL 10 + NaTT ERROR 4, 32GiB 단독)을 자동 시작한다. 취소: $ROOT/stop.request"
  sleep "$POLL"
done

ts=$(date +%Y%m%d-%H%M%S)
RUN=$ROOT/run-$ts
log "start 14-job 32GiB rerun in $RUN"
status "상태: running
실행: $RUN"
python3 -B "$ROOT/run_14_jobs.py" "$RUN" >> "$LOG" 2>&1
rc=$?
log "14-job rerun ended: rc $rc"
status "상태: ended (rc=$rc)
실행: $RUN"

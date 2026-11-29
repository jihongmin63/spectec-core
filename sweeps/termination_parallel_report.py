"""Atomic, continuously readable comparison summaries from independent TSVs."""
import datetime as dt
import json
import time

from termination_monitor import VERDICTS, KST, atomic_write, read_rows, stamp


def summarize_parallel(rows_by_tool, states, resources, deadline_epoch):
    symbols=resources['symbols']
    expected=set(symbols)
    if len(expected)!=len(symbols):
        raise ValueError('Duplicate configured symbols')
    tools=list(resources['tools'])
    per_tool, completed_sets, yes_sets = {}, [], []
    for tool in tools:
        counts=dict.fromkeys(VERDICTS,0)
        rows=rows_by_tool.get(tool,[])
        seen, yes, seconds = set(),set(),0.
        for row in rows:
            symbol=row['symbol']
            if row['tool']!=tool or symbol not in expected or symbol in seen:
                raise ValueError('Foreign or duplicate result row')
            seen.add(symbol)
            counts[row['verdict']]+=1
            seconds+=row['seconds']
            if row['verdict']=='YES': yes.add(symbol)
        status=states.get(tool,{'state':'queued'})
        pending=[s for s in symbols if s not in seen]
        per_tool[tool]=dict(counts,completed=len(seen),remaining=len(pending),seconds=seconds,
                            state=status['state'],reason=status.get('reason'),
                            next_unrecorded_symbol=pending[0] if pending else None,
                            resources=status.get('resources',{}),updated_at=status.get('updated_at'))
        completed_sets.append(seen); yes_sets.append(yes)
    all_states={s['state'] for s in per_tool.values()}
    terminal_priority=('resource_limited','blocked_resource_setup','interrupted','deadline_reached','stopped')
    state=next((s for s in terminal_priority if s in all_states),None)
    if state is None:
        state='complete' if all(v['state']=='complete' and v['remaining']==0 for v in per_tool.values()) else 'running'
    return dict(state=state,updated_at=stamp(),completed=sum(v['completed'] for v in per_tool.values()),
                total=len(tools)*len(symbols),per_tool=per_tool,
                common_completed=len(set.intersection(*completed_sets)) if completed_sets else 0,
                common_yes=len(set.intersection(*yes_sets)) if yes_sets else 0,
                max_remaining_budget_seconds=max((v['remaining'] for v in per_tool.values()),default=0)*resources['timeout_seconds'],
                timeout_seconds=resources['timeout_seconds'],memory_mode=resources['memory_mode'],
                deadline_epoch=deadline_epoch,
                deadline_at=dt.datetime.fromtimestamp(deadline_epoch,KST).isoformat(timespec='seconds'),
                until_deadline_seconds=max(0,deadline_epoch-time.time()))


def collect_parallel(run,config):
    rows,states={},{}
    for tool in config['tools']:
        directory=run/'tools'/tool
        rows[tool]=read_rows(directory/'results.tsv')
        path=directory/'worker-state.json'
        states[tool]=json.loads(path.read_text()) if path.exists() else {'state':'queued'}
    return summarize_parallel(rows,states,config,config['deadline_epoch'])


def publish_parallel(run,summary):
    atomic_write(run/'progress.json',json.dumps(summary,ensure_ascii=False,indent=2)+'\n')
    columns=['tool','state','completed','remaining',*VERDICTS,'seconds']
    table=['\t'.join(columns)]
    for tool,s in summary['per_tool'].items():
        table.append('\t'.join([tool]+[str(s[k]) for k in columns[1:]]))
    atomic_write(run/'summary.tsv','\n'.join(table)+'\n')
    lines=['P4 종료성 병렬 비교 — 진행 상태',
           '갱신: '+summary['updated_at']+' (15초 주기; 오래된 시각이면 감독 프로세스 확인)',
           '상태: '+summary['state'],
           '단계: '+summary.get('phase','measurement'),
           f"완료: {summary['completed']:,} / {summary['total']:,}",
           f"심볼·도구당 prover 실행 제한: {summary['timeout_seconds']/60:g}분 (전처리 별도)",
           '메모리 방식: '+summary['memory_mode']+' (system_watchdog은 도구별 강제 상한 없음)',
           '자동 중단: '+summary['deadline_at'],
           f"남은 마감 시간: {summary['until_deadline_seconds']/3600:.2f}시간",
           f"공통 완료 심볼: {summary['common_completed']}; 공통 YES: {summary['common_yes']}",
           '초기 작은 slice 평균을 전체 ETA로 외삽하지 않습니다.',
           'CPU·RSS 지표는 worker 누적/표본값이며 개별 심볼의 정확한 자원 사용량이 아닙니다.',
           'TIMEOUT/MAYBE는 미증명입니다. NO는 원명세 비종료의 확정 증거가 아닙니다.',
           '',*table,'']
    for tool,s in summary['per_tool'].items():
        r=s['resources']
        lines.append(f"{tool}: 다음 미기록 심볼={s['next_unrecorded_symbol']}; "
                     f"RSS 합={r.get('rss_sum_bytes',0)/2**30:.2f}GiB; "
                     f"관측 최대={r.get('sampled_rss_peak_bytes',0)/2**30:.2f}GiB")
        if s['reason']: lines.append('  중단 이유: '+s['reason'])
    if summary.get('reason'): lines.append('전체 상태 이유: '+summary['reason'])
    atomic_write(run/'STATUS.txt','\n'.join(lines)+'\n')

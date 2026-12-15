#!/usr/bin/env python3
"""Persist the authorized audit in tmux and resume unfinished coordinator turns."""
import csv
import json
import os
from pathlib import Path
import subprocess
from datetime import datetime, timezone

RUN = Path(__file__).resolve().parent
CONFIG = json.loads((RUN / 'launch-config.json').read_text())
OUTPUT = Path(CONFIG['output'])
TARGETS = {row['symbol']: row['best'] for row in json.loads((RUN / 'targets.json').read_text())}
STATE = {'session': CONFIG['session'], 'launcher_pid': os.getpid(),
         'manager': CONFIG['manager'], 'subagents': CONFIG['subagents'],
         'total': len(TARGETS), 'reviewed': 0}

def update(**changes):
    STATE.update(changes)
    STATE['updated_at'] = datetime.now(timezone.utc).isoformat()
    tmp = RUN / 'status.json.tmp'
    tmp.write_text(json.dumps(STATE, ensure_ascii=False, indent=2) + '\n')
    tmp.replace(RUN / 'status.json')

def report(message):
    print(datetime.now(timezone.utc).isoformat(), message, flush=True)

def coverage():
    path = OUTPUT / 'results.tsv'
    if not path.exists():
        return 0, False
    try:
        with path.open(newline='') as stream:
            reader = csv.DictReader(stream, delimiter='\t')
            if reader.fieldnames != ['정의', '도구 최선 결과', '검토 판정', '근거']:
                return 0, False
            rows = list(reader)
        seen = set()
        for row in rows:
            symbol = row['정의']
            if symbol in seen or symbol not in TARGETS:
                return len(seen), False
            if row['도구 최선 결과'] != TARGETS[symbol] or row['검토 판정'] not in {'TRUE', 'FALSE', 'UNKNOWN'}:
                return len(seen), False
            if not row['근거'] or not row['근거'].strip() or None in row:
                return len(seen), False
            seen.add(symbol)
        return len(seen), seen == set(TARGETS) and (OUTPUT / 'summary.md').is_file()
    except (OSError, KeyError, csv.Error, TypeError):
        return 0, False

def main():
    thread_id = None
    attempt = 0
    stale_turns = 0
    previous_count = 0
    while True:
        attempt += 1
        prefix = RUN / f'attempt-{attempt:03d}'
        command = CONFIG['base_command'] + ['exec']
        if thread_id:
            command += ['resume', '--json', '-o', str(prefix) + '-last.txt', thread_id, '-']
            prompt_path = RUN / 'resume.txt'
        else:
            command += ['--strict-config', '--json', '-o', str(prefix) + '-last.txt', '-']
            prompt_path = RUN / 'prompt.txt'
        report(f'Starting coordinator attempt {attempt}: gpt-6-sol / xhigh; subagents gpt-6-sol / high')
        update(state='starting', attempt=attempt, thread_id=thread_id)
        with prompt_path.open() as prompt, open(str(prefix) + '-stderr.log', 'w') as errors, open(str(prefix) + '-events.jsonl', 'w') as events:
            process = subprocess.Popen(command, cwd=CONFIG['root'], stdin=prompt,
                                       stdout=subprocess.PIPE, stderr=errors, text=True, bufsize=1)
            update(state='running', coordinator_pid=process.pid)
            for line in process.stdout:
                events.write(line)
                events.flush()
                try:
                    event = json.loads(line)
                except json.JSONDecodeError:
                    continue
                if event.get('type') == 'thread.started':
                    thread_id = event['thread_id']
                    update(thread_id=thread_id)
                    report(f'Coordinator thread: {thread_id}')
                if event.get('type') in {'item.completed', 'turn.completed'}:
                    count, _ = coverage()
                    update(reviewed=count)
            returncode = process.wait()
        count, complete = coverage()
        update(returncode=returncode, reviewed=count)
        report(f'Attempt {attempt} exited {returncode}; reviewed {count}/{len(TARGETS)}')
        if returncode != 0:
            update(state='error', detail=f'See {prefix.name}-stderr.log and events.jsonl')
            return
        if (OUTPUT / 'BLOCKED.md').exists():
            update(state='blocked', detail=str(OUTPUT / 'BLOCKED.md'))
            return
        if complete:
            update(state='complete')
            report('Audit coverage and output format verified complete.')
            return
        if not thread_id:
            update(state='error', detail='No coordinator thread id available for resume')
            return
        stale_turns = stale_turns + 1 if count <= previous_count else 0
        previous_count = count
        if stale_turns >= 3:
            update(state='needs_attention', detail='Three coordinator turns ended without new validated rows')
            return
        report('Resuming unfinished coordinator thread.')

if __name__ == '__main__':
    try:
        main()
    except BaseException as error:
        update(state='error', detail=f'{type(error).__name__}: {error}')
        raise

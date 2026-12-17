#!/usr/bin/env python3
"""Run the requested read-only Claude audit and retain public outputs and status."""
import datetime as dt
import hashlib
import json
from pathlib import Path
import subprocess
import traceback

OUT = Path(__file__).resolve().parent
BINARY = '/root/.vscode-server/extensions/anthropic.claude-code-2.1.346-linux-x64/resources/native-binary/claude'


def stamp():
    return dt.datetime.now(dt.timezone.utc).isoformat()


def public_event(value):
    if isinstance(value, dict):
        if value.get('type') in ('thinking', 'redacted_thinking'):
            return None
        return {k: public_event(v) for k, v in value.items()
                if k not in ('thinking', 'signature')}
    if isinstance(value, list):
        return [cleaned for item in value if (cleaned := public_event(item)) is not None]
    return value


def main():
    status_path = OUT / 'status.json'
    assert not status_path.exists(), 'Refusing to overwrite an existing audit'
    command = [BINARY, '-p', '--model', 'claude-opus-5-5', '--effort', 'max',
               '--tools', 'Read,Glob,Grep', '--allowedTools', 'Read,Glob,Grep',
               '--safe-mode', '--restricted', '--strict-mcp-config',
               '--mcp-config', '{"mcpServers":{}}', '--permission-mode', 'dontAsk',
               '--no-session-persistence', '--output-format', 'stream-json', '--verbose']
    (OUT / 'command.json').write_text(json.dumps(command, indent=2) + '\n')
    state = dict(state='starting', started_at=stamp(), requested_model='claude-opus-5-5',
                 requested_effort='max', cwd=str(OUT / 'input'),
                 tool_calls=0, observed_models=[],
                 prompt_sha256=hashlib.sha256((OUT / 'prompt.md').read_bytes()).hexdigest())

    def save():
        state['updated_at'] = stamp()
        temporary = status_path.with_suffix('.json.tmp')
        temporary.write_text(json.dumps(state, indent=2) + '\n')
        temporary.replace(status_path)

    save()
    result_event = None
    try:
        with (OUT / 'stderr.log').open('x') as err, (OUT / 'events.jsonl').open('x') as events:
            process = subprocess.Popen(command, cwd=OUT / 'input', stdin=subprocess.PIPE,
                                       stdout=subprocess.PIPE, stderr=err, text=True, bufsize=1)
            state.update(state='running', pid=process.pid)
            save()
            process.stdin.write((OUT / 'prompt.md').read_text())
            process.stdin.close()
            for line in process.stdout:
                try:
                    event = public_event(json.loads(line))
                except json.JSONDecodeError:
                    # Do not interpret unexpected CLI output as a completed review.
                    state['unexpected_output_lines'] = state.get('unexpected_output_lines', 0) + 1
                    save()
                    continue
                events.write(json.dumps(event, ensure_ascii=False) + '\n')
                events.flush()
                model = event.get('model') or event.get('message', {}).get('model')
                if model and model not in state['observed_models']:
                    state['observed_models'].append(model)
                for block in event.get('message', {}).get('content', []):
                    if isinstance(block, dict) and block.get('type') == 'tool_use':
                        state['tool_calls'] += 1
                        state['last_tool'] = block.get('name')
                        print(stamp(), 'tool', block.get('name'), flush=True)
                if event.get('type') == 'result':
                    result_event = event
                    (OUT / 'result.json').write_text(json.dumps(event, indent=2, ensure_ascii=False) + '\n')
                    if event.get('result'):
                        (OUT / ('report.md' if not event.get('is_error') else 'error.md')).write_text(event['result'] + '\n')
                save()
            code = process.wait()
        successful = code == 0 and result_event is not None and not result_event.get('is_error')
        state.update(state='complete' if successful else 'failed', exit_code=code,
                     finished_at=stamp(), result_subtype=(result_event or {}).get('subtype'))
        save()
        print(state['state'], 'tool_calls', state['tool_calls'], flush=True)
        return 0 if successful else 1
    except BaseException as error:
        state.update(state='failed', error=repr(error), finished_at=stamp())
        save()
        traceback.print_exc()
        return 1


if __name__ == '__main__':
    raise SystemExit(main())

#!/usr/bin/env python3
"""Validate a complete fresh matrix and every preserved attempt before selecting roots.

Population extraction and known-cycle crosschecks are mechanical evidence.
They are not a manual source audit and do not turn solver NO into source NO.
"""
import argparse
import collections
import csv
import datetime
import hashlib
import json
import math
from pathlib import Path
import signal

SOLVER = {'YES', 'NO', 'MAYBE', 'TIMEOUT', 'ERROR', 'DEGENERATE'}
INFRA = {'INFRA_ERROR', 'RESOURCE_LIMIT', 'HARNESS_TIMEOUT'}
TOOLS = ('aprove', 'natt', 'nattpp', 'muterm', 'nti', 'mint')


def read(path):
    return json.loads(path.read_text())


def sha(path):
    with path.open('rb') as stream:
        return hashlib.file_digest(stream, 'sha256').hexdigest()


def write(path, obj):
    path.write_text(json.dumps(obj, ensure_ascii=False, indent=2)+'\n')


def nonnegative(value):
    assert isinstance(value, (int, float)) and not isinstance(value, bool)
    assert math.isfinite(value) and value >= 0


def header_verdict(tool, path, allow_unterminated):
    """Independently inspect the saved header, excluding AProVE's proof echo.

    A saved log supplies the token, not its original observation time.
    """
    with path.open('rb') as stream:
        for line in stream:
            if not line.endswith(b'\n') and not allow_unterminated:
                return None
            token = line.strip().decode('utf-8', errors='replace')
            if tool == 'aprove':
                if token.startswith('proof of '):
                    return None
                if token == 'KILLED':
                    return 'TIMEOUT'
                if token in ('YES', 'NO', 'MAYBE', 'TIMEOUT'):
                    return token
            else:
                return token if token in ('YES', 'NO', 'MAYBE', 'TIMEOUT') else None
    return None


def classify(record, observed):
    """Check recorded timing/exit facts and reproduce the adapter's classification."""
    for key in ('seconds', 'decision_seconds', 'wall_seconds'):
        nonnegative(record[key])
    assert record['decision_seconds'] <= record['seconds'] <= record['wall_seconds']
    assert record['timeout_seconds'] == 1800
    assert isinstance(record['timed_out'], bool)
    assert record['first_global_verdict'] == observed
    when = record['first_global_verdict_seconds']
    if observed is None:
        assert when is None
    else:
        nonnegative(when)
        assert when <= record['seconds']
    natural = record['natural_exit_code']
    assert natural is None or (isinstance(natural, int) and not isinstance(natural, bool))
    assert natural not in (126, 127, -signal.SIGKILL, -signal.SIGTERM, -signal.SIGINT)
    if natural is not None and natural != 0:
        return 'ERROR'
    if record['timed_out'] or record['decision_seconds'] > 1800:
        return observed if observed in ('YES', 'NO') and when <= 1800 else 'TIMEOUT'
    if observed is None:
        return 'ERROR'
    return observed


def audit(run, out):
    assert not out.exists(), 'Use a fresh audit output directory'
    progress, config, manifest = (read(run/n) for n in ('progress.json','config.json','manifest.json'))
    assert progress['state'] == 'complete', 'The final matrix is not complete'
    symbols = config['symbols']
    assert len(symbols) == len(set(symbols)) and set(config['tools']) == set(TOOLS)
    assert config['timeout_seconds'] == 1800 and config['tool_slots']['aprove'] == 1
    assert len(config['slots']) == 6
    expected = {(s,t) for s in symbols for t in TOOLS}
    assert manifest['definitions'] == len(symbols)
    assert manifest['jobs'] == len(expected) and manifest['budget_seconds'] == 1800
    assert progress['completed'] == progress['total'] == len(expected)
    assert sha(run/'manifest.json') == (run/'manifest.sha256').read_text().strip()
    config_sha = hashlib.sha256(json.dumps(config, sort_keys=True).encode()).hexdigest()
    assert config_sha == (run/'config.sha256').read_text().strip()
    checked = {}
    def verify(path, expected_hash):
        path = Path(path)
        actual = checked.setdefault(str(path), None)
        if actual is None:
            actual = checked[str(path)] = sha(path)
        assert actual == expected_hash, ('hash mismatch', str(path))
    for f in manifest['files']:
        verify(f['path'], f['sha256'])
    inputs = read(run/'inputs.json')
    tool_config = read(run/'tool-config.json')
    manifest_sha = sha(run/'manifest.json')
    manifest_paths = {str(Path(f['path']).resolve()): f['sha256'] for f in manifest['files']}
    for name in ('config.json', 'inputs.json', 'tool-config.json', 'symbols.tsv'):
        assert manifest_paths.get(str((run/name).resolve())) == sha(run/name)
    for symbol in symbols:
        for tool in TOOLS:
            source = inputs[symbol]['files'][tool]
            assert manifest_paths.get(str(Path(source['path']).resolve())) == source['sha256']

    def validate_adapter(attempt, key, require_raw=False):
        adapter = read(attempt/'solver-result.json')
        assert (adapter['symbol'], adapter['tool']) == key
        assert adapter['verdict'] in SOLVER
        nonnegative(adapter['seconds'])
        assert adapter['timeout_seconds'] == 1800
        assert adapter['config_sha256'] == config_sha
        assert adapter['manifest_sha256'] == manifest_sha
        record = inputs[key[0]]
        if require_raw or (attempt/'raw.tsv').exists():
            lines = (attempt/'raw.tsv').read_text().splitlines()
            fingerprint = hashlib.sha256(json.dumps(dict(symbol=key[0], tool=key[1],
                timeout=1800.0, input=record.get('files', {}).get(key[1])), sort_keys=True).encode()).hexdigest()
            assert len(lines) == 2 and lines[0] == '# spectec-termination-v1\t'+fingerprint
            row = lines[1].split('\t')
            assert len(row) == 6 and row[:3] == [*key, adapter['verdict']]
            assert math.isclose(float(row[4]), adapter['seconds'], abs_tol=1e-6)
        if not adapter['solver_invoked']:
            assert adapter['seconds'] == 0
            if record.get('export_error'):
                assert adapter['verdict'] == 'ERROR' and adapter['stage'] == 'export'
            else:
                assert record['empty'] and adapter['verdict'] == 'DEGENERATE'
            return adapter
        assert not record.get('empty') and not record.get('export_error')
        source = record['files'][key[1]]
        assert adapter['input'] == dict(source, bytes=Path(source['path']).stat().st_size)
        verify(source['path'], source['sha256'])
        spec = tool_config['tools'][key[1]]
        orders = ('Linear LPO MaxPlus StdMat(2) SPO(Model(Finite)) '
                  'RPLex(WPO(MaxPlus),StdMat(2)) SPO(RTLex(Mark(MaxPlus),Mark(Linear))) '
                  'LexMat(3) SPO(Model(LexMat(3))) SPO(RTLex(Mark(MaxPlus),Mark(MaxPlus)))')
        arguments = {'aprove':[source['path'],'1800'], 'natt':[source['path'],'-V'],
            'nattpp':['-q',source['path']], 'muterm':['-i',source['path']],
            'nti':[source['path'],'-v'], 'mint':['-o',orders,source['path']]}
        assert adapter['command'] == [spec['executable']]+arguments[key[1]]
        assert adapter['cwd'] == spec['cwd']
        assert adapter['tmpdir'] == str(attempt/'tmp')
        environment = dict(tool_config['environment'])
        environment.update(TMPDIR=str(attempt/'tmp'), TMP=str(attempt/'tmp'),
                           TEMP=str(attempt/'tmp'), TZ='Asia/Seoul')
        assert adapter['environment_sha256'] == hashlib.sha256(
            json.dumps(environment,sort_keys=True).encode()).hexdigest()
        invocation = read(attempt/'invocation.json')
        assert all(adapter[k] == v for k,v in invocation.items())
        for channel in ('stdout','stderr'):
            assert Path(adapter[channel]['path']) == attempt/'proofs'/key[1]/('solver.'+channel)
            verify(adapter[channel]['path'], adapter[channel]['sha256'])
        observed = header_verdict(key[1], Path(adapter['stdout']['path']),
            adapter['natural_exit_code'] is not None and not adapter['timed_out'])
        assert classify(adapter, observed) == adapter['verdict']
        return adapter

    final = {}
    chosen = set()
    for path in sorted((run/'tools').glob('*/jobs/*/result.json')):
        result = read(path)
        key = result['symbol'], result['tool']
        assert key in expected and key not in final
        assert config['symbols'][int(path.parent.name)] == key[0]
        assert result['verdict'] in SOLVER | INFRA
        assert result['cpus'] == config['slots'][result['slot']]
        nonnegative(result['wall_seconds'])
        nonnegative(result['peak_rss_bytes'])
        attempt = run/result['attempt']
        assert attempt.parent == path.parent and attempt.is_dir()
        chosen.add(str(attempt))
        if result['verdict'] in SOLVER:
            adapter = validate_adapter(attempt, key, require_raw=True)
            assert adapter['verdict'] == result['verdict']
            assert math.isclose(adapter['seconds'], result['seconds'], abs_tol=1e-6)
            assert result['exit_code'] == (0 if result['verdict'] == 'YES' else 1)
        else:
            assert result['seconds'] is None
            if result['verdict'] == 'HARNESS_TIMEOUT':
                assert result['wall_seconds'] >= config['job_wall_seconds']
            else:
                name = 'infrastructure.json' if result['verdict'] == 'INFRA_ERROR' else 'resource-limit.json'
                evidence = read(attempt/name)
                assert (evidence['symbol'],evidence['tool'],evidence['verdict']) == (*key,result['verdict'])
        final[key] = result
    assert set(final) == expected
    with (run/'results.tsv').open() as stream:
        table = list(csv.DictReader(stream, delimiter='\t'))
    assert len(table) == len(expected)
    assert {(r['symbol'],r['tool']) for r in table} == expected
    for row in table:
        r = final[row['symbol'],row['tool']]
        assert row['verdict'] == r['verdict'] and row['seconds'] == str(r['seconds'])
    attempts = []
    unexplained = []
    for path in sorted((run/'tools').glob('*/jobs/*/attempt-*')):
        tool, index = path.parents[2].name, int(path.parent.name)
        assert tool in TOOLS and 0 <= index < len(symbols)
        key = symbols[index], tool
        evidence = [n for n in ('solver-result.json','infrastructure.json','resource-limit.json',
                                'interrupted.json','infra-error.json') if (path/n).exists()]
        final_harness_timeout = str(path) in chosen and final[key]['verdict'] == 'HARNESS_TIMEOUT'
        if not evidence and not final_harness_timeout:
            unexplained.append(str(path))
        if (path/'solver-result.json').exists():
            validate_adapter(path, key)
        for name in evidence:
            if name == 'solver-result.json':
                continue
            record = read(path/name)
            assert isinstance(record, dict) and record['finished_at']
            if name == 'interrupted.json':
                assert record['reason'] in ('stopped','deadline_reached','supervisor_lost')
            else:
                if name == 'infra-error.json' and record.get('kind') == 'frozen_contract' and 'symbol' not in record:
                    assert record['tool'] == tool and record['index'] == index
                else:
                    assert (record['symbol'],record['tool']) == key
                if name == 'infra-error.json':
                    assert isinstance(record['kind'],str) and record['kind']
                else:
                    assert record['verdict'] == ('INFRA_ERROR' if name == 'infrastructure.json' else 'RESOURCE_LIMIT')
                    assert record['seconds'] is None
                    nonnegative(record['wall_seconds'])
        inventory = []
        for raw in sorted(p for p in path.rglob('*') if p.is_file() and 'tmp' not in p.relative_to(path).parts):
            digest = sha(raw)
            inventory.append(dict(path=str(raw),sha256=digest,bytes=raw.stat().st_size,
                hash_status='matched_measurement_record' if str(raw) in checked else 'audit_time_inventory_only'))
        attempts.append(dict(path=str(path), selected_final=str(path) in chosen, evidence=evidence,
                             final_harness_timeout=final_harness_timeout, files=inventory))
    assert not unexplained, ('unexplained attempts', unexplained)
    cycle_path = Path('/root/spectec-core/sweeps/termination-pre-fix-20261208/witnesses/full-input-cycle-embeddings.json')
    cycles = collections.defaultdict(list)
    unmatched_cycles = []
    for row in read(cycle_path)['results']:
        symbol = row['symbol']
        if symbol not in symbols:
            continue
        raw = inputs[symbol]['files']['aprove']
        if row['input_sha256'] != raw['sha256']:
            unmatched_cycles.append(dict(symbol=symbol, reason='different raw input hash'))
            continue
        verify(raw['path'], row['input_sha256'])
        verify(row['template'], row['template_sha256'])
        assert manifest_paths.get(str(cycle_path.resolve())) == sha(cycle_path)
        assert manifest_paths.get(str(Path(row['template']).resolve())) == row['template_sha256']
        cycles[row['symbol']].append(row['head'])
    matrix = {s:{t:final[s,t]['verdict'] for t in TOOLS} for s in symbols}
    selections = {
        'no_yes_with_maybe': [s for s,v in matrix.items() if 'YES' not in v.values() and 'MAYBE' in v.values()],
        'any_no': [s for s,v in matrix.items() if 'NO' in v.values()],
        'known_cycle_with_yes': [s for s,v in matrix.items() if s in cycles and 'YES' in v.values()],
    }
    out.mkdir(parents=True)
    for name, selected in selections.items():
        with (out/(name+'.tsv')).open('w') as stream:
            writer = csv.writer(stream,delimiter='\t')
            writer.writerow(['symbol','kind','ctrs_rules','trs_rules','known_trs_cycles',*TOOLS])
            for s in selected:
                writer.writerow([s,'function' if s.startswith('$') else 'relation', inputs[s]['ctrs_rules'],
                    inputs[s]['trs_rules'],','.join(cycles[s]),*[matrix[s][t] for t in TOOLS]])
    summary = dict(audited_at_kst=datetime.datetime.now(datetime.timezone(datetime.timedelta(hours=9))).isoformat(),
        run=str(run),manifest_sha256=sha(run/'manifest.json'),results_sha256=sha(run/'results.tsv'),
        definitions=len(symbols),final_rows=len(final),attempts=len(attempts),verified_file_hashes=len(checked),
        per_tool={t:dict(collections.Counter(final[s,t]['verdict'] for s in symbols)) for t in TOOLS},
        selections={k:len(v) for k,v in selections.items()},
        unmatched_cycle_inputs=unmatched_cycles,
        auditor_sha256=sha(Path(__file__).resolve()),
        limitations=['Source review of selected populations remains separate.',
            'Known cycles are whole-TRS witnesses, not reachability proofs from every entry root.',
            'Header tokens are reparsed; observation times are checked recorded values, not reconstructed from logs.',
            'Interrupted logs lacking measurement-time hashes have audit-time inventory hashes only.',
            'Pilot results must never be copied into the main matrix.'])
    write(out/'summary.json',summary)
    write(out/'attempts.json',attempts)
    write(out/'final-rows.json',list(final.values()))
    print(json.dumps(summary,ensure_ascii=False,indent=2))


if __name__ == '__main__':
    parser = argparse.ArgumentParser()
    parser.add_argument('run',type=Path)
    parser.add_argument('output',type=Path)
    args = parser.parse_args()
    audit(args.run.resolve(),args.output.resolve())

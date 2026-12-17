#!/usr/bin/env python3
"""Freeze new measurement plans after verified postpatch export; never start jobs."""
import datetime as dt
import hashlib
import json
from pathlib import Path
import shutil
import tempfile

ROOT = Path(__file__).resolve().parents[3]
BASE = ROOT / 'sweeps/builtin-rules-20261215'
POST = BASE / 'postpatch'
CRC = ROOT / 'sweeps/confluence-matching-fix/confluence-direct-30m-20261213-extern-filtered'
TERM = ROOT / 'sweeps/remeasure-69145b19/termination-30m-part-b-20261212-133033'
CODE = ('termination_full.py', 'termination_monitor.py', 'termination_parallel_resources.py',
        'confluence_job.py', 'capture_mfe.py')
EXTERNAL_TOOL_DIRS = ('aprove', 'natt', 'nattpp', 'muterm', 'nti', 'mint',
                      'maude', 'mfe', 'z3')

def sha(path):
    return hashlib.sha256(path.read_bytes()).hexdigest()

def write(path, obj):
    path.write_text(json.dumps(obj, indent=2, ensure_ascii=False) + '\n')

def replace_tree(value, old, new):
    if isinstance(value, str):
        return value.replace(str(old), str(new))
    if isinstance(value, list):
        return [replace_tree(v, old, new) for v in value]
    if isinstance(value, dict):
        return {k: replace_tree(v, old, new) for k, v in value.items()}
    return value

def unique_rows(rows, key):
    indexed = {row[key]: row for row in rows}
    if len(indexed) != len(rows):
        raise ValueError(f'Duplicate {key} in measurement input')
    return indexed

def validate_feed_plan(before_rows, after_rows, changes, groups, count=868):
    before = unique_rows(before_rows, 'symbol')
    after = unique_rows(after_rows, 'symbol')
    changes = unique_rows(changes, 'symbol')
    assert len(before) == len(after) == len(changes) == count
    assert set(before) == set(after) == set(changes)
    affected = set()
    for symbol, current in after.items():
        old, change = before[symbol], changes[symbol]
        ctrs_changed = old['slice_sha256'] != current['slice_sha256']
        trs_changed = old['trs_sha256'] != current['trs_sha256']
        assert (change['ctrs_changed'], change['trs_changed']) == (ctrs_changed, trs_changed)
        assert current['trs_status'] == 'OK'
        if ctrs_changed or trs_changed:
            affected.add(symbol)
    seen = set()
    for rep, members in groups.items():
        assert members and rep == members[0] and len(set(members)) == len(members)
        assert not seen.intersection(members)
        assert set(members) <= set(after)
        assert len({after[s]['slice_sha256'] for s in members}) == 1
        assert len({after[s]['rules'] for s in members}) == 1
        seen.update(members)
    assert seen == set(after)
    assert len({after[rep]['slice_sha256'] for rep in groups}) == len(groups)
    return affected

def external_tool_hashes():
    files = sorted(p for name in EXTERNAL_TOOL_DIRS
                   for p in (ROOT / 'spectec/tools' / name).rglob('*') if p.is_file())
    assert files and all((ROOT / 'spectec/tools' / name).is_dir()
                         for name in EXTERNAL_TOOL_DIRS)
    runtimes = [Path('/usr/bin/python3'), Path(shutil.which('java')),
                Path(shutil.which('bash')), Path('/bin/sh')]
    assert all(p.is_file() for p in runtimes)
    return ([{'path': str(p.relative_to(ROOT)), 'sha256': sha(p)} for p in files]
            + [{'path': str(p), 'sha256': sha(p)} for p in runtimes])

def publish_runs(stage, base):
    destinations = [base / mode for mode in ('termination', 'confluence')]
    assert all(not path.exists() for path in destinations), 'Refusing to overwrite measurement run'
    published = []
    try:
        for mode, destination in zip(('termination', 'confluence'), destinations):
            (stage / mode).rename(destination)
            published.append((destination, stage / mode))
    except BaseException:
        for destination, original in reversed(published):
            destination.rename(original)
        raise

def main():
    summary = json.loads((POST / 'export-summary.json').read_text())
    assert summary['definitions'] == 868 and not summary['trs_errors']
    assert (POST / 'validation-approved.json').is_file(), 'Independent validation must finish first'
    assert sha(POST / 'scope.json') == sha(BASE / 'prepatch/scope.json')
    assert sha(POST / 'scope.json') == sha(ROOT / 'paper/data/evaluation-2026-12-15/inputs/evaluation-scope.json')
    changes = json.loads((POST / 'changes.json').read_text())
    before_rows = json.loads((BASE / 'prepatch/feeds.json').read_text())
    after_rows = json.loads((POST / 'feeds.json').read_text())
    feeds = unique_rows(after_rows, 'symbol')
    for row in after_rows:
        assert sha(ROOT / row['ctrs_path']) == row['slice_sha256']
        assert sha(ROOT / row['trs_path']) == row['trs_sha256']
        assert set(row['checker_inputs']) == {'aprove', 'natt', 'nattpp', 'mint', 'muterm', 'nti'}
        for item in row['checker_inputs'].values():
            assert sha(ROOT / item['path']) == item['sha256']
    groups = json.loads((POST / 'groups.json').read_text())
    affected = validate_feed_plan(before_rows, after_rows, changes, groups)
    assert summary['changed_definitions'] == len(affected)
    assert summary['groups'] == len(groups)
    assert summary['feeds_sha256'] == sha(POST / 'feeds.json')
    assert summary['groups_sha256'] == sha(POST / 'groups.json')
    assert summary['termination_checker_pairs'] == 6 * len(affected)
    assert set(summary['affected_groups']) == {rep for rep, members in groups.items()
                                               if affected.intersection(members)}
    assert all(not (BASE / mode).exists() for mode in ('termination', 'confluence'))
    external_tools = external_tool_hashes()
    with tempfile.TemporaryDirectory(prefix='.measurement-plan-', dir=BASE) as temporary:
      stage = Path(temporary)
      for mode, source in [('termination', TERM), ('confluence', CRC)]:
        run = stage / mode
        final = BASE / mode
        run.mkdir()
        (run / 'bin').mkdir()
        shutil.copy2(POST / 'bin/spectec', run / 'bin/spectec')
        shutil.copytree(POST / 'spec', run / 'spec')
        (run / 'code').mkdir()
        for name in CODE:
            shutil.copy2(CRC / 'code' / name, run / 'code' / name)
        config = replace_tree(json.loads((source / 'config.json').read_text()), source, final)
        config['symbols'] = ([s for s in feeds if s in affected] if mode == 'termination'
                             else [rep for rep, members in groups.items() if affected.intersection(members)])
        config.update(job_rss_limit_bytes=32 * 2**30, queue_seed=20261215,
                      status_title=f'15 builtin rules: {mode} remeasurement',
                      started_at=dt.datetime.now(dt.timezone.utc).isoformat(),
                      deadline_epoch=dt.datetime.now(dt.timezone.utc).timestamp() + 7 * 86400)
        assert config['timeout_seconds'] == 1800 and config['job_wall_seconds'] == 2400
        assert config['max_parallel'] == 6 and len(config['slots']) == 6
        assert config['max_job_restarts'] == 3
        assert config['memory_estimate']['resource_retries'] == 1
        for tool, settings in config['tools'].items():
            (run / 'tools' / tool / 'tmp').mkdir(parents=True)
            assert '--normalize' not in settings['command']
            expected_specs = json.loads((POST / 'spec-order.json').read_text())
            expected_specs = [str(final / 'spec' / Path(p).relative_to(POST / 'spec')) for p in expected_specs]
            assert [p for p in settings['command'] if p.endswith('.spectec')] == expected_specs
        assert set(config['tools']) == ({'aprove', 'natt', 'nattpp', 'mint', 'muterm', 'nti'}
                                        if mode == 'termination' else {'mfe'})
        write(run / 'groups.json', groups)
        shutil.copy2(POST / 'feeds.json', run / 'feeds.json')
        (run / 'symbols.tsv').write_text(''.join(f"{s}\t{feeds[s]['rules']}\n" for s in config['symbols']))
        (run / 'slices.tsv').write_text(''.join(f"{s}\t{r['rules']}\t{r['slice_sha256']}\n" for s, r in feeds.items()))
        write(run / 'config.json', config)
        paths = [p for p in run.rglob('*') if p.is_file()]
        write(run / 'manifest.json', {
            'settings_source': str(source / 'config.json'),
            'settings_source_sha256': sha(source / 'config.json'),
            'postpatch_manifest_sha256': sha(POST / 'manifest.json'),
            'scope_sha256': sha(POST / 'scope.json'),
            'job_count': len(config['symbols']) * len(config['tools']),
            'normalization_retries': 0,
            'external_tools': external_tools,
            'files': [{'path': str((final / p.relative_to(run)).relative_to(ROOT)), 'sha256': sha(p)}
                      for p in sorted(paths)]})
      publish_runs(stage, BASE)
      for mode in ('termination', 'confluence'):
        config = json.loads((BASE / mode / 'config.json').read_text())
        print(mode, len(config['symbols']), len(config['tools']))

if __name__ == '__main__':
    main()

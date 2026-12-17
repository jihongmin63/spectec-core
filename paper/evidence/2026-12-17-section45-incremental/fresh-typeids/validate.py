#!/usr/bin/env python3
"""Validate the static premises and preserved observations; run no interpreter."""
import hashlib
import json
from pathlib import Path

OUT = Path(__file__).resolve().parent
ROOT = OUT.parents[3]
OLD = ROOT / 'paper/evidence/2026-12-15-confluence-unknown-reanalysis'
FROZEN = ROOT / 'sweeps/builtin-rules-20261215/postpatch'


def sha(path):
    return hashlib.sha256(path.read_bytes()).hexdigest()


def main():
    files = [
        'spectec/targets/p4/builtins/fresh.ml', 'spectec/targets/p4/p4.ml',
        'spectec/lib/interp/runtime/expression.ml', 'spectec/lib/interp/runtime/cache.ml',
        'spectec/lib/interp/eval_il/interp.ml', 'spectec/lib/interp/eval_sl/interp.ml',
        'spectec/lib/interp/target/target.ml', 'spectec/lib/interp/interp.ml',
        'spectec/lib/interp/eval_il/eval_il.ml', 'spectec/lib/interp/eval_sl/eval_sl.ml']
    prior = {r['path']: r['sha256'] for r in json.loads((OLD / 'implementation-hashes.json').read_text())}
    records = []
    for path in files:
        digest = sha(ROOT / path)
        assert digest == sha(FROZEN / 'source' / path), path
        if path in prior:
            assert digest == prior[path], path
        records.append(dict(path=path, sha256=digest, frozen_equal=True,
                            prior_audit_equal=(digest == prior[path]) if path in prior else None))
    path = '2-static-runtime/2.0-domain.spectec'
    spec = ROOT / 'spectec/specs/p4' / path
    assert spec.read_bytes() == (FROZEN / 'spec' / path).read_bytes()
    assert spec.read_bytes() == (ROOT / 'sweeps/remeasure-69145b19/spec-69145b19' / path).read_bytes()
    records.append(dict(path=str(spec.relative_to(ROOT)), sha256=sha(spec), frozen_equal=True, prior_audit_equal=True))
    source = spec.read_text()
    assert "def $fresh_typeIds(0) = eps\ndef $fresh_typeIds(n) = $fresh_typeId() :: $fresh_typeIds(n')\n  -- if n =/= 0\n  -- if n' = $(n - 1)" in source
    expression = (ROOT / files[2]).read_text()
    assert 'let value_h = eval_exp ctx exp_h in\n      let value_t = eval_exp ctx exp_t in' in expression
    assert 'tid_counter := 0;' in (ROOT / files[1]).read_text()
    assert '("fresh_typeId", Define.T0.a0 fresh_tid)' in (ROOT / files[0]).read_text()
    observations = []
    for mode in ['IL', 'SL']:
        paths = [OLD / f'batches/other/runtime/fresh-{mode}-{i}.log' for i in [1, 2]]
        assert paths[0].read_bytes() == paths[1].read_bytes()
        for p in paths:
            text = p.read_text()
            assert 'determinism=false' in text and 'INPUT_TYPECHECK\tOK' in text
            assert 'FRESH__0,\n  FRESH__1,\n  FRESH__2' in text
            observations.append(dict(path=str(p.relative_to(ROOT)), sha256=sha(p), reused=True))
    graph = json.loads((OLD / 'dependency-graph.json').read_text())['nodes']
    rows = json.loads((OLD / 'combined-results.json').read_text())
    dependents = []
    for row in rows:
        todo, seen = [row['source_mapping']['source_symbol']], set()
        while todo:
            node = todo.pop()
            if node in seen:
                continue
            seen.add(node)
            todo.extend(graph.get(node, {}).get('calls', []))
        if '$fresh_typeId' in seen:
            dependents.append(row['definition'])
    assert dependents == ['$fresh_typeIds']
    feeds = {}
    for stage in ['prepatch', 'postpatch']:
        feeds[stage] = next(r for r in json.loads((FROZEN.parent / stage / 'feeds.json').read_text())
                            if r['symbol'] == '$fresh_typeIds')
    assert feeds['prepatch']['slice_sha256'] == feeds['postpatch']['slice_sha256']
    assert feeds['prepatch']['trs_sha256'] == feeds['postpatch']['trs_sha256']
    for feed in feeds.values():
        assert sha(ROOT / feed['ctrs_path']) == feed['slice_sha256']
    preserved = json.loads((OUT / 'baseline/hashes.json').read_text())
    assert all(sha(OUT / 'baseline' / path) == digest for path, digest in preserved.items())
    result = dict(all_pass=True, method='Static premise/provenance checks and reused observations; manual proof in evidence.md.',
                  implementation_records=records, preserved_observations=observations,
                  audited_fresh_dependents=dependents, unchanged_feed_hash=feeds['postpatch']['slice_sha256'],
                  new_checker_runs=0, new_interpreter_runs=0, preserved_baseline_files=len(preserved))
    (OUT / 'validation.json').write_text(json.dumps(result, indent=2) + '\n')
    print(json.dumps({k: v for k, v in result.items()
                      if k not in {'implementation_records', 'preserved_observations'}}, indent=2))


if __name__ == '__main__':
    main()

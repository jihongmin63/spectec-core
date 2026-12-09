#!/usr/bin/env python3
"""Check source-review coverage and evidence locations, not semantic claims."""
import datetime
import hashlib
import json
from pathlib import Path

HERE = Path(__file__).resolve().parent
DOC = HERE.parent
REPO = DOC.parents[2]


def digest(path):
    return hashlib.sha256(path.read_bytes()).hexdigest()


def main():
    source_map = DOC / 'source-map/source-map.json'
    roots = {r['root']: r for r in json.loads(source_map.read_text())['roots']}
    documents = sorted(p for p in HERE.glob('*.json')
                       if p.name not in ('verification.json', 'artifact-hashes.json'))
    seen, source_files, counts = set(), {}, []
    checks = 0
    evidence_count = 0
    for document in documents:
        data = json.loads(document.read_text())
        assert data['source_map_sha256'] == digest(source_map)
        clause_count = 0
        for row in data['rows']:
            name = row['root']
            assert name not in seen, name
            seen.add(name)
            mapped = roots[name]
            declaration = row.get('declaration', row.get('source_declaration'))
            clauses = row.get('clauses', row.get('source_clauses'))
            assert declaration == mapped['source_declaration'], name
            assert clauses == mapped['source_clauses'], name
            assert row['original_symbol'] == mapped['original_symbol'], name
            assert row.get('clauses_read', len(clauses)) == len(clauses), name
            checks += 5
            clause_count += len(clauses)
            for location in [declaration] + [c['location'] for c in clauses]:
                path = Path(location['file'])
                if path not in source_files:
                    source_files[path] = digest(path)
                assert source_files[path] == location['source_file_sha256'], path
                assert 1 <= location['start_line'] <= location['end_line'] <= len(path.read_text().splitlines())
                checks += 2
        for observation in data.get('observations', []):
            assert set(observation['roots']) <= {r['root'] for r in data['rows']}
            for evidence in observation['evidence']:
                path = Path(evidence['file'])
                if not path.is_absolute():
                    path = REPO / path
                assert path.read_text().splitlines()[evidence['line'] - 1] == evidence['text']
                evidence_count += 1
                checks += 1
        counts.append(dict(document=document.name, roots=len(data['rows']),
                           clauses=clause_count, sha256=digest(document)))
    assert len(seen) == 161
    assert all('/5-typing/' in roots[name]['source_declaration']['file'] for name in seen)
    output = dict(
        checked_at_kst=datetime.datetime.now(datetime.timezone(datetime.timedelta(hours=9))).isoformat(),
        roots=len(seen), clauses=sum(r['clauses'] for r in counts),
        source_files=len(source_files), checks=checks, exact_evidence_anchors=evidence_count,
        source_map_sha256=digest(source_map), documents=counts,
        source_file_hashes={str(p): sha for p, sha in sorted(source_files.items())},
        limitations=['Verifies recorded coverage, source identity, and exact anchors only.',
                     'Does not validate all semantic reasoning or establish absence of defects.',
                     'Verdict-blind pre-review; final measured-population audit remains separate.'])
    (HERE / 'verification.json').write_text(json.dumps(output, ensure_ascii=False, indent=2) + '\n')
    artifacts = {str(p.relative_to(HERE)): digest(p) for p in sorted(HERE.iterdir())
                 if p.is_file() and p.name != 'artifact-hashes.json'}
    (HERE / 'artifact-hashes.json').write_text(json.dumps(artifacts, indent=2) + '\n')
    print(json.dumps({k: output[k] for k in ('roots', 'clauses', 'source_files', 'checks', 'exact_evidence_anchors')}))


if __name__ == '__main__':
    main()

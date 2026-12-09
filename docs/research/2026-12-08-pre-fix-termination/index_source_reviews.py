#!/usr/bin/env python3
"""Join verdict-blind reviews to all frozen roots without claiming solver completion."""
import csv
import datetime
import hashlib
import json
from pathlib import Path

DOC = Path(__file__).resolve().parent
REPO = DOC.parents[2]


def sha(path):
    return hashlib.sha256(path.read_bytes()).hexdigest()


def main():
    mapping = DOC / 'source-map/source-map.json'
    roots = json.loads(mapping.read_text())['roots']
    by_name = {r['root']: r for r in roots}
    assignments = {}
    groups = []
    for folder, table in [
        ('source-review-aux-operations', 'coverage.tsv'),
        ('source-review-static-ir', 'root-coverage.tsv'),
        ('source-review-surface-instantiation', 'coverage.tsv'),
        ('source-review-typing-context', 'root-coverage.tsv'),
        ('source-review-typing-table', 'root-coverage.tsv'),
        ('source-review-typing-relations', None),
    ]:
        directory = DOC / folder
        manifest_path = directory / 'artifact-hashes.json'
        manifest = json.loads(manifest_path.read_text())
        files = manifest.get('files', manifest)
        if isinstance(files, dict):
            entries = [(directory / path, digest) for path, digest in files.items()]
        else:
            entries = [(REPO / row['path'] if 'path' in row else directory / row['file'],
                        row['sha256']) for row in files]
        for path, digest in entries:
            assert sha(path) == digest, path
        if table:
            with (directory / table).open() as stream:
                records = list(csv.DictReader(stream, delimiter='\t'))
            names = [r['root'] for r in records]
        else:
            names = [r['root'] for path in sorted(directory.glob('*.json'))
                     for r in json.loads(path.read_text()).get('rows', [])]
        assert len(names) == len(set(names)), folder
        for name in names:
            assert name in by_name and name not in assignments, name
            assignments[name] = folder
        groups.append(dict(directory=folder, roots=len(names),
                           source_clause_occurrences=sum(len(by_name[n]['source_clauses']) for n in names),
                           artifact_manifest_sha256=sha(manifest_path),
                           verified_artifacts=len(entries)))
    assert set(assignments) == set(by_name) and len(assignments) == 650
    output = DOC / 'source-review-index'
    output.mkdir(exist_ok=False)
    with (output / 'roots.tsv').open('w') as stream:
        writer = csv.writer(stream, delimiter='\t', lineterminator='\n')
        writer.writerow(['root', 'kind', 'review_directory', 'original_symbol',
                         'source_declaration', 'source_clause_occurrences', 'status'])
        for root in roots:
            loc = root['source_declaration']
            writer.writerow([root['root'], root['kind'], assignments[root['root']],
                             root['original_symbol'], f"{loc['repository_path']}:{loc['start_line']}",
                             len(root['source_clauses']), 'pre_review_not_final_population_audit'])
    summary = dict(indexed_at_kst=datetime.datetime.now(datetime.timezone(datetime.timedelta(hours=9))).isoformat(),
                   roots=650, source_clause_occurrences=sum(len(r['source_clauses']) for r in roots),
                   unique_source_clauses=len({(c['location']['file'], c['location']['start_line'],
                                             c['location']['start_column_zero_based'])
                                            for r in roots for c in r['source_clauses']}),
                   groups=groups, source_map_sha256=sha(mapping),
                   root_index_sha256=sha(output / 'roots.tsv'),
                   scope='Verifies recorded coverage and file identity, not absence of property defects.',
                   final_matrix_complete=False, final_selected_population_audited=False)
    (output / 'summary.json').write_text(json.dumps(summary, ensure_ascii=False, indent=2) + '\n')
    print(json.dumps(summary, ensure_ascii=False, indent=2))


if __name__ == '__main__':
    main()

#!/usr/bin/env python3
"""Build research inputs from historical IL/EL provenance; not a source diagnosis."""
import collections
import csv
import datetime
import hashlib
import json
from pathlib import Path
import subprocess

HERE = Path(__file__).resolve().parent
ROOT = HERE.parents[3]
RUN = ROOT / 'sweeps/termination-pre-fix-20261208'
CANDIDATE = RUN / 'candidate-8b5bb4d5'
COMMIT = '8b5bb4d5b965340b2e7b9b9ee3c749b2292ac586'
KST = datetime.timezone(datetime.timedelta(hours=9))


def digest(path):
    with Path(path).open('rb') as stream:
        return hashlib.file_digest(stream, 'sha256').hexdigest()


def write_json(path, data):
    path.write_text(json.dumps(data, ensure_ascii=False, indent=2) + '\n')


def git(*args):
    return subprocess.check_output(['git', *args], cwd=ROOT)


raw = json.loads((HERE / 'raw-il-source-map.json').read_text())
with (RUN / 'export-index.tsv').open() as stream:
    exported = list(csv.DictReader(stream, delimiter='\t'))
assert raw['root_order'] == [row['symbol'] for row in exported]
assert [row['root'] for row in raw['records']] == raw['root_order']
assert len(raw['root_order']) == len(set(raw['root_order'])) == 650
exports = {row['symbol']: row for row in exported}
assert len(raw['spec_files']) == 79

sources = {}
source_lines = {}
for file in raw['spec_files']:
    path = Path(file)
    relative = str(path.relative_to(CANDIDATE))
    data = path.read_bytes()
    blob = hashlib.sha1(b'blob ' + str(len(data)).encode() + b'\0' + data).hexdigest()
    expected = git('rev-parse', f'{COMMIT}:{relative}').decode().strip()
    assert blob == expected, file
    sources[file] = dict(path=file, repository_path=relative, source_commit=COMMIT,
                         sha256=hashlib.sha256(data).hexdigest(), git_blob_sha1=blob, bytes=len(data))
    source_lines[file] = data.decode().splitlines()


def location(region):
    file = region['file']
    assert file == region['end_file'] and file in sources
    lines = source_lines[file]
    assert 1 <= region['start_line'] <= region['end_line'] <= len(lines)
    return dict(region, repository_path=sources[file]['repository_path'],
                source_file_sha256=sources[file]['sha256'])


def coordinates(region):
    return f"{region['repository_path']}:{region['start_line']}:{region['start_column_zero_based'] + 1}-{region['end_line']}:{region['end_column_zero_based'] + 1}"


records = []
clauses = []
classes = collections.Counter()
for row in raw['records']:
    root = row['root']
    prepared = row['prepared']
    original = row['original_il']
    assert len(row['source_declarations']) == 1
    declaration = row['source_declarations'][0]
    assert prepared['identifier_region'] == original['identifier_region'] == declaration['identifier_region']
    assert original['symbol'] == declaration['symbol']
    assert prepared['kind'] == original['kind'] == declaration['kind']
    source_regions = [value['region'] for value in row['source_clauses']]
    original_regions = [value['region'] for value in original['clauses']]
    prepared_regions = [value['region'] for value in prepared['clauses']]
    assert len(source_regions) == len(original_regions) == len(prepared_regions)
    assert sorted(map(json.dumps, source_regions)) == sorted(map(json.dumps, original_regions)) == sorted(map(json.dumps, prepared_regions))
    renamed = prepared['symbol'] != original['symbol']
    sanitized = root != prepared['symbol']
    classification = 'preparation_renamed_and_sanitized' if renamed and sanitized else 'preparation_renamed' if renamed else 'sanitized' if sanitized else 'direct'
    classes[classification] += 1
    empty = exports[root]['empty'] == 'true'
    if empty:
        assert not source_regions
    record = dict(root=root, kind=prepared['kind'], original_symbol=original['symbol'],
                  prepared_symbol=prepared['symbol'], mapping_class=classification, empty=empty,
                  source_declaration=location(declaration['definition_region']),
                  original_identifier=location(original['identifier_region']),
                  original_il_definition=location(original['definition_region']),
                  prepared_il_definition=location(prepared['definition_region']),
                  source_clause_count=len(source_regions), prepared_il_clause_count=len(prepared_regions),
                  source_clauses=[], mapping_evidence=row['mapping_evidence'],
                  investigation_status='source_location_input_only_not_manually_diagnosed')
    for index, clause in enumerate(row['source_clauses']):
        matching_prepared = [i for i, value in enumerate(prepared_regions) if value == clause['region']]
        matching_original = [i for i, value in enumerate(original_regions) if value == clause['region']]
        assert matching_prepared and matching_original
        mapped = dict(source_clause_index=index, rule_label=clause['label'],
                      location=location(clause['region']), identifier_location=location(clause['identifier_region']),
                      prepared_il_clause_indices=matching_prepared, original_il_clause_indices=matching_original)
        record['source_clauses'].append(mapped)
        clauses.append(dict(root=root, original_symbol=original['symbol'], **mapped))
    records.append(record)

assert len(clauses) == 2438
assert dict(classes) == dict(direct=531, preparation_renamed=89, sanitized=30)
empty_roots = [row['root'] for row in records if row['empty']]
assert set(empty_roots) == {'ExternFunctionCall_eval_lctk', '$init_objectState'}

with (HERE / 'roots.tsv').open('w') as stream:
    fields = ['root','kind','original_symbol','prepared_symbol','mapping_class','empty',
              'declaration_file','declaration_file_sha256','declaration_location','identifier_location',
              'source_clause_count','prepared_il_clause_count','investigation_status']
    writer = csv.DictWriter(stream, fieldnames=fields, delimiter='\t', lineterminator='\n')
    writer.writeheader()
    for row in records:
        output = {key:row[key] for key in fields if key in row}
        output.update(declaration_file=row['source_declaration']['repository_path'],
                      declaration_file_sha256=row['source_declaration']['source_file_sha256'],
                      declaration_location=coordinates(row['source_declaration']),
                      identifier_location=coordinates(row['original_identifier']))
        writer.writerow(output)
with (HERE / 'clauses.tsv').open('w') as stream:
    fields = ['root','original_symbol','source_clause_index','rule_label','source_file','source_file_sha256',
              'source_location','prepared_il_clause_indices','original_il_clause_indices']
    writer = csv.DictWriter(stream, fieldnames=fields, delimiter='\t', lineterminator='\n')
    writer.writeheader()
    for row in clauses:
        output = {key:row[key] for key in fields if key in row}
        output.update(source_file=row['location']['repository_path'],source_file_sha256=row['location']['source_file_sha256'],
                      source_location=coordinates(row['location']),
                      prepared_il_clause_indices=json.dumps(row['prepared_il_clause_indices']),
                      original_il_clause_indices=json.dumps(row['original_il_clause_indices']))
        writer.writerow(output)
write_json(HERE / 'source-files.json', list(sources.values()))
write_json(HERE / 'source-map.json', dict(source_commit=COMMIT,
    coordinate_convention='Raw Common.Source regions: line numbers 1-based, columns 0-based. TSV display columns add 1. Regions are preserved as supplied by the historical parser, not reconstructed token bounds.',
    scope='Research input only. This map is not a manual source diagnosis, termination result, or reachability proof.',
    roots=records))

protected = json.loads((HERE / 'protected-before.json').read_text())
for value in protected['files']:
    value['after_sha256'] = digest(value['path'])
    assert value['after_sha256'] == value['actual_sha256'] == value['sha256']
protected['after_at_kst'] = datetime.datetime.now(KST).isoformat()
assert digest(protected['manifest']) == protected['manifest_sha256']
write_json(HERE / 'protected-after.json', protected)
harness = CANDIDATE / 'spectec/replay_audit'
identity = {str(path.relative_to(ROOT)): digest(path) for path in [harness/'dune', harness/'source_map.ml', CANDIDATE/'spectec/_build/default/replay_audit/source_map.exe']}
write_json(HERE / 'verification.json', dict(verified_at_kst=datetime.datetime.now(KST).isoformat(),
    complete=True, root_count=len(records), function_roots=sum(row['kind']=='function' for row in records),
    relation_roots=sum(row['kind']=='relation' for row in records), original_source_symbols=len(set(row['original_symbol'] for row in records)),
    source_clause_occurrences=len(clauses), all_prepared_clause_regions_match_original_el=True,
    mapping_classes=dict(classes), empty_roots=empty_roots, historical_source_files_verified=79,
    export_index_order_and_population_equal=True, protected_executables_unchanged=3,
    pilot_manifest_unchanged=True, harness_identity=identity,
    output_sha256={name:digest(HERE/name) for name in ['raw-il-source-map.json','source-map.json','roots.tsv','clauses.tsv','source-files.json']},
    limitations=['Mapping inputs only; no manual source diagnosis or solver execution.',
                 'Specializations share the original declaration and clause locations; this does not make specialized bodies textually identical.',
                 'Source positions are historical Common.Source regions, including their original parser bounds.']))
print(json.dumps(dict(complete=True,roots=len(records),clauses=len(clauses),mapping_classes=dict(classes),
                      empty_roots=empty_roots,protected_executables_unchanged=3)))

#!/usr/bin/env python3
"""Join manually authored notes to frozen source-map; bookkeeping only.
No solver, translator, interpreter, or semantic verdict is run here.
Writes only files next to this script.
"""
from pathlib import Path
from collections import Counter, defaultdict
import csv, datetime, hashlib, io, json, os, re

OUT = Path(__file__).resolve().parent
REPO = OUT.parents[3]
MAP = OUT.parent / "source-map/source-map.json"
PREFIXES = ("spectec/specs/p4/0-aux/", "spectec/specs/p4/3-operations/")

def sha(p):
    return hashlib.sha256(p.read_bytes()).hexdigest()

def dump(name, obj):
    (OUT/name).write_text(json.dumps(obj, ensure_ascii=False, indent=2)+"\n")

def locstr(loc):
    a, b = loc['start_line'], loc['end_line']
    return str(a) if a == b else f"{a}-{b}"

m = json.loads(MAP.read_text())
targets = [r for r in m['roots'] if r['source_declaration']['repository_path'].startswith(PREFIXES)]
assert len(targets) == 108
assert len({r['root'] for r in targets}) == 108
with (OUT/'manual-notes.tsv').open() as f:
    rows = list(csv.DictReader(f, delimiter='\t'))
assert len(rows) == 81
assert all(None not in r and all(v for v in r.values()) for r in rows)
manual = {r['original_symbol']:r for r in rows}
assert len(manual) == len(rows)
groups = defaultdict(list)
for r in targets:
    groups[r['original_symbol']].append(r)
assert set(groups) == set(manual)

checks = []
def check(name, value):
    assert value, name
    checks.append({'name':name, 'passed':True})

notes, excerpts, files = [], [], {}
for index, (sym, rs) in enumerate(sorted(groups.items(), key=lambda item: (
        item[1][0]['source_declaration']['repository_path'],
        item[1][0]['source_declaration']['start_line'])), 1):
    r = rs[0]
    decl = r['source_declaration']
    source = Path(decl['file'])
    source_lines = source.read_text().splitlines()
    check(f'{sym}:source_hash', sha(source) == decl['source_file_sha256'])
    check(f'{sym}:all_specializations_share_declaration_and_clauses', all(
        q['source_declaration'] == decl and q['source_clauses'] == r['source_clauses']
        for q in rs))
    # Prepared IL clause indices may vary between specializations. Only source locations
    # and source clauses matter to this manual review.
    clauses = []
    calls = set()
    for c in r['source_clauses']:
        loc = c['location']
        lines = source_lines[loc['start_line']-1:loc['end_line']]
        source_text = '\n'.join(lines)
        check(f'{sym}:clause:{c["source_clause_index"]}:starts_at_original_def',
              re.match(r'^def\s+'+re.escape(sym)+r'(?=[<(\s=])', source_text) is not None)
        # Strip only the first declaration-head name. Remaining names are textual
        # call occurrences, not a proof of evaluation order or source feasibility.
        body = re.sub(r'^def\s+'+re.escape(sym), '', source_text, count=1)
        calls.update('$'+name for name in re.findall(r'\$([A-Za-z_][A-Za-z0-9_\']*)', body))
        clauses.append({'source_clause_index':c['source_clause_index'], 'location':loc,
                        'reviewed':True, 'review_basis':'direct human/model reading of full source clause'})
    check(f'{sym}:all_source_clauses_attached', len(clauses)==r['source_clause_count'])
    note_id = f'AO-{index:03d}'
    note = dict(manual[sym])
    note.update({'note_id':note_id,'roots':[q['root'] for q in rs],
                 'source_declaration':decl,'source_clauses':clauses,
                 'named_calls_textual_index':sorted(calls),
                 'direct_self_call_in_source':sym in calls,
                 'classification':'manual source observation; not solver verdict or complete proof',
                 'new_confirmed_termination_defect':False,
                 'new_confirmed_confluence_defect':False})
    notes.append(note)
    files[str(source)] = {'path':str(source),'repository_path':decl['repository_path'],
                          'sha256':sha(source),'line_count':len(source_lines)}
    excerpts.append(f'[{note_id}] {sym}\nsource: {source}\nsha256: {sha(source)}')
    for label,loc in [('declaration',decl)]+[(f'clause {c["source_clause_index"]}',c['location']) for c in r['source_clauses']]:
        excerpts.append(f'{label} [{locstr(loc)}]')
        excerpts += [f'{line_no:4} {source_lines[line_no-1]}' for line_no in range(loc['start_line'],loc['end_line']+1)]
    excerpts.append('')

note_by_sym = {n['original_symbol']:n for n in notes}
coverage = []
for r in targets:
    n=note_by_sym[r['original_symbol']]
    coverage.append({'root':r['root'],'note_id':n['note_id'],'original_symbol':r['original_symbol'],
        'kind':r['kind'],'mapping_class':r['mapping_class'],'empty':str(r['empty']).lower(),
        'repository_path':r['source_declaration']['repository_path'],
        'source_file_sha256':r['source_declaration']['source_file_sha256'],
        'declaration_lines':locstr(r['source_declaration']),
        'all_clause_lines':','.join(locstr(c['location']) for c in r['source_clauses']),
        'source_clause_count':r['source_clause_count'],'status':'all declaration and clause text manually read'})
with (OUT/'coverage.tsv').open('w') as f:
    writer=csv.DictWriter(f,fieldnames=list(coverage[0]),delimiter='\t',lineterminator='\n')
    writer.writeheader(); writer.writerows(coverage)

review_lines=[
    '0-aux / 3-operations 사전 원문 조사 — 원문 선언별 수동 노트',
    '역사 commit: '+m['source_commit'],
    '범위: 108 roots / 81 original declarations. 모든 source clause를 직접 읽었다.',
    '이 문서는 solver 결과를 분류한 것이 아니며, 최종 noYES+MAYBE 집합 전수조사를 뜻하지 않는다.',
    '원문 수준의 감소 후보/분기 구분은 번역 전체의 종료성 또는 합류성 증명이 아니다.',
    'named_calls는 원문 이름 토큰의 보조 index이며 인수·타입을 무시한 reachability 증명으로 사용하지 않는다.',
    ''
]
labels={'termination_observation':'재귀·호출 의존성','overlap_observation':'절 중첩 관찰',
        'boundary_observation':'경계값·부분 정의','known_mechanism_link':'기존 메커니즘 연결','functional_note':'별도 기능 메모'}
for n in notes:
    review_lines += [f'[{n["note_id"]}] {n["original_symbol"]}',
        'roots: '+', '.join(n['roots']),
        'source: '+n['source_declaration']['repository_path'],
        'declaration: '+locstr(n['source_declaration']),
        'all clauses: '+', '.join(locstr(c['location']) for c in n['source_clauses']),
        'source sha256: '+n['source_declaration']['source_file_sha256'],
        'named calls: '+(', '.join(n['named_calls_textual_index']) or '(none)')]
    review_lines += [labels[k]+': '+n[k] for k in labels]
    review_lines.append('')
(OUT/'review.txt').write_text('\n'.join(review_lines)+'\n')
(OUT/'source-excerpts.txt').write_text('\n'.join(excerpts)+'\n')
dump('review.json',{'source_commit':m['source_commit'],'scope_prefixes':list(PREFIXES),
                   'source_map_sha256':sha(MAP),'review_type':'manual prior source review; solver-result-independent',
                   'notes':notes})

before=json.loads((OUT/'protected-before.json').read_text())
after=[]
for item in before['files']:
    p=Path(item['path'])
    if not p.is_absolute(): p=REPO/p
    h=sha(p)
    check('protected input unchanged: '+str(p),h==item['sha256'])
    after.append({'path':str(p),'sha256':h,'bytes':p.stat().st_size})
dump('protected-after.json',{'time_kst':datetime.datetime.now(datetime.timezone(datetime.timedelta(hours=9))).isoformat(),'files':after})
check('scope roots exactly covered once',len(coverage)==108 and len({x['root'] for x in coverage})==108)
check('all 81 manual records joined',len(notes)==81)
check('all notes contain all five observation fields',all(all(n[k] for k in labels) for n in notes))
check('CPU affinity restricted to requested monitor cores',set(os.sched_getaffinity(0)) <= {14,15,30,31})
stats={'roots':len(coverage),'original_declarations':len(notes),
       'source_clauses_unique_by_original':sum(len(n['source_clauses']) for n in notes),
       'root_clause_coverage_including_specializations':sum(r['source_clause_count'] for r in targets),
       'source_files':list(files.values()),'root_kinds':dict(Counter(r['kind'] for r in targets)),
       'mapping_classes':dict(Counter(r['mapping_class'] for r in targets)),
       'empty_roots_in_scope':[r['root'] for r in targets if r['empty']],
       'direct_self_call_original_symbols':[n['original_symbol'] for n in notes if n['direct_self_call_in_source']],
       'new_confirmed_termination_defects':0,'new_confirmed_confluence_defects':0,
       'not_claimed':['all-650-root review','final noYES+MAYBE review','complete termination proof','confluence proof','new finite witness'],
       'cpu_affinity':sorted(os.sched_getaffinity(0)),
       'solver_runs':0,'translator_runs':0,'interpreter_runs':0,
       'input_results_read':'No pilot/full solver verdicts read for this review; known witness summary already known.',
       'checks_passed':len(checks),'checks':checks}
dump('verification.json',stats)
print(json.dumps({k:v for k,v in stats.items() if k not in {'checks','source_files','direct_self_call_original_symbols'}},ensure_ascii=False,indent=2))

import collections,csv,hashlib,json,pathlib,re
O=pathlib.Path(__file__).resolve().parent;R=O.parents[2]
def read(p):return json.loads(p.read_text())
def rows(p):return list(csv.DictReader(p.open(),delimiter='\t'))
def sha(p):return hashlib.sha256(p.read_bytes()).hexdigest()
i=read(O/'interpreter/inventory.json');r=read(O/'rewrite/builtin-status.json');s=read(O/'summary.json')
assert i['counts']=={'declarations':50,'registrations':44,'matched':44,'missing':6,'extra':0,'arity_mismatch':0,'duplicate_declarations':0,'duplicate_registrations':0}
assert len(r['rows'])==50 and len({x['name'] for x in r['rows']})==50
missing={x['name'] for x in i['missing']};no_rules={x['name'] for x in r['rows'] if x['analysis']=='no_rule'}
assert len(no_rules)==15 and missing<=no_rules
assert {x['name'] for x in r['rows'] if not x['interpreter_registered']}==missing
assert (O/'interpreter/logs/build.status').read_text().strip()=='0'
assert (O/'interpreter/logs/run.status').read_text().strip()=='0'
assert sha(O/'rewrite/select-action-slice.ctrs')=='69592392c3de66c8ffe2c8e87e39562f0e29193f35c3e49e3c512ec76d8fa75c'
measured={x['symbol']:x for x in rows(R/'paper/data/evaluation-2026-12-15/confluence/definition-outcomes.tsv')}
assert len(measured)==868
results=[]
for filename,n,kinds,groups in [('missing-interpreter-6-union.json',2,{'function':2},2),('missing-analysis-rules-15-union.json',47,{'function':9,'relation':38},15)]:
 d=read(O/'impact'/filename);xs=[x for x in d['roots'] if x['termination_868']]
 assert len(xs)==n and dict(collections.Counter(x['kind'] for x in xs))==kinds
 assert len({x['measurement_symbol'] for x in xs})==n
 assert len({x['confluence_representative'] for x in xs})==groups
 assert all(x['measurement_symbol'] in measured for x in xs)
 assert all(x['confluence_868_member'] for x in xs)
 assert d['confluence_766_representative_count']==groups
 results.append({'scenario':filename,'definitions':n,'kinds':kinds,'current_crc_groups':groups})
for f,n in [('missing6-affected-definitions.tsv',2),('analysis15-affected-definitions.tsv',47)]:assert len(rows(O/f))==n
before=read(O/'start-files.json');changed=[x['path'] for x in before if not (R/x['path']).is_file() or sha(R/x['path'])!=x['sha256']]
assert not changed,changed
report=(O/'report.md').read_text()
for target in re.findall(r'\]\(([^)]+)\)',report):
 if not target.startswith(('http:', 'https:')):assert (O/target.split('#')[0]).exists(),target
result={'ok':True,'builtin_declarations':50,'interpreter_registered':44,'interpreter_missing':sorted(missing),'analysis_no_rule_count':15,'impact_scenarios':results,'preserved_start_files':len(before),'changed_preexisting_files':changed,'frozen_select_action_slice_hash_verified':True,'report_links_resolve':True}
(O/'verification.json').write_text(json.dumps(result,indent=2)+'\n');print(json.dumps(result,indent=2))

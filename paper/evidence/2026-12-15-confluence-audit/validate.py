#!/usr/bin/env python3
"""Validate audit coverage, linked evidence, measured-source integrity and runtime checks.
This is an integrity checker, not a theorem prover or a substitute for Claude review.
"""
import collections,csv,hashlib,json,pathlib,re,subprocess,urllib.parse
OUT=pathlib.Path(__file__).resolve().parent;ROOT=OUT.parents[2]
def sha(p):return hashlib.sha256(p.read_bytes()).hexdigest()
rows=json.loads((OUT/'results.json').read_text());groups=json.loads((OUT/'group-results.json').read_text());targets=json.loads((OUT/'targets.json').read_text())
assert len(rows)==len({r['definition'] for r in rows})==398
assert len(groups)==len({r['representative'] for r in groups})==394
expected={m['symbol']:(t['representative'],m['verdict']) for t in targets for m in t['members']}
assert {r['definition']:(r['representative'],r['tool_result']) for r in rows}==expected
assignments=[]
for p in (OUT/'batches').glob('batch-*/assignment.json'):assignments += [r['representative'] for r in json.loads(p.read_text())]
assert len(assignments)==len(set(assignments))==394 and set(assignments)=={g['representative'] for g in groups}
with (OUT/'results.tsv').open() as f:
 table=list(csv.reader(f,delimiter='\t'))
assert table[0]==['정의','도구 결과','검토 판정','근거'] and len(table)==399
assert all(len(r)==4 for r in table)
assert [(r[0],r[1],r[2]) for r in table[1:]]==[(r['definition'],r['tool_result'],r['verdict']) for r in rows]
md=(OUT/'summary.md').read_text();assert len([s for s in md.splitlines() if s.startswith('| ')])==400
for r in rows:
 assert r['verdict'] in ['TRUE','FALSE','UNKNOWN'] and r['global_ctrs_verdict']=='UNKNOWN'
 assert r['input_scope']=='finite_ground_declared_typed_values' and r['semantic_scope']=='original_source_ground_call'
 assert r.get('integration_reason',r['reason']) and r['scope'] and r['source_refs']
 if r['verdict']=='FALSE':
  assert r['definition']=='$partition_parameterListIR' and r['classification']=='raw_input_only'
  assert (OUT/r['counterexample']).is_file()
 for ref in r['source_refs']:
  p,_,line=ref.rpartition(':');assert (ROOT/p).exists() and int(line)>0
prov=json.loads((OUT/'provenance.json').read_text())
assert subprocess.check_output(['git','branch','--show-current'],cwd=ROOT,text=True).strip()==prov['branch']
assert subprocess.check_output(['git','rev-parse','HEAD'],cwd=ROOT,text=True).strip()==prov['head']
for v in prov['metadata_checks'].values():assert sha(ROOT/v['file'])==v['expected']
for p,h in prov['input_sha256'].items():assert sha(ROOT/p)==h
baseline=json.loads((OUT/'initial-tracked-sha256.json').read_text())
assert all(sha(ROOT/p)==h for p,h in baseline.items())
input_manifest=json.loads((ROOT/'paper/data/evaluation-2026-12-15/inputs/sources.json').read_text())
for name,v in input_manifest.items():assert sha(ROOT/'paper/data/evaluation-2026-12-15/inputs'/name)==v['sha256']
source_hashes=json.loads((OUT/'local-review/source-hashes.json').read_text())
for r in source_hashes:
 assert r['match'] and sha(ROOT/'spectec/specs/p4'/r['path'])==r['hashes']['current']
runtime=json.loads((OUT/'runtime/verification.json').read_text());assert runtime['passed']
for r in runtime['result_details']:assert sha(OUT/'runtime'/r['log'])==r['log_sha256']
for p,h in runtime['sha256'].items():assert sha(ROOT/p)==h
assert (OUT/'local-review/runtime-review.md').is_file()
claude=json.loads((OUT/'claude-adversarial-review/status.json').read_text())
findings=json.loads((OUT/'claude-adversarial-review/findings.json').read_text())
review_complete=bool(findings.get('coverage_complete') and findings.get('dispositions_complete'))
if review_complete:
 assert claude['executed'] and findings['review_executed']
 assert set(findings['reviewed_representatives'])==set(assignments)
 assert len(findings['reviewed_representatives'])==394
 assert claude['state']=='completed' and claude['exit_code']==0 and claude['result_received']
 assert {f['id'] for f in findings['findings']}=={f'C{i:02d}' for i in range(1,10)}
 coverage=json.loads((OUT/'claude-adversarial-review/coverage.json').read_text())
 assert coverage['reviewed_representatives']==findings['reviewed_representatives']
 for batch in coverage['batches'].values():assert not batch['missing'] and not batch['extra'] and not batch['duplicates']
 access=json.loads((OUT/'claude-adversarial-review/access-audit.json').read_text())
 assert access['all_tools_read_only'] and access['all_successful_explicit_paths_inside_approved_payload']
 payload=OUT/'claude-adversarial-review/payload'
 manifest=json.loads((OUT/'claude-adversarial-review/payload-manifest.json').read_text())
 assert len(manifest['entries'])==715 and all(sha(payload/e['path'])==e['sha256'] for e in manifest['entries'])
 probes=OUT/'claude-adversarial-review/c06-runtime'
 probe_rows=json.loads((probes/'results.json').read_text())
 assert {(r['case'],r['mode']) for r in probe_rows}=={(c,m) for c in ['distinct','duplicate'] for m in ['IL','SL']}
 for r in probe_rows:
  assert r['exit_code']==(0 if r['case']=='distinct' else 1)
  assert sha(probes/(r['case']+'.p4'))==r['program_sha256']
  assert sha(probes/r['stdout'])==r['stdout_sha256'] and sha(probes/r['stderr'])==r['stderr_sha256']
 text_probes=OUT/'claude-adversarial-review/c07-runtime'
 text_rows=json.loads((text_probes/'results.json').read_text())
 assert len(text_rows)==len({r['label'] for r in text_rows})==18
 for r in text_rows:
  assert sha(text_probes/r['log'])==r['log_sha256'] and r['exit_code']==0
  expected='RESULT\tRETURNED\t' if r['wrapper'].endswith('_valid') else 'RESULT\tEVALUATION_ERROR'
  assert expected in r['result_lines']
  if not r['wrapper'].endswith('_valid'):assert 'requires a single-character text' in (text_probes/r['log']).read_text()
 builtin_sweep=json.loads((OUT/'claude-adversarial-review/c02-builtin-sweep.json').read_text())
 assert {r['representative'] for r in builtin_sweep['rows']}=={r['representative'] for r in groups if r['verdict']=='TRUE'}
 assert all(not r['unclassified_called_symbols'] for r in builtin_sweep['rows'])
 for finding in findings['findings']:
  assert finding['disposition'] in ['accepted','rebutted','unresolved']
  assert finding['disposition_reason'] and finding['evidence']
  for ref in finding['evidence']:
   assert (OUT/ref.partition('#')[0]).is_file(),ref
# Write the success report only after every assertion has passed.
report={'integrity_checks_passed':True,'definitions':398,'representatives':394,'missing':0,'duplicates':0,'four_column_rows':398,'definition_verdicts':dict(collections.Counter(r['verdict'] for r in rows)),'baseline_tracked_files_preserved':len(baseline),'source_files_preserved':len(source_hashes),'input_manifest_hashes_verified':len(input_manifest),'runtime_verification_passed':True,'claude_executed':claude['executed'],'claude_representatives_reviewed':394 if review_complete else None,'post_review_p4_probes_verified':4 if review_complete else None,'post_review_text_probes_verified':18 if review_complete else None,'claude_findings_adjudicated':len(findings.get('findings') or []) if review_complete else None,'overall_task_complete':review_complete,'note':'Coverage and evidence integrity only; mathematical verdicts retain their stated scope and uncertainty.'}
links=0
documents=[OUT/'README.md',OUT/'summary.md',OUT/'runtime/README.md',OUT/'local-review/dispositions.md']
if review_complete:documents += [OUT/'claude-adversarial-review/README.md',OUT/'claude-adversarial-review/dispositions.md',OUT/'claude-adversarial-review/c05-c06-c08-c09-verification.md']
for p in documents:
 for match in re.finditer(r'\[[^\]]*\]\(([^)]+)\)',p.read_text()):
  url=match.group(1)
  if '://' in url:continue
  path,sep,anchor=url.partition('#');dest=p.parent/urllib.parse.unquote(path)
  assert dest.is_file(),(str(p),url)
  if anchor:
   assert f'id="{anchor}"' in dest.read_text(),(str(p),url)
  links+=1
report['evidence_links_checked']=links
(OUT/'verification.json').write_text(json.dumps(report,ensure_ascii=False,indent=2)+'\n')
print(json.dumps(report,ensure_ascii=False,indent=2))

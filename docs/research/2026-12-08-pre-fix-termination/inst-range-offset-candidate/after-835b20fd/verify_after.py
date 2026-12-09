#!/usr/bin/env python3
from pathlib import Path
import json,hashlib,datetime,os
OUT=Path(__file__).resolve().parent
REPO=OUT.parents[4]
sha=lambda p:hashlib.sha256(p.read_bytes()).hexdigest()
checks=[]
def check(name,ok):
 assert ok,name
 checks.append(name)
manifest_path=OUT/'after-manifest.json';manifest=json.loads(manifest_path.read_text())
result=json.loads((OUT/'native-results.json').read_text())
check('execution manifest frozen',result['manifest_sha256']==sha(manifest_path))
orig=json.loads((OUT/'original-source-before.json').read_text())
check('original manifest frozen',sha(OUT/'original-source-before.json')==manifest['original_source_manifest_sha256'])
for item in orig['original_files']:check('original '+item['relative_path'],sha(REPO/item['path'])==item['sha256'])
for key in ['spec_files','native_builtin_files','interpreter_files','harness_files','probes']:
 for item in manifest[key]:check(key+' '+item['path'],sha(Path(item['path']) if Path(item['path']).is_absolute() else REPO/item['path'])==item['sha256'])
check('after executable',sha(Path(manifest['executable']['path']))==manifest['executable']['sha256'])
phase1=OUT.parent
check('phase1 manifest unchanged',sha(phase1/'phase1-manifest.json')==manifest['phase1_manifest_sha256'])
p1=json.loads((phase1/'phase1-manifest.json').read_text())
check('phase1 hashes list unchanged',sha(phase1/'artifact-hashes.json')==p1['artifact_hashes_sha256'])
for item in json.loads((phase1/'artifact-hashes.json').read_text())['files']:check('phase1 '+item['path'],sha(REPO/item['path'])==item['sha256'])
# Frozen before executables and originals, including archives outside the new build root.
for item in json.loads((phase1/'protected-after.json').read_text())['files']:check('before protected '+item['path'],sha(Path(item['path']))==item['sha256'])
check('range call-only input byte identical to before', (OUT/'range.spectec').read_bytes()==(phase1/'first-match-v3.spectec').read_bytes())
check('four requested runs',len(result['runs'])==4 and {x['name'] for x in result['runs']}=={'range-default','range-det','offset-default','offset-det'})
for rec in result['runs']:
 name=rec['name'];stdout=(OUT/(name+'.stdout')).read_text();stderr=(OUT/(name+'.stderr')).read_bytes()
 check(name+' success',rec['exit_code']==0 and rec['status']=='completed' and not stderr)
 check(name+' stdout hash',sha(OUT/(name+'.stdout'))==rec['stdout_sha256'])
 check(name+' stderr hash',sha(OUT/(name+'.stderr'))==rec['stderr_sha256'])
 check(name+' actual full spec and mode','files=81 check_determinism='+str(rec['check_determinism']).lower() in stdout)
 check(name+' exact result',stdout.splitlines()[1:]==['RESULT { [] }','RESULT '+('3 w 5' if name.startswith('range') else '1 w 1')])
 check(name+' affinity',set(rec['cpu_affinity'])=={14,15,30,31})
build=json.loads((OUT/'build-result.json').read_text())
check('build successful',build['exit_code']==0)
check('build all observed affinities',build['max_child_affinity_is_within_requested'])
check('build j2','-j2' in build['argv'])
check('promotions disabled','--ignore-promoted-rules' in build['argv'])
check('no translator transplant',manifest['translator']=={'available_in_actual_commit':False,'trs_generation':'deferred','transplant':False,'synthetic_trs':False})
check('monitor affinity',set(os.sched_getaffinity(0))=={14,15,30,31})
summary={'verified_at_kst':datetime.datetime.now(datetime.timezone(datetime.timedelta(hours=9))).isoformat(),'checks_passed':len(checks),'original_source_files_unchanged':len(orig['original_files']),'phase1_artifacts_unchanged':p1['files'],'before_protected_files_unchanged':89,'after_native_runs_successful':4,'after_spec_files':len(manifest['spec_files']),'same_range_input_bytes':True,'native_range_default_and_det':'3 w 5','native_offset_default_and_det':'1 w 1','after_trs':'not generated: no rewrite library in actual commit','source_defect_classification':'pending parent review','solver_runs':0,'checks':checks}
(OUT/'verification.json').write_text(json.dumps(summary,indent=2)+'\n')
print(json.dumps({k:v for k,v in summary.items() if k!='checks'},indent=2))

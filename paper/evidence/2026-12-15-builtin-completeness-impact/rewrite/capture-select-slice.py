#!/usr/bin/env python3
from pathlib import Path
import hashlib,json,subprocess,sys
repo=Path('/root/spectec-core')
out=repo/'paper/evidence/2026-12-15-builtin-completeness-impact/rewrite'
run=repo/'sweeps/confluence-matching-fix/confluence-direct-30m-20261213-extern-filtered'
manifest=json.loads((run/'manifest.json').read_text())
for record in manifest['files']:
    actual=hashlib.sha256(Path(record['path']).read_bytes()).hexdigest()
    if actual!=record['sha256']: raise RuntimeError('frozen input changed: '+record['path'])
config=json.loads((run/'config.json').read_text())
source=next(iter(config['tools'].values()))['command']
specs=source[source.index('--all')+1:]
command=[str(run/'bin/spectec'),'verify','slice','--symbol','$select_action',*specs]
(out/'select-action-command.json').write_text(json.dumps({'argv':command,'run':str(run),'manifest_files':len(manifest['files'])},indent=2)+'\n')
with (out/'select-action-slice.ctrs').open('wb') as output,(out/'select-action-stderr.log').open('wb') as error:
    result=subprocess.run(command,stdout=output,stderr=error,timeout=300)
(out/'select-action-status.json').write_text(json.dumps({'exit':result.returncode,'sha256':hashlib.sha256((out/'select-action-slice.ctrs').read_bytes()).hexdigest(),'bytes':(out/'select-action-slice.ctrs').stat().st_size},indent=2)+'\n')
print(result.returncode)
sys.exit(result.returncode)

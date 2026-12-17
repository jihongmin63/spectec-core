"""Hash complete exported feeds, reconcile baseline, and regroup scoped symbols."""
import csv,hashlib,json,sys
from pathlib import Path
R=Path(__file__).resolve().parents[3]
run=Path(sys.argv[1]).resolve()
def sha(p):return hashlib.sha256(p.read_bytes()).hexdigest()
def readrows(p):return list(csv.DictReader(p.open(),delimiter='\t'))
expected=(run/'symbols.txt').read_text().splitlines()
rows=readrows(run/'export.tsv')
assert (run/'export.status').read_text().strip()=='0'
assert len(rows)==len(expected)==868
assert [r['symbol'] for r in rows]==expected and len(set(expected))==868
for row in rows:
 stem=run/'slices'/f"{int(row['index']):04d}"
 row['slice_sha256']=sha(stem.with_suffix('.ctrs'))
 row['trs_sha256']=sha(stem.with_suffix('.trs')) if row['trs_status']=='OK' else None
 row['ctrs_path']=str(stem.with_suffix('.ctrs').relative_to(R))
 row['trs_path']=str(stem.with_suffix('.trs').relative_to(R)) if row['trs_status']=='OK' else None
 row['rules']=int(row['rules'])
 if run.name=='postpatch' and row['trs_status']=='OK':
  row['checker_inputs']={}
  for tool,extension in {'aprove':'trs','natt':'xml','nattpp':'ari','mint':'ari','muterm':'trs','nti':'trs'}.items():
   path=stem.parent/f'{stem.name}.{tool}.{extension}'
   row['checker_inputs'][tool]={'path':str(path.relative_to(R)),'sha256':sha(path)}
  assert row['checker_inputs']['aprove']['sha256']==row['trs_sha256']
groups={}
for row in rows:groups.setdefault(row['slice_sha256'],[]).append(row['symbol'])
groups={xs[0]:xs for xs in groups.values()}
(run/'feeds.json').write_text(json.dumps(rows,indent=2)+'\n')
(run/'groups.json').write_text(json.dumps(groups,indent=2)+'\n')
summary={'definitions':len(rows),'groups':len(groups),'trs_errors':[r['symbol'] for r in rows if r['trs_status']!='OK']}
old=R/'sweeps/confluence-matching-fix/confluence-direct-30m-20261213-extern-filtered/slices.tsv'
old_hashes={a[0]:a[2] for line in old.read_text().splitlines() if (a:=line.split('\t'))}
summary['old_crc_comparison']={'matched':sum(old_hashes.get(r['symbol'])==r['slice_sha256'] for r in rows),'changed':[r['symbol'] for r in rows if r['symbol'] in old_hashes and old_hashes[r['symbol']]!=r['slice_sha256']],'not_in_corrected_run':[r['symbol'] for r in rows if r['symbol'] not in old_hashes]}
if run.name=='postpatch':
 before=json.loads((run.parent/'prepatch/feeds.json').read_text());by={r['symbol']:r for r in before}
 changes=[{'symbol':r['symbol'],'ctrs_changed':r['slice_sha256']!=by[r['symbol']]['slice_sha256'],'trs_changed':r['trs_sha256']!=by[r['symbol']]['trs_sha256'],'before_rules':by[r['symbol']]['rules'],'after_rules':r['rules']} for r in rows]
 candidates={r['measurement_symbol'] for r in readrows(R/'paper/evidence/2026-12-15-builtin-completeness-impact/analysis15-affected-definitions.tsv')}
 changed={r['symbol'] for r in changes if r['ctrs_changed'] or r['trs_changed']}
 summary.update(changed_definitions=len(changed),outside_candidates=sorted(changed-candidates),unchanged_candidates=sorted(candidates-changed),termination_checker_pairs=6*len(changed),trs_changed_definitions=sum(r['trs_changed'] for r in changes),affected_groups=[rep for rep,members in groups.items() if changed.intersection(members)])
 (run/'changes.json').write_text(json.dumps(changes,indent=2)+'\n')
summary['feeds_sha256']=sha(run/'feeds.json');summary['groups_sha256']=sha(run/'groups.json')
(run/'export-summary.json').write_text(json.dumps(summary,indent=2)+'\n')
print(json.dumps(summary,indent=2))

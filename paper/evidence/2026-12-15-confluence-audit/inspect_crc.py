#!/usr/bin/env python3
"""Read-only inspection of fixed measurement inputs and selected CRC transcripts."""
import collections,csv,hashlib,json,pathlib
ROOT=pathlib.Path(__file__).resolve().parents[3]
OUT=pathlib.Path(__file__).resolve().parent
DATA=ROOT/'paper/data/evaluation-2026-12-15'
def sha(p): return hashlib.sha256(p.read_bytes()).hexdigest()
def table(p): return list(csv.DictReader(p.open(),delimiter='\t'))
targets=json.loads((OUT/'targets.json').read_text())
source_manifest=json.loads((DATA/'inputs/sources.json').read_text())
input_checks={name:sha(DATA/'inputs'/name)==v['sha256'] for name,v in source_manifest.items()}
assert all(input_checks.values()),input_checks
runs={'original':ROOT/'sweeps/confluence-direct-30m-20261210-155810','corrected':ROOT/'sweeps/confluence-matching-fix/confluence-direct-30m-20261213-extern-filtered'}
configs={k:json.loads((v/'config.json').read_text()) for k,v in runs.items()}
newgroups=json.loads((DATA/'inputs/corrected-crc-groups.json').read_text())
rows=[]
for t in targets:
 rep=t['representative']; which='corrected' if rep in newgroups else 'original'; run=runs[which]
 index=configs[which]['symbols'].index(rep)
 record=run/f'tools/mfe/jobs/{index:04d}/result.json'; result=json.loads(record.read_text())
 assert result['symbol']==rep and result['verdict']==t['tool_result'],rep
 logs=list((run/result['attempt']/'proofs').glob('*/stdout.log')); assert len(logs)==1,(rep,logs)
 log=logs[0]; content=log.read_text(); norm=' '.join(content.split())
 feed=log.parent/'input.maude'
 quotes=[line for line in content.splitlines() if any(x in line.lower() for x in ['critical pairs','specification is','sort-decreasing','church-rosser','operational','terminat','sufficient','commutativ','assum'])]
 row={'representative':rep,'members':[m['symbol'] for m in t['members']],'verdict':t['tool_result'],'run':which,'record':str(record.relative_to(ROOT)),'record_sha256':sha(record),'log':str(log.relative_to(ROOT)),'log_sha256':sha(log),'feed':str(feed.relative_to(ROOT)),'feed_sha256':sha(feed),'crc_confluent_text':'The specification is confluent.' in norm,'crc_local_text':'The specification is locally-confluent.' in norm,'sort_decreasing':'The module is sort-decreasing.' in norm,'church_rosser_success':'Success: The module is therefore Church-Rosser.' in norm,'quotes':quotes,'operational_termination':'not established by this audit','source_translation_soundness':'not established by CRC success'}
 rows.append(row)
(OUT/'local-review/crc-records.json').write_text(json.dumps(rows,indent=2)+'\n')
summary={'input_manifest_checks':input_checks,'groups':len(rows),'yes_groups':sum(r['verdict']=='YES' for r in rows),'maybe_groups':sum(r['verdict']=='MAYBE' for r in rows),'yes_flags':{k:sum(r[k] for r in rows if r['verdict']=='YES') for k in ['crc_confluent_text','crc_local_text','sort_decreasing','church_rosser_success']},'transcript_caveats':dict(collections.Counter(q.strip() for r in rows if r['verdict']=='YES' for q in r['quotes'] if 'assum' in q.lower() or 'terminat' in q.lower()))}
# Check actual source bytes for both CRC runs and the navigation snapshot.
base=ROOT/'spectec/specs/p4'; others={**{k:v/'spec' for k,v in runs.items()},'navigation':ROOT/'sweeps/remeasure-69145b19/spec-69145b19'}
source_checks=[]
for p in sorted(base.rglob('*.spectec')):
 rel=p.relative_to(base); hashes={'current':sha(p)}
 for k,v in others.items(): hashes[k]=sha(v/rel) if (v/rel).exists() else None
 source_checks.append({'path':str(rel),'hashes':hashes,'match':len(set(hashes.values()))==1})
summary['source_files']=len(source_checks);summary['source_files_match']=sum(x['match'] for x in source_checks)
(OUT/'local-review/source-hashes.json').write_text(json.dumps(source_checks,indent=2)+'\n')
(OUT/'local-review/crc-summary.json').write_text(json.dumps(summary,indent=2)+'\n')
print(json.dumps(summary,indent=2),flush=True)

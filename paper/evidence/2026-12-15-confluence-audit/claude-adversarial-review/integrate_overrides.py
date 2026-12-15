#!/usr/bin/env python3
"""Merge explicit Claude dispositions, preserving worker evidence and proof text."""
import json
from pathlib import Path
HERE=Path(__file__).resolve().parent
OUT=HERE.parent
current={r['representative']:r for r in json.loads((OUT/'group-results.json').read_text())}
inputs=[
 ('c01-scope-clarifications.json','c01-verification.md'),
 ('c03-c04-overrides.json','c03-c04-verification.md'),
 ('c04-supplemental-overrides.json','c03-c04-verification.md'),
 ('c05-overrides.json','c05-c06-c08-c09-verification.md'),
 ('c02-c07-overrides.json','c02-c07-verification.md'),
]
merged={}
for filename,evidence in inputs:
 assert (HERE/evidence).is_file(),evidence
 for change in json.loads((HERE/filename).read_text()):
  rep=change['representative'];assert rep in current
  r=dict(merged.get(rep,{}));r.update(change)
  # The public table must show the mathematical reason, not merely an edit note.
  if 'integration_reason' in change:r['claude_disposition_note']=change['integration_reason']
  if 'reason' in change:r['integration_reason']=change['reason']
  refs=current[rep].get('integration_evidence',[])+r.get('integration_evidence',[])+['claude-adversarial-review/'+evidence,'claude-adversarial-review/dispositions.md']
  r['integration_evidence']=list(dict.fromkeys(refs))
  merged[rep]=r
(HERE/'overrides.json').write_text(json.dumps(list(merged.values()),ensure_ascii=False,indent=2)+'\n')
print('Explicit changes:',len(merged))

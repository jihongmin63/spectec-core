"""Check probe definitions against exact existing translation fragments."""
from probe import OUT,parse_ari
import json
expected=[['format','CTRS','join']]
for prefix,stem in [('P','p-open-positive-specialized'),('K','kind-positive-specialized'),('B','branches-negative-specialized')]:
 forms=parse_ari((OUT/(stem+'.ari')).read_text());names={f[1] for f in forms if f[0]=='fun'}
 def rename(t):
  if isinstance(t,str):return prefix+t if t in names else t
  return [rename(x) for x in t]
 for f in forms[1:]:
  if f[0]=='fun':expected.append(['fun',prefix+f[1],f[2]])
  elif f[0]=='rule' and not (isinstance(f[1],list) and f[1][0]=='run'):expected.append(['rule']+[rename(t) for t in f[1:]])
expected += [['fun',x,'0'] for x in ['probe','good','bad']]+[['rule','probe','good']]
manifest=json.loads((OUT/'boundary-queries.json').read_text())
for name,m in manifest.items():
 qs=m['queries']
 probes=([['rule','probe','bad']+[['=',q,t] for _,q,t in qs]] if m['expected']=='NO' else [['rule','probe','bad',['=',q,t]] for _,q,t in qs])
 actual=parse_ari((OUT/(name+'.ari')).read_text())
 assert [x for x in actual if x[0]!='fun']==[x for x in expected+probes if x[0]!='fun']
 assert all(x in expected for x in actual if x[0]=='fun')
print('Exact static/step fragments and 8-conjunction / 10-disjunction probes verified.')
base=parse_ari((OUT/'boundaries-p-invalid-pruned.ari').read_text())
def semantic(fs):return [f for f in fs if f[0]=='rule' and f[1]!='probe']
def queries(fs):return [f for f in fs if f[0]=='rule' and f[1]=='probe' and len(f)>3]
left=parse_ari((OUT/'boundaries-p-sort-id-invalid.ari').read_text())
right=parse_ari((OUT/'boundaries-p-aux-invalid.ari').read_text())
assert semantic(base)==semantic(left)==semantic(right)
assert queries(base)==queries(left)+queries(right)
print('p 3+4 partition preserves all semantic rules and all seven marker guards.')

"""Hand-derived finite-sort cover fixtures, not a production translation."""
from probe import OUT,convert
import json
def app(f,*xs):return [f,*xs] if xs else f
def rule(l,r,*cs):return ['rule',l,r]+[['=',a,b] for a,b in cs]
def fmt(t):return t if isinstance(t,str) else '('+' '.join(map(fmt,t))+')'
def save(name,sig,rules,expected,lemma):
 forms=[['format','CTRS','join']]+[['fun',f,str(n)] for f,n in sig.items()]+rules
 ari='\n'.join(map(fmt,forms))+'\n'
 for ext,content in [('.ari',ari),('.cops',convert(ari)),('.scope.json',json.dumps({'expected':expected,'scope':'finite narrow-sort head cover with fixture-specific impossible open branch proof','lemma':lemma},indent=2))]:
  with (OUT/(name+ext)).open('x') as h:h.write(content)
sig={x:0 for x in ['a','b','c']}
r=[rule('a','b'),rule('a','c'),rule('b','c',('b','c'))]
for positive in [False,True]:
 save('finite-split-'+('positive' if positive else 'negative'),sig,r+([rule('b','c')] if positive else []),'YES' if positive else 'NO','A terms are c or typed variables. b descendants are b,c only, so b JOIN any open A variable is impossible at every finite derivation height. Retain b JOIN c without orientation.')
sig={x:0 for x in ['b','c','d','start','ok','bad']};sig['h']=1
r=[rule('b','d'),rule('c','d'),rule(app('h','c'),'ok'),rule(app('h','d'),'ok')]
for x in ['c','d']:r.append(rule('start',x,('b',x),(app('h',x),'ok')))
for negative in [False,True]:
 save('finite-binder-'+('negative' if negative else 'positive'),sig,r+([rule('start','bad')] if negative else []),'NO' if negative else 'YES','A terms are c,d or typed variables. b descendants b,d cannot join any typed variable. Simultaneously substitute x in both JOINs and RHS. c JOIN b at d although b does not reach c.')
sig={x:0 for x in ['d','e','start','good','bad']};sig['pair']=2
for enabled in [False,True]:
 r=[rule('start','bad')]
 lhs=app('pair','d','d' if enabled else 'e')
 for x in ['d','e']:r.append(rule('start','good',(lhs,app('pair',x,x))))
 save('finite-repeated-'+('enabled' if enabled else 'blocked'),sig,r,'NO' if enabled else 'YES','A terms d,e and typed variables are irreducible. pair(d,e) cannot join pair(x,x); pair(d,d) can with x=d. The open-variable branch is impossible by inert head/argument distinction.')
print('Wrote 6 finite-cover controls')

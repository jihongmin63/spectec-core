"""Create executable Maude probes for the terminating static sublanguage only.
Does not interpret general JOIN or replace the external confluence tools.
"""
from experiment import OUT,cases,emit,a,v
import json,re

def tokens(s):return re.findall(r'\(|\)|[^\s()]+',s)
def sexp(ts):
    t=ts.pop(0)
    if t!='(':return t
    out=[]
    while ts[0]!=')':out.append(sexp(ts))
    ts.pop(0);return out

def mf(t):return t if isinstance(t,str) else t[0]+'('+','.join(mf(k) for k in t[1:])+')'
def variables(t,decl):
    if isinstance(t,str):return set() if t in decl else {t}
    return set().union(*(variables(x,decl) for x in t[1:]))

queries={
 'split-negative': [('isA(qa)','isA(qa)'),('isA(qc)','tt'),('isA(tt)','isA(tt)'),('isA(run(qc))','isA(run(qc))'),('isA(isA(qc))','isA(tt)'),('isA(varA(iz))','tt'),('isA(varA(isu(iz)))','tt'),('isA(varA(tt))','isA(varA(tt))')],
 'p-open-positive':[('isB(qc)','isB(qc)'),('isB(qd)','tt'),('isB(varB(iz))','tt'),('isB(varA(iz))','isB(varA(iz))'),('isB(qp(qd))','tt'),('isB(qp(qc))','isB(qp(qc))'),('isB(qp(tt))','isB(qp(tt))')],
 'kind-positive':[('kind(qcons(qa,qcat(qcons(qb,qnil),qnil)))','tt'),('isList(qcons(qa,qcat(qcons(qb,qnil),qnil)))','isList(qcons(qa,qcat(qcons(qb,qnil),qnil)))'),('isList(qcons(qa,qcons(qb,qnil)))','tt'),('kind(qcons(qa,qcat(qa,qnil)))','tt'),('isList(qcons(qa,qcat(qa,qnil)))','isList(qcons(qa,qcat(qa,qnil)))')]
}
parts=['set show timing off .']; expect=[]
for name,qs in queries.items():
    forms=[sexp(tokens(line)) for line in emit(next(c for c in cases if c['name']==name),'specialized').splitlines()]
    decl={f[1]:int(f[2]) for f in forms if f[0]=='fun'}
    rules=[f for f in forms if f[0]=='rule' and f[1][0] not in ('run','step')]
    mod=name.upper().replace('-','')
    parts+=['fmod '+mod+' is','sort T .']
    for f,n in decl.items():parts.append('op '+f+' : '+(' '.join(['T']*n))+' -> T .')
    vs=sorted(set().union(*(variables(r[1],decl)|variables(r[2],decl)|set().union(*(variables(c[1],decl)|variables(c[2],decl) for c in r[3:])) for r in rules)))
    parts+=['vars '+' '.join(vs)+' : T .']
    for r in rules:
        assert set().union(*(variables(c[1],decl)|variables(c[2],decl) for c in r[3:])) <= variables(r[1],decl)
        parts.append(('ceq ' if r[3:] else 'eq ')+mf(r[1])+' = '+mf(r[2])+(' if '+' /\\ '.join(mf(c[1])+' = '+mf(c[2]) for c in r[3:]) if r[3:] else '')+' .')
    parts.append('endfm')
    for query,answer in qs:
        parts.append('red in '+mod+' : '+query+' .');expect.append(dict(case=name,query=query,answer=answer))
parts.append('quit')
(OUT/'static-only.maude').write_text('\n'.join(parts)+'\n')
(OUT/'static-only-expected.json').write_text(json.dumps(expect,indent=2)+'\n')
source='''set show timing off .
mod KIND-BRANCH is
 sorts List Text Val .
 subsorts List < Text < Val .
 ops a b : -> Text .
 op nil : -> List .
 op cons : Val List -> List .
 op cat : Text Text -> Text .
 var X : Val .
 var XS : List .
 var YS : Text .
 rl cat(nil, YS) => YS .
 rl cat(cons(X, XS), YS) => cons(X, cat(XS, YS)) .
endm
search in KIND-BRANCH : cat(cons(cat(cons(a,nil),b),nil),nil) =>! N:[Val] .
search in KIND-BRANCH : cons(a,cat(cons(b,nil),nil)) =>! N:[Val] .
search in KIND-BRANCH : cons(a,cat(a,nil)) =>! N:[Val] .
mod OPEN-P is
 sorts A B Val .
 subsorts A B < Val .
 op c : -> A .
 op d : -> B .
 op p : B -> B .
 var Z : B .
 rl p(Z) => Z .
endm
search in OPEN-P : p(c) =>! N:[Val] .
search in OPEN-P : p(d) =>! N:[Val] .
search in OPEN-P : p(Z:B) =>! N:[Val] .
quit
'''
(OUT/'source-boundaries.maude').write_text(source)
print('static-only queries',len(expect),'and source boundary searches prepared')

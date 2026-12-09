"""One-layer static sort cover, only for extra variables of narrow sort."""
import copy,itertools,json
from experiment import OUT,cases,emit,a,v

def vars_in(t):
    if isinstance(t,str): return {t[1:]}
    return set().union(*(vars_in(x) for x in t[1:]))
def sub(t,name,replacement):
    if isinstance(t,str): return replacement if t==v(name) else t
    return a(t[0],*[sub(x,name,replacement) for x in t[1:]])

# Source-level placeholder var codes are handled after emit: they are inert,
# original declared variables, not extra source constructors.
def unfold(c):
    c=copy.deepcopy(c); rules=[]; fresh=0
    sorts=sorted(set(['Val']+[s for args,r in c['sigs'].values() for s in args+[r]]+[s for e in c['edges'] for s in e]))
    clo={s:{s} for s in sorts}
    for lo,hi in c['edges']:clo[lo].add(hi)
    for _ in sorts:
        for s in sorts:clo[s]|=set().union(*(clo[u] for u in list(clo[s])))
    for r in c['rules']:
        current=[r]
        for name,s in r['vars'].items():
            if name in vars_in(r['lhs']) or s=='Val':continue
            options=[]
            for f,(args,result) in c['sigs'].items():
                if s not in clo[result]:continue
                names=['fresh'+str(fresh+i) for i in range(len(args))];fresh+=len(args)
                options.append((a(f,*map(v,names)),dict(zip(names,args)),None))
            for lo in sorts:
                if s in clo[lo]:
                    n='identity'+str(fresh);fresh+=1
                    options.append((a('OPEN'+lo,v(n)),{},n))
            expanded=[]
            for old,(term,newvars,identity) in itertools.product(current,options):
                new=copy.deepcopy(old)
                new['lhs']=sub(new['lhs'],name,term);new['rhs']=sub(new['rhs'],name,term)
                new['conds']=[(sub(l,name,term),sub(r,name,term)) for l,r in new['conds']]
                del new['vars'][name];new['vars'].update(newvars)
                if identity:new.setdefault('identities',[]).append(identity)
                expanded.append(new)
            current=expanded
        rules+=current
    c['rules']=rules
    # Emit baseline plus add the idok guards to exactly the expanded rules.
    # emit does not consume identities, so postprocess by their fresh names.
    result=emit(c,'specialized')
    for lo in sorts:result=result.replace('qOPEN'+lo,'var'+lo)
    lines=[]
    for line in result.splitlines():
        if line.startswith('(rule ') and ('(run ' in line or '(step ' in line):
            ids=sorted(set(__import__('re').findall(r'\bidentity\d+\b',line)))
            if ids:line=line[:-1]+''.join(' (= (idok '+i+') tt)' for i in ids)+')'
        lines.append(line)
    return '\n'.join(lines)+'\n'

if __name__=='__main__':
    for c in cases:
        if c['name'].startswith(('split-','binder-','repeated-')):
            result=unfold(c)
            (OUT/(c['name']+'-unfolded.ari')).write_text(result)
    print('generated exact one-layer narrow-binder covers')

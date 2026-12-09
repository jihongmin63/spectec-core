"""Run the executable step-predicate fragment of actual emitted inputs in Maude.
Only fixtures with unconditional source rules are selected. No JOIN is oriented.
"""
from experiment import OUT,cases,emit
from prepare_local import tokens,sexp,mf,variables
import datetime,hashlib,json,os,re,subprocess,time
from pathlib import Path
from zoneinfo import ZoneInfo
queries={
'p-open-positive':[
('step(qp(qc),qc)',False),('step(qp(qd),qd)',True),('step(qp(varB(iz)),varB(iz))',True),('step(qp(varA(iz)),varA(iz))',False),('step(qp(tt),tt)',False),('step(qp(isB(qd)),isB(qd))',False),('step(qp(run(qd)),run(qd))',False),('step(qp(varB(iz)),varB(isu(iz)))',False)],
'kind-positive':[
('step(qcons(qa,qcat(qcons(qb,qnil),qnil)),qcons(qa,qcons(qb,qcat(qnil,qnil))))',True),
('step(qcons(qa,qcons(qb,qcat(qnil,qnil))),qcons(qa,qcons(qb,qnil)))',True),
('step(qcat(qa,qnil),qa)',False),
('step(qcat(qcons(qcat(qcons(qa,qnil),qb),qnil),qnil),qcons(qcat(qcons(qa,qnil),qb),qcat(qnil,qnil)))',True),
('step(qcat(qcons(qcat(qcons(qa,qnil),qb),qnil),qnil),qcat(qcons(qcons(qa,qcat(qnil,qb)),qnil),qnil))',True),
('step(qcat(qcons(qcons(qa,qb),qnil),qnil),qcons(qcons(qa,qb),qcat(qnil,qnil)))',False)],
'branches-negative':[
('step(qf(qg(qa)),qp)',True),('step(qf(qg(qa)),qf(qb))',True),('step(qf(qb),qq)',True)]}
parts=['set show timing off .']; expected=[]
for name,qs in queries.items():
    forms=[sexp(tokens(line)) for line in emit(next(c for c in cases if c['name']==name),'specialized').splitlines()]
    decl={f[1]:int(f[2]) for f in forms if f[0]=='fun'}
    rules=[f for f in forms if f[0]=='rule' and f[1][0]!='run']
    mod=name.upper().replace('-','');parts+=['fmod '+mod+' is','sort T .']
    for f,n in decl.items():parts.append('op '+f+' : '+(' '.join(['T']*n))+' -> T .')
    vs=sorted(set().union(*(variables(r[1],decl)|variables(r[2],decl)|set().union(*(variables(c[1],decl)|variables(c[2],decl) for c in r[3:])) for r in rules)))
    parts+=['vars '+' '.join(vs)+' : T .']
    for r in rules:
        assert set().union(*(variables(c[1],decl)|variables(c[2],decl) for c in r[3:]))<=variables(r[1],decl)
        assert all('run' not in str(c) for c in r[3:])
        parts.append(('ceq ' if r[3:] else 'eq ')+mf(r[1])+' = '+mf(r[2])+(' if '+' /\\ '.join(mf(c[1])+' = '+mf(c[2]) for c in r[3:]) if r[3:] else '')+' .')
    parts.append('endfm')
    for query,ok in qs:
        parts.append('red in '+mod+' : '+query+' .');expected.append(dict(case=name,query=query,expected_tt=ok))
parts.append('quit');feed='\n'.join(parts)+'\n';(OUT/'step-fragment.maude').write_text(feed)
exe=Path('/root/spectec-core/spectec/tools/maude/maude');start=time.monotonic();kst=datetime.datetime.now(ZoneInfo('Asia/Seoul')).isoformat()
p=subprocess.run([str(exe),'-no-banner','-no-advise','-no-wrap'],input=feed.encode(),stdout=subprocess.PIPE,stderr=subprocess.PIPE,timeout=10,env=dict(os.environ,TZ='Asia/Seoul',MAUDE_LIB=str(exe.parent)))
(OUT/'step-fragment.stdout').write_bytes(p.stdout);(OUT/'step-fragment.stderr').write_bytes(p.stderr)
answers=re.findall(r'^result T: (.*)$',p.stdout.decode(),re.M)
assert len(answers)==len(expected) and not p.stderr and p.returncode==0
for e,answer in zip(expected,answers):e['actual']=answer;assert (answer=='tt')==e['expected_tt'],e
(OUT/'step-fragment-results.json').write_text(json.dumps({'started_kst':kst,'wall_s':time.monotonic()-start,'budget_s':10,'binary':str(exe),'binary_sha256':hashlib.sha256(exe.read_bytes()).hexdigest(),'scope':'step fragment of unconditional-source fixtures; full run/JOIN target not executed by Maude','queries':expected},indent=2)+'\n')
print('actual emitted step fragment:',len(expected),'queries matched; no stderr')

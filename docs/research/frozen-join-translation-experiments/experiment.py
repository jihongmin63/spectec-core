#!/usr/bin/env python3
"""Research-only ARI emitter and serial remote runner; no local confluence oracle."""
import argparse, datetime, hashlib, html, json, os, re, time
from pathlib import Path
from urllib import request, parse
from zoneinfo import ZoneInfo
os.environ['TZ']='Asia/Seoul'
OUT=Path(__file__).resolve().parent

def a(f,*xs): return (f,*xs)
def v(x): return '?'+x
def fmt(t):
    if isinstance(t,str): return t[1:]
    return t[0] if len(t)==1 else '('+' '.join([t[0],*[fmt(x) for x in t[1:]]])+')'
def rule(l,r,cs=()): return (l,r,list(cs))
def source(name,sigs,edges,rules,expected,notes):
    return dict(name=name,sigs=sigs,edges=edges,rules=rules,expected=expected,notes=notes)
def sr(l,r,vs=None,cs=()): return dict(lhs=l,rhs=r,vars=vs or {},conds=list(cs))
x=v('x'); y=v('y'); z=v('z'); xs=v('xs'); ys=v('ys')
base={'a':([], 'Val'),'b':([], 'Val'),'c':([], 'A')}
cases=[]
cases.append(source('split-negative',base,[('A','Val')],[sr(a('a'),a('b')),sr(a('a'),a('c')),sr(a('b'),a('c'),{'x':'A'},[(a('b'),x)])],'NO','Original split-witness counterexample; b and c remain distinct normal forms.'))
cases.append(source('split-positive',base,[('A','Val')],cases[-1]['rules']+[sr(a('b'),a('c'))],'YES','Exactly one added unconditional bridge b -> c.'))
binder={'b':([], 'Val'),'c':([], 'A'),'d':([], 'Val'),'start':([], 'Val'),'ok':([], 'Val'),'h':(['A'],'Val')}
br=[sr(a('b'),a('d')),sr(a('c'),a('d')),sr(a('h',a('c')),a('ok')),sr(a('start'),x,{'x':'A'},[(a('b'),x),(a('h',x),a('ok'))])]
cases.append(source('binder-positive',binder,[('A','Val')],br,'YES','start -> c -> d; b JOIN c at d, but b cannot reach c. Same x in both JOINs and RHS.'))
cases.append(source('binder-negative',binder|{'bad':([], 'Val')},[('A','Val')],br+[sr(a('start'),a('bad'))],'NO','One additional start -> bad branch conflicts with d.'))
ps={'c':([], 'A'),'d':([], 'B'),'p':(['B'],'B')}
cases.append(source('p-open-positive',ps,[('A','Val'),('B','Val')],[sr(a('p',z),z,{'z':'B'})],'YES','p(c) blocked; p(d)->d; p(Z:B)->Z; all finite p nests and every variable identity encoded.'))
rep=base|{'pair':(['Val','Val'],'Val'),'start':([], 'Val'),'ok':([], 'Val')}
cases.append(source('repeated-negative',rep,[('A','Val')],[sr(a('a'),a('b')),sr(a('a'),a('c')),sr(a('start'),a('ok'),{'x':'A'},[(a('pair',a('b'),a('c')),a('pair',x,x))])],'NO','x=a must not activate start; original a fork remains.'))
ks={'nil':([], 'List'),'a':([], 'Text'),'b':([], 'Text'),'cat':(['Text','Text'],'Text'),'cons':(['Val','List'],'List')}
kr=[sr(a('cat',a('nil'),ys),ys,{'ys':'Text'}),sr(a('cat',a('cons',x,xs),ys),a('cons',x,a('cat',xs,ys)),{'x':'Val','xs':'List','ys':'Text'})]
cases.append(source('kind-positive',ks,[('List','Text'),('Text','Val')],kr,'NO','CORRECTED: nested cat has two normal forms; kind-only cons(a,cat(cons(b,nil),nil)) recovers List; cons(a,cat(a,nil)) stays stuck; RHS cat may be Text so cons is kind-only.'))
bs={k:([], 'Val') for k in ['a','b','p','q']}; bs.update({'f':(['Val'],'Val'),'g':(['Val'],'Val')})
rr=[sr(a('g',a('a')),a('b')),sr(a('f',a('g',a('a'))),a('p')),sr(a('f',a('b')),a('q'))]
cases.append(source('branches-negative',bs,[],rr,'NO','f(g(a)) -> p and f(g(a)) -> f(b) -> q; both positions must remain.'))
cases.append(source('branches-positive',bs,[],rr+[sr(a('p'),a('q'))],'YES','One bridge p -> q closes the outside/inside peak.'))
# No constructors of S: open variables must still retain the fork.
cases.append(source('empty-open-negative',{'f':(['S'],'Val'),'a':([], 'Val'),'b':([], 'Val')},[('S','Val')],[sr(a('f',x),a('a'),{'x':'S'}),sr(a('f',x),a('b'),{'x':'S'})],'NO','No ground S terms; f(Z:S) -> a,b is preserved using an inert typed variable code.'))

# Corrected whole-system controls: close h(c)->h(d) and retain d:A.
binder_closed=dict(binder);binder_closed['d']=([], 'A')
binder_rules=br+[sr(a('h',a('d')),a('ok'))]
cases.append(source('binder-control-positive',binder_closed,[('A','Val')],binder_rules,'YES','Corrected whole-system positive: b and c join d:A; h(c) and h(d) both reduce ok; start chooses c or d, which join.'))
cases.append(source('binder-control-negative',binder_closed|{'bad':([], 'Val')},[('A','Val')],binder_rules+[sr(a('start'),a('bad'))],'NO','Exactly one added start -> bad rule.'))

def emit(case,mode):
    sig=case['sigs']; sorts=sorted(set(['Val']+[s for args,r in sig.values() for s in args+[r]]+[s for e in case['edges'] for s in e]))
    # The fixtures intentionally have one connected kind; declaration checks are explicit.
    closure={s:{s} for s in sorts}
    for lo,hi in case['edges']: closure[lo].add(hi)
    for _ in sorts:
        for s in sorts: closure[s]|=set().union(*(closure[u] for u in list(closure[s])))
    assert all('Val' in closure[s] for s in sorts)
    decl={'tt':0,'iz':0,'isu':1,'idok':1,'kind':1,'run':1,'step':2}
    decl.update({'q'+f:len(args) for f,(args,r) in sig.items()})
    decl.update({'var'+s:1 for s in sorts}); decl.update({'is'+s:1 for s in sorts})
    rules=[rule(a('idok',a('iz')),a('tt')),rule(a('idok',a('isu',x)),a('tt'),[(a('idok',x),a('tt'))])]
    def q(t): return t if isinstance(t,str) else a('q'+t[0],*[q(k) for k in t[1:]])
    def ok(s,t): return (a('is'+s,t),a('tt'))
    def kind(t): return (a('kind',t),a('tt'))
    for s in sorts:
        rules += [rule(a('is'+s,a('var'+s,x)),a('tt'),[(a('idok',x),a('tt'))]),rule(a('kind',a('var'+s,x)),a('tt'),[(a('idok',x),a('tt'))])]
    for lo,hi in case['edges']: rules.append(rule(a('is'+hi,x),a('tt'),[ok(lo,x)]))
    for f,(args,result) in sig.items():
        vv=[v('u'+str(i)) for i in range(len(args))]; t=a('q'+f,*vv)
        rules.append(rule(a('is'+result,t),a('tt'),[ok(s,k) for s,k in zip(args,vv)]))
        rules.append(rule(a('kind',t),a('tt'),[kind(k) for k in vv]))
    root=[]
    for r in case['rules']:
        l=q(r['lhs']); rhs=q(r['rhs'])
        cs=[ok(s,v(k)) for k,s in r['vars'].items()]+[(a('run',q(lc)),a('run',q(rc))) for lc,rc in r['conds']]
        rules.append(rule(a('step',l,rhs),a('tt'),cs))
        root.append(rule(a('run',l),a('run',rhs),cs))
    contexts=[]
    for f,(args,result) in sig.items():
        vv=[v('u'+str(i)) for i in range(len(args))]
        for i in range(len(args)):
            ww=vv.copy(); ww[i]=v('new')
            l=a('q'+f,*vv); r=a('q'+f,*ww)
            cs=[(a('step',vv[i],ww[i]),a('tt'))]+[kind(k) for j,k in enumerate(vv) if i!=j]
            rules.append(rule(a('step',l,r),a('tt'),cs))
            contexts.append(rule(a('run',l),a('run',r),cs))
    if mode=='relational': rules.append(rule(a('run',x),a('run',y),[(a('step',x,y),a('tt'))]))
    else: rules+=root+contexts
    lines=['(format CTRS join)']+[f'(fun {f} {n})' for f,n in decl.items()]
    for l,r,cs in rules:
        lines.append('(rule '+fmt(l)+' '+fmt(r)+''.join(' (= '+fmt(s)+' '+fmt(t)+')' for s,t in cs)+')')
    return '\n'.join(lines)+'\n'

def generate():
    for c in cases:
        (OUT/(c['name']+'.source.json')).write_text(json.dumps(c,indent=2)+'\n')
        for mode in ['relational','specialized']:
            (OUT/(c['name']+'-'+mode+'.ari')).write_text(emit(c,mode))
    print('generated',len(cases)*2,'actual ARI JOIN inputs')

def submit(names,tools):
    for name in names:
        inp=(OUT/(name+'.ari')).read_text()
        for tool in tools:
            label='CR/2025/CTRS/'+tool; stem=name+'-'+tool
            if (OUT/(stem+'.result.json')).exists(): raise RuntimeError('Refusing to overwrite result '+stem)
            payload={'property':'CR','tool':label,'problem':inp,'timeout':'5'}
            (OUT/(stem+'.request.json')).write_text(json.dumps(payload,indent=2)+'\n')
            meta={'case':name,'tool':label,'budget_s':5,'started_kst':datetime.datetime.now(ZoneInfo('Asia/Seoul')).isoformat(),'input_sha256':hashlib.sha256(inp.encode()).hexdigest(),'policy':'UNVERIFIED-TOOL; target only; no source YES promotion'}
            start=time.monotonic()
            try:
                req=request.Request('https://ari-web.uibk.ac.at/job',data=parse.urlencode(payload).encode())
                with request.urlopen(req,timeout=30) as response:
                    raw=response.read(); meta['http_status']=response.status; meta['headers']=dict(response.headers)
                (OUT/(stem+'.html')).write_bytes(raw)
                txt=raw.decode()
                m=re.search(r'<span class="font-semibold text-[^"]+">([^<]+)</span>(?:<span[^>]*>[^<]*</span>)?<div class="min-w-16">([^<]+)</div>',txt)
                meta['verdict']=html.unescape(m[1]) if m else 'UNPARSED'
                meta['service_time']=m[2] if m else None
                scripts=re.findall(r'<script id="result-content-\d+" type="text/plain">(.*?)</script>',txt,re.S)
                (OUT/(stem+'.txt')).write_text('\n'.join(html.unescape(t) for t in scripts))
                meta['raw_nonempty']=any(s.strip() for s in scripts)
            except Exception as exc: meta.update(verdict='TRANSPORT-ERROR',error=repr(exc))
            meta['wall_s']=round(time.monotonic()-start,3)
            meta['ended_kst']=datetime.datetime.now(ZoneInfo('Asia/Seoul')).isoformat()
            (OUT/(stem+'.result.json')).write_text(json.dumps(meta,indent=2)+'\n')
            print(stem,meta['verdict'],meta['wall_s'],flush=True)

if __name__=='__main__':
    parser=argparse.ArgumentParser(); parser.add_argument('action',choices=['generate','submit']); parser.add_argument('names',nargs='*'); parser.add_argument('--tools',nargs='+',default=['CO3','CONFident'])
    args=parser.parse_args()
    if args.action=='generate': generate()
    else: submit(args.names,args.tools)

#!/usr/bin/env python3
"""Throwaway semantic experiments. Not a product exporter or confluence prover.
1: finite static-sort JOIN exploration; 2: independent quoted proof replay;
4: dynamically recoverable sort control and two deliberately weak restrictions.
Run with TZ=Asia/Seoul python3 -B probe.py. Each fixture has a finite extra-variable
candidate list; closure is computed to saturation or fails a hard size/round cap.
"""
from dataclasses import dataclass
from collections import deque
from itertools import product
from datetime import datetime
from pathlib import Path
import copy
import json
import time


def t(f, *args): return (f, *args)
def v(name): return '?' + name
def ov(name, sort): return ('@var', name, sort)
def isv(x): return isinstance(x, str) and x.startswith('?')
def vs(x):
    if isv(x): return {x}
    if x[0] == '@var': return set()
    return set().union(*(vs(a) for a in x[1:]))
def inst(x, sigma):
    if isv(x): return sigma[x]
    if x[0] == '@var': return x
    return (x[0], *(inst(a, sigma) for a in x[1:]))
def match(p, x, sigma=None):
    sigma = {} if sigma is None else sigma
    if isv(p):
        if p in sigma: return sigma if sigma[p] == x else None
        return dict(sigma, **{p: x})
    if p[0] == '@var' or x[0] == '@var': return sigma if p == x else None
    if p[0] != x[0] or len(p) != len(x): return None
    for a, b in zip(p[1:], x[1:]):
        sigma = match(a, b, sigma)
        if sigma is None: return None
    return sigma

def positions(x):
    yield (), x
    if x[0] != '@var':
        for i, a in enumerate(x[1:]):
            for p, b in positions(a): yield (i, *p), b

def replace(x, pos, y):
    if not pos: return y
    i, *rest = pos
    args = list(x[1:]); args[i] = replace(args[i], rest, y)
    return (x[0], *args)

@dataclass
class Rule:
    lhs: tuple
    rhs: tuple
    types: dict
    conds: tuple = ()

@dataclass
class Case:
    name: str
    sig: dict
    edges: list
    rules: list
    starts: list
    candidates: list
    def supers(self, sort):
        found = {sort}
        while True:
            nxt = found | {b for a, b in self.edges if a in found}
            if nxt == found: return found
            found = nxt
    def sorts(self, term):
        if term[0] == '@var': return self.supers(term[2])
        decl = self.sig.get(term[0])
        if decl is None or len(decl[0]) != len(term)-1: return set()
        args, result = decl
        if all(s in self.sorts(a) for a, s in zip(term[1:], args)):
            return self.supers(result)
        return set()
    def kinds(self):
        sorts = {s for args, r in self.sig.values() for s in [*args, r]}
        sorts |= {s for pair in self.edges for s in pair}
        groups = {s: {s} for s in sorts}
        for _ in sorts:
            for a, b in self.edges:
                merged = groups[a] | groups[b]
                for s in merged: groups[s] = merged
        return groups
    def kind(self, term):
        groups = self.kinds()
        if term[0] == '@var': return groups.get(term[2])
        decl = self.sig.get(term[0])
        if decl is None or len(decl[0]) != len(term)-1: return None
        args, result = decl
        if all(self.kind(a) == groups[s] for a, s in zip(term[1:], args)):
            return groups[result]
        return None


def paths(nodes, proofs):
    adj = {s: [] for s in nodes}
    for (s, target), cert in proofs.items(): adj[s].append((target, cert))
    result = {}
    for start in nodes:
        found = {start: []}; todo = deque([start])
        while todo:
            source = todo.popleft()
            for target, cert in adj[source]:
                if target not in found:
                    found[target] = found[source] + [(target, cert)]
                    todo.append(target)
        result[start] = found
    return result


def explore(case, dynamic=False):
    pool = set()
    def add(term):
        pool.update(s for _, s in positions(term))
    for term in case.starts + case.candidates: add(term)
    proofs = {}
    for round_ in range(60):
        oldsize = len(pool), len(proofs)
        reach = paths(pool, proofs)
        fresh = {}
        for source in sorted(pool, key=repr):
            for pos, subject in positions(source):
                for rid, rule in enumerate(case.rules):
                    seed = match(rule.lhs, subject)
                    if seed is None: continue
                    free = sorted(set(rule.types) - set(seed))
                    for values in product(case.candidates, repeat=len(free)):
                        sigma = dict(seed, **dict(zip(free, values)))
                        if dynamic:
                            typed = all(any(sort in case.sorts(u) for u in reach.get(sigma[x], {sigma[x]: []}))
                                        for x, sort in rule.types.items())
                        else:
                            typed = all(sort in case.sorts(sigma[x]) for x, sort in rule.types.items())
                        if not typed: continue
                        joins = []
                        for left, right in rule.conds:
                            a, b = inst(left, sigma), inst(right, sigma)
                            add(a); add(b)
                            common = set(reach.get(a, {})) & set(reach.get(b, {}))
                            if not common: break
                            common = sorted(common, key=repr)[0]
                            joins.append((reach[a][common], reach[b][common]))
                        if len(joins) != len(rule.conds): continue
                        target = replace(source, pos, inst(rule.rhs, sigma))
                        assert case.kind(target) == case.kind(source) is not None
                        add(target)
                        key = source, target
                        if key not in proofs and key not in fresh:
                            fresh[key] = {'rule': rid, 'position': pos, 'substitution': sigma, 'joins': joins}
        proofs.update(fresh)
        assert len(pool) < 1500, (case.name, 'term bound')
        if oldsize == (len(pool), len(proofs)):
            return pool, proofs, paths(pool, proofs), round_
    raise AssertionError((case.name, 'round bound'))

# The quoted checker does not call the explorer's type checker, matcher, JOIN
# oracle, or transition generation. It verifies supplied finite derivation trees.
def quote(term):
    if term[0] == '@var': return ('V', term[1], term[2])
    return ('Q', term[0], tuple(quote(a) for a in term[1:]))

def pack(cert):
    return {'rule': cert['rule'], 'position': list(cert['position']),
            'substitution': {x: quote(a) for x, a in cert['substitution'].items()},
            'joins': [[[[quote(end), pack(p)] for end, p in path] for path in pair]
                      for pair in cert['joins']]}

class FrozenChecker:
    def __init__(self, case):
        self.case = case
        self.order = {s: case.supers(s) for s in case.kinds()}
        self.groups = case.kinds()
    def inspect(self, code):
        if not isinstance(code, (tuple, list)) or len(code) != 3: raise ValueError('malformed code')
        if code[0] == 'V':
            if not isinstance(code[1], str) or code[2] not in self.order: raise ValueError('bad object variable')
            return self.order[code[2]], self.groups[code[2]]
        if code[0] != 'Q' or code[1] not in self.case.sig: raise ValueError('not source code')
        args, result = self.case.sig[code[1]]
        if not isinstance(code[2], (tuple, list)) or len(code[2]) != len(args): raise ValueError('arity')
        children = [self.inspect(child) for child in code[2]]
        if any(kind != self.groups[s] for (_, kind), s in zip(children, args)): raise ValueError('kind mismatch')
        sorts = self.order[result] if all(s in ss for (ss, _), s in zip(children, args)) else set()
        return sorts, self.groups[result]
    def canonical(self, code):
        self.inspect(code)
        if code[0] == 'V': return tuple(code)
        return ('Q', code[1], tuple(self.canonical(a) for a in code[2]))
    def build(self, term, subst):
        if isv(term): return subst[term]
        if term[0] == '@var': return quote(term)
        return ('Q', term[0], tuple(self.build(a, subst) for a in term[1:]))
    def focus(self, code, path):
        for pos in path:
            if code[0] != 'Q' or type(pos) is not int or pos < 0: raise ValueError('position')
            code = code[2][pos]
        return code
    def update(self, code, path, new):
        if not path: return new
        pos, *rest = path
        args = list(code[2]); args[pos] = self.update(args[pos], rest, new)
        return ('Q', code[1], tuple(args))
    def step(self, before, after, proof, depth=0):
        try:
            if depth > 100: return False
            before, after = self.canonical(before), self.canonical(after)
            _, bk = self.inspect(before); _, ak = self.inspect(after)
            if bk != ak: return False
            rid = proof['rule']
            if type(rid) is not int or not 0 <= rid < len(self.case.rules): return False
            rule = self.case.rules[rid]
            subst = {x: self.canonical(a) for x, a in proof['substitution'].items()}; pos = proof['position']
            if set(subst) != set(rule.types): return False
            for x, sort in rule.types.items():
                if sort not in self.inspect(subst[x])[0]: return False
            if self.focus(before, pos) != self.build(rule.lhs, subst): return False
            if after != self.update(before, pos, self.build(rule.rhs, subst)): return False
            if len(proof['joins']) != len(rule.conds): return False
            for (left, right), witnesses in zip(rule.conds, proof['joins']):
                if len(witnesses) != 2: return False
                ends = []
                for start, path in zip((self.build(left, subst), self.build(right, subst)), witnesses):
                    current = start
                    for target, nested in path:
                        if not self.step(current, target, nested, depth+1): return False
                        current = self.canonical(target)
                    ends.append(current)
                if ends[0] != ends[1]: return False
            return True
        except (KeyError, ValueError, TypeError, IndexError): return False


a,b,c,d,nil,ok,start = map(t, ['a','b','c','d','nil','ok','start'])
x,y,xs,ys = map(v,['x','y','xs','ys'])
def consts(names, sort): return {n: ([], sort) for n in names}
def R(lhs, rhs, types=None, *conds): return Rule(lhs,rhs,types or {},conds)
base = dict(consts(['a','b'], 'Val'), **consts(['c'], 'A'))
edges = [('A','Val')]
split = Case('split_witness',base,edges,[R(a,b),R(a,c),R(b,c,{x:'A'},(b,x))],[a],[a,b,c])
use = Case('narrow_rhs_later_join',dict(consts(['b','c','d'],'A'), **consts(['start','ok'],'Val'),h=(['A'],'Val')),
           edges,[R(b,d),R(c,d),R(t('h',c),ok),R(start,x,{x:'A'},(b,x),(t('h',x),ok))], [start],[b,c,d])
rep = Case('repeated_pattern',dict(base, pair=(['Val','Val'],'Val'),start=([],'Val'),ok=([],'Val')),edges,
           [R(a,b),R(a,c),R(start,ok,{x:'A'},(t('pair',b,c),t('pair',x,x)))],[start],[a,b,c])
p_case=Case('narrow_p_and_open_variable',dict(consts(['c'],'A'),**consts(['d'],'B'),p=(['B'],'B')),
            [('A','Val'),('B','Val')],[R(t('p',x),x,{x:'B'})], [t('p',c),t('p',d),t('p',ov('Z','B'))],[c,d])
good=t('cons',a,t('cat',t('cons',b,nil),nil)); bad=t('cons',a,t('cat',a,nil))
kind=Case('kind_recovery_and_failure',dict(consts(['a','b'],'Text'),nil=([],'List'),cons=(['Val','List'],'List'),cat=(['Text','Text'],'Text')),
          [('List','Text'),('Text','Val')],[R(t('cat',nil,ys),ys,{ys:'Text'}),R(t('cat',t('cons',x,xs),ys),t('cons',x,t('cat',xs,ys)),{x:'Val',xs:'List',ys:'Text'})], [good,bad],[])
p,q=map(t,['p','q'])
branches=Case('outer_inner',dict(consts(['a','b','p','q'],'Val'),f=(['Val'],'Val'),g=(['Val'],'Val')),[],
              [R(t('g',a),b),R(t('f',t('g',a)),p),R(t('f',b),q)], [t('f',t('g',a))],[])
low=t('low')
diamond=Case('diamond',{'low':([], 'Low'),'f':(['Top'],'Top')},[('Low','Left'),('Low','Right'),('Left','Top'),('Right','Top')],
             [R(t('f',x),x,{x:'Left'})],[t('f',low)],[])
opened=Case('uninhabited_sort_open_peak',dict(consts(['a','b'],'Val'),f=(['S'],'Val')),[('S','Val')],
            [R(t('f',x),a,{x:'S'}),R(t('f',x),b,{x:'S'})],[t('f',ov('Z','S'))],[])
weak=Case('variable_hidden_condition',dict(base,f=(['Val'],'Val')),edges,
          [R(a,b),R(a,c),R(t('f',x),c,{x:'Val',y:'A'},(x,y))],[t('f',b),t('f',a)],[a,b,c])


def weak_gates(case):
    heads = {r.lhs[0] for r in case.rules}
    deps = {h:set() for h in heads}
    descent = True
    for r in case.rules:
        proper = {term for pos,term in positions(r.lhs) if pos}
        for left,right in r.conds:
            for term in (left,right):
                if not isv(term): deps[r.lhs[0]] |= {s[0] for _,s in positions(term) if not isv(s) and s[0] in heads}
            descent &= left in proper
    def cyclic(h, stack):
        return h in stack or any(cyclic(g,stack|{h}) for g in deps[h])
    return {'explicit_condition_head_acyclic':not any(cyclic(h,set()) for h in heads),
            'condition_left_is_proper_lhs_subterm':descent}


def main():
    rows=[]; samples={}; tables={}; certificates={}
    for case in [split,use,rep,p_case,kind,branches,diamond,opened,weak]:
        tic=time.monotonic(); pool,proofs,reach,rounds=explore(case)
        checker=FrozenChecker(case)
        accepted=0
        for (s,tgt),proof in proofs.items():
            cp=pack(proof)
            assert checker.step(quote(s),quote(tgt),cp),(case.name,s,tgt)
            accepted+=1
        tables[case.name]=(pool,proofs,reach)
        # Every enumerated source transition was independently replayed.
        rows.append({'case':case.name,'terms':len(pool),'source_edges':len(proofs),'quoted_proofs_accepted':accepted,
                     'rounds':rounds,'wall_s':round(time.monotonic()-tic,6)})
        certificates[case.name]=[{'before':quote(s),'after':quote(z),'proof':pack(proof)}
                                 for (s,z),proof in proofs.items()]
        if proofs:
            (s,tgt),proof=max(proofs.items(),key=lambda item:(bool(item[1]['joins']),item[0][0] in case.starts))
            samples[case.name]={'before':quote(s),'after':quote(tgt),'proof':pack(proof)}
    def reachable(case,s,tgt): return tgt in tables[case.name][2][s]
    assert reachable(split,a,b) and reachable(split,a,c) and not reachable(split,b,c)
    assert reachable(use,start,c) and not reachable(use,b,c)  # JOIN, not directed matching
    assert not reachable(rep,start,ok)
    assert not reachable(p_case,t('p',c),c) and reachable(p_case,t('p',d),d)
    assert reachable(p_case,t('p',ov('Z','B')),ov('Z','B'))
    final=t('cons',a,t('cons',b,nil))
    assert not kind.sorts(good) and reachable(kind,good,final) and 'List' in kind.sorts(final)
    assert not kind.sorts(bad) and set(tables[kind.name][2][bad])=={bad}
    assert reachable(branches,t('f',t('g',a)),p) and reachable(branches,t('f',t('g',a)),q)
    assert reachable(diamond,t('f',low),low)
    assert reachable(opened,t('f',ov('Z','S')),a) and reachable(opened,t('f',ov('Z','S')),b)
    mutations=[]
    for case in [split,rep,weak]:
        dynamic_pool,dyn,dr,_=explore(case,dynamic=True)
        # Compare identical domains: the dynamic run may discover extra condition
        # terms with perfectly valid source steps. They are not false steps.
        common_case=copy.copy(case)
        common_case.starts=sorted(dynamic_pool,key=repr)
        common_pool,common_source,_,_=explore(common_case)
        assert common_pool == dynamic_pool
        added=set(dyn)-set(common_source)
        assert added
        checker=FrozenChecker(case)
        rejected=sum(not checker.step(quote(s),quote(z),pack(dyn[s,z])) for s,z in added)
        assert rejected==len(added)
        mutations.append({'case':case.name,'common_domain_terms':len(common_pool),'dynamic_added_edges':len(added),'quoted_rejected':rejected,'weak_gates':weak_gates(case)})
        if case is weak: assert all(weak_gates(case).values())
    # Corrupt an otherwise valid JOIN proof by deleting its paths.
    up=tables[use.name][1][start,c]; badproof=pack(up)
    badproof['joins'][0]=[[],[]]
    assert not FrozenChecker(use).step(quote(start),quote(c),badproof)
    # A helper disguised as source syntax must not be accepted.
    for malformed in [('Q','is_A',(('Q','c',()),)),('Q','tt',()),('Q','p',(('Q','tt',()),))]:
        try: FrozenChecker(p_case).inspect(malformed)
        except ValueError: pass
        else: raise AssertionError('auxiliary accepted')
    # Repeated LHS occurrences are checked against the same substitution.
    repeated=Case('nonlinear_head',dict(consts(['b','c','ok'],'Val'),pair=(['Val','Val'],'Val')),[],[R(t('pair',x,x),ok,{x:'Val'})],[],[])
    forged={'rule':0,'position':[],'substitution':{x:quote(b)},'joins':[]}
    assert not FrozenChecker(repeated).step(quote(t('pair',b,c)),quote(ok),forged)
    result={'recorded_kst':datetime.now().astimezone().isoformat(),'cases':rows,'negative_controls':mutations,
            'forged_join_rejected':True,'auxiliary_code_rejected':True,'inconsistent_repeat_rejected':True,
            'scope':'Finite source exploration and quoted proof replay; no general confluence theorem or ARI exporter.',
            'proof_samples':samples,'certificates':certificates}
    print(json.dumps(result,indent=2))

if __name__=='__main__': main()

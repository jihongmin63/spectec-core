#!/usr/bin/env python3
"""Finite least-fixed-point JOIN probes, not a general confluence checker.
Run with TZ=Asia/Seoul. Terms outside each explicit universe are never inferred.
All generated successors must remain inside that universe. No evaluation strategy.
"""
import itertools
import json
from datetime import datetime


def app(f, *xs):
    return (f, *xs)


def var(t):
    return isinstance(t, str) and t.startswith('?')


def variables(t):
    if var(t):
        return {t}
    return set().union(*(variables(x) for x in t[1:])) if isinstance(t, tuple) else set()


def match(p, t, subst):
    if var(p):
        if p in subst:
            return subst if subst[p] == t else None
        return dict(subst, **{p: t})
    if not isinstance(p, tuple) or not isinstance(t, tuple):
        return subst if p == t else None
    if p[0] != t[0] or len(p) != len(t):
        return None
    for x, y in zip(p[1:], t[1:]):
        subst = match(x, y, subst)
        if subst is None:
            return None
    return subst


def instantiate(t, subst):
    if var(t):
        return subst[t]
    return (t[0], *(instantiate(x, subst) for x in t[1:])) if isinstance(t, tuple) else t


def reachability(universe, edges):
    reach = {t: {t} for t in universe}
    for s, t in edges:
        reach[s].add(t)
    changed = True
    while changed:
        changed = False
        for s in universe:
            new = set().union(*(reach[t] for t in tuple(reach[s])))
            if not new <= reach[s]:
                reach[s] |= new
                changed = True
    return reach


def solve(universe, rules, allowed=lambda name, term: True):
    """A rule is (lhs, rhs, [(join_left, join_right), ...]).
    Every round uses only the previous relation for condition proofs.
    Context closure is unrestricted. Extra variables range over the finite U.
    """
    universe = set(universe)
    edges = set()
    for layer in range(100):
        reach = reachability(universe, edges)
        new = set(edges)
        for t in universe:
            for lhs, rhs, conds in rules:
                sigma = match(lhs, t, {})
                if sigma is None:
                    continue
                names = variables(lhs) | variables(rhs)
                for a, b in conds:
                    names |= variables(a) | variables(b)
                free = sorted(names - sigma.keys())
                for values in itertools.product(universe, repeat=len(free)):
                    sub = dict(sigma, **dict(zip(free, values)))
                    if not all(allowed(v, s) for v, s in sub.items()):
                        continue
                    sides = [(instantiate(a, sub), instantiate(b, sub)) for a, b in conds]
                    # Guard terms outside U have no proof in this bounded probe.
                    if not all(a in reach and b in reach and reach[a] & reach[b] for a, b in sides):
                        continue
                    result = instantiate(rhs, sub)
                    assert result in universe, ('successor outside universe', t, result)
                    new.add((t, result))
            if isinstance(t, tuple):
                for i in range(1, len(t)):
                    for a, b in edges:
                        if t[i] == a:
                            result = t[:i] + (b,) + t[i+1:]
                            assert result in universe, ('context successor outside universe', result)
                            new.add((t, result))
        if new == edges:
            return edges, reach, layer
        edges = new
    raise AssertionError('fixed point not reached')


def rule(a, b, *conds):
    return a, b, list(conds)


def join(reach, a, b):
    return bool(reach[a] & reach[b])


def unary_universe(leaves, heads, depth):
    u = set(leaves)
    for _ in range(depth):
        u |= {app(f, t) for f in heads for t in tuple(u)}
    return u


x = '?x'
A = lambda t: app('isA', t)
V = lambda t: app('isVal', t)
fork = [rule('a', 'b'), rule('a', 'c')]
source = fork + [rule('b', 'c', ('b', x))]
se, sr, sl = solve({'a', 'b', 'c'}, source, lambda v, t: t == 'c')
assert not join(sr, 'b', 'c') and sr['a'] == {'a', 'b', 'c'}
target = fork + [rule('b', 'c', (A(x), 'tt'), ('b', x)),
                 rule(V('a'), 'tt'), rule(V('b'), 'tt'), rule(A('c'), 'tt'),
                 rule(V(x), 'tt', (A(x), 'tt'))]
u = unary_universe({'a', 'b', 'c', 'tt'}, ['isA', 'isVal'], 2)
te, tr, tl = solve(u, target)
assert ('b', 'c') in te and join(tr, 'b', 'c')
# U is the unconditional TRS proved equivalent in the accompanying report.
effective = fork + [rule('b', 'c'), rule(V('a'), 'tt'), rule(V('b'), 'tt'),
                    rule(A('c'), 'tt'), rule(V('c'), 'tt')]
ue, ur, ul = solve(u, effective)
assert te == ue
assert all(join(tr, p, q) for descendants in tr.values() for p in descendants for q in descendants)
assert all(not join(tr, A(t), 'tt') and not join(tr, V(t), 'tt')
           for t in ['tt', A('c'), V('a'), A('tt'), V('tt')])

# Keep x=a fixed, and use different descendants in different conditions/occurrences.
# There is deliberately no b->c rule in this independent fixture.
k = lambda a, b: app('k', a, b)
h = lambda t: app('h', t)
base = {'a', 'b', 'c', 'tt', 'ok'}
cu = base | {k(a, b) for a in 'abc' for b in 'abc'} | {h(a) for a in 'abc'}
cu |= {A(a) for a in 'abc'}
ce, cr, cl = solve(cu, fork + [rule(A('c'), 'tt'), rule(h('c'), 'ok')])
assert join(cr, A('a'), 'tt') and join(cr, 'b', 'a') and join(cr, h('a'), 'ok')
assert join(cr, k('a', 'a'), k('b', 'c'))
assert not join(cr, 'b', 'c') and not join(cr, k('c', 'c'), k('b', 'c'))

# One change only: the sort guard on p's original variable.
B = lambda t: app('isB', t)
p = lambda t: app('p', t)
pu = {'c', 'd', 'tt', p('c'), p('d')}
pu |= {f(t) for f in [A, B] for t in tuple(pu)}
mem = [rule(A('c'), 'tt'), rule(B('d'), 'tt')]
_, pg, _ = solve(pu, mem + [rule(p(x), x, (B(x), 'tt'))])
_, pn, _ = solve(pu, mem + [rule(p(x), x)])
assert not join(pg, p('c'), 'c') and not join(pg, A(p('c')), 'tt')
assert join(pg, p('d'), 'd') and join(pn, A(p('c')), 'tt')

# Incomparable sorts can each be reached along a different branch.
su = {'a', 'c', 'd', 'tt'} | {f(t) for f in [A, B] for t in ['a', 'c', 'd']}
_, split, _ = solve(su, [rule('a', 'c'), rule('a', 'd'),
                        rule(A('c'), 'tt'), rule(B('d'), 'tt')])
assert join(split, A('a'), 'tt') and join(split, B('a'), 'tt')
assert not join(split, 'c', 'd')

# Both inheritance paths recognize the same declared Low constant.
D = lambda sort, t: app('is' + sort, t)
du = {'low', 'tt'} | {D(s, 'low') for s in ['Low', 'Left', 'Right', 'Top']}
dr = [rule(D('Low', 'low'), 'tt')]
for child, parent in [('Low', 'Left'), ('Low', 'Right'), ('Left', 'Top'), ('Right', 'Top')]:
    dr.append(rule(D(parent, x), 'tt', (D(child, x), 'tt')))
_, diamond, _ = solve(du, dr)
assert all(join(diamond, D(s, 'low'), 'tt') for s in ['Low', 'Left', 'Right', 'Top'])

print(json.dumps({
    'recorded_kst': datetime.now().astimezone().isoformat(),
    'source': {'universe': 3, 'edges': len(se), 'layers': sl, 'b_c_join': False},
    'target': {'universe': len(u), 'edges': len(te), 'layers': tl,
               'matches_effective_trs_on_universe': True, 'finite_confluence': True},
    'correlated_join_and_repeated_occurrences': 'PASS',
    'global_p_guard_control': 'PASS',
    'incomparable_type_branches': 'PASS',
    'diamond_membership': 'PASS',
    'helper_rejection_in_finite_universe': 'PASS',
    'scope': 'Finite probes only; general arguments are separate in the report.'
}, indent=2))

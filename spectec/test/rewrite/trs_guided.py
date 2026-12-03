"""Experimental sorted-guided search. Only exact raw TRS rules create steps.

The fixed-carried recursive strategy is deliberately incomplete. Maude events
rank candidates; they never authorize a rewrite or supply a substituted rhs.
"""
import hashlib
import time
from dataclasses import dataclass


class Term:
    __slots__ = ('name', 'args', '_hash')
    def __init__(self, name, args):
        self.name, self.args = name, args
        self._hash = hash((name, args))
    def __hash__(self): return self._hash
    def __eq__(self, other):
        return self is other or (isinstance(other, Term) and self.name == other.name and self.args == other.args)
    def __str__(self):
        return self.name + ('(' + ','.join(map(str, self.args)) + ')' if self.args else '')
    @property
    def variable(self): return self.name.startswith('?')


def term(name, args=()): return Term(name, tuple(args))


def from_json(value):
    if not isinstance(value, list): raise ValueError('invalid structured term')
    if len(value)==2 and value[0]=='var' and isinstance(value[1],str):
        return term('?'+value[1])
    if len(value)==3 and value[0]=='app' and isinstance(value[1],str) and isinstance(value[2],list):
        return term(value[1],(from_json(a) for a in value[2]))
    raise ValueError('invalid structured term')


def parse(text, symbols=None):
    i, n = 0, len(text)
    def space():
        nonlocal i
        while i < n and text[i].isspace(): i += 1
    def one():
        nonlocal i
        space(); first = i
        while i < n and text[i] not in '(), \t\r\n': i += 1
        if i == first: raise ValueError(f'invalid term at {i}')
        name = text[first:i]
        if symbols is not None:
            if name not in symbols: raise ValueError(f'unknown Maude symbol {name}')
            name = symbols[name]
        space(); args = []
        if i < n and text[i] == '(':
            i += 1; space()
            if i < n and text[i] == ')': i += 1
            else:
                while True:
                    args.append(one()); space()
                    if i >= n or text[i] not in ',)': raise ValueError(f'invalid arguments at {i}')
                    end = text[i] == ')'; i += 1
                    if end: break
        return term(name, args)
    result = one(); space()
    if i != n: raise ValueError(f'trailing term input at {i}')
    return result


def match(pattern, subject, env=None):
    env = {} if env is None else dict(env)
    def go(p, s):
        if p.variable:
            if p.name in env: return env[p.name] == s
            env[p.name] = s; return True
        return p.name == s.name and len(p.args) == len(s.args) and all(go(a,b) for a,b in zip(p.args,s.args))
    return env if go(pattern, subject) else None


def subst(t, env):
    if t.variable:
        if t.name not in env: raise ValueError('unbound rhs variable ' + t.name)
        return env[t.name]
    return term(t.name, (subst(a,env) for a in t.args)) if t.args else t


def apply(rules, start, step):
    rid, pos = step
    if not 0 <= rid < len(rules): raise ValueError('trace rule index out of range')
    def at(t, p):
        if not p:
            lhs, rhs = rules[rid]; env = match(lhs,t)
            if env is None: raise ValueError('trace rule does not match')
            return subst(rhs,env)
        i = p[0]
        if not 0 <= i < len(t.args): raise ValueError('trace position out of range')
        args = list(t.args); args[i] = at(args[i],p[1:]); return term(t.name,args)
    return at(start,pos)


def replay(rules, start, trace):
    for step in trace: start = apply(rules,start,step)
    return start


def encode_trace(rules_text, start, witness):
    digest = hashlib.md5(rules_text.encode()).hexdigest()
    lines = ['TRS-TRACE\t1\t'+digest, 'start\t'+str(start)]
    lines += ['step\t%d\t%s' % (rid,','.join(map(str,pos))) for rid,pos in witness.trace]
    return '\n'.join(lines+['end\t'+str(witness.term),''])


@dataclass
class Witness:
    term: Term
    trace: list
    seconds: float | None = None


class SearchLimit(Exception):
    pass


class Engine:
    def __init__(self, rules, groups):
        self.rules, self.groups = rules, dict(groups)
        self.index = {}
        for first,count in groups:
            lhs,_ = rules[first]
            self.index.setdefault((lhs.name,len(lhs.args)),[]).append(first)
        self.hints = {}
        self.defined = {(lhs.name,len(lhs.args)) for lhs,_ in rules}
        self.different_forms = []
        self.obligations = []
        self.pending = []
        self.visited = 0
        self.transitions = 0
        self.seconds = 0
        self.backtracks = 0

    def check(self):
        if self.timeout and time.monotonic()-self.started >= self.timeout:
            raise SearchLimit('TIME_LIMIT')
        if self.visited >= self.max_states: raise SearchLimit('STATE_LIMIT')

    def find(self, start, target, timeout, max_states):
        self.started = time.monotonic(); self.timeout = timeout; self.max_states = max_states
        self.visited = self.transitions = self.backtracks = 0
        self.obligations = []; self.pending = []; self.seen = set(); self.limit_pending = []
        self.different_forms = []
        different_seen = set()
        def has_defined(t):
            return (t.name,len(t.args)) in self.defined or any(map(has_defined,t.args))
        def observe(t,trace):
            if t!=target and t not in different_seen and not has_defined(t):
                different_seen.add(t); self.different_forms.append(Witness(t,list(trace),time.monotonic()-self.started))
        try:
            return next(self.reach(start,lambda t:t==target,frozenset(),frozenset(),observe=observe),None)
        finally:
            self.seconds = time.monotonic()-self.started

    def reach(self, start, accept, active, path, skip_zero=False, observe=None, prior=()):
        self.check()
        if start in path: return
        if start not in self.seen:
            self.seen.add(start); self.visited += 1
        if not skip_zero:
            if observe: observe(start,prior)
            if accept(start): yield Witness(start,[])
        path = path | {start}
        for w in self.reductions(start,active):
            self.check()
            # A consumer can match a defined-symbol pattern before normalization.
            current = start; prefix = []
            for step in w.trace:
                self.check(); current = apply(self.rules,current,step); prefix.append(step)
                self.transitions += 1
                if current not in self.seen:
                    self.seen.add(current); self.visited += 1
                if observe: observe(current,prior+tuple(prefix))
                if accept(current): yield Witness(current,list(prefix))
            for tail in self.reach(w.term,accept,active,path,skip_zero=True,observe=observe,prior=prior+tuple(w.trace)):
                yield Witness(tail.term,w.trace+tail.trace)

    def reductions(self, start, active):
        ids = self.index.get((start.name,len(start.args)),[])
        hints = self.hints.get(start,[])
        ordered = sorted(ids,key=lambda r:(hints.index(r) if r in hints else len(hints), r))
        def roots():
            for rid in ordered:
                self.check()
                if (rid,start) in active: continue
                if match(self.rules[rid][0],start) is None: continue
                after = apply(self.rules,start,(rid,()))
                count = self.groups[rid]
                if count == 1: yield Witness(after,[(rid,())])
                else:
                    for w in self.chain(after,rid+1,rid+count,active|{(rid,start)},rid):
                        yield Witness(w.term,[(rid,())]+w.trace)
        def children():
            for i,arg in enumerate(start.args):
                for w in self.reductions(arg,active):
                    args=list(start.args); args[i]=w.term
                    yield Witness(term(start.name,args),[(r,(i,)+p) for r,p in w.trace])
        # Ground redexes in the sorted trace get first choice. Otherwise expose
        # the next redex by reducing arguments, as the direct runner does.
        if hints:
            yield from roots(); yield from children()
        else:
            yield from children(); yield from roots()

    def chain(self, helper, consumer, end, active, producer):
        lhs,_ = self.rules[consumer]
        if not helper.args: return
        subject = helper.args[0]; carried = helper.args[1:]
        def wrap(s): return term(helper.name,(s,)+carried)
        def accepts(s): return match(lhs,wrap(s)) is not None
        obligation = {'producer':producer,'consumer':consumer,'helper':str(helper),
                      'subject':str(subject),'pattern':str(lhs.args[0]),'fixed_carried':True}
        self.pending.append(obligation)
        succeeded = False
        try:
            for sub in self.reach(subject,accepts,active,frozenset()):
                self.check()
                after = apply(self.rules,wrap(sub.term),(consumer,()))
                lifted = [(r,(0,)+p) for r,p in sub.trace]+[(consumer,())]
                if consumer+1 == end:
                    succeeded=True; yield Witness(after,lifted)
                else:
                    for tail in self.chain(after,consumer+1,end,active,producer):
                        succeeded=True; yield Witness(tail.term,lifted+tail.trace)
            if not succeeded:
                self.backtracks += 1
                if len(self.obligations)<100: self.obligations.append(obligation)
        except SearchLimit:
            # Snapshot the active directional obligations; a limit is not cached.
            if not self.limit_pending: self.limit_pending=list(self.pending)
            raise
        finally:
            self.pending.pop()

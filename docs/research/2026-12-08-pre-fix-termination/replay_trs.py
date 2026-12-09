#!/usr/bin/env python3
"""Search and independently replay ground steps of the actual exported TRS.

No arithmetic or builtin shortcuts: every step identifies an input-file rule,
its ground substitution, and the position where it is applied. Search uses a
leftmost-innermost strategy and all matching rules at that position.
"""
import collections
import hashlib
import json
from pathlib import Path
import re
import sys


def parse_term(text, variables=frozenset()):
    tokens=re.findall(r'[^\s(),]+|[(),]',text); index=0
    def term():
        nonlocal index
        name=tokens[index];index+=1;args=[]
        if index<len(tokens) and tokens[index]=='(':
            index+=1
            if tokens[index]!=')':
                while True:
                    args.append(term())
                    if tokens[index]!=',':break
                    index+=1
            assert tokens[index]==')';index+=1
        return (name,tuple(args))
    result=term();assert index==len(tokens),(text,index,tokens);return result


def show(t):
    return t[0]+('('+', '.join(map(show,t[1]))+')' if t[1] else '')


def match(pattern,term,variables,bindings):
    name,args=pattern
    if name in variables:
        assert not args
        if name in bindings:return bindings[name]==term
        bindings[name]=term;return True
    return name==term[0] and len(args)==len(term[1]) and all(match(p,t,variables,bindings) for p,t in zip(args,term[1]))


def substitute(term,variables,bindings):
    if term[0] in variables:return bindings[term[0]]
    return (term[0],tuple(substitute(t,variables,bindings) for t in term[1]))


def replace(term,position,value):
    if not position:return value
    i,*tail=position;args=list(term[1]);args[i]=replace(args[i],tail,value);return (term[0],tuple(args))


def at(term,position):
    for i in position:term=term[1][i]
    return term


def replay(path,start,variables,rules):
    current=start
    for step in path:
        lhs,rhs=rules[step['rule']-1];bindings={}
        assert match(lhs,at(current,step['position']),variables,bindings)
        nxt=replace(current,step['position'],substitute(rhs,variables,bindings))
        assert show(current)==step['before'] and show(nxt)==step['after']
        current=nxt
    return current


def search(file,start_text,target_text=None,limit=50000):
    text=file.read_text();variables=set();rules=[]
    for line in text.splitlines():
        if line.startswith('(VAR'):variables=set(line[4:].rstrip(')').split())
        m=re.fullmatch(r'  (.*?) -> (.*)',line)
        if m:rules.append((parse_term(m[1]),parse_term(m[2])))
    byhead=collections.defaultdict(list)
    for n,(lhs,rhs) in enumerate(rules,1):byhead[lhs[0]].append((n,lhs,rhs))
    def successors(term):
        for i,child in enumerate(term[1]):
            found=list(successors(child))
            if found:
                for nxt,n,pos in found:yield replace(term,[i],nxt),n,[i]+pos
                return
        for n,lhs,rhs in byhead[term[0]]:
            bindings={}
            if match(lhs,term,variables,bindings):yield substitute(rhs,variables,bindings),n,[]
    start=parse_term(start_text);target=parse_term(target_text) if target_text else None
    queue=collections.deque([start]);parents={start:None};edge={};found=None;closing=None
    while queue and len(parents)<limit:
        current=queue.popleft()
        for nxt,n,pos in successors(current):
            step=dict(rule=n,position=pos,before=show(current),after=show(nxt))
            if (target is None and nxt==start) or (target is not None and nxt==target):
                found=current;closing=step;break
            if nxt not in parents:
                parents[nxt]=current;edge[nxt]=step;queue.append(nxt)
        if closing:break
    path=[]
    if closing:
        while parents[found] is not None:path.append(edge[found]);found=parents[found]
        path.reverse();path.append(closing)
        final=replay(path,start,variables,rules)
        assert final==(target if target is not None else start)
    return dict(input=str(file),sha256=hashlib.sha256(file.read_bytes()).hexdigest(),start=start_text,target=target_text,
                result=('verified_rewrite_path' if target else 'verified_nonempty_cycle') if closing else 'not_found',
                visited=len(parents),steps=len(path),path=path,
                scope='Exported ground TRS; source feasibility is established separately by full-spec interpreter observations.')


if __name__=='__main__':
    record=search(Path(sys.argv[1]),sys.argv[2],sys.argv[4] if len(sys.argv)>4 else None)
    Path(sys.argv[3]).write_text(json.dumps(record,indent=2)+'\n')
    print(record['result'],'visited',record['visited'],'steps',record['steps'])
    if record['result']=='not_found':sys.exit(1)

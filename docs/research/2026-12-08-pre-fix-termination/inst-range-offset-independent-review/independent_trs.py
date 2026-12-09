"""Small independent first-order term checker; no imports from candidate replay code."""
import re

def parse(text):
    if not isinstance(text,str): raise ValueError("term must be text")
    tokens=re.findall(r"[(),]|[^\s(),]+",text);cursor=0
    def term():
        nonlocal cursor
        if cursor>=len(tokens) or tokens[cursor] in {"(",")",","}:raise ValueError("missing symbol")
        symbol=tokens[cursor];cursor+=1;args=[]
        if cursor<len(tokens) and tokens[cursor]=="(":
            cursor+=1;args.append(term())
            while cursor<len(tokens) and tokens[cursor]==",":
                cursor+=1;args.append(term())
            if cursor>=len(tokens) or tokens[cursor]!=")":raise ValueError("missing close parenthesis")
            cursor+=1
        return symbol,tuple(args)
    result=term()
    if cursor!=len(tokens):raise ValueError("trailing input")
    return result

def render(term):
    symbol,args=term
    return symbol+("("+", ".join(render(a) for a in args)+")" if args else "")

def is_ground(term,variables):
    return term[0] not in variables and all(is_ground(x,variables) for x in term[1])

def bindings(pattern,target,variables):
    result={}
    def walk(p,t):
        if p[0] in variables:
            if p[1]:raise ValueError("variable applied to arguments")
            if p[0] in result:return result[p[0]]==t
            result[p[0]]=t;return True
        return p[0]==t[0] and len(p[1])==len(t[1]) and all(walk(a,b) for a,b in zip(p[1],t[1]))
    return result if walk(pattern,target) else None

def instantiate(term,variables,subst):
    if term[0] in variables:
        if term[1] or term[0] not in subst:raise ValueError("unbound or applied variable")
        return subst[term[0]]
    return term[0],tuple(instantiate(a,variables,subst) for a in term[1])

def at(term,position):
    if not isinstance(position,list):raise ValueError("position must be a list")
    for index in position:
        if type(index) is not int or index<0 or index>=len(term[1]):raise ValueError("invalid position")
        term=term[1][index]
    return term

def replace(term,position,value):
    if not position:return value
    index=position[0];args=list(term[1]);args[index]=replace(args[index],position[1:],value)
    return term[0],tuple(args)

def apply_at(term,lhs,rhs,variables,position):
    target=at(term,position);subst=bindings(lhs,target,variables)
    if subst is None:raise ValueError("rule does not match")
    return replace(term,position,instantiate(rhs,variables,subst)),subst

def positions(term,prefix=()):
    yield prefix,term
    for i,arg in enumerate(term[1]):yield from positions(arg,prefix+(i,))

def is_normal(term,variables,rules):
    # Every original rule is tested at every position, with no head-index omission.
    for _,subterm in positions(term):
        for lhs,_ in rules:
            if bindings(lhs,subterm,variables) is not None:return False
    return True

def verify_step(current,step,variables,rules,line_numbers):
    number=step.get("rule")
    if type(number) is not int or not 1<=number<=len(rules):raise ValueError("invalid rule number")
    if type(step.get("source_line")) is not int or step["source_line"]!=line_numbers[number-1]:raise ValueError("source line mismatch")
    if parse(step["before"])!=current:raise ValueError("broken before/after chain")
    if not is_ground(current,variables):raise ValueError("non-ground term")
    lhs,rhs=rules[number-1]
    result,subst=apply_at(current,lhs,rhs,variables,step["position"])
    if result!=parse(step["after"]):raise ValueError("wrong recorded rewrite result")
    if not isinstance(step.get("substitution"),dict):raise ValueError("invalid substitution")
    actual={k:parse(v) for k,v in step["substitution"].items()}
    if actual!=subst:raise ValueError("recorded substitution mismatch")
    if not is_ground(result,variables):raise ValueError("non-ground result")
    return result

def load_rules(text):
    variables=None;rules=[];line_numbers=[];opened=False;closed=False
    for number,line in enumerate(text.splitlines(),1):
        stripped=line.strip()
        if not stripped:continue
        if stripped.startswith("(VAR ") and stripped.endswith(")"):
            if variables is not None or opened:raise ValueError("duplicate or late VAR")
            names=stripped[5:-1].split();variables=set(names)
            if len(names)!=len(variables):raise ValueError("duplicate variable")
        elif stripped=="(RULES":
            if opened or variables is None:raise ValueError("invalid RULES opening")
            opened=True
        elif stripped==")":
            if not opened or closed:raise ValueError("invalid RULES close")
            closed=True
        else:
            if not opened or closed or stripped.count(" -> ")!=1:raise ValueError("unsupported TRS line")
            lhs,rhs=stripped.split(" -> ");rules.append((parse(lhs),parse(rhs)));line_numbers.append(number)
    if variables is None or not opened or not closed:raise ValueError("incomplete TRS")
    return variables,rules,line_numbers

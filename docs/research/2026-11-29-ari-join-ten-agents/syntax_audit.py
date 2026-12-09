"""Syntax/hash audit only: does not evaluate rewriting or decide confluence."""
import hashlib,json,re
from pathlib import Path
BASE=Path(__file__).resolve().parent

def sha(p):return hashlib.sha256(p.read_bytes()).hexdigest()
def ari_parse(text):
 text=re.sub(r';[^\n]*','',text);tokens=re.findall(r'\(|\)|[^\s()]+',text);i=0
 def one():
  nonlocal i
  t=tokens[i];i+=1
  if t!='(':return t
  a=[]
  while tokens[i]!=')':a.append(one())
  i+=1;return a
 forms=[]
 while i<len(tokens):forms.append(one())
 assert forms[0]==['format','CTRS','join']
 sig={x[1]:int(x[2]) for x in forms if x[0]=='fun'}
 rules=[x for x in forms if x[0]=='rule']
 return sig,rules

def cops_parse(text):
 text=re.sub(r';[^\n]*','',text)
 tokens=re.findall(r'->|==|[(),|]|[^\s(),|]+',text);i=0;variables=set();rules=[]
 def take(t):
  nonlocal i
  assert tokens[i]==t,(i,t,tokens[i]);i+=1
 def term():
  nonlocal i
  s=tokens[i];i+=1
  assert s not in ['(',')',',','|','->','==']
  if i<len(tokens) and tokens[i]=='(':
   i+=1;a=[s]
   if tokens[i]!=')':
    a.append(term())
    while tokens[i]==',':i+=1;a.append(term())
   take(')');return a if len(a)>1 else s
  return s
 while i<len(tokens):
  take('(');head=tokens[i];i+=1
  if head=='CONDITIONTYPE':take('JOIN');take(')')
  elif head=='VAR':
   while tokens[i]!=')':variables.add(tokens[i]);i+=1
   take(')')
  elif head=='RULES':
   while tokens[i]!=')':
    l=term();take('->');r=term();rule=['rule',l,r]
    if tokens[i]=='|':
     i+=1;l=term();take('==');r=term();rule.append(['=',l,r])
     while tokens[i]==',':
      i+=1;l=term();take('==');r=term();rule.append(['=',l,r])
    rules.append(rule)
   take(')')
  else:raise ValueError('unsupported COPS block '+head)
 return variables,rules

def verify(ari,cops):
 ari=ari.resolve();cops=cops.resolve()
 sig,ar=ari_parse(ari.read_text());variables,cr=cops_parse(cops.read_text());assert ar==cr,(str(ari),'rule AST mismatch')
 used={};seenvars=set()
 def walk(t):
  if isinstance(t,str):
   if t in variables:seenvars.add(t);assert t not in sig
   else:assert t in sig and sig[t]==0,(str(ari),t);used[t]=0
  else:
   head=t[0];assert head in sig and len(t)-1==sig[head],(str(ari),t);used[head]=len(t)-1
   for c in t[1:]:walk(c)
 for r in ar:
  walk(r[1]);walk(r[2])
  for c in r[3:]:assert c[0]=='=';walk(c[1]);walk(c[2])
 assert seenvars==variables,(str(ari),'unused VAR declarations',variables-seenvars)
 assert used==sig,(str(ari),'unused/missing signature',set(sig)-set(used))
 return {'ari':str(ari.relative_to(BASE)),'cops':str(cops.relative_to(BASE)),'rules':len(ar),'ari_sha256':sha(ari),'cops_sha256':sha(cops)}
if __name__=='__main__':
 import argparse
 ap=argparse.ArgumentParser();ap.add_argument('paths',nargs='*',type=Path);a=ap.parse_args()
 ps=a.paths or sorted(BASE.glob('**/*.ari'))
 print(json.dumps([verify(p,p.with_suffix('.cops')) for p in ps],ensure_ascii=False,indent=2))

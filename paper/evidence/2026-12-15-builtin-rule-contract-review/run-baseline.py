"""Revalidate baseline without overwriting any previous report or PDF."""
from pathlib import Path
import datetime, hashlib, json, subprocess, sys, traceback
R=Path(__file__).resolve().parents[3]
OUT=Path(__file__).resolve().parent/'baseline'; OUT.mkdir(exist_ok=True)
results=[]
def save():
 (OUT/'status.json').write_text(json.dumps({'state':'running','checks':results},indent=2)+'\n')
def command(label,argv,cwd):
 started=datetime.datetime.now(datetime.timezone.utc).isoformat()
 with (OUT/(label+'.log')).open('w') as log:
  p=subprocess.run(argv,cwd=cwd,stdout=log,stderr=subprocess.STDOUT)
 results.append({'label':label,'command':argv,'cwd':str(cwd),'exit_code':p.returncode,'started_utc':started})
 save()
command('paper-tests',[sys.executable,'-m','unittest','discover','-s','paper/scripts','-p','test_*.py','-v'],R)
# Compile unchanged validator logic using its ORIGINAL __file__ so all reads resolve
# as before. Redirect only its final report write to this new output directory.
for dirname,script,filename,label in [
 ('2026-12-15-builtin-completeness-impact','verify.py','verification.json','builtin-audit'),
 ('2026-12-15-confluence-unknown-reanalysis','validate.py','verification.json','source-audit'),
 ('2026-12-15-confluence-unknown-reanalysis','verify_runtime.py','runtime-verification.json','runtime-observations')]:
 source=R/'paper/evidence'/dirname/script; original=source.read_text()
 old=f"(O/'{filename}').write_text"; new=f"(OUT/'{label}.json').write_text"
 assert original.count(old)==1
 patched=original.replace(old,new)
 (OUT/(label+'-validator.py')).write_text(patched)
 driver="from pathlib import Path; OUT=Path("+repr(str(OUT))+ "); __file__="+repr(str(source))+"; exec(compile(Path("+repr(str(OUT/(label+'-validator.py')))+").read_text(),__file__,'exec'))"
 command(label,[sys.executable,'-c',driver],R)
 results[-1]['original_script_sha256']=hashlib.sha256(source.read_bytes()).hexdigest()
 results[-1]['adaptation']='Only final report destination redirected; original __file__ retained; validation assertions unchanged.'
 save()
command('paper-pdf',['latexmk','-pdf','-interaction=nonstopmode','-halt-on-error','-file-line-error','-outdir='+str(OUT/'pdf'),'main.tex'],R/'paper')
pdf=OUT/'pdf/main.pdf'
final={'state':'finished','ok':all(x['exit_code']==0 for x in results),'checks':results,'pdf_sha256':hashlib.sha256(pdf.read_bytes()).hexdigest() if pdf.exists() else None,'finished_utc':datetime.datetime.now(datetime.timezone.utc).isoformat()}
(OUT/'status.json').write_text(json.dumps(final,indent=2)+'\n')
print(json.dumps(final,indent=2),flush=True)
raise SystemExit(not final['ok'])

import datetime,hashlib,json,pathlib,subprocess
P=pathlib.Path(__file__).resolve().parent;R=P.parents[3]
cmd=['latexmk','-pdf','-interaction=nonstopmode','-halt-on-error','-file-line-error','-outdir=build','main.tex']
r={'command':cmd,'cwd':str(R/'paper'),'started_utc':datetime.datetime.now(datetime.timezone.utc).isoformat(),'state':'running'}
(P/'build-status.json').write_text(json.dumps(r,indent=2)+'\n')
with (P/'latexmk.log').open('w') as f:result=subprocess.run(cmd,cwd=R/'paper',stdout=f,stderr=subprocess.STDOUT)
r.update(state='finished',exit_code=result.returncode,finished_utc=datetime.datetime.now(datetime.timezone.utc).isoformat())
pdf=R/'paper/build/main.pdf'
if pdf.exists():r.update(pdf=str(pdf.relative_to(R)),pdf_sha256=hashlib.sha256(pdf.read_bytes()).hexdigest())
(P/'build-status.json').write_text(json.dumps(r,indent=2)+'\n');print(json.dumps(r),flush=True)
raise SystemExit(result.returncode)

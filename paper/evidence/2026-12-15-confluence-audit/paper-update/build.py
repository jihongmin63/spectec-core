import pathlib,subprocess,json,datetime
out=pathlib.Path(__file__).resolve().parent
root=out.parents[3]
cmd=['latexmk','-pdf','-interaction=nonstopmode','-halt-on-error','-file-line-error','-outdir=build','main.tex']
record={'command':cmd,'started_at':datetime.datetime.now(datetime.timezone.utc).isoformat(),'state':'running'}
(out/'build-status.json').write_text(json.dumps(record,indent=2)+'\n')
with (out/'latexmk.log').open('w') as log:
 result=subprocess.run(cmd,cwd=root/'paper',stdout=log,stderr=subprocess.STDOUT)
record.update(state='finished',exit_code=result.returncode,finished_at=datetime.datetime.now(datetime.timezone.utc).isoformat())
(out/'build-status.json').write_text(json.dumps(record,indent=2)+'\n')

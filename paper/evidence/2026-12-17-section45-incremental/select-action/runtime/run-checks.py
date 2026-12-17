#!/usr/bin/env python3
"""Run typed, all-clause IL/SL observations without changing measured source."""
from pathlib import Path
import json, subprocess
root = Path(__file__).resolve().parent
repo = root.parents[4]
build = ['opam','exec','--switch=spectecx','--','env',f'OCAMLPATH={repo}/_build/install/default/lib','ocamlfind','ocamlopt','-linkpkg','-package','spectec,spectec.instrumentation,spectec-target-p4.builtins','-o',str(root/'run.exe'),str(root/'run.ml')]
p = subprocess.run(build,cwd=repo,text=True,stdout=subprocess.PIPE,stderr=subprocess.STDOUT)
(root/'build.log').write_text(p.stdout)
(root/'build-command.json').write_text(json.dumps(build,indent=2)+'\n')
assert p.returncode == 0, p.stdout
results = []
for case in json.loads((root/'cases.json').read_text()):
    for mode in ['IL','SL']:
        cmd = [str(root/'run.exe'),str(repo/'sweeps/builtin-rules-20261215/postpatch/spec'),str(root/'checks.spectec'),case['relation'],mode,'all','true']
        p = subprocess.run(cmd,cwd=repo,text=True,stdout=subprocess.PIPE,stderr=subprocess.STDOUT)
        log = f"{case['case']}-{mode}.log"
        (root/log).write_text(p.stdout)
        good = p.returncode == 0 and f"RESULT\t{case['expected']}" in p.stdout and 'INPUT_TYPECHECK\tOK' in p.stdout and 'INPUT_CHECKS\t1' in p.stdout
        if case['expected_action'] is not None:
            good = good and f"FUNCTION_RESULT\t{case['expected_action']} None" in p.stdout
        results.append(dict(case=case['case'],mode=mode,command=cmd,process_status=p.returncode,expected=case['expected'],expected_action=case['expected_action'],passed=good,log=log))
(root/'results.json').write_text(json.dumps(results,indent=2)+'\n')
print(f"{sum(x['passed'] for x in results)}/{len(results)} typed IL/SL cases matched expected observations")
assert all(x['passed'] for x in results)

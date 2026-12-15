#!/usr/bin/env python3
"""Run concrete witnesses using the unchanged interpreter and bounded trace observer."""
import argparse,csv,json,resource,subprocess,time,hashlib
from pathlib import Path
OUT=Path(__file__).resolve().parent
ROOT=OUT.parents[3]
def limits():
    resource.setrlimit(resource.RLIMIT_AS,(4*1024**3,4*1024**3))
    resource.setrlimit(resource.RLIMIT_CPU,(45,45))
def main():
    parser=argparse.ArgumentParser()
    parser.add_argument('--mode',choices=['IL','SL'],default='IL')
    parser.add_argument('--limit',type=int,default=32)
    parser.add_argument('--symbols',nargs='*')
    parser.add_argument('--baseline',action='store_true')
    parser.add_argument('--witness-file',type=Path,default=OUT/'inputs/all-witnesses.spectec')
    args=parser.parse_args()
    targets=[r['정의'] for r in csv.DictReader((OUT.parent/'results.tsv').open(),delimiter='\t') if r['검토 판정']=='FALSE']
    if args.symbols: targets=args.symbols
    if args.baseline: targets=['Baseline']
    logs=OUT/'logs';logs.mkdir(exist_ok=True)
    results=[]
    for symbol in targets:
        wrapper='Audit_run_'+symbol
        path=logs/f'{symbol}-{args.mode}-{args.limit}.log'
        command=[str(OUT/'harness/run.exe'),str(ROOT/'sweeps/remeasure-69145b19/spec-69145b19'),str(args.witness_file.resolve()),wrapper,symbol,args.mode,str(args.limit)]
        started=time.monotonic()
        with path.open('w') as output:
            try:
                process=subprocess.run(command,cwd=ROOT,stdout=output,stderr=subprocess.STDOUT,timeout=60,preexec_fn=limits)
                code=process.returncode
            except subprocess.TimeoutExpired:
                code='WALL_TIMEOUT'
        lines=path.read_text().splitlines()
        result=next((x.split('\t')[1] for x in lines if x.startswith('RESULT\t')),'NO_RESULT')
        fp=next((x.split('\t')[1].split(',') for x in lines if x.startswith('FINGERPRINTS\t')),[])
        depths=next(([int(v) for v in x.split('\t')[1].split(',')] for x in lines if x.startswith('PATH_LENGTHS\t') and x.split('\t')[1]),[])
        countline=next((x for x in lines if x.startswith('COUNTS\t')),'')
        checks=next((int(x.split('\t')[1]) for x in lines if x.startswith('INPUT_CHECKS\t')),0)
        exact_equal=[x.split('\t')[1]=='true' for x in lines if x.startswith('PROJECTION_EQUAL_PREVIOUS\t')]
        exact_tail=len(exact_equal)>=8 and all(exact_equal[-7:])
        same_tail=len(fp)>=8 and len(set(fp[-8:]))==1
        depth_steps=[y-x for x,y in zip(depths[-8:-1],depths[-7:])]
        segments=[];segment=None
        for line in lines:
            if line.startswith('CONSTRUCTOR\t'):
                if segment is not None: segments.append(segment)
                segment=[]
            elif segment is not None and line.startswith(('REL_ENTER\t','REL_EXIT\t','RULE_ENTER\t')):
                segment.append(line)
        stable_sequence=len(segments)>=7 and all(seg==segments[-1] for seg in segments[-7:])
        repeat=code==0 and result=='BOUNDED_REPEAT' and same_tail and exact_tail and stable_sequence and 'constructor_exits=0' in countline and len(depth_steps)==7 and len(set(depth_steps))==1 and depth_steps[0]>=0 and checks>0
        row={'symbol':symbol,'witness_sha256':hashlib.sha256(args.witness_file.read_bytes()).hexdigest(),'binary_sha256':hashlib.sha256((OUT/'harness/run.exe').read_bytes()).hexdigest(),'mode':args.mode,'limit':args.limit,'exit_code':code,'outcome':result,'repeat_validated':repeat,'equal_projection_last_8':same_tail,'exact_value_equality_last_7':exact_tail,'stable_call_sequence_last_7':stable_sequence,'last_path_lengths':depths[-8:],'input_checks':checks,'constructor_calls':len(depths),'counts':countline,'seconds':round(time.monotonic()-started,3),'log':str(path.relative_to(OUT)),'command':command}
        results.append(row)
        print(json.dumps(row,ensure_ascii=False),flush=True)
        label='baseline' if args.baseline else 'subset' if args.symbols else 'all'
        (OUT/f'runs-{label}-{args.mode}-{args.limit}.json').write_text(json.dumps(results,ensure_ascii=False,indent=2)+'\n')
if __name__=='__main__':main()

#!/usr/bin/env python3
"""Serial experiment runner; fresh output only, own process group limits only."""
import argparse,csv,datetime,hashlib,json,os,signal,subprocess,sys,time,shutil
from trs_sorted_trace import extract_result
from pathlib import Path
from zoneinfo import ZoneInfo

os.environ['TZ']='Asia/Seoul'; time.tzset()
ROOT=Path(__file__).resolve().parents[3]
MAIN=Path('/root/spectec-core')
INC=MAIN/'spectec/testdata/interp/p4/p4c/includes'
CORPUS=INC.parent
EXE=ROOT/'_build/default/spectec/test/rewrite/trs_guided_experiment.exe'
CLI=ROOT/'_build/default/spectec/bin/main.exe'
MAUDE=MAIN/'spectec/tools/maude/maude'
PY=Path(__file__).parent
SPECS=sorted((ROOT/'spectec/specs/p4').rglob('*.spectec'))
CASES={'empty':ROOT/'_test/trs-run/empty.p4','typedef':ROOT/'_test/trs-run/typedef.p4',
       'action':ROOT/'_test/trs-run/action.p4',
       'routing':CORPUS/'p4_16_samples/basic_routing-bmv2.p4',
       'parser-unroll':CORPUS/'p4_16_samples/parser-unroll-test3.p4',
       'table-entries':CORPUS/'p4_16_samples/init-entries-bmv2.p4'}
GIB=1024**3

def stamp(): return datetime.datetime.now(ZoneInfo('Asia/Seoul')).isoformat(timespec='seconds')
def sha(p): return hashlib.sha256(p.read_bytes()).hexdigest()
def save(p,x): p.write_text(json.dumps(x,ensure_ascii=False,indent=2)+'\n')
def memory():
    b=Path('/sys/fs/cgroup'); s=dict(line.split() for line in (b/'memory.stat').read_text().splitlines())
    current=int((b/'memory.current').read_text()); limit=int((b/'memory.max').read_text())
    working=current-int(s.get('inactive_file',0))-int(s.get('slab_reclaimable',0))
    return {'current':current,'limit':limit,'working_estimate':working}

def group_rss(pgid):
    total=0
    for p in Path('/proc').glob('[0-9]*/stat'):
        try:
            f=p.read_text().rsplit(')',1)[1].split()
            if int(f[2])==pgid: total+=int(f[21])*os.sysconf('SC_PAGE_SIZE')
        except (OSError,ValueError,IndexError): pass
    return total

def run(cmd,log,stdin=None,limit=120):
    log.mkdir()
    cmd=list(map(str,cmd)); save(log/'command.json',cmd)
    before=memory()
    if before['limit']-before['working_estimate']<6*GIB:
        result={'status':'RESOURCE_DEFERRED','before':before,'wall_seconds':0,'peak_rss_mib':0,'returncode':None}
        save(log/'result.json',result); return result
    started=time.monotonic(); peak=0; status='DONE'
    with (log/'stdout').open('wb') as out,(log/'stderr').open('wb') as err:
        input_file=stdin.open('rb') if stdin else subprocess.DEVNULL
        try:
            p=subprocess.Popen(cmd,cwd=ROOT,stdin=input_file,stdout=out,stderr=err,start_new_session=True,
                               env=dict(os.environ,PYTHONDONTWRITEBYTECODE='1',TZ='Asia/Seoul'))
            with (log/'resources.jsonl').open('w') as samples:
                while p.poll() is None:
                    elapsed=time.monotonic()-started; rss=group_rss(p.pid); peak=max(peak,rss)
                    samples.write(json.dumps({'seconds':elapsed,'rss':rss})+'\n')
                    if elapsed>limit: status='WALL_LIMIT'
                    elif rss>4*GIB: status='RSS_LIMIT'
                    elif out.tell()>GIB: status='OUTPUT_LIMIT'
                    if status!='DONE':
                        os.killpg(p.pid,signal.SIGKILL); p.wait(); break
                    time.sleep(.1)
        finally:
            if stdin: input_file.close()
    result={'status':status,'returncode':p.returncode,'wall_seconds':time.monotonic()-started,
            'peak_rss_mib':peak/1024**2,'before':before,'finished_kst':stamp()}
    save(log/'result.json',result); return result

def failure_rows(case, budgets, phase, process, export=None, sorted_run=None):
    outcome = process['status'] if process['status'] != 'DONE' else 'ERROR'
    prior = [p for p in (export,sorted_run) if p]
    previous = sum(p['wall_seconds'] for p in prior)
    peak = max(p['peak_rss_mib'] for p in [process,*prior])
    return [dict(case=case, budget=b, max_states=1000000, status=phase+'_'+outcome,
                 returncode=process['returncode'], total_wall_seconds=previous+process['wall_seconds'],
                 peak_rss_mib=peak, export_seconds=export['wall_seconds'] if export else process['wall_seconds'],
                 sorted_seconds=process['wall_seconds'] if phase=='SORTED' else (sorted_run['wall_seconds'] if sorted_run else None),
                 match_found=False, different_found=False) for b in budgets]


def classify_validation(replay_code, verify_code, error):
    if replay_code != 0: return 'REPLAY_ERROR'
    if verify_code == 0: return 'MATCH_FOUND'
    if 'TRS result differs from interpreter' in error: return 'DIFFERENT_FOUND'
    return 'VALIDATION_ERROR'


def first_match(comparisons):
    matches=[c for c in comparisons if c['status']=='MATCH_FOUND']
    if not matches: return None,None
    candidate=min(matches,key=lambda c:c['discovery_seconds'])
    return candidate['discovery_seconds'],candidate['steps']


def save_rows(out, rows):
    save(out/'results.json',rows)
    fields=list(dict.fromkeys(k for r in rows for k in r))
    with (out/'results.tsv').open('w') as f:
        w=csv.DictWriter(f,fields,delimiter='\t'); w.writeheader(); w.writerows(rows)


def validate_candidate(bundle, dest, trace, tag, inp, log_base):
    check_dir=dest/('check-'+tag); check_dir.mkdir()
    for f in bundle.iterdir():
        if f.name != 'sorted-result.txt': (check_dir/f.name).symlink_to(f)
    (check_dir/'sorted-result.txt').symlink_to(dest/'sorted-result.txt')
    (check_dir/'witness.trace').symlink_to(trace)
    rep=run([CLI,'run','--trs','--replay-trace',trace,*SPECS],log_base/('replay-'+tag))
    ver=run([EXE,'verify',check_dir,inp,INC,*SPECS],log_base/('verify-'+tag))
    err=log_base/('verify-'+tag)/'stderr'
    status=classify_validation(rep['returncode'],ver['returncode'],err.read_text() if err.exists() else '')
    return {'trace':str(trace),'status':status,'replay_seconds':rep['wall_seconds'],
            'verify_seconds':ver['wall_seconds'],'independent_replay':rep['returncode']==0,
            'value_comparison':ver['returncode']==0},[rep,ver]


def main():
    ap=argparse.ArgumentParser(); ap.add_argument('--out',type=Path,required=True)
    ap.add_argument('--cases',nargs='+',choices=CASES,default=list(CASES))
    ap.add_argument('--compact',action='store_true')
    ap.add_argument('--root-trace',action='store_true')
    ap.add_argument('--budgets',nargs='+',type=int,default=[2,10,30]); a=ap.parse_args()
    a.compact=a.compact or a.root_trace
    a.out=a.out.resolve(); a.out.mkdir(exist_ok=False)
    os.sched_setaffinity(0,{14,15,30,31})
    files=[EXE,CLI,MAUDE,*SPECS,*[CASES[c] for c in a.cases],*INC.rglob('*.p4'),*PY.glob('*trs*py')]
    manifest={'created_kst':stamp(),'head':subprocess.check_output(['git','rev-parse','HEAD'],cwd=ROOT,text=True).strip(),
              'compact_trace':a.compact,'root_trace':a.root_trace,'cases':{c:str(CASES[c]) for c in a.cases},'budgets':a.budgets,'max_states':1000000,
              'sorted_wall_limit':300,'cpus':[14,15,30,31],'rss_limit':4*GIB,'resource_guard_working_headroom':6*GIB,
              'notes':['Serial processes; unrelated workloads stay active.','RSS sampled sum of owned process-group RSS; shared pages may count twice.',
                       'Sorted trace hints choose candidates; only original raw TRS matching creates steps.','With root_trace only Program-ok trials are visible; internal paths come from bounded raw local search.',
                       'Visited counts distinct local raw terms, unlike baseline whole-start BFS states; transitions include repeated subtrace replay checks.',
                       'Fixed carried strategy is incomplete. TIME_LIMIT/UNRESOLVED is not rejection.'],
              'sha256':{str(p):sha(p) for p in files}}
    sources=[*PY.glob('*trs*py'),PY/'trs_guided_experiment.ml',PY/'test_trs_provenance.ml',PY/'dune',
             ROOT/'spectec/lib/rewrite/unravel.ml',ROOT/'spectec/lib/rewrite/unravel.mli',
             ROOT/'spectec/lib/rewrite/maude/to_mfe.ml',ROOT/'spectec/lib/rewrite/maude/to_mfe.mli']
    snap=a.out/'source'; snap.mkdir()
    for p in sources:
        target=snap/p.relative_to(ROOT); target.parent.mkdir(parents=True,exist_ok=True); shutil.copy2(p,target)
    (a.out/'source.patch').write_bytes(subprocess.check_output(['git','diff','--binary'],cwd=ROOT))
    save(a.out/'manifest.json',manifest)
    rows=[]
    experiment_started=time.monotonic()
    for case in a.cases:
        print(stamp(),case,'export',flush=True); d=a.out/case; d.mkdir(); inp=CASES[case]
        bundle=d/'bundle'; export=run([EXE,'export-root-trace' if a.root_trace else ('export-compact' if a.compact else 'export'),bundle,inp,INC,*SPECS],d/'export')
        if export['returncode']!=0:
            rows.extend(failure_rows(case,a.budgets,'EXPORT',export)); save_rows(a.out,rows); continue
        print(stamp(),case,'sorted',flush=True)
        sorted_run=run([MAUDE,'-no-banner','-no-advise','-no-wrap'],d/'sorted',stdin=bundle/'sorted.maude',limit=300)
        (bundle/'sorted.log').symlink_to(d/'sorted/stdout')
        if sorted_run['returncode']!=0:
            rows.extend(failure_rows(case,a.budgets,'SORTED',sorted_run,export)); save_rows(a.out,rows); continue
        sorted_result=extract_result((bundle/'sorted.log').read_text())
        (bundle/'sorted-result.txt').write_text((sorted_result or '')+'\n')
        sorted_check=run([EXE,'check-sorted',bundle,inp,INC,*SPECS],d/'check-sorted')
        if sorted_check['returncode']!=0:
            rows.extend(failure_rows(case,a.budgets,'SORTED_VALIDATION',sorted_check,export,sorted_run)); save_rows(a.out,rows); continue
        for budget in a.budgets:
            print(stamp(),case,'extract',budget,flush=True)
            dest=d/('budget-'+str(budget))
            ex=run([sys.executable,PY/'extract_trs_guided.py',bundle,dest,'--budget',str(budget)]+(['--compact'] if a.compact else []),d/('extract-'+str(budget)),limit=budget+90)
            detail=json.loads((dest/'extraction.json').read_text()) if (dest/'extraction.json').exists() else {'status':ex['status']}
            row={'case':case,'budget':budget,'max_states':1000000,'export_seconds':export['wall_seconds'],
                 'sorted_seconds':sorted_run['wall_seconds'],'sorted_check_seconds':sorted_check['wall_seconds'],'sorted_interpreter_match':True,'extract_wall_seconds':ex['wall_seconds'],**detail}
            timings=[export,sorted_run,sorted_check,ex]
            candidates=([dest/'witness.trace'] if (dest/'witness.trace').exists() else [])+sorted(dest.glob('different-*.trace'))
            comparisons=[]
            for i,trace in enumerate(candidates):
                comparison,checks=validate_candidate(bundle,dest,trace,str(budget)+'-'+str(i),inp,d)
                comparison['discovery_seconds']=(detail['first_witness_seconds'] if trace.name=='witness.trace'
                    else detail['different_discovery_seconds'][int(trace.stem.split('-')[1])])
                comparison['steps']=sum(line.startswith('step\t') for line in trace.read_text().splitlines())
                comparisons.append(comparison); timings+=checks
            row['match_found']=any(c['status']=='MATCH_FOUND' for c in comparisons)
            row['different_found']=any(c['status']=='DIFFERENT_FOUND' for c in comparisons)
            row['candidate_comparisons']=comparisons
            row['replay_seconds']=sum(c['replay_seconds'] for c in comparisons)
            row['verify_seconds']=sum(c['verify_seconds'] for c in comparisons)
            row['independent_replay']=bool(comparisons) and all(c['independent_replay'] for c in comparisons)
            row['value_comparison']=row['match_found']
            row['first_match_seconds'],row['first_match_steps']=first_match(comparisons)
            row['first_match_pipeline_seconds']=(export['wall_seconds']+sorted_run['wall_seconds']+
                sorted_check['wall_seconds']+detail['setup_seconds']+row['first_match_seconds']) if row['match_found'] else None
            if any(c['status'] in ['REPLAY_ERROR','VALIDATION_ERROR'] for c in comparisons): row['status']='VALIDATION_ERROR'
            elif row['different_found']: row['status']='MATCH_AND_DIFFERENT_FOUND' if row['match_found'] else 'DIFFERENT_FOUND'
            elif row['match_found']: row['status']='MATCH_FOUND'
            row.update(total_wall_seconds=sum(t['wall_seconds'] for t in timings),peak_rss_mib=max(t['peak_rss_mib'] for t in timings))
            rows.append(row); save_rows(a.out,rows)
            print(stamp(),case,budget,row['status'],flush=True)
    save(a.out/'completion.json',{'finished_kst':stamp(),'driver_wall_seconds':time.monotonic()-experiment_started,
        'row_total_definition':'unamortized sum of measured export, sorted, sorted-check, extraction, replay and verification stages; export/sorted/sorted-check reused across budgets',
        'artifact_sha256':{str(p.relative_to(a.out)):sha(p) for p in a.out.rglob('*') if p.is_file() and not p.is_symlink()}})

if __name__=='__main__': main()

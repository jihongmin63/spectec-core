#!/usr/bin/env python3
"""Recheck saved execution traces, input coverage, controls, and provenance."""
import collections,csv,hashlib,json,re
from datetime import datetime,timezone
from pathlib import Path
OUT=Path(__file__).resolve().parent
ROOT=OUT.parents[3]
def sha(p):return hashlib.sha256(p.read_bytes()).hexdigest()
def check_trace(row):
    path=OUT/row['log'];lines=path.read_text().splitlines()
    assert row['exit_code']==0 and row['repeat_validated'],row['symbol']
    assert row['binary_sha256']==sha(OUT/'harness/run.exe')
    assert row['witness_sha256']==sha(OUT/'inputs/all-witnesses.spectec')
    assert 'RESULT\tBOUNDED_REPEAT' in lines
    assert 'REL_ENTER\t'+row['symbol'] in lines
    entries=[x for x in lines if x.startswith('CONSTRUCTOR\t')]
    assert len(entries)==row['limit']
    assert not any(x.startswith('REL_EXIT\tConstructor_call\t') for x in lines)
    flags=[x for x in lines if x.startswith('PROJECTION_EQUAL_PREVIOUS\t')]
    assert len(flags)==row['limit'] and all(x.endswith('\ttrue') for x in flags[-7:])
    paths=[int(re.search(r'path_length=(\d+)',x).group(1)) for x in entries]
    assert all(b-a==1 for a,b in zip(paths[-8:-1],paths[-7:]))
    segments=[];segment=None
    for line in lines:
        if line.startswith('CONSTRUCTOR\t'):
            if segment is not None:segments.append(segment)
            segment=[]
        elif segment is not None and line.startswith(('REL_ENTER\t','REL_EXIT\t','RULE_ENTER\t')):segment.append(line)
    assert len(segments)==row['limit']-1
    assert all(x==segments[-1] for x in segments[-7:])
    checks=int(next(x.split('\t')[1] for x in lines if x.startswith('INPUT_CHECKS\t')))
    assert checks==sum(x.startswith('REL_ENTER\t') for x in lines)==row['input_checks']
    assert not any('INPUT_TYPE_ERROR' in x or 'HARNESS_ERROR' in x for x in lines)
    return checks

def main():
    originals=list(csv.DictReader((OUT.parent/'results.tsv').open(),delimiter='\t'))
    targets=[r['정의'] for r in originals if r['검토 판정']=='FALSE']
    assert len(targets)==34 and len(set(targets))==34
    bymode={};checks=0
    for mode in ['IL','SL']:
        rows=json.loads((OUT/f'runs-all-{mode}-32.json').read_text())
        assert [r['symbol'] for r in rows]==targets
        assert all(r['mode']==mode and r['limit']==32 for r in rows)
        for row in rows:checks+=check_trace(row)
        bymode[mode]={r['symbol']:r for r in rows}
        deep=json.loads((OUT/f'runs-subset-{mode}-128.json').read_text())
        assert len(deep)==1 and deep[0]['symbol']=='Constructor_call'
        check_trace(deep[0])
        baseline=json.loads((OUT/f'runs-baseline-{mode}-32.json').read_text())
        assert len(baseline)==1 and baseline[0]['outcome']=='RETURNED' and baseline[0]['exit_code']==0
        lines=(OUT/baseline[0]['log']).read_text().splitlines()
        assert sum(x.startswith('CONSTRUCTOR\t') for x in lines)==1
        assert sum(x.startswith('REL_EXIT\tConstructor_call\ttrue') for x in lines)==1
    prov=json.loads((OUT/'provenance.json').read_text())
    for path,expected in prov['spec_files'].items():assert sha(ROOT/path)==expected,path
    assert len(prov['spec_files'])==103
    whole=json.loads((OUT/'whole-program/results.json').read_text())
    assert len(whole)==8
    for row in whole:
        assert row['status']['kind']=='exit'
        assert row['status']['code']==(0 if row['case'].startswith('acyclic') else 1)
    source_map={x['symbol']:x['source'] for x in json.loads((OUT.parent/'source-map.json').read_text())}
    rows=[];md=['| 정의 | 도구 최선 결과 | 검토 판정 | 근거 |','|---|---|---|---|']
    for symbol in targets:
        il=bymode['IL'][symbol];sl=bymode['SL'][symbol]
        evidence=f"IL·SL 각각 생성자 32회 진입·반환 0회; 입력 타입 검사 및 PATH를 제외한 값의 구조적 동일성, 반복 규칙 순서 확인. [IL 로그]({il['log']}) · [SL 로그]({sl['log']}). 검사기가 32번째 진입에서 중단; 무한 반복 근거와 전체 프로그램 범위는 [설명](README.md) 참조."
        rows.append([symbol,'MAYBE','FALSE',evidence])
        source=source_map[symbol]
        md.append(f"| [{symbol}](../../../../{source['path']}#L{source['line']}) | MAYBE | FALSE | {evidence} |")
    with (OUT/'results.tsv').open('w',newline='') as stream:
        writer=csv.writer(stream,delimiter='\t');writer.writerow(['정의','도구 최선 결과','검토 판정','근거']);writer.writerows(rows)
    (OUT/'summary.md').write_text('\n'.join(md)+'\n')
    result={'checked_at':datetime.now(timezone.utc).isoformat(),'reproduced_symbols':targets,'target_count':34,'modes':['IL','SL'],'individual_runs':68,'relation_input_type_checks':checks,'per_run_constructor_entries':32,'per_run_constructor_exits':0,'deep_constructor_entries':128,'baseline_modes_returned':['IL','SL'],'whole_program_cases':8,'whole_program_self_cases':'TYPECHECK_REJECTED','finite_trace_alone_proves_infinity':False,'source_invariant_review':'review.md','binary_sha256':sha(OUT/'harness/run.exe'),'witness_sha256':sha(OUT/'inputs/all-witnesses.spectec')}
    (OUT/'verification.json').write_text(json.dumps(result,ensure_ascii=False,indent=2)+'\n')
    print(json.dumps({k:v for k,v in result.items() if k not in ['reproduced_symbols']},ensure_ascii=False))
if __name__=='__main__':main()

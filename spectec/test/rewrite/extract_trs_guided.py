#!/usr/bin/env python3
"""Extract a raw witness from an immutable experiment bundle and sorted hints."""
import argparse
import csv
import json
import os
from pathlib import Path
import sys
import time
from trs_guided import Engine, parse, encode_trace, replay, SearchLimit, from_json
from trs_sorted_trace import parse_trace, extract_result

os.environ['TZ']='Asia/Seoul'
time.tzset()
sys.setrecursionlimit(30000)


def extract(bundle, out, budget, max_states, compact=False):
    started=time.monotonic()
    raw=(bundle/'rules.tsv').read_text()
    rules=[(from_json(a),from_json(b)) for a,b in json.loads((bundle/'rules.json').read_text())]
    groups=[]; labels={}; provenance={}
    with (bundle/'provenance.tsv').open() as f:
        for row in csv.DictReader(f,delimiter='\t'):
            first,count=int(row['first_trs_rule']),int(row['rule_count'])
            groups.append((first,count)); labels[int(row['analysis_rule'])]=first
            for i in range(first,first+count): provenance[i]=row
    if sorted(i for first,count in groups for i in range(first,first+count))!=list(range(len(rules))):
        raise ValueError('provenance does not cover exact rules')
    symbols={}
    for line in (bundle/'symbol-map.tsv').read_text().splitlines():
        raw_name,maude_name=line.split('\t')
        if maude_name in symbols and symbols[maude_name]!=raw_name: raise ValueError('ambiguous Maude spelling')
        symbols[maude_name]=raw_name
    text=(bundle/'sorted.log').read_text()
    events,diagnostics=parse_trace(text,compact=compact)
    if diagnostics: raise ValueError('sorted trace diagnostics: '+repr(diagnostics[:10]))
    target_text=extract_result(text)
    if target_text is None: raise ValueError('no sorted result')
    (out/'sorted-result.txt').write_text(target_text+'\n')
    target=parse(target_text,symbols)
    start=parse((bundle/'start.term').read_text())
    engine=Engine(rules,groups)
    supplemental=[]; skipped=[]
    for event in events:
        if event['label'] not in labels:
            if event['label'] is None:
                supplemental.append({k:event[k] for k in ['redex','contractum','equation']})
            else: skipped.append(event['label'])
            continue
        redex=parse(event['redex'],symbols)
        rid=labels[event['label']]
        ids=engine.hints.setdefault(redex,[])
        if rid not in ids: ids.append(rid)
    setup=time.monotonic()-started
    result={'budget':budget,'max_states':max_states,'sorted_events':len(events),
            'visited_definition':'distinct raw terms in recursive local subproblems and intermediate chains; not whole-start BFS states',
            'hint_redexes':len(engine.hints),'supplemental_events':len(supplemental),
            'out_of_slice_labels':sorted(set(skipped)),'setup_seconds':setup,
            'first_witness_seconds':None,'first_witness_wall_seconds':None,
            'trace_length':None,'status':'UNRESOLVED'}
    w=None
    try:
        w=engine.find(start,target,timeout=budget,max_states=max_states)
    except SearchLimit as exc:
        result['status']=str(exc)
    except RecursionError:
        result['status']='RECURSION_LIMIT'
    if w is not None:
        result.update(status='WITNESS_FOUND_RAW_TARGET',first_witness_seconds=engine.seconds,
                      first_witness_wall_seconds=time.monotonic()-started,trace_length=len(w.trace))
        # This validation is additional to the separate existing OCaml replay.
        if replay(rules,start,w.trace)!=target: raise ValueError('internal witness replay differs')
        (out/'witness.trace').write_text(encode_trace(raw,start,w))
    result.update(search_seconds=engine.seconds,visited=engine.visited,
                  transitions=engine.transitions,backtracks=engine.backtracks,
                  extraction_wall_seconds=time.monotonic()-started)
    for i,different in enumerate(engine.different_forms):
        (out/('different-%04d.trace'%i)).write_text(encode_trace(raw,start,different))
    result['different_raw_constructor_forms']=len(engine.different_forms)
    result['different_discovery_seconds']=[w.seconds for w in engine.different_forms]
    pending=getattr(engine,'limit_pending',[])
    obligations=pending if pending else engine.obligations
    for ob in obligations:
        ob['provenance']=provenance[ob['consumer']]
        ob['consumer_rule']=[str(x) for x in rules[ob['consumer']]]
    (out/'obligations.json').write_text(json.dumps({'kind':'active_at_limit' if pending else 'failed_search_trials',
          'not_a_nonreachability_proof':True,'obligations':obligations,
          'sorted_supplemental_events':supplemental},indent=2)+'\n')
    (out/'extraction.json').write_text(json.dumps(result,indent=2)+'\n')
    return result


def main():
    ap=argparse.ArgumentParser()
    ap.add_argument('bundle',type=Path); ap.add_argument('out',type=Path)
    ap.add_argument('--compact',action='store_true')
    ap.add_argument('--budget',type=float,required=True)
    ap.add_argument('--max-states',type=int,default=1000000)
    args=ap.parse_args()
    if args.budget<0 or args.max_states<1: ap.error('invalid budget/state limit')
    args.out.mkdir(exist_ok=False)
    try: result=extract(args.bundle,args.out,args.budget,args.max_states,args.compact)
    except Exception as exc:
        result={'status':'EXTRACTION_ERROR','error':repr(exc)}
        (args.out/'extraction.json').write_text(json.dumps(result,indent=2)+'\n')
        raise
    print(json.dumps(result),flush=True)

if __name__=='__main__': main()

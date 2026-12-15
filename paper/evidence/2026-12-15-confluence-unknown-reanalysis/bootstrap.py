import collections,csv,hashlib,json,pathlib,subprocess,datetime
R=pathlib.Path.cwd(); O=R/'paper/evidence/2026-12-15-confluence-unknown-reanalysis'; A=R/'paper/evidence/2026-12-15-confluence-audit'
def put(p,x): (O/p).write_text(json.dumps(x,indent=2,ensure_ascii=False)+'\n')
def git(*a):return subprocess.check_output(['git',*a])
(O/'baseline/status.txt').write_bytes(git('status','--short'))
(O/'baseline/tracked.diff').write_bytes(git('diff','--binary','HEAD'))
paths=sorted(set(git('ls-files','-m','-z').decode().split('\0')+git('ls-files','--others','--exclude-standard','-z').decode().split('\0'))-{''})
paths=[p for p in paths if not p.startswith(str(O.relative_to(R))+'/')]
put('baseline/files.json',[{'path':p,'sha256':hashlib.sha256((R/p).read_bytes()).hexdigest(),'bytes':(R/p).stat().st_size} for p in paths if (R/p).is_file()])
(O/'baseline/archive-paths.txt').write_text('\n'.join(paths)+'\n')
allrows=json.loads((A/'results.json').read_text()); grows=json.loads((A/'group-results.json').read_text()); targets=json.loads((A/'targets.json').read_text()); u=[r for r in allrows if r['verdict']=='UNKNOWN']; reps={r['representative'] for r in u}
assert len(u)==80 and len(reps)==77
meas=list(csv.DictReader((R/'paper/data/evaluation-2026-12-15/confluence/definition-outcomes.tsv').open(),delimiter='\t')); md={r['symbol']:r for r in meas}; groups=json.loads((R/'paper/data/evaluation-2026-12-15/confluence/groups.json').read_text())
ts=[t for t in targets if t['representative'] in reps]
for t in ts:
 assert {m['symbol'] for m in t['members']}==set(groups[t['representative']])
 for m in t['members']:assert md[m['symbol']]['representative']==t['representative']
put('targets.json',ts);put('baseline/unknown-results.json',u);put('baseline/unknown-group-results.json',[r for r in grows if r['representative'] in reps])
# Structural source domains, without reusing previous reasons.
batches={'maps':[],'numeric':[],'other':[]}
for t in ts:
 n=t['representative']
 if n.startswith(('$bin_','$un_')) or n in ['$int_of_integerValue','$nat_of_integerValue','$write_value_field_from_bits_prime','$write_value_from_bits','$strip_prefix_rec','$strip_suffix_rec']: b='numeric'
 elif n.startswith(('$add_','$find_','$update_','$merge_','$extend_map_')): b='maps'
 else:b='other'
 batches[b].append(t)
for b,rows in batches.items():put('assignments/'+b+'.json',rows)
put('assignment-coverage.json',{'groups':len(ts),'definitions':len(u),'origin_counts':dict(collections.Counter(r['tool_result'] for r in u)),'batches':{b:{'groups':len(rs),'definitions':sum(len(t['members']) for t in rs),'representatives':[t['representative'] for t in rs]} for b,rs in batches.items()}})
put('provenance.json',{'started_utc':datetime.datetime.now(datetime.timezone.utc).isoformat(),'branch':git('branch','--show-current').decode().strip(),'head':git('rev-parse','HEAD').decode().strip(),'requested_coordinator':{'model':'gpt-6-sol','reasoning_effort':'xhigh'},'actual_coordinator':'Not exposed by available tools; cannot verify or change in-session.','requested_subagents':{'model':'gpt-6-sol','reasoning_effort':'high'},'applicable_agents_md':[],'scope':'original source-call reductions on finite ground declared typed values, including premise and RHS helper reductions; no assumed unique keys or implicit alpha quotient','prior_audit':'../2026-12-15-confluence-audit','external_transmission':'No new Claude transmission authorized or performed.'})
print(json.dumps(json.loads((O/'assignment-coverage.json').read_text()),indent=2))

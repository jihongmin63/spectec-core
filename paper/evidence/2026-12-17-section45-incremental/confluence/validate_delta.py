#!/usr/bin/env python3
"""Read-only selective confluence premise/delta check; writes only beside itself."""
import collections, hashlib, json, pathlib, re, subprocess
ROOT = pathlib.Path(__file__).resolve().parents[4]
OUT = pathlib.Path(__file__).resolve().parent
BASE = 'd36f570ff94994dcf600cc75b7027e08d6823e3f'
NAMES = ['ConstDecl_eval','$enter_e','$exit_e','$find_parserState_e','$find_typeDef_e','$find_type_e','$add_var_e','$add_vars_e','$find_var_e','$update_var_e','$find_objectState_e','$update_objectState_e','$write_value_field_from_bits_prime','$write_value_fields_from_bits_prime','$write_value_from_bits_prime','$write_values_from_bits_prime','$write_value_from_bits']
def read(p): return (ROOT/p).read_bytes()
def sha(b): return hashlib.sha256(b).hexdigest()
def historical(p): return subprocess.check_output(['git','show',BASE+':'+p],cwd=ROOT)
def let_body(b,name):
    s=b.decode(); match=re.search(r'^let (?:rec )?'+re.escape(name)+r'(?=\s|\()',s,re.M)
    assert match,name
    rest=s[match.start():]; end=re.search(r'\nlet (?:rec )?',rest)
    return rest[:end.start()] if end else rest
old_hashes={r['path']:r['sha256'] for r in json.loads(read('paper/evidence/2026-12-15-confluence-unknown-reanalysis/implementation-hashes.json'))}
checks=[]
whole_unchanged=['spectec/targets/p4/builtins/maps.ml','spectec/targets/p4/builtins/fresh.ml','spectec/lib/interp/builtins/arg.ml','spectec/lib/lang/il/value.ml','spectec/lib/interp/eval_il/interp.ml','spectec/lib/interp/eval_sl/interp.ml','spectec/lib/interp/runtime/expression.ml','spectec/lib/interp/runtime/cache.ml','spectec/targets/p4/p4.ml']
for p in whole_unchanged:
    current=read(p); frozen=read('sweeps/builtin-rules-20261215/postpatch/source/'+p)
    checks.append({'path':p,'check':'prior_audit_current_frozen_whole_file_equal','old_sha256':old_hashes[p],'current_sha256':sha(current),'frozen_sha256':sha(frozen),'pass':sha(current)==sha(frozen)==old_hashes[p]})
for p,names in [('spectec/targets/p4/builtins/numerics.ml',["bits_to_int_unsigned'",'bits_to_int_unsigned','bits_to_int_signed','int_to_bitstr',"int_to_bitstr'","pow2'","shl'"]),('spectec/lib/lang/il/opaque.ml',['compare','hash','to_ocaml_opt','has_type'])]:
    before=historical(p); current=read(p); frozen=read('sweeps/builtin-rules-20261215/postpatch/source/'+p)
    checks.append({'path':p,'check':'historical_base_is_prior_audit_and_current_is_frozen','pass':sha(before)==old_hashes[p] and current==frozen})
    for name in names:
        a,b,c=[let_body(v,name) for v in [before,current,frozen]]
        # New following-function comments do not change an existing let body.
        a,b,c=[re.sub(r'\s*\(\*.*?\*\)\s*$', '', v, flags=re.S).rstrip() for v in [a,b,c]] if name in ['bits_to_int_signed'] else [v.rstrip() for v in [a,b,c]]
        checks.append({'path':p,'definition':name,'check':'old_current_frozen_let_body_equal','sha256':sha(b.encode()),'pass':a==b==c})
# All specification premises used here, including both boundary checks.
for p in ['8-dynamic/8.01.1-eval-context.spectec','8-dynamic/8.01.2-eval-arch.spectec','8-dynamic/8.07-eval-declaration.spectec','2-static-runtime/2.1.2-value-aux.spectec','2-static-runtime/2.0-domain.spectec','4-p4-ir/4.1-ir-call-helper.spectec']:
    a=read('sweeps/builtin-rules-20261215/prepatch/spec/'+p);b=read('sweeps/builtin-rules-20261215/postpatch/spec/'+p);c=read('spectec/specs/p4/'+p)
    checks.append({'path':'spectec/specs/p4/'+p,'check':'prepatch_postpatch_current_spec_equal','sha256':sha(c),'pass':a==b==c})
feeds={stage:{r['symbol']:r for r in json.loads(read(f'sweeps/builtin-rules-20261215/{stage}/feeds.json'))} for stage in ['prepatch','postpatch']}
rows=[]
for name in NAMES+['$fresh_typeIds','$partition_parameterListIR']:
    a,b=feeds['prepatch'][name],feeds['postpatch'][name]
    def rules(r):return [l.strip() for l in read(r['ctrs_path']).decode().splitlines() if l.lstrip().startswith(('eq ','ceq '))]
    ar,br=rules(a),rules(b); added=list((collections.Counter(br)-collections.Counter(ar)).elements());removed=list((collections.Counter(ar)-collections.Counter(br)).elements())
    row={'definition':name,'prepatch':{k:a[k] for k in ['ctrs_path','slice_sha256','rules']},'postpatch':{k:b[k] for k in ['ctrs_path','slice_sha256','rules']},'added_equations':added,'removed_equations':removed,'added_equation_heads':sorted({re.match(r'(?:c?eq) ([^( =]+)',l).group(1) for l in added})}
    rows.append(row)
    checks.append({'definition':name,'check':'frozen_slice_hashes_match_manifest','pass':sha(read(a['ctrs_path']))==a['slice_sha256'] and sha(read(b['ctrs_path']))==b['slice_sha256']})
    if name == '$update_var_e':
        normal=lambda x: x.replace('isStuckHead(field-blockEvalLayer-FRAME(field-evalContext-BLOCK(EC:EvalContext))) = false /\\ ', '').replace('nil = field-localEvalLayer-FRAMES(field-evalContext-LOCAL(EC:EvalContext))', 'field-localEvalLayer-FRAMES(field-evalContext-LOCAL(EC:EvalContext)) = nil')
        transformed=[x for x in added if x.startswith('ceq $update-var-e(')]
        checks.append({'definition':name,'check':'exactly_two_expected_translator_condition_replacements','pass':len(removed)==len(transformed)==2 and sorted(map(normal,removed))==sorted(map(normal,transformed))})
    else: checks.append({'definition':name,'check':'no_removed_equations','pass':not removed})
    if name in ['$fresh_typeIds','$partition_parameterListIR']:checks.append({'definition':name,'check':'unchanged_checker_input','pass':a['slice_sha256']==b['slice_sha256']})
result={'command':'python3 paper/evidence/2026-12-17-section45-incremental/confluence/validate_delta.py','method':'Selective static premise/body/hash validation, no rerun of source proofs or checker jobs.','checks':checks,'all_pass':all(c['pass'] for c in checks)}
(OUT/'slice-deltas.json').write_text(json.dumps(rows,indent=2)+'\n')
(OUT/'validation.json').write_text(json.dumps(result,indent=2)+'\n')
print(json.dumps({'all_pass':result['all_pass'],'checks':len(checks),'failed':[c for c in checks if not c['pass']]}))
assert result['all_pass']

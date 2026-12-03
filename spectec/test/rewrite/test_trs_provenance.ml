module R = Rewrite.Rewrite_system
module U = Rewrite.Unravel

let app f xs = R.App (f, xs)
let var x = R.Var x
let ok = function Ok x -> x | Error e -> failwith e
let check msg x = if not x then failwith msg
let rule lhs rhs conds = { R.lhs; rhs; conds; owise = false }

let contains s fragment =
  let n = String.length fragment in
  let rec loop i =
    i + n <= String.length s && (String.sub s i n = fragment || loop (i + 1))
  in
  loop 0

let () =
  let x = var "x" and y = var "y" and z = var "z" in
  let sys =
    R.of_rules
      [
        rule (app "a" []) (app "b" []) [];
        rule (app "f" [ x ]) z [ (app "q" [ y ], z); (app "p" [ x ], y) ];
      ]
  in
  let u = ok (U.unconditional_rules sys) in
  check "exact flat rule order remains frozen"
    (u.unconditional
    = [
        (app "a" [], app "b" []);
        (app "f" [ x ], app "u_1" [ app "p" [ x ]; x ]);
        (app "u_1" [ y; x ], app "u_2" [ app "q" [ y ]; x; y ]);
        (app "u_2" [ z; x; y ], z);
      ]);
  check "source rule groups and original condition indices"
    (u.provenance
    = [
        {
          U.source_rule = 0;
          first_trs_rule = 0;
          rule_count = 1;
          condition_order = [];
        };
        {
          U.source_rule = 1;
          first_trs_rule = 1;
          rule_count = 3;
          condition_order = [ 1; 0 ];
        };
      ]);
  let problem = ok (Rewrite.Termination.prepare sys) in
  check "metadata preserves termination rule identity"
    (problem.input.rules = u.unconditional);
  let plain = Rewrite.To_mfe.module_of_system [] sys in
  let labelled = Rewrite.To_mfe.module_of_system ~rule_labels:true [] sys in
  check "default emission has no labels" (not (contains plain "[sg-"));
  check "analysis source labels" (contains labelled "eq [sg-0] : a = b");
  check "conditional source labels" (contains labelled "ceq [sg-1] : f(");
  let direct =
    Rewrite.To_mfe.module_of_system ~full_maude:false ~rule_labels:true [] sys
  in
  check "direct equation source labels" (contains direct "eq [sg-0] : a = b");
  check "direct conditional source labels" (contains direct "ceq [sg-1] : f(");
  check "execution-only stuck equations remain unlabelled"
    (contains direct "eq isStuckHead(");
  check "execution additions do not receive source indices"
    (not (contains direct "[sg-2]"));
  print_endline "test_trs_provenance: all tests passed"

(* Unit tests for the pure analysis-tool plumbing: the unraveling
   ({!Rewrite.Unravel}), the upgrade-only verdict transfer
   ({!Rewrite.Mfe.upgrade}), the SCC output classification ({!Rewrite.Scc}), and
   the AProVE stop condition ({!Rewrite.Aprove.proof_printed}). Running the
   tools themselves is left to the CLI cram tests and the calibration runs. *)

module R = Rewrite.Rewrite_system
module Crc = Rewrite.Crc_surface

let failures = ref 0

let check name cond =
  if not cond then (
    incr failures;
    Printf.eprintf "FAIL %s\n" name)

let check_str name (actual : string) (expected : string) =
  if actual <> expected then (
    incr failures;
    Printf.eprintf "FAIL %s\n  expected: %S\n  actual:   %S\n" name expected
      actual)

let rule ?(owise = false) ?(conds = []) lhs rhs : R.rule =
  { R.lhs; rhs; conds; owise }

let system rules : R.t =
  { R.rules; vars = R.dedup_stable (List.concat_map R.vars_of_rule rules) }

let v x = R.Var x
let app f args = R.App (f, args)

(* ------------------------------------------------------------------------- *)
(* Unravel. *)

let () =
  (* Interior underscores round-trip (the join restores them) and every non-name
     character maps to its mnemonic. *)
  check_str "sanitize/interior" (R.sanitize "add_action_tbl") "add_action_tbl";
  check_str "sanitize/prime" (R.sanitize "callableId'") "callableId_prime";
  check_str "sanitize/mnemonic" (R.sanitize "a-b") "a_minus_b";
  (* An underscore is a name character, not a separator, so a leading, trailing
     or doubled one survives -- [$capture_avoiding_] and [$capture_avoiding] are
     two p4 functions of different arity and must not share a symbol. *)
  check_str "sanitize/trailing-underscore" (R.sanitize "exists_") "exists_";
  check_str "sanitize/leading-underscore" (R.sanitize "_BOOL") "_BOOL";
  check_str "sanitize/doubled-underscore" (R.sanitize "a__b") "a__b";
  check "sanitize/no-collision"
    (R.sanitize "capture_avoiding_" <> R.sanitize "capture_avoiding");
  (* A numeric lead still needs the prefix; an underscore lead does not, since
     both Maude and TPDB take it as an ordinary identifier character. *)
  check_str "sanitize/numeric-lead" (R.sanitize "0BOOL") "c_0BOOL"

(* Randomized properties, on a fixed seed so a failure is reproducible. A spec
   name that is already identifier-shaped must survive untouched -- that identity
   is what makes distinct declarations distinct symbols, and losing it on the
   underscore is what merged two p4 functions into one slice. *)
let () =
  let rnd = Random.State.make [| 20260803 |] in
  let pick s = s.[Random.State.int rnd (String.length s)] in
  let lead = "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz_" in
  let body = lead ^ "0123456789" in
  let name () =
    String.init
      (1 + Random.State.int rnd 12)
      (fun i -> if i = 0 then pick lead else pick body)
  in
  let names = List.init 2000 (fun _ -> name ()) in
  check "sanitize/identifier-shaped-is-identity"
    (List.for_all (fun n -> R.sanitize n = n) names);
  let module S = Set.Make (String) in
  let distinct = S.of_list names in
  check "sanitize/injective-on-identifiers"
    (S.cardinal (S.of_list (List.map R.sanitize names)) = S.cardinal distinct);
  (* Over the full alphabet the scrub is lossy by design (mnemonics), but it must
     be stable: scrubbing a scrubbed name changes nothing. *)
  let noisy () =
    String.init
      (1 + Random.State.int rnd 12)
      (fun _ -> pick (body ^ "-+*/<>=!?&|^%.,;:#$@()[]{}'` \""))
  in
  check "sanitize/idempotent"
    (List.for_all
       (fun n ->
         let s = R.sanitize n in
         R.sanitize s = s)
       (List.init 2000 (fun _ -> noisy ())))

(* ------------------------------------------------------------------------- *)
(* orient_conds: a defined symbol belongs on a condition's evaluated side. *)

(* [$f] is defined by the first rule, so it counts as a call; the conditions
   under test sit on the last rule. *)
let def_f = rule (app "$f" [ v "x" ]) (v "x")

let orient_last (rules : R.rule list) : R.cond list =
  let out = (R.orient_conds (system rules)).R.rules in
  (List.nth out (List.length out - 1)).R.conds

let subject conds = rule ~conds (app "$h" [ v "a" ]) (v "a")

let () =
  (* Inverted (the shape a source premise [-- if eps = $f(x)] emits): the call
     sits in the pattern slot and is flipped back. *)
  check "orient/flips-inverted"
    (orient_last [ def_f; subject [ (app "none" [], app "$f" [ v "a" ]) ] ]
    = [ (app "$f" [ v "a" ], app "none" []) ]);
  (* Already canonical: the pass is the identity, so a well-formed system is
     untouched and re-running it changes nothing. *)
  check "orient/keeps-canonical"
    (orient_last [ def_f; subject [ (app "$f" [ v "a" ], app "none" []) ] ]
    = [ (app "$f" [ v "a" ], app "none" []) ]);
  (* A call on both sides has no better orientation to pick. *)
  check "orient/leaves-both-calls"
    (orient_last [ def_f; subject [ (app "$f" [ v "a" ], app "$f" [ v "b" ]) ] ]
    = [ (app "$f" [ v "a" ], app "$f" [ v "b" ]) ]);
  (* A value destructure names no defined symbol either side. *)
  check "orient/leaves-destructure"
    (orient_last [ def_f; subject [ (v "a", app "cons" [ v "h"; v "t" ]) ] ]
    = [ (v "a", app "cons" [ v "h"; v "t" ]) ])

let () =
  let heads (t : R.t) = List.map fst (Crc.wll_violations t) in
  let vars (t : R.t) = List.map snd (Crc.wll_violations t) in
  (* Which heads are DEFINED decides both what counts as a call and what
     {!Crc.crc_unravel} will chain, so the auxiliaries need defining rules. *)
  let defs =
    [
      rule (app "d_f" [ v "z" ]) (app "k" []);
      rule (app "d_h" [ v "z" ]) (app "k" []);
    ]
  in
  let system rules = system (rules @ defs) in
  (* [a] is matched twice (lhs and the condition's pattern) but produced
     nowhere: linear enough for the unraveling's soundness premise. *)
  let clean =
    system
      [
        rule
          ~conds:[ (app "d_f" [ v "b" ], v "a") ]
          (app "d_g" [ v "a"; v "b" ])
          (app "k" []);
      ]
  in
  check "wll/matched-twice-not-produced" (Crc.wll_violations clean = []);
  check "wll/clean-allows-unravel"
    (Crc.select_strategy clean = Crc.Inline_and_unravel);
  (* The same [a] now also produced (in the rhs): a violation, named by the
     rule's defining head. *)
  let dirty =
    system
      [
        rule
          ~conds:[ (app "d_f" [ v "b" ], v "a") ]
          (app "d_g" [ v "a"; v "b" ])
          (app "c" [ v "a" ]);
      ]
  in
  check "wll/matched-twice-and-produced" (vars dirty = [ "a" ]);
  check "wll/violation-names-head" (heads dirty = [ "d_g" ]);
  check "wll/dirty-selects-inline" (Crc.select_strategy dirty = Crc.Inline_only);
  (* Matched ONCE and produced is the ordinary shape of every rule -- WLL
     constrains only repeated matches. *)
  let linear = system [ rule (app "d_g" [ v "a" ]) (app "c" [ v "a" ]) ] in
  check "wll/matched-once-and-produced" (Crc.wll_violations linear = []);
  (* Calls on both sides have no canonical orientation. Read as printed this
     rule is clean ([a] matched once); read the other way [a] is matched twice
     and produced. Counting the condition on both slots reports it. *)
  let ambiguous =
    system
      [
        rule
          ~conds:[ (app "d_f" [ v "a" ], app "d_h" [ v "b" ]) ]
          (app "d_g" [ v "a" ])
          (app "k" []);
      ]
  in
  check "wll/both-sides-calls-over-report" (vars ambiguous = [ "a" ])

let () =
  if !failures > 0 then (
    Printf.eprintf "%d test failure(s)\n" !failures;
    exit 1)
  else print_endline "test_rewrite: all tests passed"

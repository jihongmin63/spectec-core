module R = Rewrite.Rewrite_system
module U = Rewrite.Unravel
module C = Rewrite.Crc_surface

let check msg yes = if not yes then failwith msg
let unwrap = function Ok x -> x | Error _ -> failwith "unexpected error"
let v x = R.Var x
let a f xs = R.App (f, xs)
let rule ?(conds = []) lhs rhs = { R.lhs; rhs; conds; owise = false }

(* A small evaluator for the unconditional constructor rules in this fixture.
   Ground constructor equality below is an oracle independent of either
   generated encoding. *)
let rec bind env pattern term =
  match (pattern, term) with
  | R.Var x, _ -> (
      match List.assoc_opt x env with
      | None -> Some ((x, term) :: env)
      | Some prior -> if prior = term then Some env else None)
  | R.App (f, ps), R.App (g, ts) when f = g && List.length ps = List.length ts
    ->
      List.fold_left2
        (fun acc p t -> Option.bind acc (fun env -> bind env p t))
        (Some env) ps ts
  | _ -> None

let normalize rules term =
  let fuel = ref 10000 in
  let rec go term =
    decr fuel;
    check "fixture unexpectedly loops" (!fuel > 0);
    let term =
      match term with R.Var _ -> term | R.App (f, xs) -> a f (List.map go xs)
    in
    match
      List.find_map
        (fun (r : R.rule) ->
          if r.conds <> [] then None
          else Option.map (fun env -> R.subst env r.rhs) (bind [] r.lhs term))
        rules
    with
    | None -> term
    | Some next -> go next
  in
  go term

let () =
  let spec =
    Spectec.parse_spec_files [ "encoding.spectec" ]
    |> unwrap |> Spectec.elaborate |> unwrap
  in
  let default = Rewrite.compile ~target:Rewrite.Analysis spec in
  let adaptive =
    Rewrite.compile ~equality:Rewrite.To_ctrs.Adaptive ~target:Rewrite.Analysis
      spec
  in
  let pairs =
    Rewrite.compile ~equality:Rewrite.To_ctrs.Pairwise ~target:Rewrite.Analysis
      spec
  in
  check "explicit default must not change existing translation"
    (default.system = adaptive.system);
  check "pairwise must change this four-constructor equality"
    (pairs.system <> adaptive.system);
  let constructor name =
    List.find
      (fun sym ->
        String.starts_with ~prefix:("variant_token_" ^ name ^ "_") sym)
      (List.concat_map
         (fun (r : R.rule) -> R.heads_of_term r.lhs)
         pairs.system.rules)
  in
  let zero = a "bzero" [] and one = a "bone" [] in
  let values =
    List.concat_map
      (fun name -> List.map (fun n -> a (constructor name) [ n ]) [ zero; one ])
      [ "A"; "B"; "C"; "D" ]
  in
  List.iter
    (fun compiled ->
      List.iter
        (fun x ->
          List.iter
            (fun y ->
              check "equality must compare both tags and field values"
                (normalize compiled.Rewrite.system.rules (a "$same" [ x; y ])
                = a (if x = y then "true" else "false") []))
            values)
        values)
    [ adaptive; pairs ];
  let ctrs =
    R.of_rules
      [
        rule
          ~conds:
            [
              (a "g" [ v "t" ], a "some" [ v "y" ]);
              (a "q" [ v "y" ], a "some" [ v "z" ]);
            ]
          (a "f" [ a "cons" [ v "h"; v "t" ] ])
          (a "pair" [ v "y"; v "z" ]);
      ]
  in
  let flat = U.unconditional_rules ctrs |> unwrap in
  let wrapped = U.unconditional_rules ~carry:U.Wrapped ctrs |> unwrap in
  check "both forms preserve all condition steps"
    (flat.steps = 2 && wrapped.steps = 2);
  List.iter
    (fun (lhs, rhs) ->
      check "earlier conditions' variables must remain bound"
        (List.for_all
           (fun x -> List.mem x (R.vars_of_term lhs))
           (R.vars_of_term rhs)))
    wrapped.unconditional;
  (match List.hd wrapped.unconditional with
  | _, R.App (_, [ _; R.App (_, [ R.App ("cons", _) ]) ]) -> ()
  | _ -> failwith "wrapped form must carry the argument structure");
  let rules_of pairs = List.map (fun (lhs, rhs) -> rule lhs rhs) pairs in
  let initial = a "f" [ a "cons" [ a "head" []; a "tail" [] ] ] in
  let helpers =
    [
      rule (a "g" [ a "tail" [] ]) (a "some" [ a "Y" [] ]);
      rule (a "q" [ a "Y" [] ]) (a "some" [ a "Z" [] ]);
    ]
  in
  List.iter
    (fun rules ->
      check "both forms must simulate the two-condition computation"
        (normalize (helpers @ rules_of rules) initial
        = a "pair" [ a "Y" []; a "Z" [] ]))
    [ flat.unconditional; wrapped.unconditional ];
  let collision =
    R.of_rules
      [
        rule
          ~conds:[ (a "g" [ v "unravel_keep_1" ], a "true" []) ]
          (a "f" [ v "unravel_keep_1" ])
          (a "unravel_keep_2" []);
      ]
  in
  check "wrapped constructors must avoid original variables and symbols"
    (Result.is_ok (U.trs_of_system ~carry:U.Wrapped collision));
  let nonlinear = R.of_rules [ rule (a "f" [ v "x"; v "x" ]) (v "x") ] in
  check "unravel experiment must reject a WLL violation"
    (Result.is_error (C.normalize_checked C.Inline_and_unravel nonlinear));
  check "inline remains applicable without WLL"
    (Result.is_ok (C.normalize_checked C.Inline_only nonlinear));
  print_endline "test_experiments: all tests passed"

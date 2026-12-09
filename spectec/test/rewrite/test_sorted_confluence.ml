module R = Rewrite.Rewrite_system
module E = Rewrite.Sorted_confluence
module J = Rewrite.Join_checker

let app f xs = R.App (f, xs)
let var x = R.Var x
let rule ?(conds = []) lhs rhs = { R.lhs; rhs; conds; owise = false }
let check msg p = if not p then failwith msg

let signature entries =
  let tbl = Hashtbl.create 16 in
  List.iter (fun (f, a, r) -> Hashtbl.add tbl f (a, r)) entries;
  tbl

let encode ?(edges = []) ?(types = []) sigs rules =
  E.encode ~max_rules:100 ~signatures:(signature sigs) ~edges
    ~var_sorts:(fun r ->
      List.filter (fun (v, _) -> List.mem v (R.vars_of_rule r)) types)
    (R.of_rules rules)

let expect_error name f =
  match f () with
  | Error _ -> ()
  | Ok _ -> failwith (name ^ ": expected rejection")

let rec match_term env pattern subject =
  match (pattern, subject) with
  | R.Var v, t -> (
      match List.assoc_opt v env with
      | None -> Some ((v, t) :: env)
      | Some old -> if old = t then Some env else None)
  | R.App (f, xs), R.App (g, ys) when f = g && List.length xs = List.length ys
    ->
      List.fold_left2
        (fun env x y -> Option.bind env (fun e -> match_term e x y))
        (Some env) xs ys
  | _ -> None

let rec steps rules term =
  let root =
    List.filter_map
      (fun (r : R.rule) ->
        if r.conds <> [] then None
        else
          Option.map (fun env -> R.subst env r.rhs) (match_term [] r.lhs term))
      rules
  in
  let inside =
    match term with
    | R.Var _ -> []
    | R.App (f, args) ->
        List.concat
          (List.mapi
             (fun i arg ->
               List.map
                 (fun next ->
                   R.App
                     (f, List.mapi (fun j x -> if i = j then next else x) args))
                 (steps rules arg))
             args)
  in
  List.sort_uniq compare (root @ inside)

let reachable rules depth start =
  let rec go n seen frontier =
    if n = 0 then seen
    else
      let next =
        List.concat_map (steps rules) frontier
        |> List.filter (fun t -> not (List.mem t seen))
        |> List.sort_uniq compare
      in
      go (n - 1) (seen @ next) next
  in
  go depth [ start ] [ start ]

(* A bounded finite-domain oracle for actual JOIN conditions. The rule's
   condition-only variables range over [domain], and each condition checks a
   common reduct, rather than the execution-oriented left-to-right relation.
   This is a small regression oracle, not a decision procedure for CTRSs. *)
let rec join_steps rules domain fuel term =
  if fuel = 0 then []
  else
    let root =
      List.concat_map
        (fun (r : R.rule) ->
          match match_term [] r.lhs term with
          | None -> []
          | Some matched ->
              let extras =
                R.dedup_stable (R.vars_of_rule r)
                |> List.filter (fun v -> not (List.mem_assoc v matched))
              in
              let rec extend env = function
                | [] -> [ env ]
                | v :: rest ->
                    List.concat_map
                      (fun t -> extend ((v, t) :: env) rest)
                      domain
              in
              extend matched extras
              |> List.filter_map (fun env ->
                     let join (a, b) =
                       let left =
                         join_reachable rules domain (fuel - 1) (R.subst env a)
                       and right =
                         join_reachable rules domain (fuel - 1) (R.subst env b)
                       in
                       List.exists (fun t -> List.mem t right) left
                     in
                     if List.for_all join r.conds then Some (R.subst env r.rhs)
                     else None))
        rules
    in
    let inside =
      match term with
      | R.Var _ -> []
      | R.App (f, args) ->
          List.concat
            (List.mapi
               (fun i arg ->
                 List.map
                   (fun next ->
                     R.App
                       (f, List.mapi (fun j x -> if i = j then next else x) args))
                   (join_steps rules domain fuel arg))
               args)
    in
    List.sort_uniq compare (root @ inside)

and join_reachable rules domain fuel start =
  let rec go n seen frontier =
    if n = 0 then seen
    else
      let next =
        List.concat_map (join_steps rules domain n) frontier
        |> List.filter (fun t -> not (List.mem t seen))
        |> List.sort_uniq compare
      in
      go (n - 1) (seen @ next) next
  in
  go fuel [ start ] [ start ]

let () =
  check "last verdict only" (J.parse_final "YES\nproof continues\n" = None);
  check "final yes" (J.parse_final "subproblem YES\nYES\n" = Some J.Yes);
  check "oriented rejected" (J.parse_final "JOIN unsupported\nYES\n" = None);
  check "earlier parse failure rejects final YES"
    (J.parse_final "ERROR: parse failed\nYES\n" = None);
  check "missing executable"
    (Result.is_error
       (J.run
          ~cmd:[ "/no/such/join-checker" ]
          ~input:"(format CTRS join)\n" ~timeout:1));
  let run script timeout =
    J.run
      ~cmd:[ "/bin/sh"; "-c"; script ]
      ~input:"(format CTRS join)\n" ~timeout
  in
  let good =
    match run "cat >/dev/null; printf 'YES\\n'" 2 with
    | Ok value -> value
    | Error message -> failwith message
  in
  check "detailed local run"
    (good.verdict = J.Yes
    && good.input = "(format CTRS join)\n"
    && good.executable_digest <> ""
    && good.stdout = "YES\n");
  let bad =
    match run "printf 'YES\\n'; printf 'bad\\n' >&2; exit 3" 2 with
    | Ok value -> value
    | Error message -> failwith message
  in
  check "nonzero cannot be YES" (bad.verdict = J.Error && bad.stderr = "bad\n");
  let unsupported =
    match run "printf 'YES\\n'; printf 'JOIN unsupported\\n' >&2" 2 with
    | Ok value -> value
    | Error message -> failwith message
  in
  check "stderr JOIN rejection cannot be YES" (unsupported.verdict = J.Error);
  let late =
    match run "sleep 2; printf 'YES\\n'" 1 with
    | Ok value -> value
    | Error message -> failwith message
  in
  check "timeout cannot be YES" (late.verdict = J.Timeout);
  let sigs =
    [
      ("a", [], "Nat");
      ("n", [], "Nat");
      ("b", [], "Bool");
      ("c", [], "Val");
      ("f", [ "Val" ], "Val");
    ]
  in
  let rules =
    [
      rule (app "a" []) (app "f" [ app "b" [] ]);
      rule (app "a" []) (app "c" []);
      rule (app "f" [ var "X" ]) (app "c" []);
    ]
  in
  (* The deliberately ill-sorted a -> f(b) fixture is checked separately;
     the basic narrow-match example uses an a of result Val. *)
  expect_error "sort increase" (fun () ->
      encode
        ~edges:[ ("Nat", "Val"); ("Bool", "Val") ]
        ~types:[ ("X", "Nat") ]
        sigs rules);
  let sigs = ("a", [], "Val") :: List.tl sigs in
  let out =
    encode
      ~edges:[ ("Nat", "Val"); ("Bool", "Val") ]
      ~types:[ ("X", "Nat") ]
      sigs rules
  in
  let exported = match out with Ok x -> x | Error e -> failwith e in
  check "join header"
    (String.starts_with ~prefix:"(format CTRS join)" exported.ari);
  check "no bare narrow pattern" (not (String.contains exported.ari ':'));
  let a_reducts =
    List.filter_map
      (fun (r : R.rule) -> if r.lhs = app "a" [] then Some r.rhs else None)
      exported.rules
  in
  check "two a reducts" (List.length a_reducts = 2);
  let left, right =
    match a_reducts with [ x; y ] -> (x, y) | _ -> assert false
  in
  let lreach = reachable exported.rules 4 left in
  let rreach = reachable exported.rules 4 right in
  check "narrow sort blocks spurious join"
    (not (List.exists (fun t -> List.mem t rreach) lreach));
  let joined =
    encode
      [ ("a", [], "Val"); ("b", [], "Val"); ("c", [], "Val"); ("d", [], "Val") ]
      [
        rule ~conds:[ (app "b" [], app "c" []) ] (app "a" []) (app "d" []);
        rule (app "b" []) (app "d" []);
        rule (app "c" []) (app "d" []);
      ]
  in
  let joined = match joined with Ok x -> x | Error e -> failwith e in
  check "join condition is preserved"
    (String.starts_with ~prefix:"(format CTRS join)" joined.ari
    && List.exists (fun (r : R.rule) -> r.conds <> []) joined.rules);
  let shared =
    encode
      ~edges:[ ("A", "Val") ]
      ~types:[ ("X", "A") ]
      [ ("a", [], "A"); ("f", [ "Val"; "Val" ], "Val"); ("g", [ "A" ], "A") ]
      [
        rule
          ~conds:[ (app "g" [ var "X" ], app "a" []) ]
          (app "f" [ var "X"; var "X" ])
          (var "X");
      ]
  in
  let shared = match shared with Ok x -> x | Error e -> failwith e in
  check "nonlinear variable shared across head, rhs, condition"
    (List.exists
       (fun (r : R.rule) ->
         R.count_var "X" r.lhs = 2
         && R.count_var "X" r.rhs = 1
         && List.exists
              (fun (a, b) -> R.count_var "X" a + R.count_var "X" b = 1)
              r.conds)
       shared.rules);
  let diamond =
    encode
      ~edges:
        [ ("Low", "Left"); ("Low", "Right"); ("Left", "Top"); ("Right", "Top") ]
      ~types:[ ("X", "Left") ]
      [ ("low", [], "Low"); ("g", [ "Top" ], "Top") ]
      [ rule (app "g" [ var "X" ]) (app "g" [ var "X" ]) ]
  in
  check "diamond encoding" (Result.is_ok diamond);
  let collision =
    encode
      ~edges:[ ("A", "Val") ]
      ~types:[ ("X", "A") ]
      [
        ("a", [], "A");
        ("f", [ "Val" ], "Val");
        ("__sort_inj_0_0", [ "A" ], "Val");
      ]
      [ rule (app "f" [ var "X" ]) (app "a" []) ]
  in
  let collision = match collision with Ok x -> x | Error e -> failwith e in
  check "generated symbol avoids unused declared symbol"
    (List.for_all
       (fun (r : R.rule) ->
         match r.lhs with
         | R.App ("f", [ R.App (injection, _) ]) ->
             injection <> "__sort_inj_0_0"
         | _ -> true)
       collision.rules);
  let nested =
    encode
      ~edges:
        [ ("Low", "Left"); ("Low", "Right"); ("Left", "Top"); ("Right", "Top") ]
      ~types:[ ("X", "Low") ]
      [
        ("start", [], "Top");
        ("start_right", [], "Top");
        ("q", [], "Left");
        ("r", [], "Right");
        ("low", [], "Low");
        ("h", [ "Top" ], "Top");
        ("done", [], "Top");
      ]
      [
        rule (app "start" []) (app "h" [ app "q" [] ]);
        rule (app "start_right" []) (app "h" [ app "r" [] ]);
        rule (app "q" []) (app "low" []);
        rule (app "r" []) (app "low" []);
        rule (app "h" [ var "X" ]) (app "done" []);
      ]
  in
  let nested = match nested with Ok x -> x | Error e -> failwith e in
  check "diamond and sort decrease permit later narrow match"
    (List.mem (app "done" []) (reachable nested.rules 5 (app "start" [])));
  check "right diamond parent also permits narrow match"
    (List.mem (app "done" []) (reachable nested.rules 5 (app "start_right" [])));
  let binder =
    [ rule ~conds:[ (app "n" [], var "Y") ] (app "f" [ var "X" ]) (var "Y") ]
  in
  let uniform_binder =
    encode
      ~types:[ ("Y", "Val") ]
      [
        ("a", [], "Val");
        ("c", [], "Val");
        ("d", [], "Val");
        ("ok", [], "Val");
        ("h", [ "Val" ], "Val");
      ]
      [
        rule
          ~conds:[ (app "c" [], var "Y"); (app "h" [ var "Y" ], app "ok" []) ]
          (app "a" []) (var "Y");
        rule (app "c" []) (app "d" []);
        rule (app "h" [ app "d" [] ]) (app "ok" []);
      ]
  in
  check "uniform Val binder flows to later JOIN and RHS"
    (match uniform_binder with
    | Ok export ->
        List.exists
          (fun (r : R.rule) ->
            r.lhs = app "a" [] && r.rhs = var "Y" && List.length r.conds = 2)
          export.rules
    | Error _ -> false);
  let a = app "a" []
  and b = app "b" []
  and c = app "c" []
  and d = app "d" []
  and ok = app "ok" [] in
  let join_binder_rules =
    [
      rule ~conds:[ (b, var "Y"); (app "h" [ var "Y" ], ok) ] a (var "Y");
      rule b d;
      rule c d;
      rule (app "h" [ c ]) ok;
    ]
  in
  let join_binder_sigs =
    [
      ("a", [], "Val");
      ("b", [], "Nat");
      ("c", [], "Nat");
      ("d", [], "Nat");
      ("ok", [], "Val");
      ("h", [ "Val" ], "Val");
    ]
  in
  let joined =
    encode
      ~edges:[ ("Nat", "Val") ]
      ~types:[ ("Y", "Val") ]
      join_binder_sigs join_binder_rules
    |> function
    | Ok x -> x
    | Error message -> failwith message
  in
  let injection =
    match List.find (fun (r : R.rule) -> r.lhs = a) joined.rules with
    | { conds = (R.App (i, [ R.App ("b", []) ]), _) :: _; _ } -> i
    | _ -> failwith "expected Nat-to-Val injection in JOIN condition"
  in
  let lift t = app injection [ t ] in
  check "JOIN binder source witness requires joining two branches"
    (List.mem c (join_reachable join_binder_rules [ b; c; d; ok ] 4 a)
    && not (List.mem c (reachable join_binder_rules 3 b)));
  check "JOIN binder target preserves later condition and RHS witness"
    (List.mem (lift c)
       (join_reachable joined.rules [ lift b; lift c; lift d; ok ] 4 a));
  let u = app "u" [] in
  let patterned_rules =
    [
      rule
        ~conds:[ (b, app "box" [ var "Y" ]); (app "h" [ var "Y" ], ok) ]
        a (var "Y");
      rule b (app "box" [ u ]);
      rule (app "h" [ u ]) ok;
    ]
  in
  let patterned =
    encode
      ~types:[ ("Y", "Val") ]
      [
        ("a", [], "Val");
        ("b", [], "Val");
        ("u", [], "Val");
        ("ok", [], "Val");
        ("h", [ "Val" ], "Val");
        ("box", [ "Val" ], "Val");
      ]
      patterned_rules
    |> function
    | Ok x -> x
    | Error message -> failwith message
  in
  check "constructor-pattern binder reaches RHS through JOIN"
    (List.mem u (join_reachable patterned_rules [ u ] 4 a)
    && List.mem u (join_reachable patterned.rules [ u ] 4 a));
  expect_error "unused narrow declaration blocks unrestricted binder" (fun () ->
      encode
        ~edges:[ ("Nat", "Val") ]
        ~types:[ ("Y", "Val") ]
        (("narrow", [ "Nat" ], "Nat") :: join_binder_sigs)
        join_binder_rules);
  expect_error "escaping condition binder" (fun () ->
      encode
        ~edges:[ ("Nat", "Val") ]
        ~types:[ ("X", "Val"); ("Y", "Nat") ]
        sigs binder);
  expect_error "ill-sorted extra-variable witness" (fun () ->
      encode
        ~edges:[ ("A", "Val"); ("B", "Val") ]
        ~types:[ ("Y", "A"); ("Z", "B") ]
        [ ("a", [], "A"); ("c", [], "A"); ("p", [ "B" ], "B") ]
        [
          rule ~conds:[ (app "c" [], var "Y") ] (app "a" []) (var "Y");
          rule (app "p" [ var "Z" ]) (var "Z");
        ]);
  let harmless =
    [ rule ~conds:[ (app "n" [], var "Y") ] (app "f" [ var "X" ]) (app "c" []) ]
  in
  check "local condition binder"
    (Result.is_ok
       (encode
          ~edges:[ ("Nat", "Val") ]
          ~types:[ ("X", "Val"); ("Y", "Nat") ]
          sigs harmless));
  let kind_term =
    encode
      ~edges:[ ("List", "Text"); ("Text", "Val") ]
      ~types:[ ("X", "Val"); ("XS", "List"); ("Y", "Text") ]
      [
        ("nil", [], "List");
        ("cons", [ "Val"; "List" ], "List");
        ("cat", [ "Text"; "Text" ], "Text");
      ]
      [
        rule
          (app "cat" [ app "cons" [ var "X"; var "XS" ]; var "Y" ])
          (app "cons" [ var "X"; app "cat" [ var "XS"; var "Y" ] ]);
      ]
  in
  check "Maude kind-level cat requires explicit kind completion"
    (match kind_term with
    | Error message -> Rewrite.Subproc.contains message "kind-level"
    | Ok _ -> false);
  let bad = app "p" [ c ] in
  let predicate_guard =
    [
      rule
        ~conds:[ (c, var "Y"); (app "well_A" [ var "Y" ], app "true" []) ]
        a (var "Y");
      rule (app "p" [ var "Z" ]) (var "Z");
      rule (app "well_A" [ c ]) (app "true" []);
    ]
  in
  check "JOIN sort predicate accepts a malformed binder after inner reduction"
    (List.mem bad (join_reachable predicate_guard [ bad ] 4 a))

(* A non-executable Maude equality can hide this feasible JOIN fork from CRC:
   Y=c proves b -> d, so a -> p and a -> q, with distinct normal forms. The
   external exporter must retain that fork, including its condition binder. *)
let () =
  let c f = app f [] in
  let domain = List.map c [ "a"; "b"; "c"; "d"; "p"; "q" ] in
  let rules =
    [
      rule ~conds:[ (c "c", var "Y") ] (c "b") (c "d");
      rule ~conds:[ (c "b", c "d") ] (c "a") (c "p");
      rule (c "a") (c "q");
    ]
  in
  let exported =
    match
      encode
        ~types:[ ("Y", "Val") ]
        (List.map (fun f -> (f, [], "Val")) [ "a"; "b"; "c"; "d"; "p"; "q" ])
        rules
    with
    | Ok out -> out
    | Error message -> failwith message
  in
  List.iter
    (fun (name, rs) ->
      let reducts = join_steps rs domain 3 (c "a") in
      check
        (name ^ ": feasible binder fork")
        (List.mem (c "p") reducts && List.mem (c "q") reducts);
      check
        (name ^ ": fork endpoints are distinct normal forms")
        (c "p" <> c "q"
        && join_steps rs domain 3 (c "p") = []
        && join_steps rs domain 3 (c "q") = []))
    [ ("source", rules); ("injection export", exported.rules) ]

(* The full signature and the slice must agree on subtyping before the
   exporter may claim to preserve the global analysis system. MFE's legacy
   List<Text edge depends on which operators the printed slice mentions. *)
let () =
  let slice = R.of_rules [ rule (app "bzero" []) (app "bone" []) ] in
  let text_rule = rule (app "cat" [ var "X"; var "Y" ]) (var "X") in
  let whole = R.of_rules (text_rule :: slice.rules) in
  let full_view = Rewrite.Sorted_view.of_system [] whole in
  let slice_view =
    Rewrite.Sorted_view.of_system ~sig_rules:whole.rules [] slice
  in
  check "fixture: full MFE has the List<Text edge"
    (List.mem ("List", "Text") full_view.emitted_subsorts);
  check "fixture: legacy slice omits the List<Text edge"
    (not (List.mem ("List", "Text") slice_view.emitted_subsorts));
  check "standalone slice with consistent ordering remains exportable"
    (Result.is_ok (E.of_system [] slice));
  check "external export rejects a lost global subsort edge"
    (match E.of_system ~sig_rules:whole.rules [] slice with
    | Error message -> Rewrite.Subproc.contains message "subsort"
    | Ok _ -> false)

let () = print_endline "test_sorted_confluence: all tests passed"

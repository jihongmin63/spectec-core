module R = Rewrite.Rewrite_system
module S = Rewrite.Sorted_certificate

let a s = R.App (s, [])
let app s xs = R.App (s, xs)
let v x = R.Var x
let rule ?(conds = []) lhs rhs = { R.lhs; rhs; conds; owise = false }
let guard x = app "isStuckHead" [ x ]

let base =
  R.of_rules
    [
      rule ~conds:[ (guard (a "producer"), a "false") ] (a "run") (a "true");
      rule (a "producer") (app "some" [ a "true" ]);
      rule (app "partial" [ a "true" ]) (a "true");
      rule (a "loop") (a "loop");
      rule (app "iter" [ a "nil" ]) (a "nil");
      rule
        (app "iter" [ app "cons" [ v "x"; v "xs" ] ])
        (app "cons" [ a "producer"; app "iter" [ v "xs" ] ]);
      rule
        ~conds:[ (a "producer", v "bound") ]
        (a "duplicate")
        (app "tuple" [ v "bound"; v "bound" ]);
      rule (a "numbers") (app "bd0" [ a "bone" ]);
      rule (a "declarations") (app "cons" [ a "false"; a "nil" ]);
    ]

let surface = Rewrite.Confluence_surface.prepare ~spec:[] base
let supplemented = surface.system
let ctx = S.create ~spec:[] ~system:supplemented

let find start finish =
  S.find ctx ~guide_digest:"head-guard"
    ~hints:(fun _ -> [])
    ~timeout:2. ~max_states:10000 ~start ~accept:(( = ) finish)

let () =
  let outcome = find (a "run") (a "true") in
  assert (outcome.certificate <> None);
  let cert = Option.get outcome.certificate in
  assert (
    S.check ctx ~guide_digest:"head-guard" ~start:(a "run") cert = Ok (a "true"));
  print_endline
    "constructor guard: successful computation has a checked witness"

let () =
  let succeeds t =
    let out = find (guard t) (a "false") in
    let c = Option.get out.certificate in
    assert (
      S.check ctx ~guide_digest:"head-guard" ~start:(guard t) c = Ok (a "false"))
  in
  succeeds (a "producer");
  succeeds (app "iter" [ app "cons" [ a "true"; a "nil" ] ]);
  succeeds (app "some" [ app "some" [ a "loop" ] ]);
  List.iter
    (fun t -> assert ((find (guard t) (a "false")).certificate = None))
    [ app "partial" [ a "false" ]; a "loop" ];
  assert (Result.is_error (S.check_value ctx (app "some" [ a "loop" ])));
  assert (Result.is_error (S.check_term ctx (guard (app "bd0" [ a "false" ]))));
  assert (Result.is_error (S.check_term ctx (guard (a "unknown"))));
  let target = app "cons" [ app "some" [ a "true" ]; a "nil" ] in
  let iter = app "iter" [ app "cons" [ a "false"; a "nil" ] ] in
  let cert = Option.get (find iter target).certificate in
  assert (S.check ctx ~guide_digest:"head-guard" ~start:iter cert = Ok target);
  assert (Result.is_ok (S.check_value ctx target));
  print_endline
    "constructor guard: failed match, loop, iteration, nested head and final \
     value distinguished"

let () =
  assert (
    List.filteri (fun i _ -> i < List.length base.rules) supplemented.rules
    = base.rules);
  List.iter2
    (fun x y -> assert (x == y))
    base.rules
    (List.filteri (fun i _ -> i < List.length base.rules) supplemented.rules);
  assert (
    (Rewrite.Confluence_surface.prepare ~spec:[] supplemented).system
    = supplemented);
  assert (
    List.for_all
      (fun (r : R.rule) -> r.rhs = a "false" && r.conds = [] && not r.owise)
      surface.additions);
  let slice root = R.slice supplemented ~roots:[ root ] in
  assert (
    List.for_all (fun r -> List.mem r (slice "run").rules) surface.additions);
  assert (
    not
      (List.exists
         (fun r -> R.defined_head r = Some "isStuckHead")
         (slice "partial").rules));
  let small = slice "duplicate" in
  assert (
    not
      (List.exists (fun r -> R.defined_head r = Some "isStuckHead") small.rules));
  let normalized =
    Rewrite.Confluence_surface.normalize surface
      ~strategy:Rewrite.Crc_surface.Inline_only small
  in
  assert (List.for_all (fun r -> List.mem r normalized.rules) surface.additions);
  let nctx = S.create ~spec:[] ~system:normalized in
  let out =
    S.find nctx ~guide_digest:"norm"
      ~hints:(fun _ -> [])
      ~timeout:2. ~max_states:10000 ~start:(a "duplicate")
      ~accept:(fun x -> Result.is_ok (S.check_value nctx x))
  in
  assert (out.certificate <> None);
  let c = Option.get out.certificate in
  assert (
    S.check nctx ~guide_digest:"norm" ~start:(a "duplicate") c
    = Ok c.proof.finish);
  let shadowed =
    R.of_rules (base.rules @ [ rule (app "some" [ v "x" ]) (a "true") ])
  in
  let shadowed = Rewrite.Confluence_surface.prepare ~spec:[] shadowed in
  assert (
    not
      (List.exists
         (fun (r : R.rule) ->
           match r.lhs with
           | R.App (_, [ R.App ("some", _) ]) -> true
           | _ -> false)
         shadowed.additions));
  print_endline
    "constructor guard: slicing, normalization and constructor declarations \
     checked"

let () =
  if Array.length Sys.argv = 3 && Sys.argv.(1) = "--check" then (
    let c = Result.get_ok (S.load Sys.argv.(2)) in
    assert (
      S.check ctx ~guide_digest:"head-guard" ~start:(a "run") c = Ok (a "true"));
    exit 0);
  let c = Option.get (find (a "run") (a "true")).certificate in
  let path = Filename.temp_file "confluence-head" ".cert" in
  S.save path c;
  assert (
    Sys.command
      (Filename.quote Sys.executable_name ^ " --check " ^ Filename.quote path)
    = 0);
  Sys.remove path;
  let pure = S.create ~spec:[] ~system:base in
  assert (
    Result.is_error (S.check pure ~guide_digest:"head-guard" ~start:(a "run") c));
  let bad =
    {
      c with
      signature =
        {
          c.signature with
          subsorts = ("BoolV", "BNatV") :: c.signature.subsorts;
        };
    }
  in
  assert (
    Result.is_error
      (S.check ctx ~guide_digest:"head-guard" ~start:(a "run") bad));
  let first = List.hd c.proof.steps in
  let bad =
    {
      c with
      proof = { c.proof with steps = [ { first with conditions = [] } ] };
    }
  in
  assert (
    Result.is_error
      (S.check ctx ~guide_digest:"head-guard" ~start:(a "run") bad));
  print_endline
    "constructor guard: independent replay and surface/sort/condition \
     tampering checked"

let () =
  let full =
    R.of_rules
      [
        rule (app "match_probe" [ a "true" ]) (a "true");
        rule
          ~conds:[ (app "match_probe" [ a "true" ], a "true") ]
          (a "small") (a "true");
        rule
          ~conds:[ (app "match_probe" [ a "nil" ], a "true") ]
          (a "wide") (a "false");
        rule (a "pair") (app "tuple" [ a "true"; a "false" ]);
        rule (a "triple") (app "tuple" [ a "true"; a "false"; a "nil" ]);
      ]
  in
  let c = Rewrite.Confluence_surface.prepare ~spec:[] full in
  List.iter
    (fun n ->
      assert (
        List.exists
          (fun (r : R.rule) ->
            match r.lhs with
            | R.App ("isStuckHead", [ R.App ("tuple", xs) ]) ->
                List.length xs = n
            | _ -> false)
          c.additions))
    [ 2; 3 ];
  let small = R.slice c.system ~roots:[ "small" ] in
  let ctx = S.create_slice ~spec:[] ~sig_rules:c.system.rules ~system:small in
  let sg = S.signature ctx in
  let view =
    Rewrite.To_mfe.analysis_signature ~sig_rules:c.system.rules
      ~prune_signature:true [] small
  in
  assert (List.sort compare sg.sorts = List.sort compare view.sorts);
  assert (List.sort compare sg.subsorts = List.sort compare view.subsorts);
  assert (sg.variables = view.variables);
  let ops =
    List.map
      (fun (o : S.operator) ->
        (o.symbol, (o.arguments, o.result), o.constructor))
      sg.operators
  in
  assert (List.sort compare ops = List.sort_uniq compare view.operators);
  let domain v =
    List.find_map
      (fun (s, (args, _), _) -> if s = "match_probe" then Some args else None)
      v.Rewrite.To_mfe.operators
  in
  assert (domain view = Some [ "Val" ]);
  assert (
    domain (Rewrite.To_mfe.analysis_signature ~prune_signature:true [] small)
    = Some [ "BoolV" ]);
  print_endline
    "constructor guard: tuple arities and full-system predicate domains \
     retained in CRC/sorted slice"

module S = Rewrite.Sorted_certificate
module R = Rewrite.Rewrite_system

let a s = R.App (s, [])
let app s xs = R.App (s, xs)
let v s = R.Var s
let rule ?(conds = []) lhs rhs = { R.lhs; rhs; conds; owise = false }
let zero = a "bzero"
let one = app "bd0" [ a "bone" ]

let rules =
  [
    rule
      ~conds:[ (app "g" [ v "n" ], app "bd0" [ v "x" ]) ]
      (app "f" [ v "n" ])
      (app "some" [ app "bd0" [ v "x" ] ]);
    rule ~conds:[ (app "not" [ a "false" ], a "true") ] (app "g" [ zero ]) one;
    rule (app "not" [ a "false" ]) (a "true");
    (* This term is declared, but is not a constructor merely by being ruleless. *)
    rule ~conds:[ (a "stuck", a "true") ] (a "unused") zero;
  ]

let ctx = S.create ~spec:[] ~system:{ R.vars = [ "n"; "x" ]; rules }
let start = app "f" [ zero ]
let target = app "some" [ one ]
let get_ok = function Ok x -> x | Error e -> failwith e
let rejected x = assert (Result.is_error x)

let () =
  if Array.length Sys.argv = 3 && Sys.argv.(1) = "--check" then (
    let cert = get_ok (S.load Sys.argv.(2)) in
    assert (S.check ctx ~guide_digest:"same-derivation" ~start cert = Ok target);
    print_endline "independent sorted process: passed";
    exit 0)

let emission_digests () =
  let sys = { R.vars = [ "n"; "x" ]; rules } in
  [
    Rewrite.To_mfe.module_of_system [] sys;
    Rewrite.To_mfe.module_of_system ~full_maude:false [] sys;
    Rewrite.To_mfe.module_of_system ~prune_signature:true [] sys;
    Rewrite.To_mfe.module_of_system [] (Rewrite.Crc_surface.crc_unravel sys);
  ]
  |> List.map (fun bytes -> Digest.to_hex (Digest.string bytes))

let () =
  if Array.length Sys.argv = 2 && Sys.argv.(1) = "--emit-digests" then (
    List.iter print_endline (emission_digests ());
    exit 0)

let () =
  let found =
    S.find ctx ~guide_digest:"same-derivation"
      ~hints:(fun _ -> [ 99; 0 ])
      ~timeout:2. ~max_states:10000 ~start ~accept:(( = ) target)
  in
  let cert =
    match found.certificate with
    | Some c -> c
    | None ->
        List.iter
          (fun (o : S.obligation) -> prerr_endline o.reason)
          found.obligations;
        failwith found.reason
  in
  assert (cert.proof.steps <> []);
  assert (S.check ctx ~guide_digest:"same-derivation" ~start cert = Ok target);
  let bytes = S.encode cert in
  let saved = get_ok (S.decode bytes) in
  assert (saved = cert);
  let path = Filename.temp_file "sorted-certificate" ".witness" in
  S.save path cert;
  let loaded = get_ok (S.load path) in
  assert (
    Sys.command
      (Filename.quote Sys.executable_name ^ " --check " ^ Filename.quote path)
    = 0);
  Sys.remove path;
  assert (S.check ctx ~guide_digest:"same-derivation" ~start loaded = Ok target);
  rejected (S.check ctx ~guide_digest:"other" ~start cert);
  rejected (S.check ctx ~guide_digest:"same-derivation" ~start:zero cert);
  rejected (S.check_term ctx (app "not" [ zero ]));
  rejected (S.check_term ctx (a "unknown"));
  rejected (S.check_term ctx (app "bd0" []));
  rejected (S.check_value ctx (a "stuck"));
  rejected (S.check_term ctx (a "chr"));
  let sig_bad =
    {
      cert with
      signature =
        {
          cert.signature with
          subsorts = ("BNatV", "BoolV") :: cert.signature.subsorts;
        };
    }
  in
  rejected (S.check ctx ~guide_digest:"same-derivation" ~start sig_bad);
  let first = List.hd cert.proof.steps in
  let alter step =
    {
      cert with
      proof = { cert.proof with steps = step :: List.tl cert.proof.steps };
    }
  in
  rejected
    (S.check ctx ~guide_digest:"same-derivation" ~start
       (alter { first with rule = 99 }));
  rejected
    (S.check ctx ~guide_digest:"same-derivation" ~start
       (alter
          {
            first with
            substitution = ("unrelated", zero) :: first.substitution;
          }));
  let join = List.hd first.conditions in
  assert (join.left.steps <> []);
  assert ((List.hd join.left.steps).conditions <> []);
  rejected
    (S.check ctx ~guide_digest:"same-derivation" ~start
       (alter
          {
            first with
            conditions =
              [ { join with left = { join.left with finish = a "false" } } ];
          }));
  rejected (S.decode (bytes ^ "garbage"));
  rejected (S.decode (String.sub bytes 0 (String.length bytes - 1)));
  let u =
    get_ok
      (Rewrite.Unravel.unconditional_rules { R.vars = [ "n"; "x" ]; rules })
  in
  let raw =
    Rewrite.Raw_guided.create ~rules:u.unconditional ~groups:u.provenance
      ~hints:(fun _ -> [])
  in
  let raw_result =
    Rewrite.Raw_guided.find raw ~timeout:2. ~max_states:10000 ~start
      ~accept:(( = ) target)
  in
  let w = Option.get raw_result.witness in
  assert (w.trace <> []);
  let engine = get_ok (Rewrite.Trs_run.create u.unconditional) in
  assert (Rewrite.Trs_run.replay engine ~start w.trace = Ok target);
  let raw_bytes = Rewrite.Trs_trace.encode ~rules:u.unconditional ~start w in
  let raw_document = get_ok (Rewrite.Trs_trace.decode raw_bytes) in
  assert (
    Rewrite.Trs_trace.replay ~rules:u.unconditional raw_document = Ok target);
  print_endline
    "test_sorted_certificate: saved/reloaded conditional dual witnesses passed"

let () =
  (* A genuine join requires both sides to rewrite forward. The raw directional
     consumer cannot use [right -> common] backwards to match [left]. *)
  let common = app "cons" [ a "true"; a "nil" ] in
  let start = app "joiner" [ app "some" [ a "true" ] ] in
  let rules =
    [
      rule
        ~conds:[ (a "left", a "right") ]
        (app "joiner" [ app "some" [ v "x" ] ])
        (a "true");
      rule (a "left") common;
      rule (a "right") common;
    ]
  in
  let system = { R.vars = [ "x" ]; rules } in
  let ctx = S.create ~spec:[] ~system in
  let result =
    S.find ctx ~guide_digest:"join"
      ~hints:(fun _ -> [])
      ~timeout:2. ~max_states:1000 ~start
      ~accept:(( = ) (a "true"))
  in
  let cert = Option.get result.certificate in
  let join = List.hd (List.hd cert.proof.steps).conditions in
  assert (join.left.steps <> [] && join.right.steps <> []);
  assert (
    S.check ctx ~guide_digest:"join" ~start (get_ok (S.decode (S.encode cert)))
    = Ok (a "true"));
  let raw = get_ok (Rewrite.Unravel.unconditional_rules system) in
  let e =
    Rewrite.Raw_guided.create ~rules:raw.unconditional ~groups:raw.provenance
      ~hints:(fun _ -> [])
  in
  assert (
    (Rewrite.Raw_guided.find e ~timeout:2. ~max_states:1000 ~start
       ~accept:(( = ) (a "true")))
      .witness = None);
  print_endline
    "test_sorted_certificate: genuine join/directional distinction passed"

let () =
  let start = app "blocked" [ app "some" [ zero ] ] in
  let subject = app "isStuckHead" [ a "$empty_typingContext" ] in
  let rules =
    [
      rule
        ~conds:[ (subject, a "false") ]
        (app "blocked" [ app "some" [ v "x" ] ])
        zero;
    ]
  in
  let ctx = S.create ~spec:[] ~system:{ R.vars = [ "x" ]; rules } in
  let result =
    S.find ctx ~guide_digest:"blocked"
      ~hints:(fun _ -> [])
      ~timeout:2. ~max_states:100 ~start ~accept:(( = ) zero)
  in
  assert (
    result.reason = "UNRESOLVED"
    && result.certificate = None && result.states < 5);
  assert (
    List.exists
      (fun (o : S.obligation) ->
        o.subject = subject
        && o.pattern = Some (a "false")
        && o.rule = Some 0 && o.condition = Some 0)
      result.obligations);
  rejected (S.check_value ctx subject);
  let rules = [ { (rule start zero) with owise = true } ] in
  let ctx = S.create ~spec:[] ~system:{ R.vars = []; rules } in
  let result =
    S.find ctx ~guide_digest:"owise"
      ~hints:(fun _ -> [])
      ~timeout:2. ~max_states:100 ~start ~accept:(( = ) zero)
  in
  assert (result.certificate = None);
  assert (
    List.exists
      (fun (o : S.obligation) -> o.reason = "UNSUPPORTED_OWISE")
      result.obligations);
  let limited =
    S.find ctx ~guide_digest:"limit"
      ~hints:(fun _ -> [])
      ~timeout:2. ~max_states:0 ~start ~accept:(( = ) zero)
  in
  assert (limited.reason = "STATE_LIMIT");
  print_endline
    "test_sorted_certificate: unresolved Analysis obligations passed"

let () =
  (* Captured from HEAD's original module_of_system before extracting shared
     signature preparation: default Analysis, direct execution, pruned, CRC. *)
  assert (
    emission_digests ()
    = [
        "497f9a338f48844c6fb7a960cdfdda92";
        "2cc2b34905e3559b9c9a39c4163bff24";
        "497f9a338f48844c6fb7a960cdfdda92";
        "f4b28cde7a6b218826c25c276ade5f37";
      ]);
  print_endline "test_sorted_certificate: original emitter bytes preserved"

let () =
  let rules =
    [
      rule
        ~conds:[ (app "not" [ v "x" ], a "true") ]
        (app "typed" [ v "x" ])
        (v "x");
      rule (app "not" [ a "false" ]) (a "true");
      rule (a "unusedNat") zero;
    ]
  in
  let typed_ctx = S.create ~spec:[] ~system:{ R.vars = [ "x" ]; rules } in
  let typed_start = app "typed" [ a "false" ] in
  let cert =
    Option.get
      (S.find typed_ctx ~guide_digest:"typed"
         ~hints:(fun _ -> [])
         ~timeout:2. ~max_states:100 ~start:typed_start
         ~accept:(( = ) (a "false")))
        .certificate
  in
  let bad = app "typed" [ zero ] in
  ignore (get_ok (S.check_term typed_ctx bad));
  let first = List.hd cert.proof.steps in
  let forged =
    {
      cert with
      proof =
        {
          cert.proof with
          start = bad;
          steps = [ { first with substitution = [ ("x", zero) ] } ];
        };
    }
  in
  assert (
    S.check typed_ctx ~guide_digest:"typed" ~start:bad forged
    = Error "VARIABLE_SORT: x");
  let nested = app "some" [ start ] in
  let nested_target = app "some" [ target ] in
  let cert =
    Option.get
      (S.find ctx ~guide_digest:"nested"
         ~hints:(fun _ -> [])
         ~timeout:2. ~max_states:1000 ~start:nested
         ~accept:(( = ) nested_target))
        .certificate
  in
  assert ((List.hd cert.proof.steps).position = [ 0 ]);
  assert (
    S.check ctx ~guide_digest:"nested" ~start:nested cert = Ok nested_target);
  let first = List.hd cert.proof.steps in
  rejected
    (S.check ctx ~guide_digest:"nested" ~start:nested
       {
         cert with
         proof =
           {
             cert.proof with
             steps = { first with position = [ 3 ] } :: List.tl cert.proof.steps;
           };
       });
  print_endline
    "test_sorted_certificate: variable subsorts and nested positions passed"

let () =
  let start = app "select" [ zero ] in
  let rules =
    [
      rule
        ~conds:
          [
            (app "choose" [ v "n" ], app "some" [ v "x" ]);
            (app "ok" [ v "x" ], a "true");
          ]
        (app "select" [ v "n" ])
        (app "some" [ v "x" ]);
      rule (app "choose" [ zero ]) (app "some" [ a "false" ]);
      rule (app "choose" [ zero ]) (app "some" [ a "true" ]);
      rule (app "ok" [ a "true" ]) (a "true");
    ]
  in
  let ctx = S.create ~spec:[] ~system:{ R.vars = [ "n"; "x" ]; rules } in
  let cert =
    Option.get
      (S.find ctx ~guide_digest:"rollback"
         ~hints:(fun _ -> [ 1; 2 ])
         ~timeout:2. ~max_states:1000 ~start
         ~accept:(( = ) (app "some" [ a "true" ])))
        .certificate
  in
  assert (
    S.check ctx ~guide_digest:"rollback" ~start cert
    = Ok (app "some" [ a "true" ]));
  let joined = List.hd (List.hd cert.proof.steps).conditions in
  assert ((List.hd joined.left.steps).rule = 2);
  print_endline "test_sorted_certificate: condition binding rollback passed"

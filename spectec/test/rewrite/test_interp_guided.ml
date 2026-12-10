module R = Rewrite.Rewrite_system
module G = Rewrite.Raw_guided
module T = Rewrite.Trs_run

let a x = R.App (x, [])
let app f xs = R.App (f, xs)
let v x = R.Var x

let group source_rule first_trs_rule rule_count condition_order =
  { Rewrite.Unravel.source_rule; first_trs_rule; rule_count; condition_order }

let () =
  (* A generated list operation can expose the consumer's constructor without
     first reducing the remainder of the list. No source-call hint names cat. *)
  let pending i = a ("pending" ^ string_of_int i) in
  let subject = app "cat" [ app "cons" [ a "item"; pending 0 ]; a "nil" ] in
  let rules =
    [
      (a "start", app "u" [ subject ]);
      (app "u" [ app "cons" [ a "item"; v "tail" ] ], a "ok");
      (app "cat" [ app "cons" [ v "h"; v "t" ]; v "ys" ],
       app "cons" [ v "h"; app "cat" [ v "t"; v "ys" ] ]);
    ]
    @ List.init 32 (fun i -> (pending i, pending (i + 1)))
  in
  let groups =
    group 0 0 2 [ 0 ]
    :: List.init 33 (fun i -> group (i + 1) (i + 2) 1 [])
  in
  List.iter
    (fun guided ->
      let engine = G.create ~rules ~groups ~hints:(fun _ -> []) in
      let engine =
        if not guided then engine
        else
          G.with_guidance engine
            {
              positions = (fun _ _ -> []);
              candidates = (fun _ _ -> []);
              condition = (fun scope ~producer:_ ~consumer:_ -> scope);
            }
      in
      let result =
        G.find engine ~timeout:1. ~max_states:8 ~start:(a "start")
          ~accept:(( = ) (a "ok"))
      in
      Printf.printf "generated root (guided=%b): %s\n%!" guided result.reason;
      let witness = Option.get result.witness in
      assert (witness.trace =
        [ { T.rule = 0; position = [] }; { T.rule = 2; position = [ 0 ] };
          { T.rule = 1; position = [] } ]);
      assert (T.replay (Result.get_ok (T.create rules)) ~start:(a "start") witness.trace
        = Ok (a "ok")))
    [ false; true ]

let () =
  (* An applicable unconditional root can be a dead end. The child alternative
     must remain available after that root has failed to reach the consumer. *)
  let rules =
    [ (app "f" [ a "a" ], a "dead"); (a "a", a "b");
      (app "f" [ a "b" ], a "ok") ]
  in
  let engine =
    G.create ~rules ~groups:(List.init 3 (fun i -> group i i 1 []))
      ~hints:(fun _ -> [])
  in
  let start = app "f" [ a "a" ] in
  let result =
    G.find engine ~timeout:1. ~max_states:100 ~start
      ~accept:(( = ) (a "ok"))
  in
  let witness = Option.get result.witness in
  assert (witness.trace =
    [ { T.rule = 1; position = [ 0 ] }; { T.rule = 2; position = [] } ]);
  assert (T.replay (Result.get_ok (T.create rules)) ~start witness.trace
    = Ok (a "ok"))

let () =
  (* Independent child steps have many permutations but only 256 endpoints.
     Exhausting a failed condition must still reach the next root candidate. *)
  let subject = app "pack" (List.init 8 (fun _ -> a "pending")) in
  let rules =
    [
      (a "start", app "u" [ subject ]);
      (app "u" [ a "true" ], a "wrong");
      (a "start", a "ok");
      (a "pending", a "false");
    ]
  in
  let engine =
    G.create ~rules
      ~groups:[ group 0 0 2 [ 0 ]; group 1 2 1 []; group 2 3 1 [] ]
      ~hints:(fun _ -> [])
  in
  let result =
    G.find engine ~timeout:5. ~max_states:10000 ~start:(a "start")
      ~accept:(( = ) (a "ok"))
  in
  Printf.printf "interleavings: %s, %d candidates\n%!" result.reason result.attempts;
  assert (result.witness <> None);
  assert (result.attempts < 5000);
  let w = Option.get result.witness in
  assert (w.trace = [ { T.rule = 2; position = [] } ]);
  assert (T.replay (Result.get_ok (T.create rules)) ~start:(a "start") w.trace = Ok (a "ok"))

let () =
  (* Complementary guards should try the Boolean outcome witnessed by actual
     rules first, without exhausting all interleavings of the other guard. *)
  let rec conjunction n =
    if n = 0 then a "true"
    else app "and" [ a "pending"; conjunction (n - 1) ]
  in
  let subject = conjunction 16 in
  let rules =
    [
      (a "start", app "ut" [ subject ]);
      (app "ut" [ a "true" ], a "wrong");
      (a "start", app "uf" [ subject ]);
      (app "uf" [ a "false" ], a "ok");
      (app "and" [ a "true"; v "x" ], v "x");
      (app "and" [ a "false"; v "x" ], a "false");
      (a "pending", a "false");
    ]
  in
  let engine =
    G.create ~rules
      ~groups:
        [ group 0 0 2 [ 0 ]; group 1 2 2 [ 0 ]; group 2 4 1 [];
          group 3 5 1 []; group 4 6 1 [] ]
      ~hints:(fun _ -> [])
  in
  let result =
    G.find engine ~timeout:5. ~max_states:1000 ~start:(a "start")
      ~accept:(( = ) (a "ok"))
  in
  Printf.printf "complementary guards: %s, %d candidates\n%!"
    result.reason result.attempts;
  assert (result.witness <> None);
  let w = Option.get result.witness in
  assert ((List.hd w.trace).rule = 2);
  assert (T.replay (Result.get_ok (T.create rules)) ~start:(a "start") w.trace = Ok (a "ok"))

let () =
  (* A failed final premise must roll back both the earlier binding and trace.
     The successful inner conditional is lifted through two condition slots. *)
  let rules =
    [
      (app "f" [], app "u0" [ app "g" [] ]);
      (app "u0" [ v "x" ], app "u1" [ app "ok" [ v "x" ]; v "x" ]);
      (app "u1" [ a "true"; v "x" ], v "x");
      (app "g" [], a "bad");
      (app "g" [], app "ug" [ app "h" [] ]);
      (app "ug" [ a "good" ], a "good");
      (app "h" [], a "good");
      (app "ok" [ a "good" ], a "true");
    ]
  in
  let groups =
    [
      group 0 0 3 [ 0; 1 ];
      group 1 3 1 [];
      group 2 4 2 [ 0 ];
      group 3 6 1 [];
      group 4 7 1 [];
    ]
  in
  let engine = G.create ~rules ~groups ~hints:(fun _ -> []) in
  let contexts = ref [] in
  let engine =
    G.with_guidance engine
      {
        positions = (fun _ _ -> []);
        candidates =
          (fun scope term ->
            contexts := scope :: !contexts;
            if term = a "f" then [ (0, Some 10) ]
            else if term = a "g" then [ (3, Some 20); (4, Some 21) ]
            else []);
        condition =
          (fun scope ~producer:_ ~consumer ->
            match scope with Some _ -> Some (100 + consumer) | None -> None);
      }
  in
  let result =
    G.find engine ~timeout:2. ~max_states:10000 ~start:(a "f")
      ~accept:(( = ) (a "good"))
  in
  let w = Option.get result.witness in
  assert (result.premise_scopes > 0 && result.subtrace_hits > 0);
  assert (List.mem (Some 102) !contexts);
  let replay = Result.get_ok (T.create rules) in
  assert (T.replay replay ~start:(a "f") w.trace = Ok (a "good"));
  assert (List.exists (fun (s : T.step) -> s.position = [ 0; 0 ]) w.trace);
  assert (List.for_all (fun (s : T.step) -> s.rule <> 3) w.trace);
  (* Consumer matches a defined head at zero steps; normalization would miss it. *)
  let rs =
    [
      (a "z", app "uz" [ a "p" ]); (app "uz" [ a "p" ], a "yes"); (a "p", a "no");
    ]
  in
  let g =
    G.create ~rules:rs
      ~groups:[ group 0 0 2 [ 0 ]; group 1 2 1 [] ]
      ~hints:(fun _ -> [])
  in
  let r =
    G.find g ~timeout:1. ~max_states:100 ~start:(a "z")
      ~accept:(( = ) (a "yes"))
  in
  assert (List.length (Option.get r.witness).trace = 2);
  (* Cache stores full paths, checked in the new invocation, never timeouts. *)
  let retry =
    G.find engine ~timeout:2. ~max_states:10000 ~start:(a "f")
      ~accept:(( = ) (a "good"))
  in
  assert (retry.cache_hits > 0);
  assert (
    T.replay replay ~start:(a "f") (Option.get retry.witness).trace
    = Ok (a "good"));
  let pars = Rewrite.Trs_trace.parse_term in
  let engine pairs counts =
    let rules =
      List.map
        (fun (a, b) -> (Result.get_ok (pars a), Result.get_ok (pars b)))
        pairs
    in
    let offset = ref 0 in
    let groups =
      List.mapi
        (fun i count ->
          let g = group i !offset count (List.init (count - 1) Fun.id) in
          offset := !offset + count;
          g)
        counts
    in
    (G.create ~rules ~groups ~hints:(fun _ -> [ 99 ]), rules)
  in
  let e, rs =
    engine
      [
        ("f", "u(g)");
        ("u(len(nil))", "ok");
        ("g", "len(nil)");
        ("len(nil)", "zero");
      ]
      [ 2; 1; 1 ]
  in
  let w =
    Option.get
      (G.find e ~timeout:1. ~max_states:100 ~start:(a "f")
         ~accept:(( = ) (a "ok")))
        .witness
  in
  assert (
    List.map (fun (s : T.step) -> (s.rule, s.position)) w.trace
    = [ (0, []); (2, [ 0 ]); (1, []) ]);
  let replay = Result.get_ok (T.create rs) in
  assert (
    Result.is_error
      (T.replay replay ~start:(a "f") [ { T.rule = 99; position = [] } ]));
  assert (
    Result.is_error
      (T.replay replay ~start:(a "f") [ { T.rule = 0; position = [ 0 ] } ]));
  let e, _ =
    engine [ ("f", "u(a)"); ("u(b)", "ok"); ("a", "c"); ("b", "c") ] [ 2; 1; 1 ]
  in
  assert (
    (G.find e ~timeout:1. ~max_states:100 ~start:(a "f")
       ~accept:(( = ) (a "ok")))
      .witness = None);
  let e, _ = engine [ ("f", "g"); ("g", "ok") ] [ 1; 1 ] in
  assert (
    (G.find e ~timeout:1. ~max_states:1 ~start:(a "f") ~accept:(( = ) (a "ok")))
      .reason = "STATE_LIMIT");
  assert (
    Option.is_some
      (G.find e ~timeout:1. ~max_states:100 ~start:(a "f")
         ~accept:(( = ) (a "ok")))
        .witness);
  let module C = Rewrite.Witness_codec in
  let strange = R.App ("tuple", [ R.Var "(x, y)' \000\n\t\"\\"; a "ok" ]) in
  let bytes = C.encode (C.term strange) in
  assert (Result.bind (C.decode bytes) C.to_term = Ok strange);
  assert (Result.is_error (C.decode (bytes ^ "x")));
  assert (
    Result.is_error (C.decode (String.sub bytes 0 (String.length bytes - 1))));
  print_endline "test_interp_guided: passed"

let () =
  (* A successful proof for one gensym state must not be reused at another. *)
  let zero = a "zero" in
  let one = app "succ" [ zero ] in
  let two = app "succ" [ one ] in
  let start seed = app "fresh" [ seed ] in
  let result seed next = app "tuple" [ app "name" [ seed ]; next ] in
  let rules =
    [ (start zero, result zero one); (start one, result one two) ]
  in
  let engine =
    G.create ~rules ~groups:[ group 0 0 1 []; group 1 1 1 [] ]
      ~hints:(fun _ -> [])
  in
  let run seed next =
    G.find engine ~timeout:1. ~max_states:100 ~start:(start seed)
      ~accept:(( = ) (result seed next))
  in
  let first = run zero one in
  assert (first.witness <> None && first.cache_hits = 0);
  let second = run one two in
  assert (second.witness <> None && second.cache_hits = 0);
  let replay = Result.get_ok (T.create rules) in
  assert (
    T.replay replay ~start:(start one) (Option.get second.witness).trace
    = Ok (result one two));
  let repeated = run zero one in
  assert (repeated.cache_hits > 0);
  assert (
    T.replay replay ~start:(start zero) (Option.get repeated.witness).trace
    = Ok (result zero one));
  print_endline "test_interp_guided: proof cache preserves raw gensym state"

let () =
  (* The left child can keep reducing forever. The recorded right-child
     subtrace reaches the consumer without normalizing that left child. *)
  let loop = app "loop" [ a "zero" ] in
  let subject = app "pair" [ loop; a "task" ] in
  let rules =
    [
      (a "start", app "u" [ subject ]);
      (app "u" [ app "pair" [ loop; a "ok" ] ], a "yes");
      (app "loop" [ v "x" ], app "loop" [ app "s" [ v "x" ] ]);
      (a "task", a "ok");
    ]
  in
  let groups = [ group 0 0 2 [ 0 ]; group 1 2 1 []; group 2 3 1 [] ] in
  let engine () = G.create ~rules ~groups ~hints:(fun _ -> []) in
  let find engine =
    G.find engine ~timeout:2. ~max_states:100 ~start:(a "start")
      ~accept:(( = ) (a "yes"))
  in
  assert ((find (engine ())).reason = "STATE_LIMIT");
  let guided =
    G.with_guidance (engine ())
      {
        positions =
          (fun _ term -> if term = subject then [ ([ 1 ], 42) ] else []);
        candidates =
          (fun _ term -> if term = a "task" then [ (3, Some 42) ] else []);
        condition = (fun scope ~producer:_ ~consumer:_ -> scope);
      }
  in
  let result = find guided in
  let proof = Option.get result.witness in
  assert (result.position_hints = 1);
  assert (
    List.map (fun (s : T.step) -> (s.rule, s.position)) proof.trace
    = [ (0, []); (3, [ 0; 1 ]); (1, []) ]);
  assert (
    T.replay (Result.get_ok (T.create rules)) ~start:(a "start") proof.trace
    = Ok (a "yes"));
  print_endline
    "test_interp_guided: recorded nested position bypasses divergent sibling \
     with exact replay"

let () =
  let loop = app "loop" [ a "zero" ] in
  let pair x = app "pair" [ loop; x ] in
  let rules =
    [
      (a "start", pair (a "f"));
      (a "f", a "g");
      (a "g", a "ok");
      (app "loop" [ v "x" ], app "loop" [ app "s" [ v "x" ] ]);
    ]
  in
  let engine =
    G.create ~rules
      ~groups:(List.init 4 (fun i -> group i i 1 []))
      ~hints:(fun _ -> [])
  in
  let engine =
    G.with_guidance engine
      {
        candidates =
          (fun _ term ->
            if term = a "start" then [ (0, Some 0) ]
            else if term = a "f" then [ (1, Some 10) ]
            else if term = a "g" then [ (2, Some 11) ]
            else []);
        condition = (fun scope ~producer:_ ~consumer:_ -> scope);
        positions =
          (fun scope term ->
            if scope = Some 0 && term = pair (a "f") then [ ([ 1 ], 10) ]
            else if scope = Some 10 && term = pair (a "g") then [ ([ 1 ], 11) ]
            else []);
      }
  in
  let result =
    G.find engine ~timeout:2. ~max_states:100 ~start:(a "start")
      ~accept:(( = ) (pair (a "ok")))
  in
  let proof = Option.get result.witness in
  assert (
    List.map (fun (s : T.step) -> (s.rule, s.position)) proof.trace
    = [ (0, []); (1, [ 1 ]); (2, [ 1 ]) ]);
  assert (
    T.replay (Result.get_ok (T.create rules)) ~start:(a "start") proof.trace
    = Ok (pair (a "ok")));
  print_endline
    "test_interp_guided: nested producer scope survives its RHS continuation"

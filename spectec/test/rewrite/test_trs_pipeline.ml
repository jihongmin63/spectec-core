module R = Rewrite.Rewrite_system
module T = Rewrite.Trs_run
module V = Lang.Il.Value

let check msg yes = if not yes then failwith msg
let ok = function Ok x -> x | Error _ -> failwith "unexpected error"

let spec source =
  let parsed =
    Spectec.parse_spec_source { filename = "<trs-test>"; contents = source }
  in
  match Result.bind parsed Spectec.elaborate_and_algorithmize with
  | Ok il -> il
  | Error e ->
      failwith
        (Spectec.Diagnostic.Render.render_bag
           ~ansi:Spectec.Diagnostic.Ansi.plain
           (Spectec.Error.to_diagnostics e))

module Target = struct
  let builtins = []
  let opaque_types = []
  let with_state f = f ()
  let is_impure_func _ = false
  let is_impure_rel _ = false
  let state_version = ref 0
end

let run compiled rel values =
  let start = T.start_app compiled.Rewrite.spec compiled.system rel values in
  let slice = R.slice compiled.system ~roots:(R.heads_of_term start) in
  let problem = Rewrite.Termination.prepare slice |> ok in
  let engine = T.create problem.input.rules |> ok in
  let result = T.search ~timeout:2. ~max_states:10000 engine ~start in
  check "small spec fully searched" (result.completion = T.Complete);
  let forms =
    List.filter
      (fun (w : T.witness) -> not (T.has_defined engine w.term))
      result.normal_forms
  in
  List.map
    (fun (w : T.witness) ->
      (* Replay only the rules supplied to the prover, without runner supplements. *)
      check "proof rules reproduce witness"
        (T.replay (T.create problem.input.rules |> ok) ~start w.trace
        = Ok w.term);
      try
        Rewrite.Of_maude.values_of_term compiled.spec ~rel
          ~system:compiled.system w.term
      with Rewrite.Of_maude.Parse_error msg ->
        Printf.eprintf "decode witness (%s): %s\n" msg (R.string_of_term w.term);
        raise (Rewrite.Of_maude.Parse_error msg))
    forms

let () =
  let encode = Rewrite.To_maude.value_encoder ~scalars:Structural [] in
  let shared = V.text "shared input" in
  let values =
    List.init 200 (fun _ -> shared)
    |> List.fold_left
         (fun (tail, values) v ->
           let tail = v :: tail in
           ( tail,
             V.list
               Common.Annotated.(Lang.Il.Typ.text $ Common.Location.Unknown)
               tail
             :: values ))
         ([], [])
    |> snd
  in
  let terms = List.map encode values in
  let module C = Rewrite.Witness_codec in
  List.iter
    (fun terms ->
      check "direct term codec retains exact byte format"
        (C.encode_terms terms = C.encode (C.List (List.map C.term terms))))
    [ []; [ R.Var "x:?\000λ"; R.App ("f,:()", []) ]; terms ];
  List.iter2
    (fun value term ->
      check "shared encoder preserves exact ground term"
        (term = Rewrite.To_maude.encode_value ~scalars:Structural [] value))
    values terms;
  (match terms with
  | R.App ("cons", [ _; tail ]) :: next :: _ ->
      check "successive inputs share their encoded list tail" (tail == next)
  | _ -> failwith "encoded list shape");
  let nat = V.nat (Bigint.of_int 3) in
  check "shared encoder retains scalar distinction"
    (encode nat <> encode (V.int (Bigint.of_int 3)));
  let boxes = spec "syntax box = _N nat | _I int" in
  let encode_box = Rewrite.To_maude.value_encoder ~scalars:Structural boxes in
  let box name =
    V.Make.case (Lang.Il.Typ.var "box" [])
      [
        Lang.Il.Mixfix.Atom
          Common.Annotated.(Lang.Xl.Atom.tag name $ Common.Location.Unknown);
        Lang.Il.Mixfix.Arg nat;
      ]
  in
  let n = encode_box (box "N") and i = encode_box (box "I") in
  match (n, i) with
  | R.App (_, [ natural ]), R.App (_, [ R.App ("int_pos", [ integer ]) ]) ->
      check "shared value respects expected field type" (natural = integer)
  | _ -> failwith "field coercion lost during memoized encoding"

let () =
  let source =
    {|
var n : nat
relation Pair : nat |- nat text
  hint(input %0)
rule Pair : n |- $(n + 1) ""
relation Predicate : |- nat
  hint(input %0)
rule Predicate : |- n
|}
  in
  let il = spec source in
  let compiled = Rewrite.compile ~target:Rewrite.Analysis il in
  let args = [ V.nat (Bigint.of_int 2) ] in
  let interp =
    Interp.with_target_state
      (module Target)
      (fun state ->
        let ctx = Interp.context_of_il_spec state il |> ok in
        Interp.eval_rel ctx ~rel:"Pair" ~values:args |> ok)
  in
  let results = run compiled "Pair" args in
  check "multi output matches real interpreter"
    (List.length results = 1 && Lang.Il.Eq.eq_values (List.hd results) interp);
  check "zero outputs decode success" (run compiled "Predicate" args = [ [] ]);
  let fresh =
    spec
      {|
builtin dec $fresh_typeId : text
relation Fresh : nat |- text nat
  hint(input %0)
rule Fresh : nat |- $fresh_typeId 7
|}
    |> Rewrite.compile ~target:Rewrite.Analysis
  in
  let fresh_start = T.start_app fresh.spec fresh.system "Fresh" args in
  let problem =
    Rewrite.Termination.prepare (R.slice fresh.system ~roots:[ "Fresh" ]) |> ok
  in
  check "seed is supplied"
    (match fresh_start with
    | R.App ("Fresh", [ _; R.App ("cons", _) ]) -> true
    | _ -> false);
  check "minimal gensym proof slice has no cat rules (known witness)"
    (not
       (List.exists
          (function R.App ("cat", _), _ -> true | _ -> false)
          problem.input.rules));
  let engine = T.create problem.input.rules |> ok in
  let result =
    T.search ~timeout:2. ~max_states:1000 engine ~start:fresh_start
  in
  check "missing proof rule remains observable"
    (result.completion = T.Complete && result.normal_forms <> []);
  List.iter
    (fun (w : T.witness) ->
      check "gensym witness replay"
        (T.replay engine ~start:fresh_start w.trace = Ok w.term);
      check "missing cat is not hidden by decoder"
        (try
           ignore
             (Rewrite.Of_maude.values_of_term fresh.spec ~rel:"Fresh"
                ~system:fresh.system w.term);
           false
         with Rewrite.Of_maude.Parse_error _ -> true))
    result.normal_forms;
  (* Test the decoder independently of the missing proof rule, with literal
     completed values; this is not an execution or extra rewrite rule. *)
  let enc v = Rewrite.To_maude.encode_value ~scalars:Structural fresh.spec v in
  let name = enc (V.text "FRESH'") in
  let completed =
    R.App
      ( "tuple",
        [ R.App ("tuple", [ name; enc (V.nat (Bigint.of_int 7)) ]); name ] )
  in
  let values =
    Rewrite.Of_maude.values_of_term fresh.spec ~rel:"Fresh" ~system:fresh.system
      completed
  in
  check "gensym state separate from multi-output tuple"
    (Lang.Il.Eq.eq_values
       (Rewrite.Of_maude.canonicalize values)
       (Rewrite.Of_maude.canonicalize
          [ V.text "FRESH__0"; V.nat (Bigint.of_int 7) ]));
  let native_values =
    Rewrite.Of_maude.values_of_result fresh.spec ~rel:"Fresh"
      ~system:fresh.system
      "tuple(tuple(txt(\"FRESH'\"),nat(7)),txt(\"FRESH'\"))"
  in
  check "native decoder shares nested tuple behavior"
    (Lang.Il.Eq.eq_values native_values values);
  check "native outputless relation"
    (Rewrite.Of_maude.values_of_result compiled.spec ~rel:"Predicate"
       ~system:compiled.system "bool(true)"
    = []);
  check "predicate false is not a successful empty output"
    (try
       ignore
         (Rewrite.Of_maude.values_of_term compiled.spec ~rel:"Predicate"
            ~system:compiled.system
            (R.App ("false", [])));
       false
     with Rewrite.Of_maude.Parse_error _ -> true);
  let failed =
    try
      ignore
        (Rewrite.Of_maude.values_of_term compiled.spec ~rel:"Pair"
           ~system:compiled.system
           (R.App ("unknown", [])));
      false
    with Rewrite.Of_maude.Parse_error _ -> true
  in
  check "decode error explicit" failed;
  (match Sys.getenv_opt "SPECTEC_TRS_MAUDE_TEST" with
  | None -> ()
  | Some maude_bin ->
      List.iter
        (fun (target, name) ->
          let compiled = Rewrite.compile ~target il in
          let result =
            match target with
            | Rewrite.Analysis ->
                Rewrite.Maude_run.run_direct ~maude_bin ~timeout:5
                  ~module_text:
                    (Rewrite.To_mfe.module_of_system ~full_maude:false
                       compiled.spec compiled.system)
                  ~start:
                    (Rewrite.To_mfe.start_app compiled.spec compiled.system
                       "Pair" args)
                  ()
            | Rewrite.Execution ->
                Rewrite.Maude_run.run ~maude_bin ~timeout:5
                  ~module_text:
                    (Rewrite.To_maude.module_of_system compiled.spec
                       compiled.system)
                  ~start:
                    (Rewrite.To_maude.meta_start_app compiled.spec
                       compiled.system "Pair"
                       (List.map
                          (Rewrite.To_maude.meta_term_of_value compiled.spec)
                          args))
                  ()
          in
          match result with
          | Rewrite.Maude_run.Reduced term ->
              let values =
                Rewrite.Of_maude.values_of_result compiled.spec ~rel:"Pair"
                  ~system:compiled.system term
              in
              check
                (name ^ " real Maude regression")
                (Lang.Il.Eq.eq_values values interp);
              Printf.printf "maude-regression: %s MATCH\n" name
          | result -> failwith (Rewrite.Maude_run.string_of_result result))
        [ (Rewrite.Execution, "native"); (Rewrite.Analysis, "structural") ]);
  print_endline "test_trs_pipeline: all tests passed"

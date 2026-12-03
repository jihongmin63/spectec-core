module R = Rewrite.Rewrite_system
module P = Rewrite.Provenance
module D = Instrumentation.Success_derivation
module T = Rewrite.Trs_run
module G = Derivation_guide
module V = Lang.Il.Value

module Target = struct
  let builtins = []
  let opaque_types = []
  let is_impure_func _ = false
  let is_impure_rel _ = false
  let state_version = ref 0
  let with_state f = f ()
end

let ok = function Ok x -> x | Error _ -> failwith "fixture failed"
let nat n = V.nat (Bigint.of_int n)

let run ?(construct = true) file rel inputs =
  let spec =
    Spectec.parse_spec_files [ file ]
    |> ok |> Spectec.elaborate_and_algorithmize |> ok
  in
  let expected, record =
    D.with_record ~spec (fun () ->
        Interp.with_target_state
          (module Target)
          (fun state ->
            let ctx = Interp.context_of_il_spec state spec |> ok in
            Interp.eval_rel ctx ~rel ~values:inputs |> ok))
  in
  let (compiled, start, problem, groups, indices, proof_ids), _, journal =
    P.capture spec (fun () ->
        let compiled = Rewrite.compile ~target:Analysis spec in
        let start = T.start_app compiled.spec compiled.system rel inputs in
        let sliced = R.slice compiled.system ~roots:(R.heads_of_term start) in
        let problem = Rewrite.Termination.prepare sliced |> ok in
        let proof = Rewrite.Termination.proof_surface sliced in
        let groups =
          (Rewrite.Unravel.unconditional_rules proof |> ok).provenance
        in
        let indices =
          List.mapi (fun i r -> (i, r)) compiled.system.rules
          |> List.filter (fun (_, r) -> List.exists (( == ) r) sliced.rules)
          |> List.map fst |> Array.of_list
        in
        ( (compiled, start, problem, groups, indices, P.output_ids proof),
          compiled.system ))
  in
  let guide =
    G.create ~source:spec ~compiled ~journal ~slice_indices:indices ~groups
      ~proof_ids record
  in
  let encoded = G.encode guide in
  let guide = G.decode encoded in
  assert (G.encode guide = encoded);
  if not construct then (
    let doc = Yojson.Safe.from_string encoded in
    let scopes = Yojson.Safe.Util.(member "scopes" doc |> to_list) in
    assert (
      List.exists
        (fun s ->
          Yojson.Safe.Util.(member "kind" s |> to_string) = "iteration"
          && Yojson.Safe.Util.(member "index" s |> to_int) = 0)
        scopes);
    assert (
      List.exists
        (fun s ->
          List.length Yojson.Safe.Util.(member "iterations" s |> to_list) >= 2)
        scopes);
    G.statistics guide)
  else
    let engine =
      Rewrite.Raw_guided.create ~rules:problem.input.rules ~groups
        ~hints:(G.hints guide `Raw)
      |> fun e -> Rewrite.Raw_guided.with_guidance e (G.guidance guide)
    in
    let replay = T.create problem.input.rules |> ok in
    let r =
      Rewrite.Raw_guided.find engine ~timeout:5. ~max_states:100000 ~start
        ~accept:(fun t ->
          (not (T.has_defined replay t))
          &&
          try
            let values =
              Rewrite.Of_maude.values_of_term compiled.spec
                ~system:compiled.system ~rel t
            in
            Lang.Il.Eq.eq_values values expected
          with Rewrite.Of_maude.Parse_error _ -> false)
    in
    if r.witness = None then (
      Printf.eprintf "%s: %s %d visited %d subtrace\n%s\n%!" rel r.reason
        r.visited r.subtrace_hits
        (Yojson.Safe.to_string (G.statistics guide));
      List.iter
        (fun (o : Rewrite.Raw_guided.obligation) ->
          Printf.eprintf "%d/%d: %s -> %s\n%!" o.producer o.consumer
            (R.string_of_term o.subject)
            (R.string_of_term o.pattern))
        r.obligations);
    let w = Option.get r.witness in
    assert (T.replay replay ~start w.trace = Ok w.term);
    assert (r.subtrace_hits > 0);
    if rel = "Add_each" then assert (r.position_hints > 0);
    G.statistics guide

let () =
  let open Common.Annotated in
  let typ = Lang.Il.Typ.nat $ Common.Location.Unknown in
  let nats ns = V.list typ (List.map nat ns) in
  let lists ns =
    V.list (Lang.Il.Typ.list typ $ Common.Location.Unknown) (List.map nats ns)
  in
  ignore
    (run ~construct:false "../interp/relation/iteration.spectec" "Add_nested"
       [ lists [ [ 1 ]; []; [ 2; 3 ] ]; lists [ [ 10 ]; []; [ 20; 30 ] ] ]);
  let stats =
    run "../interp/relation/iteration.spectec" "Add_each"
      [ nats [ 1; 2; 3 ]; nats [ 10; 20; 30 ] ]
  in
  assert (Yojson.Safe.Util.(member "iteration_hits" stats |> to_int) > 0);
  let stats =
    run "../interp/relation/success_derivation.spectec" "Rollback" [ nat 2 ]
  in
  assert (Yojson.Safe.Util.(member "cache_origins" stats |> to_int) > 0);
  ignore
    (run "../interp/relation/success_derivation.spectec" "Arguments" [ nat 2 ]);
  print_endline
    "test_derivation_guide: nested/empty scope indices preserved; iteration, \
     cache and specialization paths replayed"

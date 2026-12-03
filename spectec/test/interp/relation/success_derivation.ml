module D = Instrumentation.Success_derivation
module H = Harness
module V = Lang.Il.Value

let check condition message = if not condition then failwith message
let nat n = V.nat (Bigint.of_int n)
let spec = lazy (H.compile_file "success_derivation.spectec")

let eval spec relation args =
  Interp.with_target_state
    (module H.Pure_target)
    (fun state ->
      Result.bind (Interp.context_of_il_spec state spec.H.spec_al) (fun ctx ->
          Interp.eval_rel ctx ~rel:relation ~values:args))

let rollback () =
  let spec = Lazy.force spec in
  let plain = eval spec "Rollback" [ nat 2 ] in
  let observed, record =
    D.with_record ~spec:spec.spec_al (fun () -> eval spec "Rollback" [ nat 2 ])
  in
  (match (plain, observed) with
  | Ok plain, Ok observed ->
      check (List.equal V.eq plain observed) "observer changed the result"
  | _ -> failwith "rollback fixture failed");
  let calls =
    List.filter
      (fun (n : D.node) -> match n.kind with D.Call _ -> true | _ -> false)
      record.nodes
  in
  check
    (List.length calls = 3)
    "missing successful child call archive or cache hit";
  let child_calls =
    List.filter
      (fun (n : D.node) ->
        match n.kind with
        | D.Call { callee = Function "child"; _ } -> true
        | _ -> false)
      calls
  in
  (match child_calls with
  | [ original; hit ] -> (
      check ((not original.cached) && hit.cached) "cache hit was not recorded";
      match hit.cache_reference with
      | Some reference ->
          check
            (reference.call_id = original.node_id
            && reference.session = record.session)
            "cache entry does not reference its actual successful call"
      | None -> failwith "cache hit has no derivation reference")
  | _ -> failwith "unexpected child calls");
  let candidates =
    List.filter
      (fun (n : D.node) ->
        match n.kind with
        | D.Candidate _ -> (
            match n.source with Some s -> s.definition = 1 | None -> false)
        | _ -> false)
      record.nodes
  in
  (match candidates with
  | [ failed; passed ] ->
      check
        (failed.outcome = Failure && failed.children = [])
        "failed candidate committed its derivation";
      check (passed.outcome = Success) "successful candidate was not committed";
      check
        (Option.map (fun (s : D.source) -> s.candidate) failed.source
        = Some (Some 0))
        "anonymous first candidate lost ordinal";
      check
        (Option.map (fun (s : D.source) -> s.candidate) passed.source
        = Some (Some 1))
        "anonymous second candidate lost ordinal";
      check
        (not
           (List.exists
              (fun (b : D.binding) -> b.id.it = "y")
              passed.before.values))
        "failed binding leaked into next candidate"
  | _ -> failwith "missing anonymous candidates");
  check (not (D.enabled ())) "observer remained active after evaluation"

let iterations () =
  let spec = H.compile_file "iteration.spectec" in
  let ( $ ) = Common.Annotated.( $ ) in
  let typ = Lang.Il.Typ.nat $ Common.Location.Unknown in
  let nats ns = V.list typ (List.map nat ns) in
  let lists ns =
    V.list (Lang.Il.Typ.list typ $ Common.Location.Unknown) (List.map nats ns)
  in
  let result, record =
    D.with_record ~spec:spec.spec_al (fun () ->
        eval spec "Add_nested"
          [ lists [ [ 1 ]; []; [ 2; 3 ] ]; lists [ [ 10 ]; []; [ 20; 30 ] ] ])
  in
  (match result with
  | Ok [ output ] ->
      check
        (V.eq output (lists [ [ 11 ]; []; [ 22; 33 ] ]))
        "nested iteration result changed"
  | _ -> failwith "nested iteration failed");
  let groups =
    List.filter
      (fun (n : D.node) ->
        match n.kind with D.Iteration _ -> true | _ -> false)
      record.nodes
  in
  check
    (List.exists
       (fun (n : D.node) ->
         match n.kind with D.Iteration { count = 0; _ } -> true | _ -> false)
       groups)
    "zero-iteration group omitted";
  check
    (List.for_all (fun (n : D.node) -> n.source <> None) groups)
    "iteration group lost structural source path";
  check
    (List.exists
       (fun (n : D.node) ->
         List.exists (fun (b : D.binding) -> b.iters <> []) n.before.values)
       record.nodes)
    "iteration binding dimensions omitted";
  let by_id id = List.find (fun (n : D.node) -> n.node_id = id) record.nodes in
  let rec element_depth (n : D.node) =
    (match n.kind with D.Element _ -> 1 | _ -> 0)
    + match n.parent with None -> 0 | Some id -> element_depth (by_id id)
  in
  check
    (List.exists (fun n -> element_depth n >= 2) record.nodes)
    "nested element indices omitted";
  let binding_elements =
    List.filter
      (fun (n : D.node) ->
        match (n.kind, n.parent) with
        | D.Element _, Some parent -> (
            match (by_id parent).parent with
            | Some owner -> (
                match (by_id owner).kind with D.Binding _ -> true | _ -> false)
            | None -> false)
        | _ -> false)
      record.nodes
  in
  check (binding_elements <> [])
    "fixture did not exercise list binding elements";
  List.iter
    (fun (n : D.node) ->
      let children =
        List.filter_map
          (fun id ->
            let c = by_id id in
            match c.kind with D.Binding _ -> Some c | _ -> None)
          n.children
      in
      let last = List.hd (List.rev children) in
      check (n.after = last.after)
        "binder iteration element lost output bindings")
    binding_elements

let sentinel = Failure "successful derivation exception sentinel"

module Effect_target : Interp.Target.S = struct
  include H.Pure_target

  let state_version = ref 0

  let with_state f =
    let saved = !state_version in
    state_version := 0;
    Fun.protect ~finally:(fun () -> state_version := saved) f

  let builtins =
    [
      ( "fresh",
        Interp.Builtins.Define.T0.a1 Interp.Builtins.Arg.nat (fun ~at:_ _ ->
            incr state_version;
            Ok (nat !state_version)) );
      ( "explode",
        Interp.Builtins.Define.T0.a1 Interp.Builtins.Arg.nat (fun ~at:_ _ ->
            raise sentinel) );
    ]
end

let eval_effect spec relation =
  Interp.with_target_state
    (module Effect_target)
    (fun state ->
      Result.bind (Interp.context_of_il_spec state spec.H.spec_al) (fun ctx ->
          Interp.eval_rel ctx ~rel:relation ~values:[ nat 0 ]))

let effects () =
  let spec = Lazy.force spec in
  let plain = eval_effect spec "Effects" in
  let observed, record =
    D.with_record ~spec:spec.spec_al (fun () -> eval_effect spec "Effects")
  in
  List.iter
    (function
      | Ok [ value ] ->
          check
            (V.eq value (nat 2))
            "fresh state was rolled back or observer changed state"
      | _ -> failwith "fresh fixture failed")
    [ plain; observed ];
  let calls =
    List.filter
      (fun (n : D.node) ->
        match n.kind with
        | D.Call { callee = Function "fresh"; _ } -> true
        | _ -> false)
      record.nodes
  in
  (match calls with
  | [ first; second ] ->
      check
        (first.state_before = 0 && first.state_after = 1
       && second.state_before = 1 && second.state_after = 2)
        "persistent fresh state versions were lost";
      check
        ((not first.cached) && not second.cached)
        "effectful guarded call was incorrectly cached"
  | _ -> failwith "fresh calls omitted");
  let collector = D.create ~spec:spec.spec_al in
  (match D.with_session collector (fun () -> eval_effect spec "Explodes") with
  | exception exn ->
      check (exn == sentinel) "observer replaced the original exception"
  | _ -> failwith "expected original builtin exception");
  let record = D.record collector in
  check
    (match record.exit with D.Exception _ -> true | _ -> false)
    "exception exit not recorded";
  check
    (List.exists
       (fun (n : D.node) ->
         match (n.kind, n.outcome) with
         | D.Call _, D.Exception _ -> true
         | _ -> false)
       record.nodes)
    "exception call frame not closed";
  check (not (D.enabled ())) "observer leaked after exception";
  let _, caught =
    D.with_result_record ~spec:spec.spec_al (fun () ->
        try
          ignore (eval_effect spec "Explodes");
          Ok ()
        with Failure _ -> Error "caught")
  in
  check
    (match caught.exit with D.Exception _ -> true | _ -> false)
    "caught evaluator exception was relabelled as ordinary failure";
  ignore (eval spec "Rollback" [ nat 2 ])

let arguments () =
  let spec = Lazy.force spec in
  let result, record =
    D.with_record ~spec:spec.spec_al (fun () -> eval spec "Arguments" [ nat 3 ])
  in
  (match result with
  | Ok [ value ] ->
      check (V.eq value (nat 1)) "function argument result changed"
  | _ -> failwith "argument fixture failed");
  check
    (List.exists
       (fun (n : D.node) ->
         match n.kind with
         | D.Call
             {
               callee = Function "keep";
               targs = [ { it = Lang.Il.NumT `NatT; _ } ];
               _;
             } ->
             true
         | _ -> false)
       record.nodes)
    "resolved type arguments omitted";
  check
    (List.exists
       (fun (n : D.node) ->
         match n.kind with
         | D.Call
             {
               callee = Function "apply";
               inputs = { it = Lang.Il.FuncV id; _ } :: _;
               _;
             } ->
             id.it = "one"
         | _ -> false)
       record.nodes)
    "actual function argument omitted";
  check
    (List.exists
       (fun (n : D.node) ->
         List.exists
           (fun ((id : Lang.Il.id), source) -> id.it = "f" && source <> None)
           n.after.functions)
       record.nodes)
    "function argument definition identity omitted"

let warm_context () =
  let spec = Lazy.force spec in
  Interp.with_target_state
    (module H.Pure_target)
    (fun state ->
      let ctx =
        match Interp.context_of_il_spec state spec.spec_al with
        | Ok ctx -> ctx
        | Error _ -> failwith "context setup failed"
      in
      let result, record =
        D.with_record ~spec:spec.spec_al (fun () ->
            Interp.eval_rel ctx ~rel:"Rollback" ~values:[ nat 2 ])
      in
      (match result with
      | Ok _ -> ()
      | Error _ -> failwith "warm context failed");
      check
        (List.for_all
           (fun (n : D.node) ->
             match n.kind with D.Call _ -> n.source <> None | _ -> true)
           record.nodes)
        "context constructed before observer lost function source";
      let _, hit =
        D.with_record ~spec:spec.spec_al (fun () ->
            Interp.eval_rel ctx ~rel:"Rollback" ~values:[ nat 2 ])
      in
      match hit.nodes with
      | [ { cached = true; cache_reference = Some reference; _ } ] ->
          check
            (reference.session = record.session
            && List.exists
                 (fun (n : D.node) -> n.node_id = reference.call_id)
                 record.nodes)
            "warm cache reference was invented instead of preserving actual \
             entry origin"
      | _ -> failwith "warm root cache hit omitted")

let event_compatibility () =
  let spec = Lazy.force spec in
  let args = [ nat 2 ] in
  let collect observed =
    let events = ref [] in
    let module Handler = struct
      let static_dependencies = []
      let init ~spec:_ = ()
      let handle ev = events := ev :: !events
      let handle_value = None
      let finish () = ()
    end in
    let config : Instrumentation.Handler.Config.t =
      {
        name = "success-compatibility";
        modes = [ `IL ];
        handler = (module Handler);
        output = Instrumentation.Output.stdout;
      }
    in
    let f () =
      Instrumentation.with_instrumentation [ config ]
        (Instrumentation.Static.IlSpec spec.spec_al) (fun () ->
          eval spec "Rollback" args)
    in
    ignore (if observed then fst (D.with_record ~spec:spec.spec_al f) else f ());
    List.rev !events
  in
  check
    (collect false = collect true)
    "detailed observer changed legacy event stream"

let bounded_archive () =
  let spec = Lazy.force spec in
  let collector =
    D.create_with_limit ~spec:spec.spec_al ~max_failed_diagnostics:0
  in
  ignore (D.with_session collector (fun () -> eval spec "Rollback" [ nat 2 ]));
  let record = D.record collector in
  check
    (record.discarded_nodes > 0)
    "failed candidate retained its entire event journal";
  check
    (D.validate record = Ok ())
    "bounded archive has dangling call/parent/cache references";
  let calls =
    List.filter
      (fun (n : D.node) ->
        match n.kind with
        | D.Call { callee = Function "child"; _ } -> true
        | _ -> false)
      record.nodes
  in
  check
    (List.length calls = 2)
    "archive compaction discarded cached successful subproof";
  (match record.roots with
  | root :: _ ->
      check
        (Result.is_error
           (D.validate
              {
                record with
                nodes =
                  List.filter
                    (fun (n : D.node) -> n.node_id <> root)
                    record.nodes;
              }))
        "missing root accepted";
      check
        (Result.is_error
           (D.validate
              { record with nodes = List.hd record.nodes :: record.nodes }))
        "duplicate node ID accepted"
  | [] -> failwith "no successful root");
  let result, failed =
    D.with_result_record ~spec:spec.spec_al (fun () -> Error "parse failure")
  in
  check
    (result = Error "parse failure"
    && failed.exit = D.Failure && failed.roots = [])
    "pre-evaluation failure reported successful execution"

let shared_syntax () =
  let spec = Lazy.force spec in
  let spec_al =
    List.map
      (fun (d : Lang.Al.def) ->
        match d.it with
        | DecD ({ defid; clauses = [ c ]; _ } as def) when defid.it = "child" ->
            let body =
              match c.it.body.it with
              | BinE (op, typ, left, _) ->
                  {
                    c.it.body with
                    it = Lang.Il.Expression.BinE (op, typ, left, left);
                  }
              | _ -> failwith "child fixture is not an addition"
            in
            {
              d with
              it =
                Lang.Al.DecD
                  { def with clauses = [ { c with it = { c.it with body } } ] };
            }
        | _ -> d)
      spec.spec_al
  in
  let spec = { spec with H.spec_al } in
  let _, record =
    D.with_record ~spec:spec_al (fun () -> eval spec "Rollback" [ nat 2 ])
  in
  let paths =
    List.filter_map
      (fun (n : D.node) ->
        match (n.kind, n.source) with
        | D.Expression { it = VarE id; _ }, Some source
          when id.it = "x" && source.definition = 0 ->
            Some source.path
        | _ -> None)
      record.nodes
  in
  check
    (List.mem [ "body"; "child"; "0" ] paths
    && List.mem [ "body"; "child"; "1" ] paths)
    "shared expression occurrences lost distinct structural paths";
  let spec = H.compile_file "determinism.spectec" in
  let spec_al =
    List.map
      (fun (d : Lang.Al.def) ->
        match d.it with
        | RelD ({ relid; rules = first :: _; _ } as def)
          when relid.it = "Unnamed" ->
            { d with it = Lang.Al.RelD { def with rules = [ first; first ] } }
        | _ -> d)
      spec.spec_al
  in
  let _, record =
    D.with_record ~spec:spec_al (fun () ->
        Interp.with_target_state
          (module H.Pure_target)
          (fun state ->
            Result.bind
              (Interp.context_of_il_spec ~check_determinism:true state spec_al)
              (fun ctx -> Interp.eval_rel ctx ~rel:"Unnamed" ~values:[ nat 2 ])))
  in
  let ordinals =
    List.filter_map
      (fun (n : D.node) ->
        match (n.kind, n.source) with
        | D.Candidate _, Some source -> source.candidate
        | _ -> None)
      record.nodes
  in
  check
    (ordinals = [ 0; 1 ])
    "physically shared anonymous candidates lost stable ordinals"

let warm_shared_function () =
  let spec = Lazy.force spec in
  let child =
    List.find_map
      (fun (d : Lang.Al.def) ->
        match d.it with
        | DecD { defid; clauses; _ } when defid.it = "child" -> Some clauses
        | _ -> None)
      spec.spec_al
    |> Option.get
  in
  let spec_al =
    List.map
      (fun (d : Lang.Al.def) ->
        match d.it with
        | DecD ({ defid; _ } as f) when defid.it = "one" ->
            { d with it = Lang.Al.DecD { f with clauses = child } }
        | _ -> d)
      spec.spec_al
  in
  let expected =
    List.find_map
      (fun (i, (d : Lang.Al.def)) ->
        match d.it with
        | DecD { defid; _ } when defid.it = "child" -> Some i
        | _ -> None)
      (List.mapi (fun i d -> (i, d)) spec_al)
    |> Option.get
  in
  Interp.with_target_state
    (module H.Pure_target)
    (fun state ->
      let ctx = Result.get_ok (Interp.context_of_il_spec state spec_al) in
      let _, record =
        D.with_record ~spec:spec_al (fun () ->
            Interp.eval_rel ctx ~rel:"Rollback" ~values:[ nat 2 ])
      in
      List.iter
        (fun (n : D.node) ->
          match n.kind with
          | D.Call { callee = Function "child"; _ } ->
              check
                (Option.map (fun (s : D.source) -> s.definition) n.source
                = Some expected)
                "shared clause attributed global child call to another function"
          | _ -> ())
        record.nodes)

let run () =
  rollback ();
  iterations ();
  effects ();
  arguments ();
  warm_context ();
  event_compatibility ();
  bounded_archive ();
  shared_syntax ();
  warm_shared_function ()

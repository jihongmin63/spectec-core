(* Experimental, auditable pipeline. The verifier never invokes the interpreter. *)
module R = Rewrite.Rewrite_system
module T = Rewrite.Trs_run
module Trace = Rewrite.Trs_trace
module S = Rewrite.Sorted_certificate
module U = Rewrite.Unravel
module P = Rewrite.Provenance
module D = Instrumentation.Success_derivation
module C = Rewrite.Witness_codec
module V = Lang.Il.Value
module J = Yojson.Safe.Util

let ok = function Ok x -> x | Error e -> failwith e
let audit = function Ok x -> x | Error es -> failwith (String.concat "; " es)
let ensure label yes = if not yes then failwith label

let spectec_ok = function
  | Ok x -> x
  | Error e ->
      failwith
        (Spectec.Diagnostic.Render.render_bag
           ~ansi:Spectec.Diagnostic.Ansi.plain
           (Spectec.Error.to_diagnostics e))

let read path =
  let ch = open_in_bin path in
  Fun.protect
    ~finally:(fun () -> close_in ch)
    (fun () -> really_input_string ch (in_channel_length ch))

let write path text =
  let ch =
    open_out_gen [ Open_wronly; Open_creat; Open_excl; Open_binary ] 0o644 path
  in
  Fun.protect
    ~finally:(fun () -> close_out ch)
    (fun () -> output_string ch text)

let json path j = write path (Yojson.Safe.pretty_to_string j ^ "\n")
let get out name = read (Filename.concat out name)
let save out name text = write (Filename.concat out name) text
let save_json out name j = json (Filename.concat out name) j
let str s = `String s
let int i = `Int i
let secs x = `Float x

let rec sorted_length (p : S.proof) =
  List.fold_left
    (fun count (s : S.step) ->
      count + 1
      + List.fold_left
          (fun count (j : S.join) ->
            count + sorted_length j.left + sorted_length j.right)
          0 s.conditions)
    0 p.steps

let digest s = Digest.to_hex (Digest.string s)
let file_digest p = Digest.to_hex (Digest.file p)

let timed f =
  let started = Unix.gettimeofday () in
  let v = f () in
  (v, Unix.gettimeofday () -. started)

let stage_report out name phase =
  let stat = Gc.quick_stat () in
  let now = Unix.gettimeofday () in
  let kst = Unix.gmtime (now +. (9. *. 3600.)) in
  save_json out
    ("stage-" ^ name ^ "-" ^ phase ^ ".json")
    (`Assoc
       [
         ("phase", str phase);
         ("unix_time", secs now);
         ( "time_kst",
           str
             (Printf.sprintf "%04d-%02d-%02dT%02d:%02d:%02d+09:00"
                (kst.tm_year + 1900) (kst.tm_mon + 1) kst.tm_mday kst.tm_hour
                kst.tm_min kst.tm_sec) );
         ("heap_words", int stat.heap_words);
         ("allocated_bytes", secs (Gc.allocated_bytes ()));
       ])

let timed_stage out name f =
  stage_report out name "start";
  let result = timed f in
  stage_report out name "end";
  result

let equal a b =
  Lang.Il.Eq.eq_values
    (Rewrite.Of_maude.canonicalize a)
    (Rewrite.Of_maude.canonicalize b)

let rec jt = function
  | R.Var x -> `List [ str "var"; str x ]
  | R.App (f, args) -> `List [ str "app"; str f; `List (List.map jt args) ]

let term_text t = C.encode (C.term t)
let term_load s = C.decode s |> ok |> C.to_term |> ok
let location at = Common.Location.to_string at

let source (s : P.source) =
  `Assoc
    [
      ("definition", int s.definition);
      ("candidate", match s.candidate with Some i -> int i | None -> `Null);
      ("path", `List (List.map str s.path));
      ("name", str s.name);
      ("location", str (location s.at));
    ]

let rule_json (r : R.rule) =
  `Assoc
    [
      ("lhs", jt r.lhs);
      ("rhs", jt r.rhs);
      ( "conditions",
        `List (List.map (fun (l, r) -> `List [ jt l; jt r ]) r.conds) );
      ("owise", `Bool r.owise);
    ]

let journal_line (n : P.node) =
  `Assoc
    [
      ("id", int n.id);
      ("stage", str n.stage);
      ("parents", `List (List.map int n.parents));
      ("sources", `List (List.map source n.sources));
      ( "substitutions",
        `List (List.map (fun (k, v) -> `List [ str k; str v ]) n.substitutions)
      );
      ( "recipes",
        `List
          (List.map
             (fun (tag, path, ts) ->
               `List
                 [ str tag; `List (List.map str path); `List (List.map jt ts) ])
             n.recipes) );
      ("rule", match n.rule with None -> `Null | Some r -> rule_json r);
    ]

let toy_source =
  {|var n : nat
relation Pair : nat |- nat text
  hint(input %0)
rule Pair : n |- $(n + 1) ""
|}

module Toy_target = struct
  let builtins = []
  let opaque_types = []
  let with_state f = f ()
  let is_impure_func _ = false
  let is_impure_rel _ = false
  let state_version = ref 0
end

type config = {
  kind : string;
  p4 : string;
  include_dir : string;
  specs : string list;
  rel : string;
  confluence : bool;
}

let config_json c =
  `Assoc
    [
      ("confluence", `Bool c.confluence);
      ("kind", str c.kind);
      ("p4", str c.p4);
      ("include", str c.include_dir);
      ("specs", `List (List.map str c.specs));
      ("relation", str c.rel);
    ]

let config_of_json j =
  {
    confluence =
      (match J.member "confluence" j with `Null -> false | x -> J.to_bool x);
    kind = J.(member "kind" j |> to_string);
    p4 = J.(member "p4" j |> to_string);
    include_dir = J.(member "include" j |> to_string);
    specs = J.(member "specs" j |> to_list |> List.map to_string);
    rel = J.(member "relation" j |> to_string);
  }

let base c =
  let spec = Rewrite_cli.Common.load_spec c.specs |> spectec_ok in
  let inputs =
    if c.kind = "toy" then [ V.nat (Bigint.of_int 2) ]
    else
      let frontend = Rewrite_cli.P4_frontend.get () |> spectec_ok in
      [ frontend.parse ~includes:[ c.include_dir ] c.p4 |> spectec_ok ]
  in
  (spec, inputs)

type prepared = {
  config : config;
  compiled : Rewrite.compilation;
  start : R.term;
  sliced : R.t;
  proof_sliced : R.t;
  problem : Rewrite.Termination.problem;
  groups : U.rule_origin list;
  indices : int array;
  inputs : Lang.Il.value list;
  spec : Lang.Al.spec;
}

let assemble config spec inputs compiled =
  let start =
    T.start_app compiled.Rewrite.spec compiled.system config.rel inputs
  in
  let sliced = R.slice compiled.system ~roots:(R.heads_of_term start) in
  let problem = Rewrite.Termination.prepare sliced |> ok in
  let proof_sliced = Rewrite.Termination.proof_surface sliced in
  let unravel = U.unconditional_rules proof_sliced |> ok in
  ensure "exact raw rules changed" (unravel.unconditional = problem.input.rules);
  let remaining = ref sliced.rules and indices = ref [] in
  List.iteri
    (fun i r ->
      match !remaining with
      | x :: xs when x == r ->
          remaining := xs;
          indices := i :: !indices
      | _ -> ())
    compiled.system.rules;
  ensure "slice lost rule occurrence identity" (!remaining = []);
  {
    config;
    compiled;
    start;
    sliced;
    proof_sliced;
    problem;
    groups = unravel.provenance;
    indices = Array.of_list (List.rev !indices);
    inputs;
    spec;
  }

let regenerate out =
  let config =
    config_of_json (Yojson.Safe.from_string (get out "config.json"))
  in
  let spec, inputs = base config in
  assemble config spec inputs (Rewrite.compile ~target:Analysis spec)

let sorted_context p =
  if p.config.confluence then
    let full =
      (Rewrite.Confluence_surface.prepare ~spec:p.compiled.spec
         p.compiled.system)
        .system
    in
    let slice = R.slice full ~roots:(R.heads_of_term p.start) in
    S.create_slice ~spec:p.compiled.spec ~sig_rules:full.rules ~system:slice
  else S.create ~spec:p.compiled.spec ~system:p.compiled.system

let sorted_contract ctx =
  let sg = S.signature ctx in
  `Assoc
    [
      ("rules_digest", str (S.rules_digest ctx));
      ("signature_digest", str (S.signature_digest ctx));
      ("sorts", `List (List.map str sg.sorts));
      ( "subsorts",
        `List (List.map (fun (a, b) -> `List [ str a; str b ]) sg.subsorts) );
      ( "operators",
        `List
          (List.map
             (fun (o : S.operator) ->
               `List
                 [
                   str o.symbol;
                   `List (List.map str o.arguments);
                   str o.result;
                   `Bool o.constructor;
                 ])
             sg.operators) );
      ( "variables",
        `List
          (List.map
             (fun vs ->
               `List (List.map (fun (v, s) -> `List [ str v; str s ]) vs))
             sg.variables) );
    ]

let sorted_target c =
  if c.confluence then "confluence constructor-head CTRS"
  else "pure Analysis CTRS"

let input_identity c =
  `List
    (List.map
       (fun path -> `List [ str path; str (file_digest path) ])
       (c.specs @ if c.kind = "p4" then [ c.p4 ] else []))

let include_identity c =
  let rec files dir =
    Sys.readdir dir |> Array.to_list |> List.sort String.compare
    |> List.concat_map (fun name ->
           let p = Filename.concat dir name in
           if Sys.is_directory p then files p else [ p ])
  in
  if c.kind <> "p4" then `List []
  else
    `List
      (List.map
         (fun path -> `List [ str path; str (file_digest path) ])
         (files c.include_dir))

let collection_settings =
  `Assoc
    [
      ("interpreter", str "AL via Interp_mode.Il");
      ("fresh_target_state", `Bool true);
      ("fresh_value_ids", `Bool true);
      ( "cache",
        str "fresh per context; target impurity and state-version policy" );
      ("check_determinism", `Bool false);
      ("canonicalize_intermediate", `Bool false);
    ]

let observed ~out p =
  let collector = D.create ~spec:p.spec in
  try
    if p.config.kind = "toy" then
      let interp_ok = function
        | Ok x -> x
        | Error _ -> failwith "toy interpreter error"
      in
      let values =
        D.with_session collector (fun () ->
            Interp.with_target_state
              (module Toy_target)
              (fun state ->
                let ctx = Interp.context_of_il_spec state p.spec |> interp_ok in
                Interp.eval_rel ctx ~rel:p.config.rel ~values:p.inputs
                |> interp_ok))
      in
      (values, D.record collector)
    else
      let frontend = Rewrite_cli.P4_frontend.get () |> spectec_ok in
      let values, record =
        frontend.typecheck_observed ~collector ~spec_al:p.spec
          ~includes:[ p.config.include_dir ] p.config.p4
      in
      (spectec_ok values, record)
  with exn ->
    (match Success_archive.encode (D.record collector) with
    | Ok text -> save out "derivation-partial.json" text
    | Error errors ->
        save_json out "derivation-partial-error.json"
          (`List (List.map str errors)));
    raise exn

let raw_constructor p =
  let module MS = Rewrite.Maude_sorts in
  let sigs, _ =
    MS.recover ~rules:p.compiled.system.rules Structural p.compiled.spec
      (MS.type_env p.compiled.spec)
  in
  let defined = R.defined_heads p.compiled.system in
  let pairs =
    MS.builtin_ctor_arities Structural
    @ MS.ctor_arities sigs p.compiled.spec
    @ MS.symbol_arities Structural p.compiled.system.rules
  in
  let ctors = Hashtbl.create 2048 in
  let ctor = MS.ctor_attr Structural p.compiled.spec ~defined in
  List.iter
    (fun (f, n) -> if ctor f <> "" then Hashtbl.replace ctors (f, n) ())
    pairs;
  let memo = Hashtbl.create 16384 in
  let rec check t =
    match Hashtbl.find_opt memo t with
    | Some b -> b
    | None ->
        let b =
          match t with
          | R.Var _ -> false
          | R.App (f, args) ->
              Hashtbl.mem ctors (f, List.length args) && List.for_all check args
        in
        Hashtbl.add memo t b;
        b
  in
  check

let archive out p =
  let meta = Yojson.Safe.from_string (get out "manifest.json") in
  ensure "sorted target changed"
    (J.member "sorted_target" meta = str (sorted_target p.config));
  ensure "input/spec content changed"
    (J.member "inputs" meta = input_identity p.config);
  ensure "include content changed"
    (J.member "includes" meta = include_identity p.config);
  ensure "collection settings changed"
    (J.member "collection_settings" meta = collection_settings);
  List.iter
    (function
      | `List [ `String name; `String expected ] ->
          ensure "invalid artifact filename" (Filename.basename name = name);
          ensure
            ("artifact digest changed: " ^ name)
            (file_digest (Filename.concat out name) = expected)
      | _ -> failwith "manifest file row")
    J.(member "files" meta |> to_list);
  ensure "reencoded start differs" (term_load (get out "start.term") = p.start);
  ensure "exact prepared rules differ"
    (get out "rules.tsv" = Trace.rules_text p.problem.input.rules);
  ensure "exact prepared TPDB differs"
    (get out "proof.trs" = p.problem.input.tpdb);
  let archive =
    Success_archive.load (Filename.concat out "derivation.json") |> audit
  in
  Success_archive.check archive |> audit;
  let expected_digest = (D.record (D.create ~spec:p.spec)).spec_digest in
  ensure "record spec differs from regenerated spec"
    (Success_archive.spec_digest archive = expected_digest);
  let calls = Success_archive.root_calls archive |> audit in
  let outputs =
    match
      List.filter
        (fun (_, callee, inputs, _) ->
          callee = D.Relation p.config.rel
          && Lang.Il.Eq.eq_values inputs p.inputs)
        calls
    with
    | [ (_, _, _, outputs) ] -> outputs
    | _ -> failwith "record root differs from parsed input/relation"
  in
  (archive, outputs)

let decode p term =
  Rewrite.Of_maude.values_of_term p.compiled.spec ~rel:p.config.rel
    ~system:p.compiled.system term

let export ?(stream = true) out config =
  let begun = Unix.gettimeofday () in
  ensure "fresh export directory required" (not (Sys.file_exists out));
  Unix.mkdir out 0o755;
  let config =
    if config.kind = "toy" then (
      save out "toy.spectec" toy_source;
      { config with specs = [ Filename.concat out "toy.spectec" ] })
    else config
  in
  save_json out "config.json" (config_json config);
  let (spec, inputs), load_s = timed_stage out "load" (fun () -> base config) in
  let (compiled, compile_s, p, prepare_s, sorted_ids, proof_ids), _, journal =
    P.capture spec (fun () ->
        let compiled, compile_s =
          timed_stage out "compile" (fun () ->
              Rewrite.compile ~target:Analysis spec)
        in
        let sorted_ids = P.output_ids compiled.system in
        let p, prepare_s =
          timed_stage out "prepare" (fun () ->
              assemble config spec inputs compiled)
        in
        let proof_ids = P.output_ids p.proof_sliced in
        ( (compiled, compile_s, p, prepare_s, sorted_ids, proof_ids),
          compiled.system ))
  in
  let journal = { journal with P.outputs = sorted_ids } in
  let (expected, record), collect_s =
    timed_stage out "collect" (fun () -> observed ~out p)
  in
  save_json out "record-stats.json"
    (`Assoc
       [
         ("nodes", int (List.length record.nodes));
         ("discarded_nodes", int record.discarded_nodes);
       ]);
  D.validate record |> audit;
  ensure "interpreter record did not finish successfully"
    (record.exit = D.Success);
  let guide, serialize_s =
    timed_stage out "serialize-guide" (fun () ->
        let guide, _ =
          timed_stage out "guide" (fun () ->
              Derivation_guide.create
                ~progress:(fun phase ->
                  stage_report out ("guide-" ^ phase) "start")
                ~source:spec ~compiled ~journal ~slice_indices:p.indices
                ~groups:p.groups ~proof_ids record)
        in
        let _, _ = timed_stage out "guide-release" Gc.full_major in
        let (), _ =
          timed_stage out "archive" (fun () ->
              let progress phase =
                stage_report out ("archive-" ^ phase) "start"
              in
              if stream then
                Success_archive.save ~progress
                  (Filename.concat out "derivation.json")
                  record
                |> audit
              else
                save out "derivation.json"
                  (Success_archive.encode ~progress record |> audit))
        in
        (* Release the audit's parsed JSON/value graph before export. All
           phase-boundary collection remains inside serialize_guide_s. *)
        let _, _ = timed_stage out "archive-release" Gc.full_major in
        guide)
  in
  let (), guide_write_s =
    timed_stage out "guide-write" (fun () ->
        save out "guide.json" (Derivation_guide.encode guide))
  in
  save out "start.term" (term_text p.start);
  save out "rules.tsv" (Trace.rules_text p.problem.input.rules);
  save out "proof.trs" p.problem.input.tpdb;
  save out "interpreter.txt"
    (String.concat "\n" (List.map Lang.Il.Print.string_of_value expected) ^ "\n");
  let _, provenance_s =
    timed_stage out "provenance" (fun () ->
        let ch = open_out_bin (Filename.concat out "provenance.jsonl") in
        Fun.protect
          ~finally:(fun () -> close_out ch)
          (fun () ->
            Array.iter
              (fun n ->
                Yojson.Safe.to_channel ch (journal_line n);
                output_char ch '\n')
              journal.nodes))
  in
  save_json out "origins.json"
    (`Assoc
       [
         ("outputs", `List (List.map int journal.outputs));
         ("proof_outputs", `List (List.map int proof_ids));
         ("slice_indices", `List (Array.to_list (Array.map int p.indices)));
         ( "raw_groups",
           `List
             (List.map
                (fun (g : U.rule_origin) ->
                  `Assoc
                    [
                      ("source_rule", int g.source_rule);
                      ("first", int g.first_trs_rule);
                      ("count", int g.rule_count);
                      ("condition_order", `List (List.map int g.condition_order));
                    ])
                p.groups) );
       ]);
  let files =
    [
      "config.json";
      "derivation.json";
      "guide.json";
      "start.term";
      "rules.tsv";
      "proof.trs";
      "provenance.jsonl";
      "origins.json";
    ]
  in
  save_json out "manifest.json"
    (`Assoc
       [
         ("version", int 1);
         ("sorted_target", str (sorted_target config));
         ("raw_target", str "Termination.prepare(analysis slice).input.rules");
         ("inputs", input_identity config);
         ("includes", include_identity config);
         ("collection_settings", collection_settings);
         ( "files",
           `List
             (List.map
                (fun name ->
                  `List
                    [ str name; str (file_digest (Filename.concat out name)) ])
                files) );
       ]);
  let stamp name =
    J.(
      Yojson.Safe.from_file (Filename.concat out ("stage-" ^ name ^ ".json"))
      |> member "unix_time" |> to_float)
  in
  let duration name = stamp (name ^ "-end") -. stamp (name ^ "-start") in
  let archive_phases =
    [ "write-record"; "hash"; "write-json" ]
    @ (if stream then [ "write-release" ] else [])
    @ [ "decode"; "check" ]
  in
  let rec phase_times = function
    | [] -> []
    | phase :: rest ->
        let until =
          match rest with
          | next :: _ -> stamp ("archive-" ^ next ^ "-start")
          | [] -> stamp "archive-end"
        in
        ( "archive_" ^ phase ^ "_s",
          secs (until -. stamp ("archive-" ^ phase ^ "-start")) )
        :: phase_times rest
  in
  let phase_seconds =
    ("guide_build_s", secs (duration "guide"))
    :: ("archive_total_s", secs (duration "archive"))
    :: phase_times archive_phases
  in
  let report =
    `Assoc
      [
        ("status", str "COLLECTED");
        ("load_s", secs load_s);
        ("compile_s", secs compile_s);
        ("prepare_s", secs prepare_s);
        ("collect_s", secs collect_s);
        ("serialize_guide_s", secs serialize_s);
        ("archive_io", str (if stream then "stream" else "buffered"));
        ("phase_seconds", `Assoc phase_seconds);
        ("guide_write_s", secs guide_write_s);
        ("provenance_s", secs provenance_s);
        ("total_s", secs (Unix.gettimeofday () -. begun));
        ("nodes", int (List.length record.nodes));
        ("discarded_nodes", int record.discarded_nodes);
        ("slice_rules", int (List.length p.sliced.rules));
        ("raw_rules", int (List.length p.problem.input.rules));
        ("raw_digest", str (digest (Trace.rules_text p.problem.input.rules)));
        ("guide", Derivation_guide.statistics guide);
      ]
  in
  save_json out "export.json" report;
  print_endline (Yojson.Safe.to_string report)

let raw_obligation p guide (o : Rewrite.Raw_guided.obligation) =
  let group =
    List.find_opt
      (fun (g : U.rule_origin) -> o.producer = g.first_trs_rule)
      p.groups
  in
  let calls = Derivation_guide.calls_for_rule guide `Raw o.producer in
  `Assoc
    ([
       ( "scope",
         Option.fold ~none:`Null
           ~some:(Derivation_guide.scope_json guide)
           o.scope );
       ("producer", int o.producer);
       ("consumer", int o.consumer);
       ("helper", jt o.helper);
       ("source_call_ids", `List (List.map int calls));
       ( "source_mapping",
         str
           (if calls = [] then
              "GENERATED_OR_UNMAPPED: follow origins/provenance parents"
            else "RECORDED_CALL") );
       ("subject", jt o.subject);
       ("pattern", jt o.pattern);
       ("ground", `Bool (R.vars_of_term o.subject = []));
     ]
    @
    match group with
    | None -> []
    | Some g ->
        [
          ("analysis_rule", int p.indices.(g.source_rule));
          ( "analysis_condition",
            int (List.nth g.condition_order (o.consumer - o.producer - 1)) );
        ])

let save_frontier result guide (r : Rewrite.Raw_guided.result) =
  if r.witness = None then
    save_json result "raw-frontier.json"
      (`Assoc
         [
           ("reason", str r.reason);
           ("term", jt r.frontier);
           ( "scope",
             Option.fold ~none:`Null
               ~some:(Derivation_guide.scope_json guide)
               r.frontier_scope );
           ( "meaning",
             str "last visited local ground term, not a resumable full frontier"
           );
         ])

let construct out result budget mode =
  let guided = mode <> "off" in
  ensure "fresh construction directory required" (not (Sys.file_exists result));
  Unix.mkdir result 0o755;
  let (p, (arch, expected)), setup_s =
    timed (fun () ->
        let p = regenerate out in
        (p, archive out p))
  in
  let guide = Derivation_guide.decode (get out "guide.json") in
  let hint target t =
    if not guided then []
    else
      let ids = Derivation_guide.hints guide target t in
      if target = `Sorted && p.config.confluence then
        List.filter_map
          (fun id ->
            let found = ref None in
            Array.iteri
              (fun i full -> if full = id then found := Some i)
              p.indices;
            !found)
          ids
      else ids
  in
  let sorted, signature_s = timed (fun () -> sorted_context p) in
  save_json result "sorted-contract.json" (sorted_contract sorted);
  let so, sorted_s =
    timed (fun () ->
        S.find sorted ~guide_digest:(Success_archive.digest arch)
          ~hints:(hint `Sorted) ~timeout:budget ~max_states:500000
          ~start:p.start ~accept:(fun term ->
            Result.is_ok (S.check_value sorted term)))
  in
  let sorted_status =
    match so.certificate with
    | None -> so.reason
    | Some cert ->
        S.save (Filename.concat result "sorted.cert") cert;
        if equal (decode p cert.proof.finish) expected then "MATCH_FOUND"
        else "DIFFERENT_FOUND"
  in
  let (raw, accept), raw_setup_s =
    timed (fun () ->
        ( ( Rewrite.Raw_guided.create ~rules:p.problem.input.rules
              ~groups:p.groups ~hints:(hint `Raw)
          |> fun raw ->
            if mode = "on" then
              Rewrite.Raw_guided.with_guidance raw
                (Derivation_guide.guidance guide)
            else raw ),
          raw_constructor p ))
  in
  let ro =
    Rewrite.Raw_guided.find raw ~timeout:budget ~max_states:500000
      ~start:p.start ~accept
  in
  save_frontier result guide ro;
  let raw_status =
    match ro.witness with
    | None -> ro.reason
    | Some w -> (
        save result "raw.trace"
          (Trace.encode ~rules:p.problem.input.rules ~start:p.start w);
        try
          if equal (decode p w.term) expected then "MATCH_FOUND"
          else "DIFFERENT_FOUND"
        with Rewrite.Of_maude.Parse_error _ -> "DECODE_ERROR")
  in
  save_json result "sorted-obligations.json"
    (`List
       (List.map
          (fun (o : S.obligation) ->
            `Assoc
              [
                ("reason", str o.reason);
                ("subject", jt o.subject);
                ( "pattern",
                  match o.pattern with None -> `Null | Some t -> jt t );
                ( "confluence_rule",
                  if p.config.confluence then
                    Option.fold ~none:`Null ~some:int o.rule
                  else `Null );
                ( "analysis_rule",
                  match o.rule with
                  | None -> `Null
                  | Some i when not p.config.confluence -> int i
                  | Some i when i < Array.length p.indices -> int p.indices.(i)
                  | Some _ -> `Null );
                ( "source_call_ids",
                  `List
                    (List.map int
                       (match o.rule with
                       | None -> []
                       | Some i when not p.config.confluence ->
                           Derivation_guide.calls_for_rule guide `Sorted i
                       | Some i when i < Array.length p.indices ->
                           Derivation_guide.calls_for_rule guide `Sorted
                             p.indices.(i)
                       | Some _ -> [])) );
                ( "condition",
                  match o.condition with None -> `Null | Some i -> int i );
              ])
          so.obligations));
  save_json result "raw-obligations.json"
    (`List (List.map (raw_obligation p guide) ro.obligations));
  let report =
    `Assoc
      [
        ("sorted_status", str sorted_status);
        ("raw_status", str raw_status);
        ("budget_s", secs budget);
        ("guided", `Bool guided);
        ("mode", str mode);
        ("setup_s", secs setup_s);
        ("signature_s", secs signature_s);
        ("sorted_build_s", secs sorted_s);
        ("raw_setup_s", secs raw_setup_s);
        ("raw_build_s", secs ro.seconds);
        ( "raw_first_witness_s",
          match ro.witness with None -> `Null | Some _ -> secs ro.seconds );
        ( "sorted_first_witness_s",
          match so.certificate with None -> `Null | Some _ -> secs sorted_s );
        ( "raw_steps",
          match ro.witness with
          | None -> `Null
          | Some w -> int (List.length w.trace) );
        ( "sorted_steps",
          match so.certificate with
          | None -> `Null
          | Some c -> int (sorted_length c.proof) );
        ( "sorted_top_steps",
          match so.certificate with
          | None -> `Null
          | Some c -> int (List.length c.proof.steps) );
        ("raw_visited", int ro.visited);
        ("raw_attempts", int ro.attempts);
        ("raw_transitions", int ro.transitions);
        ("raw_backtracks", int ro.backtracks);
        ("raw_cache_hits", int ro.cache_hits);
        ("raw_hints_used", int ro.hints_used);
        ("raw_subtrace_hits", int ro.subtrace_hits);
        ("raw_premise_scopes", int ro.premise_scopes);
        ("raw_position_hints", int ro.position_hints);
        ("sorted_states", int so.states);
        ("guide", Derivation_guide.statistics guide);
      ]
  in
  save_json result "construction.json" report;
  print_endline (Yojson.Safe.to_string report)

let verify_proof p arch target proof_text =
  if target = "raw" then (
    let doc = Trace.decode proof_text |> ok in
    ensure "raw saved start mismatch" (doc.start = p.start);
    let term = Trace.replay ~rules:p.problem.input.rules doc |> ok in
    let engine = T.create p.problem.input.rules |> ok in
    ensure "raw endpoint is not a constructor normal form"
      (raw_constructor p term
      && (not (T.has_defined engine term))
      && T.steps engine term = []);
    term)
  else
    let ctx = sorted_context p in
    S.check ctx
      ~guide_digest:(Success_archive.digest arch)
      ~start:p.start
      (S.decode proof_text |> ok)
    |> ok

let replay target out result =
  let (p, (arch, expected)), setup_s =
    timed (fun () ->
        let p = regenerate out in
        (p, archive out p))
  in
  let filename = if target = "raw" then "raw.trace" else "sorted.cert" in
  let proof_text = get result filename in
  let term, replay_s =
    timed (fun () -> verify_proof p arch target proof_text)
  in
  let actual, decode_s = timed (fun () -> decode p term) in
  let matches, compare_s = timed (fun () -> equal actual expected) in
  let report =
    `Assoc
      [
        ("status", str (if matches then "MATCH_FOUND" else "DIFFERENT_FOUND"));
        ("target", str target);
        ("proof_digest", str (digest proof_text));
        ("guide_digest", str (Success_archive.digest arch));
        ("setup_s", secs setup_s);
        ("replay_s", secs replay_s);
        ("decode_s", secs decode_s);
        ("compare_s", secs compare_s);
        ("raw_term_digest", str (digest (term_text term)));
      ]
  in
  save_json result (target ^ "-replay.json") report;
  print_endline (Yojson.Safe.to_string report)

let compare_values out result =
  let p = regenerate out in
  let arch, expected = archive out p in
  let verified target filename =
    if not (Sys.file_exists (Filename.concat result filename)) then None
    else
      let check =
        Yojson.Safe.from_string (get result (target ^ "-replay.json"))
      in
      ensure "proof changed after replay"
        (J.(member "proof_digest" check |> to_string)
        = digest (get result filename));
      let term = verify_proof p arch target (get result filename) in
      Some (decode p term)
  in
  let (raw, sorted), recheck_s =
    timed (fun () ->
        (verified "raw" "raw.trace", verified "sorted" "sorted.cert"))
  in
  let pair a b =
    match (a, b) with Some a, Some b -> `Bool (equal a b) | _ -> `Null
  in
  let comparisons, comparison_s =
    timed (fun () ->
        [
          ("interpreter_raw", pair (Some expected) raw);
          ("interpreter_sorted", pair (Some expected) sorted);
          ("sorted_raw", pair sorted raw);
        ])
  in
  let report =
    `Assoc
      (comparisons
      @ [ ("comparison_s", secs comparison_s); ("recheck_s", secs recheck_s) ])
  in
  save_json result "comparison.json" report;
  print_endline (Yojson.Safe.to_string report)

let local out result budget mode obligation_file =
  let guided = mode <> "off" in
  ensure "fresh local directory required" (not (Sys.file_exists result));
  Unix.mkdir result 0o755;
  let p = regenerate out in
  ignore (archive out p);
  let guide = Derivation_guide.decode (get out "guide.json") in
  let old_bundle =
    Filename.concat
      (Filename.dirname (Filename.dirname obligation_file))
      "bundle"
  in
  ensure "local comparison raw rules changed"
    (get old_bundle "rules.tsv" = Trace.rules_text p.problem.input.rules);
  ensure "local comparison source input changed"
    (Trace.parse_term (get old_bundle "start.term") |> ok = p.start);
  let obligations =
    J.(Yojson.Safe.from_file obligation_file |> member "obligations" |> to_list)
  in
  let o =
    List.find (fun o -> J.(member "consumer" o |> to_int) = 20142) obligations
  in
  let helper = J.(member "helper" o |> to_string) |> Trace.parse_term |> ok in
  ensure "old helper is not ground" (R.vars_of_term helper = []);
  let subject, wrap =
    match helper with
    | R.App (f, subject :: carried) ->
        (subject, fun s -> R.App (f, s :: carried))
    | _ -> failwith "old helper shape"
  in
  let replay = T.create p.problem.input.rules |> ok in
  let consumer = J.(member "consumer" o |> to_int) in
  let old_consumer =
    match J.(member "consumer_rule" o |> to_list) with
    | [ left; right ] ->
        ( Trace.parse_term (J.to_string left) |> ok,
          Trace.parse_term (J.to_string right) |> ok )
    | _ -> failwith "old consumer rule shape"
  in
  ensure "local comparison consumer changed"
    (List.nth p.problem.input.rules consumer = old_consumer);
  let accept t =
    Result.is_ok
      (T.replay replay ~start:(wrap t) [ { T.rule = consumer; position = [] } ])
  in
  let engine =
    Rewrite.Raw_guided.create ~rules:p.problem.input.rules ~groups:p.groups
      ~hints:(fun t ->
        if guided then Derivation_guide.hints guide `Raw t else [])
    |> fun raw ->
    if mode = "on" then
      Rewrite.Raw_guided.with_guidance raw (Derivation_guide.guidance guide)
    else raw
  in
  let r =
    Rewrite.Raw_guided.find engine ~timeout:budget ~max_states:500000
      ~start:subject ~accept
  in
  save_frontier result guide r;
  (match r.witness with
  | None -> ()
  | Some w ->
      save result "local.trace"
        (Trace.encode ~rules:p.problem.input.rules ~start:subject w));
  save_json result "obligations.json"
    (`List (List.map (raw_obligation p guide) r.obligations));
  let report =
    `Assoc
      [
        ("status", str r.reason);
        ("guided", `Bool guided);
        ("mode", str mode);
        ("seconds", secs r.seconds);
        ("visited", int r.visited);
        ("attempts", int r.attempts);
        ("transitions", int r.transitions);
        ("backtracks", int r.backtracks);
        ("cache_hits", int r.cache_hits);
        ("hints", int r.hints_used);
        ("subtrace_hits", int r.subtrace_hits);
        ("premise_scopes", int r.premise_scopes);
        ("position_hints", int r.position_hints);
        ("guide", Derivation_guide.statistics guide);
      ]
  in
  save_json result "local.json" report;
  print_endline (Yojson.Safe.to_string report)

let () =
  try
    match Array.to_list Sys.argv with
    | [ _; "toy"; out ] ->
        export out
          {
            kind = "toy";
            p4 = "";
            include_dir = "";
            specs = [];
            rel = "Pair";
            confluence = false;
          }
    | _
      :: (("export" | "export-buffered" | "export-confluence") as command)
      :: out :: p4 :: include_dir
      :: (_ :: _ as specs) ->
        export
          ~stream:(command <> "export-buffered")
          out
          {
            kind = "p4";
            p4;
            include_dir;
            specs;
            rel = "Program_ok";
            confluence = command = "export-confluence";
          }
    | [ _; "construct"; out; result; budget; guided ] ->
        construct out result (float_of_string budget) guided
    | [ _; "replay-raw"; out; result ] -> replay "raw" out result
    | [ _; "replay-sorted"; out; result ] -> replay "sorted" out result
    | [ _; "compare"; out; result ] -> compare_values out result
    | [ _; "local"; out; result; budget; guided; obligation ] ->
        local out result (float_of_string budget) guided obligation
    | _ ->
        failwith
          "usage: toy OUT | export|export-confluence OUT P4 INCLUDE SPEC... | \
           construct OUT RESULT SECONDS on|off | \
           replay-raw|replay-sorted|compare OUT RESULT | local OUT RESULT \
           SECONDS on|off OLD_OBLIGATIONS"
  with exn ->
    Printf.eprintf "ERROR: %s\n%!" (Printexc.to_string exn);
    exit 1

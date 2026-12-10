(* Fast P4 candidate search over a previously exported exact raw bundle.
   This is deliberately not a verifier. Every candidate must pass the original
   interp_guided_experiment replay-raw command in a separate process. *)
module R = Rewrite.Rewrite_system
module T = Rewrite.Trs_run
module G = Rewrite.Raw_guided
module J = Yojson.Safe.Util

let ensure message yes = if not yes then failwith message
let ok = function Ok x -> x | Error e -> failwith e
let digest text = Digest.to_hex (Digest.string text)

let rec term = function
  | `List [ `String "app"; `String f; `List ts ] -> R.App (f, List.map term ts)
  | `List [ `String "var"; `String x ] -> R.Var x
  | _ -> failwith "term"

let read p =
  let c = open_in_bin p in
  let s = really_input_string c (in_channel_length c) in
  close_in c;
  s

let write p s =
  let c = open_out_gen [ Open_wronly; Open_creat; Open_excl ] 0o644 p in
  output_string c s;
  close_out c

let () =
  if Array.length Sys.argv <> 6 then
    failwith
      "usage: raw_guided_bundle BUNDLE PROOF_JSONL on|off|hints SECONDS \
       FRESH_OUTPUT";
  let begun = Unix.gettimeofday () in
  let bundle = Sys.argv.(1) in
  let manifest_text = read (Filename.concat bundle "manifest.json") in
  let manifest = Yojson.Safe.from_string manifest_text in
  let pairs j =
    J.to_list j
    |> List.map (function
         | `List [ `String path; `String hash ] -> (path, hash)
         | _ -> failwith "invalid manifest digest row")
  in
  let files = pairs (J.member "files" manifest) in
  List.iter
    (fun key ->
      List.iter
        (fun (path, hash) ->
          ensure
            ("input content changed: " ^ path)
            (Digest.to_hex (Digest.file path) = hash))
        (pairs (J.member key manifest)))
    [ "inputs"; "includes" ];
  let used = ref [] in
  let checked name =
    let text = read (Filename.concat bundle name) in
    let actual = digest text in
    ensure
      ("artifact digest changed: " ^ name)
      (List.assoc_opt name files = Some actual);
    used := (name, `String actual) :: !used;
    text
  in
  let channel = open_in Sys.argv.(2) in
  let proof_ids = ref [] in
  let rec read_rules acc =
    match input_line channel with
    | line ->
        let node = Yojson.Safe.from_string line in
        proof_ids := J.(member "id" node |> to_int) :: !proof_ids;
        let r = J.member "rule" node in
        let rule =
          {
            R.lhs = term (J.member "lhs" r);
            rhs = term (J.member "rhs" r);
            conds =
              J.(member "conditions" r |> to_list)
              |> List.map (function
                   | `List [ a; b ] -> (term a, term b)
                   | _ -> failwith "condition");
            owise = J.(member "owise" r |> to_bool);
          }
        in
        read_rules (rule :: acc)
    | exception End_of_file ->
        close_in channel;
        List.rev acc
  in
  let proof = R.of_rules (read_rules []) in
  let unraveled = ok (Rewrite.Unravel.unconditional_rules proof) in
  let rules = unraveled.unconditional in
  let expected = checked "rules.tsv" in
  ensure "ordered raw rules differ from bundle"
    (Rewrite.Trs_trace.rules_text rules = expected);
  let origins = Yojson.Safe.from_string (checked "origins.json") in
  let groups =
    J.(member "raw_groups" origins |> to_list)
    |> List.map (fun j ->
           {
             Rewrite.Unravel.source_rule = J.(member "source_rule" j |> to_int);
             first_trs_rule = J.(member "first" j |> to_int);
             rule_count = J.(member "count" j |> to_int);
             condition_order =
               J.(member "condition_order" j |> to_list |> List.map to_int);
           })
  in
  ensure "raw group provenance differs" (groups = unraveled.provenance);
  ensure "ordered proof origins differ"
    (List.rev !proof_ids
    = J.(member "proof_outputs" origins |> to_list |> List.map to_int));
  let start =
    ok
      (Result.bind
         (Rewrite.Witness_codec.decode (checked "start.term"))
         Rewrite.Witness_codec.to_term)
  in
  let loaded = Unix.gettimeofday () in
  let guide = Derivation_guide.decode (checked "guide.json") in
  let guide_loaded = Unix.gettimeofday () in
  let mode = Sys.argv.(3) in
  if not (List.mem mode [ "on"; "off"; "hints" ]) then
    invalid_arg "unknown hint mode";
  let budget = float_of_string Sys.argv.(4) in
  let out = Sys.argv.(5) in
  Unix.mkdir out 0o755;
  let engine =
    G.create ~rules ~groups ~hints:(fun t ->
        if mode = "off" then [] else Derivation_guide.hints guide `Raw t)
  in
  let engine =
    if mode = "on" then G.with_guidance engine (Derivation_guide.guidance guide)
    else engine
  in
  let defined = Hashtbl.create 8192 in
  List.iter
    (function
      | R.App (f, args), _ -> Hashtbl.replace defined (f, List.length args) ()
      | _ -> ())
    rules;
  let rec terminal = function
    | R.Var _ -> false
    | R.App (f, args) ->
        (not (Hashtbl.mem defined (f, List.length args)))
        && List.for_all terminal args
  in
  (* Candidate filter only. The independent original verifier must check the
    complete signature, groundness, normal form, decode, and source value. *)
  let accept = function
    | R.App ("tuple", [ _; _ ]) as t -> terminal t
    | _ -> false
  in
  let initialized = Unix.gettimeofday () in
  let r = G.find engine ~timeout:budget ~max_states:500000 ~start ~accept in
  let searched = Unix.gettimeofday () in
  Option.iter
    (fun w ->
      write
        (Filename.concat out "raw.trace")
        (Rewrite.Trs_trace.encode ~rules ~start w))
    r.witness;
  let json =
    `Assoc
      [
        ( "status",
          `String
            (if r.witness = None then r.reason else "UNVERIFIED_CANDIDATE") );
        ("mode", `String mode);
        ("budget_s", `Float budget);
        ("rules_digest", `String (Digest.to_hex (Digest.string expected)));
        ("projection_digest", `String (Digest.to_hex (Digest.file Sys.argv.(2))));
        ("manifest_digest", `String (digest manifest_text));
        ("used_artifact_digests", `Assoc (List.rev !used));
        ("rules_load_check_s", `Float (loaded -. begun));
        ("guide_decode_s", `Float (guide_loaded -. loaded));
        ("engine_setup_s", `Float (initialized -. guide_loaded));
        ("search_s", `Float r.seconds);
        ("serialize_s", `Float (Unix.gettimeofday () -. searched));
        ("internal_wall_s", `Float (Unix.gettimeofday () -. begun));
        ("visited", `Int r.visited);
        ("attempts", `Int r.attempts);
        ("transitions", `Int r.transitions);
        ("hints_used", `Int r.hints_used);
        ("subtrace_hits", `Int r.subtrace_hits);
        ("position_hints", `Int r.position_hints);
        ("backtracks", `Int r.backtracks);
        ("cache_hits", `Int r.cache_hits);
        ( "steps",
          `Int
            (Option.fold ~none:0
               ~some:(fun (w : T.witness) -> List.length w.trace)
               r.witness) );
      ]
  in
  write (Filename.concat out "search.json") (Yojson.Safe.pretty_to_string json);
  print_endline (Yojson.Safe.to_string json)

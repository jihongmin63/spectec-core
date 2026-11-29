module R = Rewrite.Rewrite_system
module T = Rewrite.Trs_run
module Trace = Rewrite.Trs_trace
module Decode = Rewrite.Of_maude

type prepared = { problem : Rewrite.Termination.problem; engine : T.t }

type t = {
  compiled : Rewrite.compilation;
  slicer : R.slicer;
  defined : (string, unit) Hashtbl.t;
  cache : (string list, (prepared, string) result) Hashtbl.t;
}

let create compiled =
  let defined = Hashtbl.create 127 in
  List.iter
    (fun f -> Hashtbl.add defined f ())
    (R.defined_heads compiled.Rewrite.system);
  {
    compiled;
    slicer = R.make_slicer compiled.system;
    defined;
    cache = Hashtbl.create 4;
  }

let prepare t start =
  let roots =
    R.heads_of_term start
    |> List.filter (Hashtbl.mem t.defined)
    |> List.sort_uniq String.compare
  in
  match Hashtbl.find_opt t.cache roots with
  | Some result -> result
  | None ->
      let result =
        Result.bind
          (Rewrite.Termination.prepare (R.slice_with t.slicer ~roots))
          (fun problem ->
            Result.map
              (fun engine -> { problem; engine })
              (T.create problem.input.rules))
      in
      Hashtbl.add t.cache roots result;
      result

let write path contents =
  let ch =
    open_out_gen [ Open_wronly; Open_creat; Open_excl; Open_binary ] 0o644 path
  in
  Fun.protect
    ~finally:(fun () -> close_out ch)
    (fun () -> output_string ch contents)

let read path =
  let ch = open_in_bin path in
  Fun.protect
    ~finally:(fun () -> close_in ch)
    (fun () -> really_input_string ch (in_channel_length ch))

let completion = function
  | T.Complete -> "COMPLETE"
  | State_limit -> "STATE_LIMIT"
  | Time_limit -> "TIME_LIMIT"

let show values =
  String.concat ", " (List.map Lang.Il.Print.string_of_value values)

let run t ~timeout ~max_states ~trace_dir ~rel ~expected start =
  match prepare t start with
  | Error message -> ("ERROR: TRS preparation: " ^ message, 1)
  | Ok { problem; engine } ->
      Option.iter
        (fun dir ->
          write
            (Filename.concat dir "start.term")
            (R.string_of_term start ^ "\n"))
        trace_dir;
      let result = T.search ~timeout ~max_states engine ~start in
      let matched = ref false and different = ref false in
      let values = ref 0 and stuck = ref 0 and decode_errors = ref 0 in
      let expected = Option.map (Result.map Decode.canonicalize) expected in
      let details =
        List.mapi
          (fun i (w : T.witness) ->
            let kind, detail =
              if T.has_defined engine w.term then (
                incr stuck;
                ("stuck", "stuck: " ^ R.string_of_term w.term))
              else
                match rel with
                | None ->
                    incr values;
                    ("normal", "normal-form: " ^ R.string_of_term w.term)
                | Some rel -> (
                    try
                      let actual =
                        Decode.values_of_term t.compiled.spec ~rel
                          ~system:t.compiled.system w.term
                        |> Decode.canonicalize
                      in
                      incr values;
                      match expected with
                      | Some (Ok want) ->
                          if Lang.Il.Eq.eq_values want actual then (
                            matched := true;
                            ("match", "result: MATCH_FOUND"))
                          else (
                            different := true;
                            ( "different",
                              Printf.sprintf
                                "result: DIFFERENT_FOUND\n\
                                \  interp: %s\n\
                                \  trs: %s"
                                (show want) (show actual) ))
                      | _ -> ("value", "value: " ^ show actual)
                    with Decode.Parse_error message ->
                      incr decode_errors;
                      ("decode-error", "decode error: " ^ message))
            in
            Option.iter
              (fun dir ->
                let trace = Trace.encode ~rules:problem.input.rules ~start w in
                (* Validate exactly what is persisted, including its binding to the rules. *)
                let verified =
                  Result.bind (Trace.decode trace)
                    (Trace.replay ~rules:problem.input.rules)
                in
                if verified <> Ok w.term then
                  failwith "internal TRS trace replay failure";
                write
                  (Filename.concat dir (Printf.sprintf "%s-%04d.trace" kind i))
                  trace)
              trace_dir;
            detail)
          result.normal_forms
      in
      Option.iter
        (fun dir ->
          write
            (Filename.concat dir "rules.tsv")
            (Trace.rules_text problem.input.rules);
          write (Filename.concat dir "proof.trs") problem.input.tpdb)
        trace_dir;
      let interp, interp_message =
        match expected with
        | None -> ("NOT_CHECKED", [])
        | Some (Ok _) -> ("OK", [])
        | Some (Error message) -> ("ERROR", [ "interpreter error: " ^ message ])
      in
      let summary =
        Printf.sprintf
          "trs-summary\t%s\t%b\t%b\t%d\t%d\t%d\t%s\t%d\t%d\t%d\t%.6f"
          (completion result.completion)
          !matched !different !values !stuck !decode_errors interp
          result.visited result.expanded result.transitions result.seconds
      in
      let failed = !different || !decode_errors > 0 || interp = "ERROR" in
      let code =
        if failed then 1
        else if result.completion <> T.Complete then 3
        else if !values = 0 || (interp = "OK" && not !matched) then 1
        else 0
      in
      ( String.concat "\n"
          ([ "search: " ^ completion result.completion ]
          @ interp_message @ details @ [ summary ]),
        code )

let replay t path =
  let ( let* ) = Result.bind in
  let result =
    let* doc = Trace.decode (read path) in
    let* prepared = prepare t doc.start in
    let* _ = Trace.replay ~rules:prepared.problem.input.rules doc in
    Ok (List.length doc.witness.trace)
  in
  match result with
  | Ok n -> (Printf.sprintf "trace: REPLAYED (%d steps)" n, 0)
  | Error message -> ("ERROR: " ^ message, 1)

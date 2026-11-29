open Spectec
open Common

type source_kind = Program | P4 of string
type input = Application of string * Lang.Il.value list | Raw of string

let sources ~p4 ~includes ~start =
  List.map
    (fun filename ->
      ( filename,
        P4 filename,
        fun () ->
          let ( let* ) = Result.bind in
          let* frontend = P4_frontend.get () in
          let* value = frontend.parse ~includes filename in
          Ok (Application ("Program_ok", [ value ])) ))
    p4
  @
  match start with
  | Some term -> [ ("--start", Program, fun () -> Ok (Raw term)) ]
  | None -> []

let encode ~structural { Rewrite.spec; system } = function
  | Raw term -> term
  | Application (relation, values) ->
      if structural then Rewrite.To_mfe.start_app spec system relation values
      else
        Rewrite.To_maude.meta_start_app spec system relation
          (List.map (Rewrite.To_maude.meta_term_of_value spec) values)

(* A malformed source must leave the other programs in the batch runnable.
   Frontends report both Error values and exceptions, including lexer errors. *)
let resolve encode (label, kind, build) =
  let outcome =
    try Result.map encode (build ())
    with exn -> Error (Error.UnhandledException (Printexc.to_string exn))
  in
  let outcome =
    Result.map_error
      (fun error ->
        Diagnostic.Render.render_bag ~ansi:Diagnostic.Ansi.plain
          (Error.to_diagnostics error))
      outcome
  in
  (label, kind, outcome)

let rec stitch resolved results =
  match resolved with
  | [] -> []
  | (label, kind, Error message) :: rest ->
      (label, kind, Rewrite.Maude_run.Error message) :: stitch rest results
  | (label, kind, Ok _) :: rest -> (
      match results with
      | result :: more -> (label, kind, result) :: stitch rest more
      | [] -> invalid_arg "Maude batch returned fewer results than start terms")

let compare_p4 ~includes ~spec_al { Rewrite.spec; system } filename result =
  match result with
  | Rewrite.Maude_run.Reduced term -> (
      match
        Result.bind (P4_frontend.get ()) (fun (frontend : P4_frontend.t) ->
            frontend.typecheck ~spec_al ~includes filename)
      with
      | Error _ -> ("result: interp FAILED (not compared)", false)
      | Ok interp_values -> (
          try
            let interp_values = Rewrite.Of_maude.canonicalize interp_values in
            let maude_values =
              Rewrite.Of_maude.values_of_result spec ~rel:"Program_ok" ~system
                term
              |> Rewrite.Of_maude.canonicalize
            in
            if Lang.Il.Eq.eq_values interp_values maude_values then
              ("result: MATCH", false)
            else
              let show values =
                String.concat ", "
                  (List.map Lang.Il.Print.string_of_value values)
              in
              ( Printf.sprintf "result: MISMATCH\n  interp: %s\n  maude:  %s"
                  (show interp_values) (show maude_values),
                true )
          with Rewrite.Of_maude.Parse_error message ->
            (Printf.sprintf "result: decode error: %s" message, false)))
  | _ -> ("result: not reduced (not compared)", false)

let render ~compare ~check_p4 outcomes =
  let rendered =
    List.map
      (fun (label, kind, result) ->
        let base = Rewrite.Maude_run.string_of_result result in
        let body, mismatch =
          match kind with
          | P4 filename when check_p4 ->
              let comparison, mismatch = compare filename result in
              (base ^ "\n" ^ comparison, mismatch)
          | _ -> (base, false)
        in
        (label, body, mismatch || Rewrite.Maude_run.is_failure result))
      outcomes
  in
  let text =
    match rendered with
    | [ (_, body, _) ] -> body
    | _ ->
        List.map
          (fun (label, body, _) -> Printf.sprintf "=== %s ===\n%s" label body)
          rendered
        |> String.concat "\n"
  in
  (text, List.exists (fun (_, _, failed) -> failed) rendered)

let run ~filenames ~structural ~start ~p4 ~includes ~timeout ~check_p4 =
  let* spec_al = load_spec filenames in
  let target = if structural then Rewrite.Analysis else Rewrite.Execution in
  let compiled = Rewrite.compile ~target spec_al in
  let { Rewrite.spec; system } = compiled in
  let module_text =
    if structural then
      Rewrite.To_mfe.module_of_system ~full_maude:false spec system
    else Rewrite.To_maude.module_of_system spec system
  in
  let resolved =
    sources ~p4 ~includes ~start
    |> List.map (resolve (encode ~structural compiled))
  in
  let starts =
    List.filter_map
      (fun (_, _, outcome) ->
        match outcome with Ok term -> Some term | Error _ -> None)
      resolved
  in
  let defined_heads =
    if structural then
      List.map Rewrite.Maude_ident.id
        (Rewrite.Rewrite_system.defined_heads system)
    else Rewrite.To_maude.maude_defined_heads system
  in
  let run_batch =
    if structural then Rewrite.Maude_run.run_batch_direct
    else Rewrite.Maude_run.run_batch
  in
  let results = run_batch ~timeout ~defined_heads ~module_text ~starts () in
  Ok
    (render
       ~compare:(compare_p4 ~includes ~spec_al compiled)
       ~check_p4 (stitch resolved results))

let diagnostic error =
  Diagnostic.Render.render_bag ~ansi:Diagnostic.Ansi.plain
    (Error.to_diagnostics error)

let run_trs ~filenames ~start ~p4 ~includes ~timeout ~max_states ~check_p4
    ~trace_dir ~replay_trace =
  let* spec_al = load_spec filenames in
  let compiled = Rewrite.compile ~target:Rewrite.Analysis spec_al in
  let runner = Trs_command.create compiled in
  match replay_trace with
  | Some path -> Ok (Trs_command.replay runner path)
  | None ->
      Option.iter (fun dir -> Unix.mkdir dir 0o755) trace_dir;
      let outcomes =
        sources ~p4 ~includes ~start
        |> List.mapi (fun i source ->
               let encode = function
                 | Raw text -> (
                     match Rewrite.Trs_trace.parse_term text with
                     | Ok term -> term
                     | Error message -> invalid_arg message)
                 | Application (rel, values) ->
                     Rewrite.Trs_run.start_app compiled.spec compiled.system rel
                       values
               in
               let label, kind, resolved = resolve encode source in
               let body, code =
                 match resolved with
                 | Error message -> ("ERROR: input: " ^ message, 1)
                 | Ok start -> (
                     let rel, expected =
                       match kind with
                       | Program -> (None, None)
                       | P4 filename ->
                           let expected =
                             if not check_p4 then None
                             else
                               Some
                                 (try
                                    Result.bind (P4_frontend.get ())
                                      (fun frontend ->
                                        frontend.typecheck ~spec_al ~includes
                                          filename)
                                    |> Result.map_error diagnostic
                                  with exn -> Error (Printexc.to_string exn))
                           in
                           (Some "Program_ok", expected)
                     in
                     let dir =
                       Option.map
                         (fun dir ->
                           let path =
                             Filename.concat dir (Printf.sprintf "%04d" i)
                           in
                           Unix.mkdir path 0o755;
                           path)
                         trace_dir
                     in
                     try
                       Trs_command.run runner ~timeout:(float_of_int timeout)
                         ~max_states ~trace_dir:dir ~rel ~expected start
                     with exn ->
                       ("ERROR: TRS execution: " ^ Printexc.to_string exn, 1))
               in
               (label, body, code))
      in
      let output =
        match outcomes with
        | [ (_, body, _) ] -> body
        | _ ->
            List.map
              (fun (label, body, _) ->
                Printf.sprintf "=== %s ===\n%s" label body)
              outcomes
            |> String.concat "\n"
      in
      let code =
        if List.exists (fun (_, _, c) -> c = 1) outcomes then 1
        else if List.exists (fun (_, _, c) -> c = 3) outcomes then 3
        else 0
      in
      Ok (output, code)

let command =
  Core.Command.basic
    ~summary:"run a translated spec in Maude or explore its proof TRS"
  @@
  let open Core.Command.Let_syntax in
  let open Core.Command.Param in
  let%map filenames = anon (sequence ("spec files" %: string))
  and color = Cli.Cli_args.Output.color_flag
  and trs =
    flag "--trs" no_arg
      ~doc:" explore the exact unsorted unconditional termination TRS"
  and max_states =
    flag "--max-states"
      (optional_with_default 10000 int)
      ~doc:"N TRS visited-state limit, including start (default 10000)"
  and trace_dir =
    flag "--trace-dir" (optional string)
      ~doc:
        "DIR new directory for TRS rules and replayable normal-form witnesses"
  and replay_trace =
    flag "--replay-trace" (optional string)
      ~doc:"FILE replay a TRS witness against this spec's prepared proof rules"
  and structural =
    flag "--structural" no_arg
      ~doc:" directly reduce P4 input with the structural analysis module"
  and start =
    flag "--start" (optional string)
      ~doc:"TERM native Maude META-TERM, or ground f(a,b) term with --trs"
  and p4 =
    flag "--p4" (listed string)
      ~doc:"FILE parse and typecheck a P4 program (repeatable; batched)"
  and includes =
    flag "-i" (listed string) ~doc:"DIR P4 include path (with --p4)"
  and timeout =
    flag "--timeout"
      (optional_with_default 0 int)
      ~doc:"S execution/search time limit in seconds (default 0: no time limit)"
  and check_p4 =
    flag "--check-p4" no_arg
      ~doc:" compare each P4 result with the interpreter (MATCH/MISMATCH)"
  in
  fun () ->
    require
      (not (trs && structural))
      "--trs and --structural are mutually exclusive";
    require (max_states > 0) "--max-states must be positive";
    require (timeout >= 0) "--timeout must be nonnegative";
    require
      (trs || (max_states = 10000 && trace_dir = None && replay_trace = None))
      "--max-states, --trace-dir and --replay-trace require --trs";
    require
      (replay_trace = None
      || (start = None && p4 = [] && trace_dir = None && not check_p4))
      "--replay-trace excludes --start, --p4, --check-p4 and --trace-dir";
    Option.iter
      (fun dir ->
        require (not (Sys.file_exists dir)) "--trace-dir must not already exist")
      trace_dir;
    require
      (start <> None || p4 <> [] || replay_trace <> None)
      "run needs --start TERM or --p4 FILE";
    require
      ((not structural) || (start = None && p4 <> []))
      "--structural requires --p4 input and excludes --start";
    require ((not check_p4) || p4 <> []) "--check-p4 requires --p4";
    Cli.Error_handling.guard ~color ~on_ok:(fun (out, code) ->
        Format.printf "%s\n" out;
        if code <> 0 then exit code)
    @@ fun () ->
    if trs then
      run_trs ~filenames ~start ~p4 ~includes ~timeout ~max_states ~check_p4
        ~trace_dir ~replay_trace
    else
      Result.map
        (fun (out, failed) -> (out, if failed then 1 else 0))
        (run ~filenames ~structural ~start ~p4 ~includes ~timeout ~check_p4)

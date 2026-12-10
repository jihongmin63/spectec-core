open Common

let hash_file path =
  if Sys.file_exists path then Digest.file path |> Digest.to_hex else "MISSING"

(* One artifact set per tool and measurement under [--proof-dir], written as
   each row lands so an interrupted sweep keeps its evidence. Names carry [$] and
   other punctuation the shell reads, so anything outside a bare filename
   alphabet becomes [_] -- a mangling, not a sanitization: it never collapses
   [$f] and [f] onto one path, since only the former grows a leading [_]. *)
let write_artifacts ~(dir : string) ~(tool : Rewrite.Termination.tool)
    ~(runtime_id : string) ~(budget : int) ~(sym : string)
    (report : Rewrite.Termination.report) : unit =
  let root = dir in
  let dir = Filename.concat dir (Rewrite.Termination.string_of_tool tool) in
  if not (Sys.file_exists dir) then Core_unix.mkdir_p dir;
  let basename =
    String.map
      (fun c ->
        match c with
        | 'A' .. 'Z' | 'a' .. 'z' | '0' .. '9' | '.' | '-' | '_' -> c
        | _ -> '_')
      sym
  in
  let run_key =
    String.concat "\000"
      [
        sym;
        Rewrite.Termination.string_of_tool tool;
        string_of_int budget;
        runtime_id;
        hash_file Sys.executable_name;
        Digest.to_hex (Digest.string (Option.value report.input ~default:""));
        (if tool = Rewrite.Termination.NaTTpp then "ARI" else "TPDB");
      ]
  in
  let basename = basename ^ "-" ^ Digest.to_hex (Digest.string run_key) in
  let write suffix = function
    | None -> ()
    | Some contents ->
        let oc = open_out_bin (Filename.concat dir (basename ^ suffix)) in
        Fun.protect
          ~finally:(fun () -> close_out oc)
          (fun () -> output_string oc contents)
  in
  write
    (if tool = Rewrite.Termination.NaTTpp then ".ari" else ".trs")
    report.input;
  write ".stdout" report.stdout;
  write ".stderr" report.stderr;
  write ".proof" report.proof;
  match (tool, report.proof) with
  | Rewrite.Termination.AProVE, Some proof ->
      let legacy =
        String.map
          (function
            | ('A' .. 'Z' | 'a' .. 'z' | '0' .. '9' | '.' | '-' | '_') as c -> c
            | _ -> '_')
          sym
      in
      let oc = open_out (Filename.concat root (legacy ^ ".proof")) in
      Fun.protect
        ~finally:(fun () -> close_out oc)
        (fun () -> output_string oc (proof ^ "\n"))
  | _ -> ()

let file_identity path = path ^ ":" ^ hash_file path

let path_program name =
  let path = Option.value (Sys.getenv_opt "PATH") ~default:"" in
  String.split_on_char ':' path
  |> List.find_map (fun directory ->
         let candidate = Filename.concat directory name in
         try
           Unix.access candidate [ Unix.X_OK ];
           Some (Rewrite.Subproc.absolute candidate)
         with Unix.Unix_error _ -> None)

let is_elf path =
  try
    let ic = open_in_bin path in
    Fun.protect
      ~finally:(fun () -> close_in ic)
      (fun () -> really_input_string ic 4 = "\x7fELF")
  with Sys_error _ | End_of_file -> false

let dynamic_libraries bin =
  if not (is_elf bin) then Ok []
  else
    let result =
      Rewrite.Subproc.run_separate ~cmd:[ "ldd"; bin ] ~timeout:10 ()
    in
    match result.completion with
    | Rewrite.Subproc.Natural (Unix.WEXITED 0) ->
        let paths =
          String.split_on_char '\n' result.stdout
          |> List.concat_map (fun line ->
                 String.split_on_char ' ' line
                 |> List.filter (fun token ->
                        String.length token > 0 && token.[0] = '/'))
          |> List.sort_uniq String.compare
        in
        Ok (List.map file_identity paths)
    | _ -> Error ("could not fingerprint dynamic libraries for " ^ bin)

let runtime_identity tool =
  let bin =
    Rewrite.Termination.resolve_bin tool None |> Rewrite.Subproc.absolute
  in
  let* libraries = dynamic_libraries bin in
  let programs =
    match tool with
    | Rewrite.Termination.AProVE -> [ "java"; "z3" ]
    | Rewrite.Termination.NaTTpp -> [ "z3" ]
    | Rewrite.Termination.TTT2 -> []
  in
  let dependencies =
    List.map
      (fun name ->
        match path_program name with
        | Some path -> name ^ ":" ^ file_identity path
        | None -> name ^ ":MISSING")
      programs
  in
  let files =
    [ file_identity bin ]
    @ (if tool = Rewrite.Termination.AProVE then
         [ file_identity (Filename.concat (Filename.dirname bin) "aprove.jar") ]
       else [])
    @ libraries @ dependencies
  in
  Ok
    (String.concat "\n"
       (files
       @ List.map
           (fun name ->
             name ^ "=" ^ Option.value (Sys.getenv_opt name) ~default:"")
           [ "LD_LIBRARY_PATH"; "LD_PRELOAD"; "JAVA_HOME" ]))

let ensure_identity ~out ~filenames ~runtime_id ~tool ~budget =
  match out with
  | None -> Ok ()
  | Some path ->
      let input_files =
        List.map
          (fun file -> Rewrite.Subproc.absolute file ^ ":" ^ hash_file file)
          filenames
      in
      let identity =
        String.concat "\n"
          ([
             "termination-v2";
             Rewrite.Termination.string_of_tool tool;
             string_of_int budget;
             (if tool = Rewrite.Termination.NaTTpp then "ARI-TRS"
              else "TPDB-WST");
             runtime_id;
             Sys.executable_name ^ ":" ^ hash_file Sys.executable_name;
           ]
          @ input_files)
        ^ "\n"
      in
      let sidecar = path ^ ".identity" in
      if Sys.file_exists sidecar then
        let ic = open_in sidecar in
        let previous =
          Fun.protect
            ~finally:(fun () -> close_in ic)
            (fun () -> really_input_string ic (in_channel_length ic))
        in
        if previous = identity then Ok ()
        else Error ("termination resume identity differs: " ^ sidecar)
      else if Sys.file_exists path && (Unix.stat path).st_size > 0 then
        Error ("termination output lacks identity sidecar: " ^ path)
      else
        let oc = open_out sidecar in
        Fun.protect
          ~finally:(fun () -> close_out oc)
          (fun () -> output_string oc identity);
        Ok ()

let report_row sym (report : Rewrite.Termination.report) =
  let stats =
    match report.stats with
    | Some s -> Rewrite.Unravel.string_of_stats s
    | None -> "-"
  in
  (* Answering-path time excludes unsuccessful lower budget rungs. *)
  let secs =
    match report.secs with Some s -> Printf.sprintf "%.1f" s | None -> "-"
  in
  (* Preserve failed path details even when a later path supplies the verdict. *)
  let paths =
    match report.steps with
    | [] -> "-"
    | steps ->
        String.concat " " (List.map Rewrite.Termination.string_of_step steps)
  in
  ( Printf.sprintf "%s\t%s\t%s\t%s\t%s" sym
      (Rewrite.Termination.string_of_verdict report.verdict)
      stats secs paths,
    match report.verdict with
    | Rewrite.Termination.Yes | Rewrite.Termination.Degenerate -> false
    | _ -> true )

let check ~filenames ~all ~symbols ~budget ~tool ~emit ~proof_dir ~out =
  let* { Rewrite.spec = spec_tr; system } =
    load ~target:Rewrite.Analysis filenames
  in
  let slicer = Rewrite.Rewrite_system.make_slicer system in
  let roots =
    Cli.Analysis_sweep.roots ~all ~symbols
      ~all_roots:(Rewrite.To_ctrs.def_symbols spec_tr)
      ~slice_size:(slice_size slicer)
  in
  if emit then (
    let slice = Rewrite.Rewrite_system.slice_with slicer ~roots:symbols in
    match Rewrite.Termination.export ~tool slice with
    | Ok (trs, stats) ->
        print_string trs;
        Printf.eprintf "%s\n" (Rewrite.Unravel.string_of_stats stats);
        Ok false
    | Error msg ->
        Printf.eprintf "unravel: %s\n" msg;
        Ok true)
  else
    let runtime_id =
      if Option.is_some out || Option.is_some proof_dir then
        match runtime_identity tool with
        | Ok identity -> identity
        | Error msg -> usage_error msg
      else ""
    in
    (match ensure_identity ~out ~filenames ~runtime_id ~tool ~budget with
    | Ok () -> ()
    | Error msg -> usage_error msg);
    Ok
      (Cli.Analysis_sweep.rows ~out ~roots
         ~failed_of_recorded:(fun line ->
           let _, tail, _ = Cli.Analysis_sweep.parse_row line in
           match String.split_on_char '\t' tail with
           | ("YES" | "DEGENERATE") :: _ -> false
           | _ -> true)
         ~key:(slice_key slicer)
         ~row_of:(fun sym ->
           let slice =
             Rewrite.Rewrite_system.slice_with slicer ~roots:[ sym ]
           in
           let report = Rewrite.Termination.check ~tool ~budget slice in
           Option.iter
             (fun dir ->
               write_artifacts ~dir ~tool ~runtime_id ~budget ~sym report)
             proof_dir;
           report_row sym report))

let command =
  Core.Command.basic
    ~summary:
      "prove per-symbol termination of the analysis CTRS (AProVE, TTT2, NaTT++)"
  @@
  let open Core.Command.Let_syntax in
  let open Core.Command.Param in
  let%map filenames = anon (sequence ("spec files" %: string))
  and color = Cli.Cli_args.Output.color_flag
  and symbols = symbols_flag
  and all = all_flag
  and budget =
    flag "--budget"
      (optional_with_default 300 int)
      ~doc:"S termination tool budget per symbol (default 300)"
  and tool_name =
    flag "--tool"
      (optional_with_default "aprove" string)
      ~doc:"aprove|ttt2|nattpp termination backend (default aprove)"
  and emit =
    flag "--emit" no_arg
      ~doc:" print the selected tool's exact TRS input (one --symbol)"
  and proof_dir =
    flag "--proof-dir" (optional string)
      ~doc:"DIR write input, streams, and available proofs per tool and symbol"
  and out = out_flag in
  fun () ->
    let tool =
      match Rewrite.Termination.tool_of_string tool_name with
      | Some tool -> tool
      | None -> usage_error "--tool must be aprove, ttt2, or nattpp"
    in
    Cli.Analysis_sweep.require_roots ~cmd:"termination" ~all ~symbols;
    if emit then
      Cli.Analysis_sweep.require_single_symbol ~flag:"--emit" ~all ~symbols;
    Cli.Error_handling.guard ~color ~on_ok:(fun failed -> if failed then exit 1)
    @@ fun () ->
    check ~filenames ~all ~symbols ~budget ~tool ~emit ~proof_dir ~out

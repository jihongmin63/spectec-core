open Common

(* One file per symbol under [--proof-dir], written as each row lands so an
   interrupted sweep keeps the trees it already has. Symbol names carry [$] and
   other punctuation the shell reads, so anything outside a bare filename
   alphabet becomes [_] -- a mangling, not a sanitization: it never collapses
   [$f] and [f] onto one path, since only the former grows a leading [_]. *)
let write_proof_tree ~(dir : string) ~(sym : string) (tree : string option) :
    unit =
  match tree with
  | None -> ()
  | Some tree ->
      if not (Sys.file_exists dir) then Core_unix.mkdir_p dir;
      let basename =
        String.map
          (fun c ->
            match c with
            | 'A' .. 'Z' | 'a' .. 'z' | '0' .. '9' | '.' | '-' | '_' -> c
            | _ -> '_')
          sym
      in
      let oc = open_out (Filename.concat dir (basename ^ ".proof")) in
      Fun.protect
        ~finally:(fun () -> close_out oc)
        (fun () -> output_string oc (tree ^ "\n"))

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

let check ~filenames ~all ~symbols ~budget ~budget_from ~emit ~no_child_split
    ~proof_dir ~out =
  let* { Rewrite.spec = spec_tr; system } =
    load ~target:Rewrite.Analysis filenames
  in
  (* one head index shared across the whole sweep -- [slice_with] then costs
     O(slice size) per symbol instead of rebuilding the index once per symbol *)
  let slicer = Rewrite.Rewrite_system.make_slicer system in
  let roots =
    Cli.Analysis_sweep.roots ~all ~symbols
      ~all_roots:(Rewrite.To_ctrs.def_symbols spec_tr)
      ~slice_size:(slice_size slicer)
  in
  if emit then (
    let slice =
      Rewrite.Rewrite_system.slice_with slicer ~roots:[ List.hd roots ]
    in
    match Rewrite.Termination.trs_of_slice slice with
    | Ok (trs, stats) ->
        print_string trs;
        Printf.eprintf "%s\n" (Rewrite.Unravel.string_of_stats stats);
        Ok false
    | Error msg ->
        Printf.eprintf "unravel: %s\n" msg;
        Ok true)
  else
    Ok
      (Cli.Analysis_sweep.rows ~out ~roots ~key:(slice_key slicer)
         ~row_of:(fun sym ->
           let slice =
             Rewrite.Rewrite_system.slice_with slicer ~roots:[ sym ]
           in
           let report : Rewrite.Termination.report =
             Rewrite.Termination.check ~budget ~budget_from
               ~split_children:(not no_child_split) ~roots:[ sym ] slice
           in
           Option.iter
             (fun dir -> write_proof_tree ~dir ~sym report.proof)
             proof_dir;
           report_row sym report))

let command =
  Core.Command.basic
    ~summary:
      "prove per-symbol termination of the analysis CTRS (unravel + AProVE, no \
       MTT)"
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
      ~doc:
        "S AProVE's own proof budget per symbol (default 300); the process is \
         killed S+120s in"
  and budget_from =
    flag "--budget-from"
      (optional_with_default 5 int)
      ~doc:
        "S start the budget ladder at S instead of 5, skipping the rungs below \
         it -- over a stretch of slices already known to answer near the top \
         rung the climb is pure waste (425s per symbol before the 1280 rung). \
         The saving costs the ladder's guarantee: AProVE announces at its own \
         deadline, so a rung above a symbol's real cost is reported AS that \
         cost, and seconds measured this way are not comparable to \
         default-ladder rows"
  and emit =
    flag "--emit" no_arg
      ~doc:
        " print the unraveled TRS instead of running AProVE (exactly one \
         --symbol)"
  and no_child_split =
    flag "--no-child-split" no_arg
      ~doc:
        " on an unproven plain run, do NOT re-pose its open dependency-graph \
         children as standalone problems. The split is what separates a hard \
         child from one the shared deadline never reached (48 of Program_ok's \
         75 open children close standalone in a median 37s), but it costs the \
         whole-system run's obligation echo (up to 900s past the budget, and \
         once more when that echo misses an open child) plus one run per open \
         child up to the first that does not close -- turn it off to measure \
         the plain surface alone"
  and proof_dir =
    flag "--proof-dir" (optional string)
      ~doc:
        "DIR also write each symbol's AProVE proof tree to DIR/<symbol>.proof \
         -- the step outline ((0) ITRS, (3) UsableRulesProof, (9) YES) that \
         says how far the proof got, which a one-word TIMEOUT row does not. \
         Free: the tree lands in the same instant as the verdict"
  and out = out_flag in
  fun () ->
    Cli.Analysis_sweep.require_roots ~cmd:"termination" ~all ~symbols;
    if emit then
      Cli.Analysis_sweep.require_single_symbol ~flag:"--emit" ~all ~symbols;
    Cli.Error_handling.guard ~color ~on_ok:(fun failed -> if failed then exit 1)
    @@ fun () ->
    check ~filenames ~all ~symbols ~budget ~budget_from ~emit ~no_child_split
      ~proof_dir ~out

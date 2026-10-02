open Common
module R = Rewrite.Rewrite_system

let list_symbols ~sizes spec =
  let symbols = Rewrite.def_symbols spec in
  if not sizes then String.concat "\n" symbols
  else
    let { Rewrite.system; _ } = Rewrite.compile ~target:Rewrite.Analysis spec in
    let slicer = R.make_slicer system in
    List.map (fun symbol -> (slice_size slicer symbol, symbol)) symbols
    |> List.sort compare
    |> List.map (fun (size, symbol) -> Printf.sprintf "%d\t%s" size symbol)
    |> String.concat "\n"

(* A slice is emitted the way {!Confluence_command} hands it to the MFE: its
   signature pruned to what its rules use, while predicate domains still see
   every call site of the whole system. *)
let emit_analysis ~symbol spec system =
  match symbol with
  | None -> Rewrite.To_mfe.module_of_system spec system
  | Some symbol ->
      Rewrite.To_mfe.module_of_system ~prune_signature:true
        ~sig_rules:system.R.rules spec
        (R.slice_with (R.make_slicer system) ~roots:[ symbol ])

let translate ~filenames ~ctrs ~symbol ~list ~sizes =
  let* spec = load_spec filenames in
  if list then Ok (list_symbols ~sizes spec)
  else
    let target = if ctrs then Rewrite.Analysis else Rewrite.Execution in
    let { Rewrite.spec; system } = Rewrite.compile ~target spec in
    if ctrs then Ok (emit_analysis ~symbol spec system)
    else Ok (Rewrite.To_maude.module_of_system spec system)

let command =
  Core.Command.basic ~summary:"translate a spec to an executable Maude module"
  @@
  let open Core.Command.Let_syntax in
  let open Core.Command.Param in
  let%map filenames = anon (sequence ("spec files" %: string))
  and color = Cli.Cli_args.Output.color_flag
  and ctrs =
    flag "--ctrs" no_arg
      ~doc:
        " dump the analysis CTRS (order-sorted Full Maude system, what \
         confluence checks) instead of the executable module"
  and symbol =
    flag "--symbol" (optional string)
      ~doc:
        "NAME with --ctrs, dump only this function/relation's dependency slice \
         with its signature pruned -- the module confluence checks for it"
  and list_symbols =
    flag "--list-symbols" no_arg
      ~doc:
        " list the sliceable function/relation symbols (the names --symbol and \
         the confluence/termination/scc checkers take) and exit"
  and sizes =
    flag "--sizes" no_arg
      ~doc:
        " with --list-symbols, also print each symbol's slice rule count \
         (ascending) -- the cheap CRC tractability proxy"
  in
  fun () ->
    require ((not sizes) || list_symbols) "--sizes requires --list-symbols";
    require (symbol = None || ctrs) "--symbol requires --ctrs";
    Cli.Error_handling.guard ~color ~on_ok:(fun out -> Format.printf "%s\n" out)
    @@ fun () -> translate ~filenames ~ctrs ~symbol ~list:list_symbols ~sizes

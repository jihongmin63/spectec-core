open Common
open Verify_common
module R = Rewrite.Rewrite_system

(* [spectec verify slice]: the analysis CTRS the checkers see, as the
   order-sorted Full Maude module {!Rewrite.To_mfe} emits -- whole, or one
   symbol's dependency slice -- or the size-ranked list of sliceable symbols. *)

let list_symbols spec =
  let symbols = Rewrite.def_symbols spec in
  let { Rewrite.system; _ } = Rewrite.compile ~target:Rewrite.Analysis spec in
  let slicer = R.make_slicer system in
  List.map (fun symbol -> (slice_size slicer symbol, symbol)) symbols
  |> List.sort compare
  |> List.map (fun (size, symbol) -> Printf.sprintf "%s\t%d" symbol size)
  |> String.concat "\n"

let slice ~filenames ~symbol ~list =
  let* spec = load_spec filenames in
  if list then Ok (list_symbols spec)
  else
    let { Rewrite.spec; system } =
      Rewrite.compile ~target:Rewrite.Analysis spec
    in
    let sig_rules = system.R.rules in
    let slice =
      match symbol with
      | Some symbol -> R.slice system ~roots:[ symbol ]
      | None -> system
    in
    Ok
      (Rewrite.To_mfe.module_of_system ~prune_signature:true ~sig_rules spec
         slice)

let command =
  Core.Command.basic
    ~summary:"print the analysis CTRS, or one symbol's slice, as a Maude module"
  @@
  let open Core.Command.Let_syntax in
  let open Core.Command.Param in
  let%map filenames = anon (sequence ("spec files" %: string))
  and color = Cli.Cli_args.Output.color_flag
  and symbol =
    flag "--symbol" (optional string)
      ~doc:"NAME print only this symbol's dependency slice"
  and list_symbols =
    flag "--list-symbols" no_arg
      ~doc:" list symbol and slice rule count, smallest slice first"
  in
  fun () ->
    require
      (symbol = None || not list_symbols)
      "--symbol and --list-symbols are mutually exclusive";
    Cli.Error_handling.guard ~color ~on_ok:(fun out -> Format.printf "%s\n" out)
    @@ fun () -> slice ~filenames ~symbol ~list:list_symbols

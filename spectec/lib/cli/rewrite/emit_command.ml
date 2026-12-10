open Common

(* [spectec rewrite emit]: the executable Maude module, natively delegating
   scalars ({!Rewrite.To_maude}). *)
let emit filenames =
  let* spec = load_spec filenames in
  let { Rewrite.spec; system } =
    Rewrite.compile ~target:Rewrite.Execution spec
  in
  Ok (Rewrite.To_maude.module_of_system spec system)

let command =
  Core.Command.basic ~summary:"translate a spec to an executable Maude module"
  @@
  let open Core.Command.Let_syntax in
  let open Core.Command.Param in
  let%map filenames = anon (sequence ("spec files" %: string))
  and color = Cli.Cli_args.Output.color_flag in
  fun () ->
    Cli.Error_handling.guard ~color ~on_ok:(fun out -> Format.printf "%s\n" out)
    @@ fun () -> emit filenames

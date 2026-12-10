(* Helpers the [verify] subcommands share: the analysis compile, the slice
   measures behind their sweeps, and their common flags. *)

open Common

let load_analysis filenames =
  let* spec = load_spec filenames in
  Ok (Rewrite.compile ~target:Rewrite.Analysis spec)

(* Slice-size measure for {!Cli.Analysis_sweep.roots}'s smallest-first
   ordering, over the sweep's shared head index. *)
let slice_size slicer sym =
  List.length
    (Rewrite.Rewrite_system.slice_with slicer ~roots:[ sym ])
      .Rewrite.Rewrite_system.rules

(* The identity of the question a slice poses, for the sweeps' dedup
   ({!Cli.Analysis_sweep.rows}'s [key]). Every check the sweeps run --
   confluence and termination -- is a function of the slice alone, so equal
   slices have equal verdicts, and two symbols in one call-graph SCC always
   slice equal: reaching each other, they reach the same rules. [owise] is
   spelled into the digest because {!Rewrite.Rewrite_system.string_of_rule}
   drops it. *)
let slice_digest (sliced : Rewrite.Rewrite_system.t) : string =
  let open Rewrite.Rewrite_system in
  String.concat "\n"
    (String.concat "," sliced.vars
    :: List.map
         (fun r -> (if r.owise then "owise " else "") ^ string_of_rule r)
         sliced.rules)
  |> Digest.string |> Digest.to_hex

let symbols_flag =
  Core.Command.Param.(
    flag "--symbol" (listed string)
      ~doc:"NAME check this symbol's dependency slice (repeatable)")

let all_flag =
  Core.Command.Param.(
    flag "--all" no_arg
      ~doc:" check every spec-defined symbol's slice, smallest slice first")

let out_flag =
  Core.Command.Param.(
    flag "--out" (optional string)
      ~doc:
        "TSV append rows and skip recorded symbols; use a new file for new \
         policies")

(* The few helpers every rewrite/verify subcommand shares: loading a spec to
   AL and the usage-error convention (message on stderr, exit 2). Analysis-only
   helpers live in {!Verify_common}. *)

open Spectec

let ( let* ) = Result.bind

let load_spec filenames =
  let* spec = parse_spec_files filenames in
  elaborate_and_algorithmize spec

let usage_error message =
  Format.eprintf "%s@." message;
  exit 2

let require condition message = if not condition then usage_error message

(* Diagnostic runner using the installed IL interpreter. The only target
   builtins used by the extracted source are the original text primitives.
   First-three-call logging observes their arguments without changing results. *)
module V = Lang.Il.Value
let calls = ref 0
let observe name text pattern =
 incr calls;
 if !calls <= 3 then
  Printf.printf "BUILTIN %s(%S, %S)\n%!" name text pattern

let strip_prefix ~at:_ text prefix =
 observe "strip_prefix" text prefix;
 if not (String.starts_with ~prefix text) then failwith "unexpected prefix";
 Ok (V.text (String.sub text (String.length prefix)
   (String.length text - String.length prefix)))

let strip_suffix ~at:_ text suffix =
 observe "strip_suffix" text suffix;
 if not (String.ends_with ~suffix text) then failwith "unexpected suffix";
 Ok (V.text (String.sub text 0 (String.length text - String.length suffix)))

module Target : Interp.Target.S = struct
 let builtins = let open Interp.Builtins in [
  "strip_prefix", Define.T0.a2 Arg.text Arg.text strip_prefix;
  "strip_suffix", Define.T0.a2 Arg.text Arg.text strip_suffix;
 ]
 let with_state f = f ()
 let is_impure_func _ = false
 let is_impure_rel _ = false
 let state_version = ref 0
end

let () =
 let filename = Sys.argv.(1) in
 let result, diagnostics = Spectec.with_diagnostics (fun () ->
  Result.bind (Spectec.parse_spec_files [filename]) Spectec.elaborate) in
 match result with
 | Error _ -> print_endline (Spectec.Diagnostic.Render.render_bag
    ~ansi:Spectec.Diagnostic.Ansi.plain diagnostics); exit 1
 | Ok spec ->
  print_endline "ELAB_OK; calling Probe(0)";
  try
   Interp.with_target_state (module Target) (fun state ->
    match Interp.eval_il state spec "Probe" [V.nat Bigint.zero] filename with
    | Ok (_, values) -> List.iter (fun v -> print_endline (V.to_string v)) values
    | Error e -> print_endline (Spectec.Diagnostic.Render.render_bag
        ~ansi:Spectec.Diagnostic.Ansi.plain
        (Spectec.Diagnostic.Bag.singleton (Interp.error_to_diagnostic e))); exit 2)
  with Stack_overflow -> print_endline "STACK_OVERFLOW"; exit 3

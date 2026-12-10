module V = Lang.Il.Value
module Target : Interp.Target.S = struct
 let builtins = Numeric_builtins.builtins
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
 | Error _ -> print_endline (Spectec.Diagnostic.Render.render_bag ~ansi:Spectec.Diagnostic.Ansi.plain diagnostics); exit 1
 | Ok spec ->
  print_endline "ELAB_OK; calling Probe(0)";
  try
   Interp.with_target_state (module Target) (fun state ->
    match Interp.eval_il state spec "Probe" [V.nat Bigint.zero] filename with
    | Ok (_, values) -> List.iter (fun v -> print_endline (V.to_string v)) values
    | Error e -> print_endline (Spectec.Diagnostic.Render.render_bag ~ansi:Spectec.Diagnostic.Ansi.plain (Spectec.Diagnostic.Bag.singleton (Interp.error_to_diagnostic e))); exit 2)
  with Stack_overflow -> print_endline "STACK_OVERFLOW"; exit 3

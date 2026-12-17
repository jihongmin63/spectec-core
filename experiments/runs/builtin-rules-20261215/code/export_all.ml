module R = Rewrite.Rewrite_system
let lines file = let ch=open_in file in let rec loop xs = match input_line ch with s -> loop (s::xs) | exception End_of_file -> close_in ch;List.rev xs in loop []
let write path data = let ch=open_out_bin path in output_string ch data; close_out ch
let get = function Ok v -> v | Error e -> failwith (e |> Spectec.Error.to_diagnostics |> Spectec.Diagnostic.Render.render_bag ~ansi:Spectec.Diagnostic.Ansi.plain)
let () =
 let spec_files=lines Sys.argv.(1) in
 let symbols=lines Sys.argv.(2) in
 let out=Sys.argv.(3) in
 let spec=Spectec.parse_spec_files spec_files |> get |> Spectec.elaborate_and_algorithmize |> get in
 let {Rewrite.spec;system}=Rewrite.compile ~target:Rewrite.Analysis spec in
 let slicer=R.make_slicer system in
 Printf.printf "index\tsymbol\trules\ttrs_status\n%!";
 List.iteri (fun idx symbol ->
  let slice=R.slice_with slicer ~roots:[symbol] in
  let prefix=Printf.sprintf "%s/%04d" out idx in
  let module_text=Rewrite.To_mfe.module_of_system ~prune_signature:true ~sig_rules:system.R.rules spec slice in
  write (prefix^".ctrs") (module_text^"\n");
  let status=match Rewrite.Termination.trs_of_slice slice with
   | Ok (trs,stats) -> write (prefix^".trs") trs; write (prefix^".stats") (Rewrite.Unravel.string_of_stats stats^"\n"); "OK"
   | Error e -> write (prefix^".error") e; "ERROR" in
  Printf.printf "%d\t%s\t%d\t%s\n%!" idx symbol (List.length slice.rules) status
 ) symbols

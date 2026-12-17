module R = Rewrite.Rewrite_system
let lines file = let ch=open_in file in let rec loop xs = match input_line ch with s -> loop (s::xs) | exception End_of_file -> close_in ch;List.rev xs in loop []
let write path data = let ch=open_out_bin path in output_string ch data; close_out ch
let get = function Ok v -> v | Error e -> failwith (e |> Spectec.Error.to_diagnostics |> Spectec.Diagnostic.Render.render_bag ~ansi:Spectec.Diagnostic.Ansi.plain)
let sorted = List.sort_uniq String.compare
let () =
 let spec_files=lines Sys.argv.(1) in
 let symbols=lines Sys.argv.(2) in
 let out=Sys.argv.(3) in
 let spec=Spectec.parse_spec_files spec_files |> get |> Spectec.elaborate_and_algorithmize |> get in
 let {Rewrite.spec;system}=Rewrite.compile ~target:Rewrite.Analysis spec in
 let origins=Rewrite.To_ctrs.symbol_origins spec in
 let origin_rows=Hashtbl.fold (fun symbol (o:Rewrite.To_ctrs.origin) rows ->
   (symbol^"\t"^o.name^"\t"^Common.Location.to_string o.at)::rows) origins [] |> sorted in
 write (out^"/../symbol-origins.tsv") ("symbol\tsource_name\tlocation\n"^String.concat "\n" origin_rows^"\n");
 let edges=List.concat_map (fun r -> match R.defined_head r with None -> [] | Some h ->
   R.refs_of_rule r |> sorted |> List.map (fun dep -> h^"\t"^dep)) system.R.rules |> sorted in
 write (out^"/../dependency-edges.tsv") ("head\treference\n"^String.concat "\n" edges^"\n");
 let forwards=List.filter_map (fun (r:R.rule) -> match r.lhs,r.rhs,r.conds with
   | R.App (h,args),R.App (target,args'),[] when args=args' && h<>target &&
       ((String.starts_with ~prefix:"field_" h && String.starts_with ~prefix:"field_" target) ||
        (String.starts_with ~prefix:"upd_" h && String.starts_with ~prefix:"upd_" target)) -> Some (h^"\t"^target)
   | _ -> None) system.rules |> sorted in
 write (out^"/../alias-forwarders.tsv") ("head\ttarget\n"^String.concat "\n" forwards^"\n");
 let slicer=R.make_slicer system in
 Printf.printf "index\tsymbol\trules\ttrs_status\n%!";
 List.iteri (fun idx symbol ->
  let slice=R.slice_with slicer ~roots:[symbol] in
  let prefix=Printf.sprintf "%s/%04d" out idx in
  let module_text=Rewrite.To_mfe.module_of_system ~prune_signature:true ~sig_rules:system.R.rules spec slice in
  write (prefix^".ctrs") (module_text^"\n");
  write (prefix^".heads") (String.concat "\n" (R.defined_heads slice |> sorted)^"\n");
  write (prefix^".references") (String.concat "\n" (List.concat_map R.refs_of_rule slice.rules |> sorted)^"\n");
  let status=match Rewrite.Termination.prepare slice with
   | Ok problem ->
       write (prefix^".trs") problem.input.tpdb;
       write (prefix^".stats") (Rewrite.Unravel.string_of_stats problem.stats^"\n");
       List.iter (fun tool ->
         let adapter=match Rewrite.Termination_tools.find tool with Ok a -> a | Error e -> failwith e in
         match adapter.encode problem.input with
         | Ok doc -> write (prefix^"."^tool^doc.extension) doc.contents
         | Error e -> failwith (tool^": "^e)) Rewrite.Termination_tools.names;
       "OK"
   | Error e -> write (prefix^".error") e; "ERROR" in
  Printf.printf "%d\t%s\t%d\t%s\n%!" idx symbol (List.length slice.rules) status
 ) symbols

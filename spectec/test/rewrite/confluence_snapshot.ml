module R = Rewrite.Rewrite_system
module C = Rewrite.Confluence_surface

let save path bytes =
  let oc = open_out_bin path in
  output_string oc bytes;
  close_out oc

let text sys = String.concat "\n" (List.map R.string_of_rule sys.R.rules) ^ "\n"
let digest s = Digest.to_hex (Digest.string s)

let () =
  match Array.to_list Sys.argv with
  | _ :: out :: specs when specs <> [] ->
      let spec =
        match Rewrite_cli.Common.load_spec specs with
        | Ok s -> s
        | Error _ -> failwith "spec loading failed"
      in
      let { Rewrite.spec; system = analysis } =
        Rewrite.compile ~target:Analysis spec
      in
      let surface = C.prepare ~spec analysis in
      let full = surface.system in
      Unix.mkdir out 0o755;
      let write name bytes = save (Filename.concat out name) bytes in
      write "analysis.rules" (text analysis);
      write "confluence.rules" (text full);
      write "additions.rules" (text (R.of_rules surface.additions));
      write "analysis.maude" (Rewrite.To_mfe.module_of_system spec analysis);
      write "confluence.maude" (Rewrite.To_mfe.module_of_system spec full);
      let before = R.make_slicer analysis and after = R.make_slicer full in
      let groups = Hashtbl.create 1000 in
      let rows =
        Rewrite.To_ctrs.def_symbols spec
        |> List.map (fun symbol ->
               let b = R.slice_with before ~roots:[ symbol ]
               and a = R.slice_with after ~roots:[ symbol ] in
               let d = digest (text a) in
               let members =
                 Option.value ~default:[] (Hashtbl.find_opt groups d)
               in
               Hashtbl.replace groups d (members @ [ symbol ]);
               (symbol, List.length b.rules, List.length a.rules, d))
        |> List.sort (fun (a, _, n, _) (b, _, m, _) -> compare (n, a) (m, b))
      in
      write "symbols.tsv"
        ("symbol\tanalysis_rules\tconfluence_rules\trules_digest\n"
        ^ String.concat "\n"
            (List.map
               (fun (s, b, a, d) -> Printf.sprintf "%s\t%d\t%d\t%s" s b a d)
               rows)
        ^ "\n");
      let seen = Hashtbl.create 1000 in
      let jobs =
        List.filter_map
          (fun (s, b, a, d) ->
            if Hashtbl.mem seen d then None
            else (
              Hashtbl.add seen d ();
              Some
                (`Assoc
                   [
                     ("symbol", `String s);
                     ("before", `Int b);
                     ("after", `Int a);
                     ("digest", `String d);
                     ( "members",
                       `List
                         (List.map (fun s -> `String s) (Hashtbl.find groups d))
                     );
                   ])))
          rows
      in
      write "groups.json" (Yojson.Safe.pretty_to_string (`List jobs) ^ "\n");
      let raw =
        Rewrite.Termination.prepare (R.slice analysis ~roots:[ "Program_ok" ])
        |> Result.get_ok
      in
      write "raw.rules.tsv" (Rewrite.Trs_trace.rules_text raw.input.rules);
      write "raw.trs" raw.input.tpdb;
      let pslice = R.slice full ~roots:[ "Program_ok" ] in
      let pctx =
        Rewrite.Sorted_certificate.create_slice ~spec ~sig_rules:full.rules
          ~system:pslice
      in
      write "program-ok.maude"
        (Rewrite.To_mfe.module_of_system ~prune_signature:true
           ~sig_rules:full.rules spec pslice);
      write "program-ok-contract.json"
        (Yojson.Safe.pretty_to_string
           (`Assoc
              [
                ("rules", `Int (List.length pslice.rules));
                ( "rules_digest",
                  `String (Rewrite.Sorted_certificate.rules_digest pctx) );
                ( "signature_digest",
                  `String (Rewrite.Sorted_certificate.signature_digest pctx) );
              ])
        ^ "\n");
      let ctx = Rewrite.Sorted_certificate.create ~spec ~system:full in
      write "summary.json"
        (Yojson.Safe.pretty_to_string
           (`Assoc
              [
                ("analysis_rules", `Int (List.length analysis.rules));
                ("confluence_rules", `Int (List.length full.rules));
                ("additions", `Int (List.length surface.additions));
                ("symbols", `Int (List.length rows));
                ("groups", `Int (List.length jobs));
                ( "rules_digest",
                  `String (Rewrite.Sorted_certificate.rules_digest ctx) );
                ( "signature_digest",
                  `String (Rewrite.Sorted_certificate.signature_digest ctx) );
              ])
        ^ "\n")
  | _ -> failwith "usage: confluence_snapshot OUT SPEC..."

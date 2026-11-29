module R = Rewrite.Rewrite_system

let unwrap = function
  | Ok value -> value
  | Error _ -> failwith "spec load failed"

let write path text =
  let oc = open_out_bin path in
  Fun.protect
    ~finally:(fun () -> close_out oc)
    (fun () -> output_string oc text)

let mkdir path = Unix.mkdir path 0o755

let system_text (system : R.t) =
  String.concat "\n"
    (String.concat "," system.vars
    :: List.map
         (fun (rule : R.rule) ->
           (if rule.owise then "owise " else "") ^ R.string_of_rule rule)
         system.rules)
  ^ "\n"

let snapshot_target out spec roots target =
  let label, scalars =
    match target with
    | Rewrite.Analysis -> ("analysis", Rewrite.To_ctrs.Structural)
    | Rewrite.Execution -> ("execution", Rewrite.To_ctrs.Native)
  in
  let dir = Filename.concat out label in
  mkdir dir;
  let { Rewrite.spec; system } = Rewrite.compile ~target spec in
  write (Filename.concat dir "system.rules") (system_text system);
  write (Filename.concat dir "system.marshal") (Marshal.to_string system []);
  let arities = Rewrite.Maude_sorts.symbol_arities scalars system.rules in
  write
    (Filename.concat dir "symbols.tsv")
    (String.concat "\n"
       (List.map (fun (name, n) -> Printf.sprintf "%s\t%d" name n) arities)
    ^ "\n");
  let module_text =
    match target with
    | Rewrite.Analysis ->
        Rewrite.To_mfe.module_of_system ~prune_signature:true spec system
    | Rewrite.Execution -> Rewrite.To_maude.module_of_system spec system
  in
  write (Filename.concat dir "module.maude") module_text;
  if target = Rewrite.Analysis then
    write
      (Filename.concat dir "execution.maude")
      (Rewrite.To_mfe.module_of_system ~full_maude:false spec system);
  let unique = Filename.concat dir "slices" in
  mkdir unique;
  let slicer = R.make_slicer system in
  let seen = Hashtbl.create 128 in
  let rows =
    List.map
      (fun root ->
        let slice = R.slice_with slicer ~roots:[ root ] in
        let text = system_text slice in
        let key = Digest.to_hex (Digest.string text) in
        if not (Hashtbl.mem seen key) then (
          Hashtbl.add seen key ();
          let prefix = Filename.concat unique key in
          write (prefix ^ ".rules") text;
          if target = Rewrite.Analysis then (
            write (prefix ^ ".maude")
              (Rewrite.To_mfe.module_of_system ~prune_signature:true
                 ~sig_rules:system.rules spec slice);
            match Rewrite.Termination.trs_of_slice slice with
            | Ok (trs, stats) ->
                write (prefix ^ ".trs") trs;
                write (prefix ^ ".stats")
                  (Rewrite.Unravel.string_of_stats stats ^ "\n")
            | Error message -> write (prefix ^ ".error") (message ^ "\n"));
          if Hashtbl.length seen mod 25 = 0 then
            Printf.eprintf "%s: %d unique slices\n%!" label
              (Hashtbl.length seen));
        Printf.sprintf "%s\t%s\t%d" root key (List.length slice.rules))
      roots
  in
  write (Filename.concat dir "slices.tsv") (String.concat "\n" rows ^ "\n");
  Printf.eprintf "%s: %d rules, %d roots, %d unique slices\n%!" label
    (List.length system.rules) (List.length roots) (Hashtbl.length seen)

let () =
  match Array.to_list Sys.argv with
  | _ :: out :: files when files <> [] ->
      let spec =
        Spectec.parse_spec_files files
        |> unwrap |> Spectec.elaborate_and_algorithmize |> unwrap
      in
      mkdir out;
      let roots = Rewrite.def_symbols spec in
      write (Filename.concat out "roots.txt") (String.concat "\n" roots ^ "\n");
      snapshot_target out spec roots Rewrite.Analysis;
      snapshot_target out spec roots Rewrite.Execution
  | _ -> failwith "usage: snapshot_pipeline OUT SPEC..."

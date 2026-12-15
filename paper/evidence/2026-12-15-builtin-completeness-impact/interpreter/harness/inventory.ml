open Common.Annotated

let error e =
  e |> Spectec.Error.to_diagnostics
  |> Spectec.Diagnostic.Render.render_bag
       ~ansi:Spectec.Diagnostic.Ansi.plain

let get = function Ok x -> x | Error e -> failwith (error e)

let () =
  let specdir = Sys.argv.(1) in
  let spec =
    Spectec.parse_spec_files (Spectec.collect_spec_files specdir)
    |> get |> Spectec.elaborate_and_algorithmize |> get
  in
  let declarations =
    List.filter_map
      (fun (d : Lang.Al.def) ->
        match d.it with
        | Lang.Al.BuiltinDecD { defid; tparams; params; _ } ->
            Some
              ( defid.it,
                List.length tparams,
                List.length params,
                Common.Location.to_string defid.at )
        | _ -> None)
      spec
  in
  let registry = Builtins_p4.builtins @ Builtins_p4.Ebpf.builtins in
  Printf.printf "COUNTS\t%d\t%d\n" (List.length declarations)
    (List.length registry);
  List.iter
    (fun (name, t, a, loc) ->
      Printf.printf "DECL\t%s\t%d\t%d\t%s\n" name t a loc)
    declarations;
  List.iter (fun (name, _) -> Printf.printf "REG\t%s\n" name) registry;
  let actual = Interp.Builtins.make registry in
  List.iter
    (fun (name, _, _, loc) ->
      let id = Common.Annotated.{ it = name; at = Common.Location.File loc; note = () } in
      Printf.printf "HAS\t%s\t%b\n" name (actual.is_builtin id))
    declarations

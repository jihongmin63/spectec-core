open Common.Annotated
module R = Rewrite.Rewrite_system
let get = function Ok x -> x | Error e -> failwith (e |> Spectec.Error.to_diagnostics |> Spectec.Diagnostic.Render.render_bag ~ansi:Spectec.Diagnostic.Ansi.plain)
let () =
  let original = Spectec.parse_spec_files (Spectec.collect_spec_files Sys.argv.(1)) |> get |> Spectec.elaborate_and_algorithmize |> get in
  let {Rewrite.spec;system} = Rewrite.compile ~target:Rewrite.Analysis original in
  (* Inspect the actual unpruned rule pool. Private module access is confined
     to this evidence harness; no public production API is added for it. *)
  let pool = Rewrite__Builtin.rules_of_builtins ~scalars:Rewrite.To_ctrs.Structural spec in
  let heads = R.of_rules pool |> R.defined_heads in
  let threaded_heads = R.defined_heads system in
  let registry = Builtins_p4.builtins @ Builtins_p4.Ebpf.builtins in
  let actual = Interp.Builtins.make registry in
  let declarations = List.filter_map (fun (d:Lang.Al.def) -> match d.it with
    | Lang.Al.BuiltinDecD {defid;_} -> Some defid | _ -> None) original in
  assert (List.length declarations = 50);
  assert (List.length registry = 50);
  assert (List.length (List.sort_uniq String.compare (List.map fst registry)) = 50);
  Printf.printf "builtin\tregistered\tanalysis_rule_heads\tmechanism\tdeclaration\n";
  List.iter (fun (id:Lang.Al.id) ->
    let sym = "$" ^ R.sanitize id.it in
    let comparing = Rewrite.To_ctrs.builtin_compares id.it in
    let matching = List.filter (fun h -> h = sym ||
      (comparing && String.starts_with ~prefix:(sym^"_") h)) heads in
    let mechanism = if matching <> [] then "builtin-rule-pool"
      else if id.it = "fresh_typeId" && List.mem sym threaded_heads then "gensym-threading"
      else "MISSING" in
    let registered = actual.is_builtin id in
    Printf.printf "%s\t%b\t%s\t%s\t%s\n" id.it registered
      (String.concat "," matching) mechanism (Common.Location.to_string id.at);
    assert registered; assert (mechanism <> "MISSING")) declarations;
  let anchored = Spectec.parse_spec_files
    (Spectec.collect_spec_files Sys.argv.(1) @ [Sys.argv.(2); Sys.argv.(3)])
    |> get |> Spectec.elaborate_and_algorithmize |> get in
  let compiled = Rewrite.compile ~target:Rewrite.Analysis anchored in
  let compiled_heads = R.defined_heads compiled.system in
  let required = ["sum_int"; "max_int"; "min_int"; "text_to_int"; "split_text";
    "sort_"; "bits_to_int_unsigned"; "bits_to_int_signed";
    "int_to_bits_unsigned"; "int_to_bits_signed"; "bitacc_replace";
    "init_objectState"; "init_archState"; "eval_extern_function_call";
    "eval_extern_method_call"] in
  let missing = List.filter (fun name -> not (List.mem ("$" ^ name) compiled_heads)) required in
  if missing <> [] then failwith ("Anchored pipeline missing heads: " ^ String.concat ", " missing);
  Printf.eprintf "Anchored Analysis pipeline: all 15 required heads have defining rules.\n%!"

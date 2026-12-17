module M = Rewrite.To_maude
module Run = Rewrite.Maude_run
module MI = Rewrite.Maude_ident

let unwrap = function Ok x -> x | Error _ -> failwith "alias fixture load failed"

let () =
  let spec =
    Spectec.parse_spec_source { filename = "<struct-alias>"; contents = {|
syntax base = { FIELD nat }
syntax alias = base
syntax chained = alias
var A : chained
dec $read_alias(chained) : nat
def $read_alias(A) = A.FIELD
dec $update_alias(chained, nat) : nat
def $update_alias(A, nat) = (A[ .FIELD = nat ]).FIELD
|} }
    |> unwrap |> Spectec.elaborate_and_algorithmize |> unwrap
  in
  let compiled = Rewrite.compile ~target:Rewrite.Execution spec in
  let meta n = M.meta_term_of_value compiled.spec (Lang.Il.Value.nat (Bigint.of_int n)) in
  let app name args = "'" ^ MI.id name ^ "[" ^ String.concat ", " args ^ "]" in
  let record = app "struct_base" [meta 3] in
  let starts = [app "$read_alias" [record]; app "$update_alias" [record; meta 7]] in
  let results = Run.run_batch ~maude_bin:"../../tools/maude/maude"
      ~defined_heads:(M.maude_defined_heads compiled.system)
      ~module_text:(M.module_of_system compiled.spec compiled.system) ~starts () in
  List.iter2 (fun expected result ->
    match result with
    | Run.Reduced actual when actual = expected -> ()
    | _ -> failwith ("struct alias expected " ^ expected ^ ": " ^ Run.string_of_result result))
    ["nat(3)"; "nat(7)"] results;
  print_endline "test_struct_alias: chained reads and updates passed"

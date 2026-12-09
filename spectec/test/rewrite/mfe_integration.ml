(* Opt-in integration with an installed MFE. The JOIN witness is non-confluent:
   Y=c enables b -> d, hence a -> p and a -> q (distinct normal forms). *)
module M = Rewrite.Mfe
module R = Rewrite.Rewrite_system

let c name = R.App (name, [])
let rule ?(conds = []) lhs rhs = { R.lhs; rhs; conds; owise = false }

let bad =
  R.of_rules
    [
      rule ~conds:[ (c "c", R.Var "Y") ] (c "b") (c "d");
      rule ~conds:[ (c "b", c "d") ] (c "a") (c "p");
      rule (c "a") (c "q");
    ]

let good = R.of_rules [ rule (c "a") (c "q") ]

let pending =
  R.of_rules
    [
      rule (c "b") (c "d");
      rule ~conds:[ (c "b", c "d") ] (c "a") (c "p");
      rule (c "a") (c "q");
    ]

let check label expected (r : M.result) =
  Printf.printf "%s: %s / %s\n%!" label
    (M.string_of_verdict r.church_rosser)
    (M.string_of_verdict r.coherence);
  let matches =
    match expected with
    | `Error -> (
        match r.church_rosser with
        | M.Error message -> Rewrite.Subproc.contains message "bound"
        | _ -> false)
    | `Yes -> r.church_rosser = M.Yes && r.coherence = M.Yes
    | `Maybe -> r.church_rosser = M.Maybe
  in
  if not matches then failwith (label ^ ": unexpected MFE verdict")

let () =
  if Array.length Sys.argv <> 3 then
    failwith "usage: mfe_integration.exe MAUDE_BIN MFE_DIR";
  let maude_bin = Sys.argv.(1) and mfe_dir = Sys.argv.(2) in
  let run = M.check ~timeout:15 ~maude_bin ~mfe_dir [] in
  check "single/non-executable JOIN witness" `Error (run bad);
  check "single/clean confluent" `Yes (run good);
  check "single/unconditional nonjoinable control" `Maybe (run pending);
  let observed = ref [] in
  let results =
    M.check_batch ~timeout:15 ~maude_bin ~mfe_dir
      ~on_result:(fun label result _ ->
        observed := (label, result) :: !observed)
      []
      [ ("bad", bad); ("good", good); ("pending", pending) ]
  in
  List.iter
    (fun (name, expected) ->
      check ("batch/" ^ name) expected (List.assoc name results))
    [ ("bad", `Error); ("good", `Yes); ("pending", `Maybe) ];
  if List.rev !observed <> results then failwith "batch callback differs";
  print_endline "mfe_integration: all tests passed"

module R = Rewrite.Rewrite_system
module P = Rewrite.Provenance

(* Independently replay the sidecar's positional instructions against each
   stored before-rule. This catches wrong indices, missing inserted guards,
   and a recipe attached to the wrong split clone. *)
let check_condition_recipes (journal : P.journal) =
  let rec pairs = function
    | [] -> []
    | l :: r :: rest -> (l, r) :: pairs rest
    | _ -> assert false
  in
  let rec splice at remove replacement xs =
    match (at, xs) with
    | 0, _ -> replacement @ if remove then List.tl xs else xs
    | n, x :: rest -> x :: splice (n - 1) remove replacement rest
    | _ -> assert false
  in
  Array.iter
    (fun (n : P.node) ->
      match (n.rule, n.parents) with
      | Some after, parent :: _ -> (
          match journal.nodes.(parent).rule with
          | None -> ()
          | Some before ->
              let maps =
                List.filter (fun (tag, _, _) -> tag = "condition-map") n.recipes
              in
              if maps <> [] then (
                assert (List.length maps = List.length before.conds);
                let slots =
                  List.concat_map
                    (function
                      | _, "old" :: old :: "new" :: slots, terms ->
                          let old = int_of_string old in
                          let slots = List.map int_of_string slots in
                          let expected =
                            List.nth before.conds old
                            :: List.map (List.nth after.conds) slots
                          in
                          assert (pairs terms = expected);
                          slots
                      | _ -> assert false)
                    maps
                in
                assert (
                  List.sort Int.compare slots
                  = List.init (List.length after.conds) Fun.id));
              let edits =
                List.filter
                  (fun (tag, _, _) -> tag = "condition-edit")
                  n.recipes
              in
              if edits <> [] then (
                let conds =
                  List.fold_left
                    (fun cs -> function
                      | ( _,
                          "condition" :: i :: "replacement-count" :: count :: _,
                          l :: r :: terms ) ->
                          let i = int_of_string i in
                          assert (List.nth cs i = (l, r));
                          let replacement = pairs terms in
                          assert (List.length replacement = int_of_string count);
                          splice i true replacement cs
                      | _ -> assert false)
                    before.conds edits
                in
                let theta =
                  List.filter_map
                    (function
                      | "substitution", [ v ], [ term ] -> Some (v, term)
                      | _ -> None)
                    n.recipes
                in
                let conds =
                  List.map
                    (fun (l, r) -> (R.subst theta l, R.subst theta r))
                    conds
                in
                let conds =
                  List.fold_left
                    (fun cs -> function
                      | "condition-insert", "condition" :: i :: _, [ l; r ] ->
                          splice (int_of_string i) false [ (l, r) ] cs
                      | _ -> cs)
                    conds n.recipes
                in
                assert (after.lhs = R.subst theta before.lhs);
                assert (after.rhs = R.subst theta before.rhs);
                assert (after.conds = conds)))
      | _ -> ())
    journal.nodes

let () =
  let a = R.App ("a", []) and b = R.App ("b", []) in
  let rule = { R.lhs = a; rhs = b; conds = []; owise = false } in
  let (), sys, journal =
    P.capture [] (fun () ->
        let rules = P.generated "fixture" [ rule; { rule with rhs = b } ] in
        ((), R.of_rules (P.map "copy" (fun r -> { r with rhs = r.rhs }) rules)))
  in
  assert (List.length sys.rules = 2);
  assert (List.length journal.outputs = 2);
  assert (List.nth journal.outputs 0 <> List.nth journal.outputs 1);
  assert (Array.length journal.nodes = 4);
  assert (not (P.enabled ()));
  let refused =
    try
      ignore
        (P.capture [] (fun () ->
             ((), R.of_rules (P.map "bad-parent" Fun.id [ rule ]))));
      false
    with Failure _ -> true
  in
  assert refused;
  let (), _, rolled =
    P.capture [] (fun () ->
        let rs = P.generated "kept" [ rule ] in
        let mark = P.mark () in
        P.reuse "aborted-reflection" rs;
        P.rollback mark;
        ((), R.of_rules rs))
  in
  assert (Array.length rolled.nodes = 1);
  assert (rolled.outputs = [ 0 ]);
  let x = R.Var "x" and y = R.Var "y" in
  let folded =
    {
      R.lhs = R.App ("f", [ x ]);
      rhs = y;
      conds = [ (R.App ("g", [ x ]), y) ];
      owise = false;
    }
  in
  let (), _, recipes =
    P.capture [] (fun () ->
        let rs =
          P.generated "fixture"
            [ folded; { rule with lhs = R.App ("g", [ x ]) } ]
        in
        ((), Rewrite.Crc_surface.fold_premise_binders (R.of_rules rs)))
  in
  let reachable = Hashtbl.create 32 in
  let rec walk id =
    if not (Hashtbl.mem reachable id) then (
      Hashtbl.add reachable id ();
      List.iter walk recipes.nodes.(id).parents)
  in
  List.iter walk recipes.outputs;
  assert (
    Array.exists
      (fun (n : P.node) ->
        Hashtbl.mem reachable n.id
        && List.exists (fun (tag, _, _) -> tag = "fold") n.recipes)
      recipes.nodes);
  let ok = function Ok x -> x | Error _ -> failwith "load" in
  let spec =
    Spectec.parse_spec_files [ "../../specs/impty/base/spec.spectec" ]
    |> ok |> Spectec.elaborate_and_algorithmize |> ok
  in
  List.iter
    (fun target ->
      let before = Rewrite.compile ~target spec in
      let traced, journal = Rewrite.compile_with_provenance ~target spec in
      let again, journal2 = Rewrite.compile_with_provenance ~target spec in
      assert (before.system = traced.system && traced.system = again.system);
      assert (List.length traced.system.rules = List.length journal.outputs);
      assert (journal = journal2);
      check_condition_recipes journal;
      (* These paths are shared with Success_derivation's source index. A
       compiler-only head/result/inner/expression vocabulary cannot join it. *)
      Array.iter
        (fun (n : P.node) ->
          if n.stage = "source.occurrence" then
            List.iter
              (fun (s : P.source) ->
                assert (
                  not
                    (List.exists
                       (fun part ->
                         List.mem part
                           [ "head"; "result"; "inner"; "expression" ])
                       s.path)))
              n.sources)
        journal.nodes;
      (if target = Rewrite.Analysis then
         let mapped =
           Array.exists
             (fun (n : P.node) ->
               n.stage = "Reflect.hoist_matchers.conditions"
               && List.exists
                    (fun (tag, _, _) -> tag = "condition-map")
                    n.recipes)
             journal.nodes
         in
         assert mapped);
      assert (
        Array.exists
          (fun (n : P.node) -> n.stage = "Monomorphize.clone")
          journal.nodes);
      assert (
        List.exists
          (fun id ->
            List.exists
              (fun (s : P.source) -> s.candidate <> None)
              (P.sources journal id))
          journal.outputs))
    [ Rewrite.Analysis; Rewrite.Execution ];
  (* Input slot zero is conclusion slot one: compressed indices must not be
     presented as original source locations, even when no head guard exists. *)
  let file = Filename.temp_file "provenance-input-position" ".spectec" in
  Fun.protect
    ~finally:(fun () -> Sys.remove file)
    (fun () ->
      let ch = open_out file in
      output_string ch
        "var n : nat\n\
         relation Reverse : nat |- nat\n\
        \  hint(input %1)\n\
         rule Reverse : n |- n\n";
      close_out ch;
      let spec =
        Spectec.parse_spec_files [ file ]
        |> ok |> Spectec.elaborate_and_algorithmize |> ok
      in
      let plain = Rewrite.compile ~target:Analysis spec in
      let traced, journal =
        Rewrite.compile_with_provenance ~target:Analysis spec
      in
      assert (plain.system = traced.system);
      assert (
        Array.exists
          (fun (n : P.node) ->
            List.exists
              (fun (tag, path, _) ->
                tag = "input-position"
                && path = [ "argument"; "0"; "conclusion"; "1" ])
              n.recipes)
          journal.nodes));
  print_endline "test_interp_provenance: passed"

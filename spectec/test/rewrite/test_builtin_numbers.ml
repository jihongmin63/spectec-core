(* Ground numeric builtin reductions through the emitted P4 execution module.
   The first two aggregates and both int_to_bits functions have no original
   local oracle: their expected values follow the pinned later-upstream contract. *)
module R = Rewrite.Rewrite_system
module M = Rewrite.Maude_run
module TM = Rewrite.To_maude
module V = Lang.Il.Value
module Ty = Lang.Il.Typ

let unwrap = function
  | Ok x -> x
  | Error e ->
      failwith
        (Spectec.Error.to_diagnostics e
        |> Spectec.Diagnostic.Render.render_bag
             ~ansi:Spectec.Diagnostic.Ansi.plain)

let bi = Bigint.of_int
let vi n = V.int (bi n)
let vn n = V.nat (bi n)
let overflowing_index = Bigint.of_string "4611686018427387904"
let unknown_location = Common.Location.Unknown
let ints ns =
  V.list Common.Annotated.(Ty.int $ unknown_location) (List.map vi ns)
let bits bs =
  V.list Common.Annotated.(Ty.bool $ unknown_location) (List.map V.bool bs)

type case = { label : string; name : string; args : V.t list; expected : string option }

let value label name args expected = { label; name; args; expected = Some expected }
let partial label name args = { label; name; args; expected = None }

let compact (s : string) : string =
  String.to_seq s
  |> Seq.filter (function ' ' | '\n' | '\t' | '\r' -> false | _ -> true)
  |> String.of_seq

let cases =
  [
    value "sum-empty" "sum_int" [ ints [] ] "int(0)";
    value "sum-mixed" "sum_int" [ ints [ -3; 5; 7 ] ] "int(9)";
    value "max-negative" "max_int" [ ints [ -7; -3; -9 ] ] "int(-3)";
    partial "max-empty" "max_int" [ ints [] ];
    value "min-empty" "min_int" [ ints [] ] "int(0)";
    value "min-negative" "min_int" [ ints [ 4; -5; 2 ] ] "int(-5)";
    value "unsigned-empty" "bits_to_int_unsigned" [ bits [] ] "int(0)";
    value "unsigned-bits" "bits_to_int_unsigned"
      [ bits [ true; false; true ] ] "int(5)";
    partial "signed-empty" "bits_to_int_signed" [ bits [] ];
    value "signed-negative" "bits_to_int_signed"
      [ bits [ true; false; false ] ] "int(-4)";
    value "signed-positive" "bits_to_int_signed"
      [ bits [ false; true; true ] ] "int(3)";
    value "replace-low" "bitacc_replace" [ vi 15; vi 2; vi 1; vi 0 ]
      "int(9)";
    value "replace-unmasked" "bitacc_replace" [ vi 0; vi 1; vi 0; vi 4 ]
      "int(4)";
    value "replace-negative-rhs" "bitacc_replace"
      [ vi 0; vi 0; vi 0; vi (-1) ] "int(-1)";
    partial "replace-negative-low" "bitacc_replace"
      [ vi 0; vi 1; vi (-1); vi 1 ];
    partial "replace-reversed" "bitacc_replace" [ vi 0; vi 0; vi 1; vi 1 ];
    partial "replace-index-overflow" "bitacc_replace"
      [ vi 0; V.int overflowing_index; V.int overflowing_index; vi 1 ];
    value "unsigned-width-zero" "int_to_bits_unsigned" [ vn 0; vi 9 ] "nil";
    value "unsigned-width-four" "int_to_bits_unsigned" [ vn 4; vi 9 ]
      "cons(bool(true), cons(bool(false), cons(bool(false), cons(bool(true), nil))))";
    value "signed-negative-width-four" "int_to_bits_signed" [ vn 4; vi (-3) ]
      "cons(bool(true), cons(bool(true), cons(bool(false), cons(bool(true), nil))))";
    value "signed-width-zero" "int_to_bits_signed" [ vn 0; vi (-1) ] "nil";
    partial "unsigned-width-over-cap" "int_to_bits_unsigned"
      [ vn 2049; vi 0 ];
    partial "signed-width-over-cap" "int_to_bits_signed" [ vn 2049; vi 0 ];
  ]
  @
  if Sys.getenv_opt "SPECTEC_NUMERIC_TEST_CAP" = Some "1" then
    let bitlist b =
      List.fold_right
        (fun bit tail -> "cons(bool(" ^ string_of_bool bit ^ "), " ^ tail ^ ")")
        (List.init 2048 (fun _ -> b)) "nil"
    in
    [
      value "unsigned-width-cap" "int_to_bits_unsigned" [ vn 2048; vi 0 ]
        (bitlist false);
      value "signed-width-cap" "int_to_bits_signed" [ vn 2048; vi (-1) ]
        (bitlist true);
    ]
  else []

let check_native_registry () =
  let module B = Interp.Builtins in
  let builtins = B.make Builtins_p4.builtins in
  let id name = Common.Annotated.(name $ unknown_location) in
  let call name args =
    builtins.invoke
      ~callback:(fun _ _ _ -> failwith "numeric builtin called back")
      (id name) [] args
  in
  List.iter
    (fun name ->
      if not (builtins.is_builtin (id name)) then
        failwith ("unregistered numeric builtin: " ^ name))
    [
      "sum_int"; "max_int"; "min_int"; "bits_to_int_unsigned";
      "bits_to_int_signed"; "int_to_bits_unsigned"; "int_to_bits_signed";
      "bitacc_replace";
    ];
  let expect_value label name args expected =
    match call name args with
    | Ok got when V.eq got expected -> ()
    | _ -> failwith ("native value mismatch: " ^ label)
  in
  let expect_error label name args =
    match call name args with
    | Error _ -> ()
    | Ok _ -> failwith ("native partiality mismatch: " ^ label)
  in
  let expect_overflow label name args =
    match (try Ok (call name args) with Z.Overflow -> Error ()) with
    | Error () -> ()
    | Ok _ -> failwith ("native overflow exception mismatch: " ^ label)
  in
  expect_value "sum-empty" "sum_int" [ ints [] ] (vi 0);
  expect_value "sum-mixed" "sum_int" [ ints [ -3; 5; 7 ] ] (vi 9);
  expect_value "min-empty" "min_int" [ ints [] ] (vi 0);
  expect_value "min-negative" "min_int" [ ints [ 4; -5; 2 ] ] (vi (-5));
  expect_value "max-negative" "max_int" [ ints [ -7; -3; -9 ] ]
    (vi (-3));
  expect_error "max-empty" "max_int" [ ints [] ];
  expect_error "signed-empty" "bits_to_int_signed" [ bits [] ];
  expect_value "replace-unmasked" "bitacc_replace"
    [ vi 0; vi 1; vi 0; vi 4 ] (vi 4);
  expect_error "replace-reversed" "bitacc_replace"
    [ vi 0; vi 0; vi 1; vi 1 ];
  expect_overflow "replace-index-overflow" "bitacc_replace"
    [ vi 0; V.int overflowing_index; V.int overflowing_index; vi 1 ];
  expect_value "unsigned-zero-width" "int_to_bits_unsigned"
    [ vn 0; vi 9 ] (bits []);
  expect_value "signed-negative" "int_to_bits_signed"
    [ vn 4; vi (-3) ] (bits [ true; true; false; true ]);
  expect_error "unsigned-width-2049" "int_to_bits_unsigned"
    [ vn 2049; vi 0 ];
  expect_error "signed-width-2049" "int_to_bits_signed"
    [ vn 2049; vi 0 ];
  (match call "int_to_bits_unsigned" [ vn 2048; vi 1 ] with
  | Ok got when List.length (V.get_list got) = 2048 -> ()
  | _ -> failwith "native unsigned width 2048 boundary");
  (match call "int_to_bits_signed" [ vn 2048; vi (-1) ] with
  | Ok got when List.length (V.get_list got) = 2048 -> ()
  | _ -> failwith "native signed width 2048 boundary")

let check_structural spec =
  let app f args = R.App (f, args) in
  let rec pos n =
    if n = 1 then app "bone" []
    else if n land 1 = 0 then app "bd0" [ pos (n / 2) ]
    else app "bd1" [ pos (n / 2) ]
  in
  let nat n = if n = 0 then app "bzero" [] else pos n in
  let int n =
    if n >= 0 then app "int_pos" [ nat n ]
    else app "int_neg" [ nat (-n - 1) ]
  in
  let huge_index = app "int_pos" [ app "bd0" [ nat (1 lsl 61) ] ] in
  let bool b = app (if b then "true" else "false") [] in
  let list xs =
    List.fold_right (fun x xs -> app "cons" [ x; xs ]) xs (app "nil" [])
  in
  let examples =
    [
      ("sum-empty", "sum_int", [ list [] ], Some (int 0));
      ( "sum-mixed", "sum_int",
        [ list (List.map int [ -3; 5; 7 ]) ],
        Some (int 9) );
      ( "max-negative", "max_int",
        [ list (List.map int [ -7; -3; -9 ]) ],
        Some (int (-3)) );
      ("max-empty", "max_int", [ list [] ], None);
      ("min-empty", "min_int", [ list [] ], Some (int 0));
      ( "min-negative", "min_int",
        [ list (List.map int [ 4; -5; 2 ]) ],
        Some (int (-5)) );
      ("unsigned-empty", "bits_to_int_unsigned", [ list [] ], Some (int 0));
      ( "unsigned-bits", "bits_to_int_unsigned",
        [ list (List.map bool [ true; false; true ]) ],
        Some (int 5) );
      ("signed-empty", "bits_to_int_signed", [ list [] ], None);
      ( "signed-positive", "bits_to_int_signed",
        [ list (List.map bool [ false; true; true ]) ],
        Some (int 3) );
      ( "signed-negative", "bits_to_int_signed",
        [ list (List.map bool [ true; false; false ]) ],
        Some (int (-4)) );
      ( "unsigned-zero-width", "int_to_bits_unsigned",
        [ nat 0; int 9 ],
        Some (list []) );
      ( "signed-negative-width-four", "int_to_bits_signed",
        [ nat 4; int (-3) ],
        Some (list (List.map bool [ true; true; false; true ])) );
      ( "unsigned-negative-width-four", "int_to_bits_unsigned",
        [ nat 4; int (-3) ],
        Some (list (List.map bool [ true; true; false; true ])) );
      ( "unsigned-positive-width-four", "int_to_bits_unsigned",
        [ nat 4; int 9 ],
        Some (list (List.map bool [ true; false; false; true ])) );
      ( "signed-width-zero", "int_to_bits_signed",
        [ nat 0; int (-1) ], Some (list []) );
      ( "replace-low", "bitacc_replace",
        [ int 15; int 2; int 1; int 0 ], Some (int 9) );
      ( "replace-unmasked", "bitacc_replace",
        [ int 0; int 1; int 0; int 4 ],
        Some (int 4) );
      ( "replace-negative-base", "bitacc_replace",
        [ int (-8); int 2; int 1; int 1 ], Some (int (-6)) );
      ( "replace-negative-rhs", "bitacc_replace",
        [ int 0; int 0; int 0; int (-1) ],
        Some (int (-1)) );
      ( "replace-reversed", "bitacc_replace",
        [ int 0; int 0; int 1; int 1 ],
        None );
      ( "replace-index-overflow", "bitacc_replace",
        [ int 0; huge_index; huge_index; int 1 ], None );
      ( "unsigned-width-over-cap", "int_to_bits_unsigned",
        [ nat 2049; int 0 ],
        None );
    ]
    @
    if Sys.getenv_opt "SPECTEC_NUMERIC_TEST_CAP" = Some "1" then
      [
        ( "unsigned-width-cap", "int_to_bits_unsigned",
          [ nat 2048; int 0 ],
          Some (list (List.init 2048 (fun _ -> bool false))) );
        ( "signed-width-cap", "int_to_bits_signed",
          [ nat 2048; int (-1) ],
          Some (list (List.init 2048 (fun _ -> bool true))) );
      ]
    else []
  in
  let analysis = Rewrite.compile ~target:Rewrite.Analysis spec in
  let roots =
    List.map (fun (_, name, _, _) -> "$" ^ name) examples
    |> List.sort_uniq String.compare
  in
  let analysis_slice = R.slice analysis.system ~roots in
  List.iter
    (fun head ->
      if not (List.mem head (R.defined_heads analysis_slice)) then
        failwith ("missing Analysis numeric rule: " ^ head))
    roots;
  let module_text =
    Rewrite.To_mfe.module_of_system ~module_name:"NUMBERS"
      ~prune_signature:true ~sig_rules:analysis.system.rules analysis.spec
      analysis_slice
  in
  (* MFE treats isStuckHead as an uninterpreted analysis guard. For these
     ground reductions, complete it with the same head test as To_maude:
     defined heads are stuck, constructor heads are values. The actual
     Analysis export above is unchanged. *)
  let module_text =
    let mi = Rewrite.Maude_ident.id in
    let lines = String.split_on_char '\n' module_text in
    let arg_sorts sym arity =
      let prefix = "  op " ^ mi sym ^ " : " in
      let declaration =
        match List.find_opt (String.starts_with ~prefix) lines with
        | Some line -> String.sub line (String.length prefix)
                         (String.length line - String.length prefix)
        | None -> failwith ("missing MFE operator signature: " ^ sym)
      in
      let before_arrow =
        String.sub declaration 0 (String.index declaration '-') |> String.trim
      in
      let sorts =
        String.split_on_char ' ' before_arrow
        |> List.filter (fun s -> s <> "")
      in
      if List.length sorts <> arity then
        failwith ("MFE arity mismatch: " ^ sym);
      sorts
    in
    let defined = R.defined_heads analysis.system in
    let heads =
      Rewrite.Maude_sorts.symbol_arities Rewrite.To_ctrs.Structural
        analysis_slice.rules
      |> List.filter (fun (sym, _) -> sym <> "isStuckHead")
    in
    let classify (sym, arity) =
      let args = arg_sorts sym arity in
      let pattern =
        mi sym
        ^ if args = [] then ""
          else
            "("
            ^ (List.mapi
                 (fun i sort -> Printf.sprintf "V%d:%s" i sort)
                 args
              |> String.concat ", ")
            ^ ")"
      in
      Printf.sprintf "  eq isStuckHead(%s) = %s .\n" pattern
        (if List.mem sym defined then "true" else "false")
    in
    let suffix = "endm)\n" in
    if not (String.ends_with ~suffix module_text) then
      failwith "unexpected analysis module ending";
    String.sub module_text 0 (String.length module_text - String.length suffix)
    ^ String.concat "" (List.map classify heads) ^ suffix
  in
  let print =
    Rewrite.Maude_sorts.print_term Rewrite.To_ctrs.Structural
      (Hashtbl.create 0)
  in
  let starts =
    List.map (fun (_, name, args, _) -> app ("$" ^ name) args) examples
  in
  let commands =
    List.map
      (fun start -> "(red in NUMBERS : " ^ print start ^ " .)\n")
      starts
    @ [
        "(red in NUMBERS : isStuckHead($max-int(nil)) .)\n";
        "(red in NUMBERS : isStuckHead($sum-int(cons($max-int(nil), nil))) .)\n";
        "(red in NUMBERS : isStuckHead(bone) .)\n";
        "(red in NUMBERS : bone .)\n";
      ]
  in
  let feed =
    "load " ^ Unix.realpath "../../tools/mfe/src/mfe.maude" ^ "\n"
    ^ module_text ^ "\n"
    ^ String.concat "" commands
  in
  let result_count = ref 0 in
  let keep line =
    if String.starts_with ~prefix:"result " line then incr result_count;
    not (String.starts_with ~prefix:"MFE> >" line)
  in
  let maude_dir = Unix.realpath "../../tools/maude" in
  let env =
    Array.append [| "MAUDE_LIB=" ^ maude_dir |]
      (Unix.environment ()
      |> Array.to_list
      |> List.filter (fun entry ->
             not (String.starts_with ~prefix:"MAUDE_LIB=" entry))
      |> Array.of_list)
  in
  let output, timed_out =
    Rewrite.Subproc.run ~env ~keep
      ~done_when:(fun _ -> !result_count >= List.length examples + 4)
      ~cmd:[ Unix.realpath "../../tools/maude/maude"; "-no-banner" ]
      ~feed ~timeout:90 ()
  in
  (match Sys.getenv_opt "SPECTEC_NUMERIC_DEBUG_DIR" with
  | None -> ()
  | Some dir ->
      let save filename data =
        let oc = open_out (Filename.concat dir filename) in
        output_string oc data;
        close_out oc
      in
      save "structural-module.maude" module_text;
      save "structural-output.txt" output);
  if timed_out then failwith "structural Maude reduction timed out";
  let rec results acc = function
    | [] -> List.rev acc
    | line :: rest when String.starts_with ~prefix:"result " line ->
        let rec term lines = function
          | [] -> (String.concat " " (List.rev lines), [])
          | line :: rest
            when String.starts_with ~prefix:"MFE>" line
                 || String.starts_with ~prefix:"result " line ->
              (String.concat " " (List.rev lines), line :: rest)
          | line :: rest -> term (String.trim line :: lines) rest
        in
        let value, rest = term [] rest in
        results (value :: acc) rest
    | _ :: rest -> results acc rest
  in
  let got = results [] (String.split_on_char '\n' output) in
  if List.length got < List.length examples + 4 then
    failwith
      (Printf.sprintf "structural reductions missing: %d/%d; output: %s"
         (List.length got) (List.length examples)
         (String.sub output 0 (min 200 (String.length output))));
  List.iter2
    (fun (label, name, _, expected) got ->
      let ok =
        match expected with
        | Some expected -> compact got = compact (print expected)
        | None -> Rewrite.Subproc.contains got
                    (Rewrite.Maude_ident.id ("$" ^ name))
      in
      if not ok then
        failwith
          (Printf.sprintf "structural %s expected %s, got %s" label
             (match expected with Some e -> print e | None -> "partial") got))
    examples (List.filteri (fun i _ -> i < List.length examples) got);
  let stuck_defined = List.nth got (List.length examples) in
  let stuck_nested = List.nth got (List.length examples + 1) in
  let value_ctor = List.nth got (List.length examples + 2) in
  if
    compact stuck_defined <> "true"
    || compact stuck_nested <> "true"
    || compact value_ctor <> "false"
  then
    failwith "structural stuck-head completion misclassified a head";
  Printf.printf "test_builtin_numbers: %d structural reductions passed\n"
    (List.length examples)

let () =
  check_native_registry ();
  let spec =
    (Spectec.collect_spec_files "../../specs/p4"
    @ [ "builtin-numbers.spectec" ])
    |> Spectec.parse_spec_files |> unwrap
    |> Spectec.elaborate_and_algorithmize |> unwrap
  in
  if Sys.getenv_opt "SPECTEC_NUMERIC_SKIP_STRUCTURAL" <> Some "1" then
    check_structural spec;
  let compiled = Rewrite.compile ~target:Rewrite.Execution spec in
  let module_text =
    match Sys.getenv_opt "SPECTEC_NUMERIC_MODULE_OVERRIDE" with
    | None -> TM.module_of_system compiled.spec compiled.system
    | Some path ->
        let ic = open_in path in
        Fun.protect ~finally:(fun () -> close_in ic) (fun () ->
            really_input_string ic (in_channel_length ic))
  in
  let starts =
    List.map
      (fun c ->
        let args = List.map (TM.meta_term_of_value compiled.spec) c.args in
        Printf.sprintf "'%s[%s]"
          (Rewrite.Maude_ident.id ("$" ^ c.name))
          (String.concat ", " args))
      cases
  in
  (match Sys.getenv_opt "SPECTEC_NUMERIC_DEBUG_DIR" with
  | None -> ()
  | Some dir ->
      let write name body =
        let oc = open_out (Filename.concat dir name) in
        output_string oc body;
        close_out oc
      in
      write "module.maude" module_text;
      write "starts.txt" (String.concat "\n" starts ^ "\n"));
  let results =
    M.run_batch ~maude_bin:"../../tools/maude/maude" ~timeout:180
      ~defined_heads:(TM.maude_defined_heads compiled.system)
      ~module_text ~starts ()
  in
  if List.length results <> List.length cases then failwith "numeric result count";
  let failures = ref 0 in
  List.iter2
    (fun c actual ->
      let ok =
        match (c.expected, actual) with
        | Some expected, M.Reduced got ->
            compact got = compact expected
            || (compact expected = "nil" && compact got = "(nil).List")
        | None, M.Stuck _ -> true
        | _ -> false
      in
      if not ok then (
        incr failures;
        Printf.eprintf "FAIL %s: %s\n" c.label (M.string_of_result actual)))
    cases results;
  if !failures > 0 then failwith (Printf.sprintf "%d numeric failures" !failures);
  Printf.printf "test_builtin_numbers: %d reductions passed\n"
    (List.length cases)

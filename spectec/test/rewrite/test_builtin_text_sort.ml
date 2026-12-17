module R = Rewrite.Rewrite_system
module M = Rewrite.Maude_run

let maude_bin =
  if Sys.file_exists "spectec/tools/maude/maude" then "spectec/tools/maude/maude"
  else "../../tools/maude/maude"

module String_map = Map.Make (String)

let rec match_term env pattern value =
  match (pattern, value) with
  | R.Var name, value -> (
      match String_map.find_opt name env with
      | None -> Some (String_map.add name value env)
      | Some prior when prior = value -> Some env
      | Some _ -> None)
  | R.App (p, ps), R.App (v, vs)
    when p = v && List.length ps = List.length vs ->
      List.fold_left2
        (fun acc p v -> Option.bind acc (fun env -> match_term env p v))
        (Some env) ps vs
  | _ -> None

let rec substitute env = function
  | R.Var name -> (
      match String_map.find_opt name env with
      | Some value -> value
      | None -> failwith ("unbound rewrite variable " ^ name))
  | R.App (name, args) -> R.App (name, List.map (substitute env) args)

let reducer (system : R.t) =
  let by_head = Hashtbl.create 127 in
  List.iter
    (fun (rule : R.rule) ->
      match rule.lhs with
      | R.App (head, _) ->
          Hashtbl.replace by_head head
            (rule :: Option.value ~default:[] (Hashtbl.find_opt by_head head))
      | R.Var _ -> ())
    system.rules;
  let fuel = ref 2000000 in
  let rec norm term =
    decr fuel;
    if !fuel < 0 then failwith "structural reducer exhausted fuel";
    let term =
      match term with
      | R.Var _ -> term
      | R.App (name, args) -> R.App (name, List.map norm args)
    in
    match term with
    | R.Var _ -> term
    | R.App (name, _) -> (
        let rules = Option.value ~default:[] (Hashtbl.find_opt by_head name) |> List.rev in
        match List.find_map (apply term) rules with
        | None -> term
        | Some next when next = term -> term
        | Some next -> norm next)
  and apply term (rule : R.rule) =
    let rec conds env = function
      | [] -> Some (substitute env rule.rhs)
      | (lhs, rhs) :: rest ->
          let left = norm (substitute env lhs) in
          Option.bind (match_term env rhs left) (fun env -> conds env rest)
    in
    Option.bind (match_term String_map.empty rule.lhs term) (fun env ->
        conds env rule.conds)
  in
  norm

let app name args = R.App (name, args)
let nil = app "nil" []
let cons a b = app "cons" [ a; b ]
let list xs = List.fold_right cons xs nil
let rec nat n =
  if n = 0 then app "bzero" []
  else if n = 1 then app "bone" []
  else if n mod 2 = 0 then app "bd0" [ nat (n / 2) ]
  else app "bd1" [ nat (n / 2) ]
let text_value s =
  String.to_seq s |> List.of_seq
  |> List.map (fun c -> app "chr" [ nat (Char.code c) ])
  |> list

let fail name got expected =
  failwith (Printf.sprintf "%s: expected %s, got %s" name expected got)

let compact_term s =
  let out = Buffer.create (String.length s) in
  let quoted = ref false and escaped = ref false in
  String.iter
    (fun c ->
      if !quoted then (
        Buffer.add_char out c;
        if !escaped then escaped := false
        else if c = '\\' then escaped := true
        else if c = '"' then quoted := false)
      else if c = '"' then (quoted := true; Buffer.add_char out c)
      else if c <> ' ' && c <> '\n' && c <> '\t' then Buffer.add_char out c)
    s;
  Buffer.contents out

let check_reduced name result expected =
  match result with
  | M.Reduced got when compact_term got = compact_term expected -> ()
  | result -> fail name (M.string_of_result result) expected

let check_stuck name = function
  | M.Stuck _ -> ()
  | result -> fail name (M.string_of_result result) "stuck reduction"

let load () =
  let path = Filename.temp_file "text_sort_builtin" ".spectec" in
  let oc = open_out path in
  output_string oc
    {|builtin dec $text_to_int(text) : int
builtin dec $split_text(text, text) : text*
builtin dec $sort_<X>((nat, X)*) : (nat, X)*
dec $hex_test() : int
def $hex_test() = $text_to_int("0xFF")
dec $wrap_test() : int
def $wrap_test() = $text_to_int("0x4000000000000000")
dec $split_test() : text*
def $split_test() = $split_text(",a,,", ",")
dec $sort_test() : (nat, text)*
def $sort_test() = $sort_<text>([ (2, "a"), (1, "b"), (2, "c") ])
dec $decimal_max_test() : int
def $decimal_max_test() = $text_to_int("4611686018427387903")
dec $decimal_min_test() : int
def $decimal_min_test() = $text_to_int("-4611686018427387904")
dec $underscore_test() : int
def $underscore_test() = $text_to_int("1__2_")
dec $negative_wrap_test() : int
def $negative_wrap_test() = $text_to_int("-0x4000000000000001")
dec $negative_min_test() : int
def $negative_min_test() = $text_to_int("-0x4000000000000000")
dec $unsigned_decimal_test() : int
def $unsigned_decimal_test() = $text_to_int("0u9223372036854775807")
dec $unsigned_decimal_upper_test() : int
def $unsigned_decimal_upper_test() = $text_to_int("0U4611686018427387904")
dec $negative_unsigned_test() : int
def $negative_unsigned_test() = $text_to_int("-0u4611686018427387904")
dec $overflow_test() : int
def $overflow_test() = $text_to_int("4611686018427387904")
dec $invalid_digit_test() : int
def $invalid_digit_test() = $text_to_int("0xG")
dec $empty_parse_test() : int
def $empty_parse_test() = $text_to_int("")
dec $split_empty_test() : text*
def $split_empty_test() = $split_text("", ",")
dec $split_invalid_test() : text*
def $split_invalid_test() = $split_text("abc", "ab")
dec $split_multibyte_test() : text*
def $split_multibyte_test() = $split_text("aéa", "é")
dec $sort_empty_test() : (nat, text)*
def $sort_empty_test() = $sort_<text>([])
dec $sort_single_test() : (nat, text)*
def $sort_single_test() = $sort_<text>([ (3, "only") ])
dec $sort_sorted_test() : (nat, text)*
def $sort_sorted_test() = $sort_<text>([ (1, "first"), (1, "second"), (2, "third") ])
dec $sort_reversed_test() : (nat, text)*
def $sort_reversed_test() = $sort_<text>([ (3, "high"), (2, "middle"), (1, "low") ])
|};
  close_out oc;
  let result =
    match Spectec.parse_spec_files [ path ] with
    | Error _ -> failwith "parse text/sort test spec"
    | Ok spec -> (
        match Spectec.elaborate_and_algorithmize spec with
        | Error _ -> failwith "elaborate text/sort test spec"
        | Ok spec -> spec)
  in
  Sys.remove path;
  result

let () =
  let spec = load () in
  let compiled = Rewrite.compile ~target:Rewrite.Execution spec in
  let module_text = Rewrite.To_maude.module_of_system compiled.spec compiled.system in
  let heads = Rewrite.To_maude.maude_defined_heads compiled.system in
  let run name =
    let result_sort =
      if String.starts_with ~prefix:"$split_" name
         || String.starts_with ~prefix:"$sort_" name
      then "List"
      else "IntV"
    in
    let start = "'" ^ Rewrite.Maude_ident.id name ^ "." ^ result_sort in
    M.run ~maude_bin ~module_text ~start ~defined_heads:heads ()
  in
  check_reduced "native/hex-prefix"
    (run "$hex_test") "int(255)";
  check_reduced "native/unsigned-wrap"
    (run "$wrap_test")
    "int(-4611686018427387904)";
  check_reduced "native/split-empty-fields"
    (run "$split_test")
    "cons(nil, cons(txt(\"a\"), cons(nil, cons(nil, nil))))";
  check_reduced "native/sort-stable-ties" (run "$sort_test")
    "cons(tuple(nat(1), txt(\"b\")), cons(tuple(nat(2), txt(\"a\")), cons(tuple(nat(2), txt(\"c\")), nil)))";
  check_reduced "native/decimal-max" (run "$decimal_max_test")
    "int(4611686018427387903)";
  check_reduced "native/decimal-min" (run "$decimal_min_test")
    "int(-4611686018427387904)";
  check_reduced "native/underscores" (run "$underscore_test") "int(12)";
  check_reduced "native/negative-wrap" (run "$negative_wrap_test")
    "int(4611686018427387903)";
  check_reduced "native/negative-min-wrap" (run "$negative_min_test")
    "int(-4611686018427387904)";
  check_reduced "native/unsigned-decimal" (run "$unsigned_decimal_test")
    "int(-1)";
  check_reduced "native/unsigned-decimal-upper"
    (run "$unsigned_decimal_upper_test")
    "int(-4611686018427387904)";
  check_reduced "native/negative-unsigned"
    (run "$negative_unsigned_test")
    "int(-4611686018427387904)";
  check_stuck "native/decimal-overflow" (run "$overflow_test");
  check_stuck "native/invalid-digit" (run "$invalid_digit_test");
  check_stuck "native/empty-parse" (run "$empty_parse_test");
  check_reduced "native/empty-split" (run "$split_empty_test")
    "cons(nil, nil)";
  check_stuck "native/multibyte-separator" (run "$split_multibyte_test");
  check_stuck "native/multichar-separator" (run "$split_invalid_test");
  check_reduced "native/empty-sort" (run "$sort_empty_test") "(nil).List";
  check_reduced "native/singleton-sort" (run "$sort_single_test")
    "cons(tuple(nat(3), txt(\"only\")), nil)";
  check_reduced "native/already-sorted" (run "$sort_sorted_test")
    "cons(tuple(nat(1), txt(\"first\")), cons(tuple(nat(1), txt(\"second\")), cons(tuple(nat(2), txt(\"third\")), nil)))";
  check_reduced "native/reversed-sort" (run "$sort_reversed_test")
    "cons(tuple(nat(1), txt(\"low\")), cons(tuple(nat(2), txt(\"middle\")), cons(tuple(nat(3), txt(\"high\")), nil)))";
  let structural = Rewrite.compile ~target:Rewrite.Analysis spec in
  let reduce = reducer structural.system in
  let check_term name input expected =
    let got = reduce (app input []) in
    if got <> expected then
      fail name (R.string_of_term got) (R.string_of_term expected)
  in
  let check_partial name input =
    match reduce (app input []) with
    | R.App ("int_pos", _) | R.App ("int_neg", _)
    | R.App ("nil", []) | R.App ("cons", _) ->
        failwith (name ^ ": unexpected value")
    | _ -> ()
  in
  check_term "structural/hex-prefix" "$hex_test" (app "int_pos" [ nat 255 ]);
  check_term "structural/unsigned-decimal" "$unsigned_decimal_test"
    (app "int_neg" [ nat 0 ]);
  check_term "structural/unsigned-decimal-upper" "$unsigned_decimal_upper_test"
    (app "int_neg" [ nat ((1 lsl 62) - 1) ]);
  check_term "structural/decimal-max" "$decimal_max_test"
    (app "int_pos" [ nat ((1 lsl 62) - 1) ]);
  check_term "structural/decimal-min" "$decimal_min_test"
    (app "int_neg" [ nat ((1 lsl 62) - 1) ]);
  check_term "structural/negative-min-wrap" "$negative_min_test"
    (app "int_neg" [ nat ((1 lsl 62) - 1) ]);
  check_term "structural/negative-unsigned" "$negative_unsigned_test"
    (app "int_neg" [ nat ((1 lsl 62) - 1) ]);
  check_term "structural/negative-wrap" "$negative_wrap_test"
    (app "int_pos" [ nat ((1 lsl 62) - 1) ]);
  check_partial "structural/decimal-overflow" "$overflow_test";
  check_partial "structural/invalid-digit" "$invalid_digit_test";
  check_partial "structural/empty-parse" "$empty_parse_test";
  check_term "structural/split-empty-fields" "$split_test"
    (list [ nil; text_value "a"; nil; nil ]);
  check_term "structural/stable-ties" "$sort_test"
    (list
       [
         app "tuple" [ nat 1; text_value "b" ];
         app "tuple" [ nat 2; text_value "a" ];
         app "tuple" [ nat 2; text_value "c" ];
       ]);
  check_term "structural/empty-split" "$split_empty_test" (list [ nil ]);
  check_partial "structural/multichar-separator" "$split_invalid_test";
  check_partial "structural/multibyte-separator" "$split_multibyte_test";
  check_term "structural/empty-sort" "$sort_empty_test" nil;
  check_term "structural/singleton-sort" "$sort_single_test"
    (list [ app "tuple" [ nat 3; text_value "only" ] ]);
  check_term "structural/already-sorted" "$sort_sorted_test"
    (list [
      app "tuple" [ nat 1; text_value "first" ];
      app "tuple" [ nat 1; text_value "second" ];
      app "tuple" [ nat 2; text_value "third" ];
    ]);
  check_term "structural/reversed-sort" "$sort_reversed_test"
    (list [
      app "tuple" [ nat 1; text_value "low" ];
      app "tuple" [ nat 2; text_value "middle" ];
      app "tuple" [ nat 3; text_value "high" ];
    ]);
  (* Independent oracle corpus exercises every radix/sign path, including
     partial parses. This oracle is the unchanged local text_to_int contract. *)
  let corpus =
    [ "0"; "00_"; "+0"; "-0"; "+17"; "-17"; "0o17"; "0O17";
      "0b101"; "0B101"; "0xAf"; "0XAf"; "0u17"; "0U17";
      "-0o17"; "-0b101"; "+0xAf"; "-0u17"; "1__";
      "0x_FF"; "0u_1"; "_1"; "+_1"; "0b_1"; "0x"; "0x_";
      "0u9223372036854775808"; "-4611686018427387905";
      "0o8"; "0b2"; " 1"; "1 "; ""; "+"; "-"; "1.0";
      "0x7fffffffffffffff"; "-0x7fffffffffffffff";
      "0x8000000000000000"; "0u4611686018427387904";
      "-0u4611686018427387904"; "0u9223372036854775807" ]
  in
  let starts = List.map (fun s ->
      "'" ^ Rewrite.Maude_ident.id "$text_to_int" ^ "["
      ^ Rewrite.To_maude.meta_term_of_value compiled.spec (Lang.Il.Value.text s) ^ "]") corpus in
  let results = M.run_batch ~maude_bin ~module_text ~starts ~defined_heads:heads () in
  List.iter2 (fun s result ->
      let expected = try Some (int_of_string s) with Failure _ -> None in
      let structural_result = reduce (app "$text_to_int" [text_value s]) in
      match expected with
      | Some n ->
          check_reduced ("oracle/native/" ^ s) result (Printf.sprintf "int(%d)" n);
          let expected_term = if n >= 0 then app "int_pos" [nat n]
                              else app "int_neg" [nat (- (n + 1))] in
          if structural_result <> expected_term then
            fail ("oracle/structural/" ^ s) (R.string_of_term structural_result)
              (R.string_of_term expected_term)
      | None ->
          check_stuck ("oracle/native/" ^ s) result;
          (match structural_result with
           | R.App (("int_pos" | "int_neg"), _) -> failwith ("invalid parse accepted: " ^ s)
           | _ -> ())) corpus results;
  let module V = Lang.Il.Value in
  let module Ty = Lang.Il.Typ in
  let ty = Common.Annotated.(Ty.text $ Common.Location.Unknown) in
  let registered = Interp.Builtins.make Builtins_p4.builtins in
  let call name targs args =
    registered.invoke ~callback:(fun _ _ _ -> failwith "unexpected text/sort callback")
      Common.Annotated.(name $ Common.Location.Unknown) targs args
  in
  let expected_parts = V.list ty (List.map V.text [""; "a"; ""; ""]) in
  (match call "split_text" [] [V.text ",a,,"; V.text ","] with
   | Ok got when V.eq got expected_parts && got.note.typ = expected_parts.note.typ -> ()
   | _ -> failwith "split companion result or text* type mismatch");
  List.iter (fun sep -> match call "split_text" [] [V.text "abc"; V.text sep] with
      | Error _ -> () | Ok _ -> failwith "split companion accepted invalid separator")
    [""; "ab"; "é"];
  let pair n s = V.tuple [V.nat (Bigint.of_int n); V.text s] in
  let pairs = [pair 2 "a"; pair 1 "b"; pair 2 "c"] in
  let pair_typ = (List.hd pairs).note.typ in
  (match call "sort_" [ty] [V.list Common.Annotated.(pair_typ $ Common.Location.Unknown) pairs] with
   | Ok got when List.for_all2 V.eq (V.get_list got) [pair 1 "b"; pair 2 "a"; pair 2 "c"] -> ()
   | _ -> failwith "sort companion lost stable equal-key order");
  Printf.printf "test_builtin_text_sort: 42 initial checks, %d paired parser oracle cases, 5 companion checks passed\n"
    (List.length corpus)

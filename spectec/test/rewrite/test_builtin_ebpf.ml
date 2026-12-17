module R = Rewrite.Rewrite_system
module M = Rewrite.To_maude
module MI = Rewrite.Maude_ident
module Run = Rewrite.Maude_run
module Ebpf = Builtins_p4.Ebpf
module V = Lang.Il.Value

let maude_bin =
  if Sys.file_exists "spectec/tools/maude/maude" then
    "spectec/tools/maude/maude"
  else "../../tools/maude/maude"

let spec_dir =
  if Sys.file_exists "spectec/specs/p4" then "spectec/specs/p4"
  else "../../specs/p4"

let tool_dir name =
  let from_root = "spectec/tools/" ^ name in
  if Sys.file_exists from_root then from_root else "../../tools/" ^ name

let ($) = Common.Annotated.( $ )
let at = Common.Location.Unknown

let unwrap = function
  | Ok value -> value
  | Error _ -> failwith "P4 spec load failed"

let check name expected = function
  | Run.Reduced term when String.trim term = MI.id expected ->
      Printf.printf "PASS %s\n%!" name
  | result ->
      failwith (Printf.sprintf "%s expected %s: %s" name expected
        (Run.string_of_result result))

let normalize ~module_text ~heads start =
  match Run.run ~maude_bin ~timeout:120 ~module_text ~start ~defined_heads:heads () with
  | Run.Reduced term when String.trim term = "$downerr" ->
      failwith ("invalid Maude meta term: " ^ start)
  | Run.Reduced term -> String.trim term
  | result -> failwith ("expected term did not normalize: " ^ Run.string_of_result result)

let check_equiv ~module_text ~heads name ~actual ~expected =
  let got = normalize ~module_text ~heads actual in
  let want = normalize ~module_text ~heads expected in
  if got <> want then failwith (name ^ "\nactual: " ^ got ^ "\nexpected: " ^ want);
  Printf.printf "PASS %s\n%!" name

let check_stuck ~module_text ~heads name start =
  match Run.run ~maude_bin ~timeout:120 ~module_text ~start
          ~defined_heads:heads () with
  | Run.Stuck _ -> Printf.printf "PASS %s\n%!" name
  | result -> failwith (name ^ ": " ^ Run.string_of_result result)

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
  let bool b = app (if b then "true" else "false") [] in
  let list xs =
    List.fold_right (fun x rest -> app "cons" [ x; rest ]) xs (app "nil" [])
  in
  let text s =
    s |> String.to_seq |> List.of_seq
    |> List.map (fun c -> app "chr" [ nat (Char.code c) ]) |> list
  in
  let max_int = 4611686018427387903 in
  let min_int = -4611686018427387904 in
  let packet = app "ebpf_packet_in" [ list []; nat 0 ] in
  let table = app "ebpf_table_implementation" [] in
  let init name = app "$init_objectState"
    [ text name; list []; list []; list [] ] in
  let examples =
    [ ("arch unit", app "$init_archState" [], app "ebpf_arch_unit" []);
      ("array table", init "array_table", table);
      ("packet zero", init "packet_in", packet);
      ("opaque same", app "eq_objectState" [ table; table ], bool true);
      ("opaque variant", app "eq_objectState" [ table; packet ], bool false);
      ("counter 63-bit wrap",
       app "$ebpf_update_counter" [ list [ int max_int ]; nat 0; int 1 ],
       list [ int min_int ]) ]
  in
  let analysis = Rewrite.compile ~target:Rewrite.Analysis spec in
  let roots =
    [ "$init_archState"; "$init_objectState"; "eq_objectState";
      "$ebpf_update_counter" ] in
  let slice = R.slice analysis.system ~roots in
  List.iter
    (fun head ->
      if not (List.mem head (R.defined_heads slice)) then
        failwith ("Analysis opaque rule absent: " ^ head))
    roots;
  let module_text =
    Rewrite.To_mfe.module_of_system ~module_name:"OPAQUE"
      ~prune_signature:true ~sig_rules:analysis.system.rules analysis.spec slice
  in
  let print =
    Rewrite.Maude_sorts.print_term Rewrite.To_ctrs.Structural
      (Hashtbl.create 0) in
  let commands = List.map
    (fun (_, start, _) -> "(red in OPAQUE : " ^ print start ^ " .)\n")
    examples in
  let maude_dir = Unix.realpath (tool_dir "maude") in
  let env =
    Array.append [| "MAUDE_LIB=" ^ maude_dir |]
      (Unix.environment () |> Array.to_list
       |> List.filter (fun s ->
            not (String.starts_with ~prefix:"MAUDE_LIB=" s))
       |> Array.of_list)
  in
  let result_count = ref 0 in
  let keep line =
    if String.starts_with ~prefix:"result " line then incr result_count;
    true
  in
  let output, timed_out =
    Rewrite.Subproc.run ~env ~keep
      ~done_when:(fun _ -> !result_count >= List.length examples)
      ~cmd:[ Unix.realpath maude_bin; "-no-banner" ]
      ~feed:("load " ^ Unix.realpath (tool_dir "mfe/src/mfe.maude")
            ^ "\n" ^ module_text ^ "\n" ^ String.concat "" commands)
      ~timeout:120 ()
  in
  if timed_out then failwith "Structural opaque reduction timed out";
  let rec result_terms acc = function
    | [] -> List.rev acc
    | line :: rest when String.starts_with ~prefix:"result " line ->
        let rec collect ls = function
          | [] -> (String.concat " " (List.rev ls), [])
          | line :: tail when String.starts_with ~prefix:"MFE>" line
                           || String.starts_with ~prefix:"result " line ->
              (String.concat " " (List.rev ls), line :: tail)
          | line :: tail -> collect (String.trim line :: ls) tail
        in
        let term, rest = collect [] rest in
        result_terms (term :: acc) rest
    | _ :: rest -> result_terms acc rest
  in
  let got = result_terms [] (String.split_on_char '\n' output) in
  if List.length got < List.length examples then
    failwith ("Structural opaque output incomplete: " ^ output);
  let compact s =
    s |> String.to_seq |> List.of_seq
    |> List.filter (fun c -> c <> ' ' && c <> '\n' && c <> '\t')
    |> List.to_seq |> String.of_seq in
  List.iter2
    (fun (name, _, expected) actual ->
      if compact actual <> compact (print expected) then
        failwith ("Structural " ^ name ^ " expected " ^ print expected
                  ^ ", got " ^ actual);
      Printf.printf "PASS Analysis Structural %s\n%!" name)
    examples (List.filteri (fun i _ -> i < List.length examples) got)

let () =
  let spec =
    Spectec.collect_spec_files spec_dir
    |> Spectec.parse_spec_files |> unwrap
    |> Spectec.elaborate_and_algorithmize |> unwrap
  in
  let compiled = Rewrite.compile ~target:Rewrite.Execution spec in
  if Sys.getenv_opt "SPECTEC_EBPF_STRUCTURAL_ONLY" = Some "1" then (
    check_structural spec;
    exit 0);
  let module_text = M.module_of_system compiled.spec compiled.system in
  let heads = M.maude_defined_heads compiled.system in
  if not (List.mem "$init_archState" (R.defined_heads compiled.system)) then
    failwith "init_archState rule head is absent";
  let start = Printf.sprintf "'%s.Val" (MI.id "$init_archState") in
  Run.run ~maude_bin ~timeout:120 ~module_text ~start
    ~defined_heads:(M.maude_defined_heads compiled.system) ()
  |> check "init_archState returns opaque unit" "ebpf_arch_unit";
  let meta v = M.meta_term_of_value compiled.spec v in
  let empty = V.list (Lang.Il.Typ.text $ at) [] in
  let start_builtin sym args =
    Printf.sprintf "'%s[%s]" (MI.id sym) (String.concat ", " (List.map meta args))
  in
  let table_start =
    start_builtin "$init_objectState"
      [ V.text "array_table"; empty; empty; empty ]
  in
  Run.run ~maude_bin ~timeout:120 ~module_text ~start:table_start
    ~defined_heads:(M.maude_defined_heads compiled.system) ()
  |> check "array_table initializes target table payload"
       "ebpf_table_implementation";
  let hash_start = start_builtin "$init_objectState"
    [ V.text "hash_table"; empty; empty; empty ] in
  check_equiv ~module_text ~heads "hash_table initializes target table payload"
    ~actual:hash_start ~expected:"'ebpf-table-implementation.Val";
  let packet_init_start = start_builtin "$init_objectState"
    [ V.text "packet_in"; empty; empty; empty ] in
  check_equiv ~module_text ~heads "packet_in initializes empty packet"
    ~actual:packet_init_start
    ~expected:(Printf.sprintf "'%s[%s, %s]"
      (MI.id "ebpf_packet_in") "'nil.List"
      (M.meta_term_of_value compiled.spec (V.nat Bigint.zero)));
  let value_type = Lang.Il.Typ.var "value" [] in
  let bit32 n =
    V.Make.case value_type
      [ Lang.Il.Mixfix.Arg (V.nat (Bigint.of_int 32));
        Lang.Il.Mixfix.Atom (Lang.Xl.Atom.keyword "W" $ at);
        Lang.Il.Mixfix.Arg (V.int (Bigint.of_int n)) ]
  in
  let boolean b =
    V.Make.case value_type
      [ Lang.Il.Mixfix.Atom (Lang.Xl.Atom.tag "B" $ at);
        Lang.Il.Mixfix.Arg (V.bool b) ]
  in
  let ids = V.list (Lang.Il.Typ.text $ at)
    [ V.text "sparse"; V.text "max_index" ] in
  let vals = V.list (value_type $ at) [ boolean true; bit32 2 ] in
  let counter_start =
    start_builtin "$init_objectState"
      [ V.text "CounterArray"; empty; ids; vals ]
  in
  check_equiv ~module_text ~heads
    "CounterArray permuted parameters initialize exact counters"
    ~actual:counter_start
    ~expected:(Printf.sprintf "'%s['cons[%s, 'cons[%s, 'nil.List]]]"
      (MI.id "ebpf_counter_array")
      (meta (V.int Bigint.zero)) (meta (V.int Bigint.zero)));
  check_equiv ~module_text ~heads "CounterArray zero size initializes empty list"
    ~actual:(start_builtin "$init_objectState"
      [ V.text "CounterArray"; empty; ids;
        V.list (value_type $ at) [ boolean true; bit32 0 ] ])
    ~expected:(Printf.sprintf "'%s['nil.List]"
      (MI.id "ebpf_counter_array"));
  let sparse_false_start = start_builtin "$init_objectState"
    [ V.text "CounterArray"; empty; ids;
      V.list (value_type $ at) [ boolean false; bit32 2 ] ] in
  check_equiv ~module_text ~heads "CounterArray accepts sparse=false"
    ~actual:sparse_false_start
    ~expected:(Printf.sprintf "'%s['cons[%s, 'cons[%s, 'nil.List]]]"
      (MI.id "ebpf_counter_array")
      (meta (V.int Bigint.zero)) (meta (V.int Bigint.zero)));
  let too_many_values =
    V.list (value_type $ at) [ boolean true; bit32 2; boolean false ]
  in
  let malformed_counter = start_builtin "$init_objectState"
    [ V.text "CounterArray"; empty; ids; too_many_values ] in
  (match Run.run ~maude_bin ~timeout:120 ~module_text ~start:malformed_counter
     ~defined_heads:(M.maude_defined_heads compiled.system) () with
   | Run.Stuck _ -> Printf.printf "PASS CounterArray rejects unequal arity\n%!"
   | result -> failwith ("CounterArray accepted unequal arity: " ^ Run.string_of_result result));
  check_stuck ~module_text ~heads "CounterArray missing sparse remains partial"
    (start_builtin "$init_objectState"
      [ V.text "CounterArray"; empty;
        V.list (Lang.Il.Typ.text $ at) [ V.text "max_index" ];
        V.list (value_type $ at) [ bit32 2 ] ]);
  check_stuck ~module_text ~heads "CounterArray missing max_index remains partial"
    (start_builtin "$init_objectState"
      [ V.text "CounterArray"; empty;
        V.list (Lang.Il.Typ.text $ at) [ V.text "sparse" ];
        V.list (value_type $ at) [ boolean true ] ]);
  let bit16 n =
    V.Make.case value_type
      [ Lang.Il.Mixfix.Arg (V.nat (Bigint.of_int 16));
        Lang.Il.Mixfix.Atom (Lang.Xl.Atom.keyword "W" $ at);
        Lang.Il.Mixfix.Arg (V.int (Bigint.of_int n)) ]
  in
  check_stuck ~module_text ~heads "CounterArray malformed width remains partial"
    (start_builtin "$init_objectState"
      [ V.text "CounterArray"; empty; ids;
        V.list (value_type $ at) [ boolean true; bit16 2 ] ]);
  List.iter
    (fun (label, payload) ->
      check_stuck ~module_text ~heads label
        (start_builtin "$init_objectState"
          [ V.text "CounterArray"; empty; ids;
            V.list (value_type $ at) [ boolean true; bit32 payload ] ]))
    [ ("CounterArray negative bit32 payload remains partial", -1);
      ("CounterArray 2^32 bit32 payload remains partial", 1 lsl 32) ];
  check_stuck ~module_text ~heads "CounterArray malformed sparse remains partial"
    (start_builtin "$init_objectState"
      [ V.text "CounterArray"; empty; ids;
        V.list (value_type $ at) [ bit32 1; bit32 2 ] ]);
  check_stuck ~module_text ~heads "CounterArray type arguments remain partial"
    (start_builtin "$init_objectState"
      [ V.text "CounterArray";
        V.list (value_type $ at) [ V.text "T" ]; ids; vals ]);
  check_stuck ~module_text ~heads "array_table type arguments remain partial"
    (start_builtin "$init_objectState"
      [ V.text "array_table";
        V.list (value_type $ at) [ V.text "T" ]; empty; empty ]);
  check_stuck ~module_text ~heads "unsupported constructor remains partial"
    (start_builtin "$init_objectState"
      [ V.text "unknown"; empty; empty; empty ]);
  let app sym args = Printf.sprintf "'%s[%s]" (MI.id sym) (String.concat ", " args) in
  let nil = "'nil.List" in
  let list xs = List.fold_right (fun x rest -> app "cons" [ x; rest ]) xs nil in
  let set xs = app "variant_set_lbrace___rbrace_1" [ list xs ] in
  let pair k v = app "variant_pair_colon_2" [ meta (V.text k); meta v ] in
  let empty_set = set [] in
  let frame = set [ pair "check" (boolean true) ] in
  let make_ctx ?(types = empty_set) frame =
    app "struct_evalContext"
      [ app "struct_globalInstLayer"
          [ empty_set; empty_set; empty_set; empty_set ];
        app "struct_blockInstLayer"
          [ empty_set; empty_set; empty_set; empty_set ];
        app "struct_localInstLayer" [ types; list [ frame ] ] ]
  in
  let ctx = make_ctx frame in
  let arch = app "struct_arch" [ "'ebpf-arch-unit.Val"; empty_set ] in
  let counter_obj_of values =
    app "variant_externObject_EXTERN__lt___gt___lbrace___rbrace_5"
      [ meta (V.text "CounterArray"); empty_set;
        app "ebpf_counter_array" [ list (List.map (fun n -> meta (V.int n)) values) ];
        empty_set; empty_set ]
  in
  let counter_obj = counter_obj_of [ Bigint.zero; Bigint.zero ] in
  let object_id = list [ meta (V.text "counter") ] in
  let counter_arch_of obj = app "struct_arch"
    [ "'ebpf-arch-unit.Val"; set [ app "variant_pair_colon_2"
       [ object_id; obj ] ] ] in
  let counter_arch = counter_arch_of counter_obj in
  let counter_ctx = make_ctx (set [ pair "index" (bit32 1) ]) in
  let increment_start = app "$eval_extern_method_call"
    [ counter_ctx; counter_arch; object_id; meta (V.text "increment");
      list [ meta (V.text "index") ]; nil ] in
  let find_state = app "$find_objectState_e" [ counter_arch; object_id ] in
  ignore find_state;
  let incremented_arch = counter_arch_of
    (counter_obj_of [ Bigint.zero; Bigint.one ]) in
  let return_empty = app "variant_returnResult_RETURN_1" [ "'none.Opt" ] in
  check_equiv ~module_text ~heads "CounterArray increment updates exact store"
    ~actual:increment_start
    ~expected:(app "tuple"
      [ app "tuple" [ counter_ctx; incremented_arch; return_empty ]; nil ]);
  let counter_call ctx arch method_name params =
    app "$eval_extern_method_call"
      [ ctx; arch; object_id; meta (V.text method_name);
        list (List.map (fun name -> meta (V.text name)) params); nil ]
  in
  let index_value_frame index value =
    set [ pair "index" (bit32 index); pair "value" (bit32 value) ] in
  let add_ctx = make_ctx (index_value_frame 0 5) in
  check_equiv ~module_text ~heads "CounterArray add updates exact store"
    ~actual:(counter_call add_ctx counter_arch "add" [ "index"; "value" ])
    ~expected:(app "tuple"
      [ app "tuple"
          [ add_ctx; counter_arch_of
              (counter_obj_of [ Bigint.of_int 5; Bigint.zero ]);
            return_empty ]; nil ]);
  let out_ctx = make_ctx (set [ pair "index" (bit32 3) ]) in
  check_equiv ~module_text ~heads "CounterArray out-of-range index preserves store"
    ~actual:(counter_call out_ctx counter_arch "increment" [ "index" ])
    ~expected:(app "tuple"
      [ app "tuple" [ out_ctx; counter_arch; return_empty ]; nil ]);
  let max_int = Bigint.of_string "4611686018427387903" in
  let min_int = Bigint.of_string "-4611686018427387904" in
  let overflow_ctx = make_ctx (set [ pair "index" (bit32 0) ]) in
  check_equiv ~module_text ~heads "CounterArray increment wraps native OCaml int"
    ~actual:(counter_call overflow_ctx
      (counter_arch_of (counter_obj_of [ max_int ])) "increment" [ "index" ])
    ~expected:(app "tuple"
      [ app "tuple"
          [ overflow_ctx; counter_arch_of (counter_obj_of [ min_int ]);
            return_empty ]; nil ]);
  check_stuck ~module_text ~heads "CounterArray malformed index remains partial"
    (counter_call (make_ctx (set [ pair "index" (boolean true) ]))
      counter_arch "increment" [ "index" ]);
  check_stuck ~module_text ~heads "CounterArray malformed add value remains partial"
    (counter_call
      (make_ctx (set
        [ pair "index" (bit32 0); pair "value" (boolean true) ]))
      counter_arch "add" [ "index"; "value" ]);
  check_stuck ~module_text ~heads
    "CounterArray known increment wrong parameters remain partial"
    (counter_call counter_ctx counter_arch "increment" [ "value" ]);
  let verify_true =
    app "$eval_extern_function_call"
      [ ctx; arch; meta (V.text "verify");
        list [ meta (V.text "check"); meta (V.text "toSignal") ] ]
  in
  check_equiv ~module_text ~heads "verify true preserves context and architecture"
    ~actual:verify_true
    ~expected:(app "tuple" [ ctx; arch; return_empty ]);
  let signal = app "variant_errorValue_ERROR__dot_1"
    [ meta (V.text "CustomError") ] in
  let false_ctx = make_ctx (set
    [ pair "check" (boolean false);
      app "variant_pair_colon_2" [ meta (V.text "toSignal"); signal ] ]) in
  let verify_false = app "$eval_extern_function_call"
    [ false_ctx; arch; meta (V.text "verify");
      list [ meta (V.text "check"); meta (V.text "toSignal") ] ] in
  check_equiv ~module_text ~heads "verify false rejects with actual signal"
    ~actual:verify_false
    ~expected:(app "tuple"
      [ false_ctx; arch;
        app "variant_rejectTransitionResult_REJECT_1" [ signal ] ]);
  check_stuck ~module_text ~heads "unsupported extern function remains partial"
    (app "$eval_extern_function_call"
      [ ctx; arch; meta (V.text "unknown"); nil ]);
  check_stuck ~module_text ~heads "verify wrong parameter list remains partial"
    (app "$eval_extern_function_call"
      [ ctx; arch; meta (V.text "verify");
        list [ meta (V.text "check") ] ]);
  let malformed_check_ctx = make_ctx
    (set [ pair "check" (bit32 1) ]) in
  check_stuck ~module_text ~heads "verify malformed check remains partial"
    (app "$eval_extern_function_call"
      [ malformed_check_ctx; arch; meta (V.text "verify");
        list [ meta (V.text "check"); meta (V.text "toSignal") ] ]);
  check_stuck ~module_text ~heads "unsupported extern method remains partial"
    (counter_call counter_ctx counter_arch "unknown" []);
  check_stuck ~module_text ~heads "unknown extern object remains partial"
    (counter_call counter_ctx arch "increment" [ "index" ]);
  let wrong_state_obj =
    app "variant_externObject_EXTERN__lt___gt___lbrace___rbrace_5"
      [ meta (V.text "CounterArray"); empty_set;
        "'ebpf-arch-unit.Val"; empty_set; empty_set ] in
  check_stuck ~module_text ~heads
    "archState constructor cannot act as objectState"
    (counter_call counter_ctx (counter_arch_of wrong_state_obj)
      "increment" [ "index" ]);
  let packet_obj bits cursor =
    let state =
      if cursor = 0 then Ebpf.packet_in_state (Array.of_list bits)
      else Ebpf.packet_in_state_at ~bits:(Array.of_list bits) ~cursor
    in
    app "variant_externObject_EXTERN__lt___gt___lbrace___rbrace_5"
      [ meta (V.text "packet_in"); empty_set;
        meta state;
        empty_set; empty_set ]
  in
  let packet_id = list [ meta (V.text "packet") ] in
  let packet_arch bits cursor = app "struct_arch"
    [ "'ebpf-arch-unit.Val";
      set [ app "variant_pair_colon_2" [ packet_id; packet_obj bits cursor ] ] ]
  in
  let bool_type = "'variant-boolTypeIR-BOOL-0.BoolTypeIR" in
  let types = set [ app "variant_pair_colon_2" [ meta (V.text "T"); bool_type ] ] in
  let hdr_frame value = set [ pair "hdr" (boolean value) ] in
  let packet_ctx value = make_ctx ~types (hdr_frame value) in
  let extract ctx arch = app "$eval_extern_method_call"
    [ ctx; arch; packet_id; meta (V.text "extract");
      list [ meta (V.text "hdr") ]; nil ]
  in
  let reject_short = app "variant_rejectTransitionResult_REJECT_1"
    [ app "variant_errorValue_ERROR__dot_1" [ meta (V.text "PacketTooShort") ] ] in
  check_equiv ~module_text ~heads "PacketIn short extract rejects and preserves state"
    ~actual:(extract (packet_ctx false) (packet_arch [] 0))
    ~expected:(app "tuple"
      [ app "tuple" [ packet_ctx false; packet_arch [] 0; reject_short ]; nil ]);
  check_equiv ~module_text ~heads
    "PacketIn nonempty exhausted cursor rejects and preserves state"
    ~actual:(extract (packet_ctx false) (packet_arch [ true ] 1))
    ~expected:(app "tuple"
      [ app "tuple"
          [ packet_ctx false; packet_arch [ true ] 1; reject_short ]; nil ]);
  check_equiv ~module_text ~heads "PacketIn extract writes header and advances cursor"
    ~actual:(extract (packet_ctx false) (packet_arch [ true ] 0))
    ~expected:(app "tuple"
      [ app "tuple" [ packet_ctx true; packet_arch [ true ] 1; return_empty ]; nil ]);
  check_stuck ~module_text ~heads "PacketIn unbound type T remains partial"
    (extract (make_ctx (hdr_frame false)) (packet_arch [ true ] 0));
  let huge_bit_type =
    app "variant_fixedBitTypeIR_BIT__lt___gt_1"
      [ meta (V.nat (Bigint.of_string "4611686018427387904")) ] in
  let huge_types = set
    [ app "variant_pair_colon_2" [ meta (V.text "T"); huge_bit_type ] ] in
  check_stuck ~module_text ~heads
    "PacketIn oversized type conversion remains partial"
    (extract (make_ctx ~types:huge_types (hdr_frame false))
      (packet_arch [ true ] 0));
  let packet_a = Ebpf.packet_in_state [| true; false |] in
  let packet_b = Ebpf.packet_in_state [| false; true |] in
  let encoded_a = M.meta_term_of_value compiled.spec packet_a in
  let encoded_b = M.meta_term_of_value compiled.spec packet_b in
  if encoded_a = encoded_b then failwith "externally injected packet bits collapsed";
  Printf.printf "PASS externally injected PacketIn bit payload\n%!";
  let packet_cursor0 =
    Ebpf.packet_in_state_at ~bits:[| true; false |] ~cursor:0 in
  let packet_cursor1 =
    Ebpf.packet_in_state_at ~bits:[| true; false |] ~cursor:1 in
  let encoded_cursor0 = M.meta_term_of_value compiled.spec packet_cursor0 in
  let encoded_cursor1 = M.meta_term_of_value compiled.spec packet_cursor1 in
  if encoded_cursor0 = encoded_cursor1 then
    failwith "externally injected PacketIn cursors collapsed";
  if not (V.eq packet_a packet_cursor0)
     || V.eq packet_a packet_b
     || V.eq packet_cursor0 packet_cursor1 then
    failwith "source opaque packet equality contract changed";
  Printf.printf "PASS externally injected PacketIn cursor payload\n%!";
  let foreign =
    Lang.Il.Opaque.make_typdef ~name:"objectState"
      ~compare:Stdlib.compare ~hash:Hashtbl.hash in
  (try
     ignore (M.meta_term_of_value compiled.spec (V.opaque foreign 0));
     failwith "unreified foreign opaque payload encoded"
   with Invalid_argument _ ->
     Printf.printf "PASS foreign opaque typdef stays unencodable\n%!");
  if V.eq (V.opaque foreign 0) packet_cursor0 then
    failwith "foreign opaque typdef compared equal to eBPF objectState";
  check_equiv ~module_text ~heads "opaque PacketIn unequal bits compare false"
    ~actual:(app "eq_objectState" [ encoded_a; encoded_b ])
    ~expected:(meta (V.bool false));
  check_equiv ~module_text ~heads "opaque PacketIn unequal cursors compare false"
    ~actual:(app "eq_objectState" [ encoded_cursor0; encoded_cursor1 ])
    ~expected:(meta (V.bool false));
  check_equiv ~module_text ~heads "opaque CounterArray equal values compare true"
    ~actual:(app "eq_objectState"
      [ app "ebpf_counter_array" [ list [ meta (V.int Bigint.one) ] ];
        app "ebpf_counter_array" [ list [ meta (V.int Bigint.one) ] ] ])
    ~expected:(meta (V.bool true));
  check_equiv ~module_text ~heads "opaque CounterArray unequal values compare false"
    ~actual:(app "eq_objectState"
      [ app "ebpf_counter_array" [ list [ meta (V.int Bigint.zero) ] ];
        app "ebpf_counter_array" [ list [ meta (V.int Bigint.one) ] ] ])
    ~expected:(meta (V.bool false));
  check_equiv ~module_text ~heads "opaque PacketIn and CounterArray differ"
    ~actual:(app "eq_objectState"
      [ encoded_a;
        app "ebpf_counter_array" [ list [ meta (V.int Bigint.one) ] ] ])
    ~expected:(meta (V.bool false));
  check_equiv ~module_text ~heads "opaque state variants compare false"
    ~actual:(app "eq_objectState"
      [ "'ebpf-table-implementation.Val"; encoded_a ])
    ~expected:(meta (V.bool false));
  check_structural spec;
  print_endline "test_builtin_ebpf: all tests passed"

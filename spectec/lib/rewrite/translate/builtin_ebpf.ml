module R = Rewrite_system
module T = Ctrs_term

(* These constructors encode exactly the eBPF target's otherwise opaque payloads.
   The same spelling is used by the target-neutral Opaque reifier for externally
   supplied packet states. *)
let table = T.app_t "ebpf_table_implementation" []
let arch_unit = T.app_t "ebpf_arch_unit" []
let packet bits cursor = T.app_t "ebpf_packet_in" [ bits; cursor ]
let counters values = T.app_t "ebpf_counter_array" [ values ]

let opaque_object_eq ~scalars =
  let x = T.var_t "x" and y = T.var_t "y" in
  let a = T.var_t "a" and b = T.var_t "b" in
  let eq lhs rhs = T.rule (T.app_t "eq_objectState" lhs) rhs in
  let same_packet =
    eq [ packet x a; packet y b ]
      (T.and_t (T.eq_t x y) (T.eq_t a b))
  in
  let same_counter = eq [ counters x; counters y ] (T.eq_t x y) in
  let lhs_shapes = [ table; packet x a; counters x ] in
  let rhs_shapes = [ table; packet y b; counters y ] in
  let off_diagonal =
    List.concat
      (List.mapi
        (fun i lhs ->
          List.filter_map
            (fun (j, rhs) ->
              if i = j then None
              else Some (eq [ lhs; rhs ] (T.bool_t ~scalars false)))
            (List.mapi (fun j rhs -> (j, rhs)) rhs_shapes))
        lhs_shapes)
  in
  [ eq [ table; table ] (T.bool_t ~scalars true); same_packet; same_counter ]
  @ off_diagonal

let bit32 width bits = T.app_t "variant_integerLiteral_W_2" [ width; bits ]
let boolean b = T.app_t "variant_boolValue__B_1" [ b ]
let lookup_sym = "$ebpf_constructor_arg"
let zeroes_sym = "$ebpf_counter_zeroes"

let local = T.app_t "variant_cursor_LOCAL_0" []
let bare name = T.app_t "variant_prefixedNameIR__BARE_1" [ name ]
let find_var ctx name = T.app_t "$find_var_e" [ bare name; local; ctx ]
let return_empty = T.app_t "variant_returnResult_RETURN_1" [ T.none_t ]
let reject error = T.app_t "variant_rejectTransitionResult_REJECT_1" [ error ]

let verify_rules ~scalars ~sym =
  let ctx = T.var_t "ctx" and arch = T.var_t "arch" in
  let error = T.var_t "error" in
  let args =
    [ ctx; arch; T.text_t ~scalars "verify";
      T.cons_t (T.text_t ~scalars "check")
        (T.cons_t (T.text_t ~scalars "toSignal") T.nil_t) ]
  in
  let check = find_var ctx (T.text_t ~scalars "check") in
  let signal = find_var ctx (T.text_t ~scalars "toSignal") in
  [ T.rule_cond (T.app_t sym args)
      (T.tuple_t [ ctx; arch; return_empty ])
      [ (check, boolean (T.bool_t ~scalars true)) ];
    T.rule_cond (T.app_t sym args)
      (T.tuple_t [ ctx; arch; reject error ])
      [ (check, boolean (T.bool_t ~scalars false)); (signal, error) ] ]

let big_int ~scalars text =
  let n = Bigint.of_string text in
  match scalars with
  | T.Native -> Maude_theory.int_t n
  | T.Structural -> T.int_pos_t (T.binary_of_bigint n)

(* OCaml 63-bit [int] addition wraps modulo 2^63. The shift keeps the
   dividend non-negative for every representable counter and bit<32> delta. *)
let machine_add ~scalars count delta =
  let bias = big_int ~scalars "4611686018427387904" in
  let modulus = big_int ~scalars "9223372036854775808" in
  T.sub_int_t
    (T.mod_int_t (T.add_int_t (T.add_int_t count delta) bias) modulus)
    bias

let update_counter_sym = "$ebpf_update_counter"

let counter_update_rules ~scalars =
  let xs = T.var_t "xs" and count = T.var_t "count" in
  let index = T.var_t "index" and delta = T.var_t "delta" in
  let z = T.bnat_lit ~scalars 0 and one = T.bnat_lit ~scalars 1 in
  let update xs index = T.app_t update_counter_sym [ xs; index; delta ] in
  [ T.rule (update T.nil_t index) T.nil_t;
    T.rule_cond (update (T.cons_t count xs) index)
      (T.cons_t (machine_add ~scalars count delta) xs)
      [ (T.eq_t index z, T.bool_t ~scalars true) ];
    T.rule_cond (update (T.cons_t count xs) index)
      (T.cons_t count (update xs (T.sub_t index one)))
      [ (T.eq_t index z, T.bool_t ~scalars false) ] ]

let counter_method_rules ~scalars ~sym ~method_name ~params =
  let ctx = T.var_t "ctx" and arch = T.var_t "arch" in
  let object_id = T.var_t "object_id" and old = T.var_t "old" in
  let index = T.var_t "index" and delta = T.var_t "delta" in
  let arch_new = T.var_t "arch_new" in
  let list =
    List.fold_right
      (fun name rest -> T.cons_t (T.text_t ~scalars name) rest)
      params T.nil_t
  in
  let find_state = T.app_t "$find_objectState_e" [ arch; object_id ] in
  let update_state new_state =
    T.app_t "$update_objectState_e" [ arch; object_id; new_state ]
  in
  let width = T.bnat_lit ~scalars 32 in
  let max32 = T.int_lit ~scalars (1 lsl 32) in
  let valid i =
    [ (T.leq_int_t (T.int_lit ~scalars 0) i, T.bool_t ~scalars true);
      (T.lt_int_t i max32, T.bool_t ~scalars true) ]
  in
  let delta, value_conds =
    if method_name = "increment" then
      (T.int_lit ~scalars 1, [])
    else
      (delta,
      (find_var ctx (T.text_t ~scalars "value"),
       bit32 width delta)
      :: valid delta)
  in
  [ T.rule_cond
      (T.app_t sym
         [ ctx; arch; object_id; T.text_t ~scalars method_name; list ])
      (T.tuple_t [ ctx; arch_new; return_empty ])
      ( [ (find_state, T.some_t (counters old));
          (find_var ctx (T.text_t ~scalars "index"), bit32 width index) ]
      @ valid index @ value_conds
      @ [ ( update_state
               (counters
                  (T.app_t update_counter_sym
                     [ old; T.nat_of_int_t index; delta ])),
             T.some_t arch_new ) ] ) ]

let packet_extract_rules ~scalars ~sym =
  let ctx = T.var_t "ctx" and arch = T.var_t "arch" in
  let object_id = T.var_t "object_id" in
  let bits = T.var_t "bits" and cursor = T.var_t "cursor" in
  let typ = T.var_t "typ" and subst = T.var_t "subst" in
  let size = T.var_t "size" and arch_new = T.var_t "arch_new" in
  let hdr = T.var_t "hdr" and written = T.var_t "written" in
  let ctx_new = T.var_t "ctx_new" in
  let name s = T.text_t ~scalars s in
  let lhs = T.app_t sym
    [ ctx; arch; object_id; name "extract"; T.cons_t (name "hdr") T.nil_t ]
  in
  let state new_state =
    T.app_t "$update_objectState_e" [ arch; object_id; new_state ]
  in
  let end_cursor = T.add_t cursor size in
  let max_ocaml_int = T.bnat_lit ~scalars 4611686018427387903 in
  let common =
    [ (T.app_t "$find_objectState_e" [ arch; object_id ],
       T.some_t (packet bits cursor));
      (T.app_t "$find_type_e" [ local; ctx; name "T" ], T.some_t typ);
      (T.app_t "$subst_type_e" [ local; ctx; typ ], subst);
      (T.app_t "$sizeof_maxSizeInBits_prime" [ subst ], size);
      (T.leq_t size max_ocaml_int, T.bool_t ~scalars true);
      (T.leq_t end_cursor max_ocaml_int, T.bool_t ~scalars true) ]
  in
  let short =
    T.rule_cond lhs
      (T.tuple_t
         [ ctx; arch_new;
           reject (T.app_t "variant_errorValue_ERROR__dot_1"
              [ name "PacketTooShort" ]) ])
      (common
      @ [ ( T.lt_t
              (T.len_t (T.drop_t bits (T.bnat_lit ~scalars 0)))
              end_cursor,
            T.bool_t ~scalars true );
          (state (packet bits cursor), T.some_t arch_new) ])
  in
  let enough =
    T.rule_cond lhs
      (T.tuple_t [ ctx_new; arch_new; return_empty ])
      (common
      @ [ (T.leq_t end_cursor (T.len_t bits), T.bool_t ~scalars true);
          (find_var ctx (name "hdr"), hdr);
          ( T.app_t "$write_value_from_bits"
              [ hdr; T.bnat_lit ~scalars 0;
                T.take_t (T.drop_t bits cursor) size ],
            written );
          (T.app_t "$update_var_e"
              [ local; ctx; bare (name "hdr"); written ], ctx_new);
          (state (packet bits end_cursor), T.some_t arch_new) ])
  in
  [ short; enough ]

let counter_init ~scalars ~sym =
  let ids = T.var_t "ids" and values = T.var_t "values" in
  let id = T.var_t "id" and id_tail = T.var_t "id_tail" in
  let value = T.var_t "value" and value_tail = T.var_t "value_tail" in
  let wanted = T.var_t "wanted" in
  let size = T.var_t "size" in
  let n = T.var_t "n" in
  let lookup wanted = T.app_t lookup_sym [ wanted; ids; values ] in
  let arg name = T.text_t ~scalars name in
  let true_ = T.bool_t ~scalars true and false_ = T.bool_t ~scalars false in
  let z = T.bnat_lit ~scalars 0 and one = T.bnat_lit ~scalars 1 in
  let i0 = T.int_lit ~scalars 0 in
  let count_rule b =
    T.rule_cond
      (T.app_t sym [ arg "CounterArray"; T.nil_t; ids; values ])
      (counters (T.app_t zeroes_sym [ T.nat_of_int_t size ]))
      [ (T.eq_t (T.len_t ids) (T.len_t values), true_);
        (lookup (arg "max_index"),
         T.some_t (bit32 (T.bnat_lit ~scalars 32) size));
        (T.leq_int_t i0 size, true_);
        (T.lt_int_t size (T.int_lit ~scalars (1 lsl 32)), true_);
        (lookup (arg "sparse"), T.some_t (boolean b)) ]
  in
  [
    T.rule (T.app_t lookup_sym [ wanted; T.nil_t; T.nil_t ]) T.none_t;
    T.rule_cond
      (T.app_t lookup_sym
         [ wanted; T.cons_t id id_tail; T.cons_t value value_tail ])
      (T.some_t value)
      [ (T.eq_t wanted id, true_) ];
    T.rule_cond
      (T.app_t lookup_sym
         [ wanted; T.cons_t id id_tail; T.cons_t value value_tail ])
      (T.app_t lookup_sym [ wanted; id_tail; value_tail ])
      [ (T.eq_t wanted id, false_) ];
    T.rule_cond (T.app_t zeroes_sym [ n ]) T.nil_t
      [ (T.eq_t n z, true_) ];
    T.rule_cond (T.app_t zeroes_sym [ n ])
      (T.cons_t i0 (T.app_t zeroes_sym [ T.sub_t n one ]))
      [ (T.eq_t n z, false_) ];
    count_rule true_;
    count_rule false_;
  ]

let rules ~scalars ~orig:_ ~sym name : R.rule list option =
  let ids = T.var_t "ids" and values = T.var_t "values" in
  let same_arity =
    [ (T.eq_t (T.len_t ids) (T.len_t values), T.bool_t ~scalars true) ]
  in
  let initialized name state =
    T.rule_cond
      (T.app_t sym [ T.text_t ~scalars name; T.nil_t; ids; values ])
      state same_arity
  in
  match name with
  | "init_archState" ->
      Some [ T.rule (T.app_t sym []) arch_unit;
             T.rule (T.app_t "subty_archState" [ arch_unit ])
               (T.bool_t ~scalars true);
             T.rule (T.app_t "eq_archState" [ arch_unit; arch_unit ])
               (T.bool_t ~scalars true) ]
  | "init_objectState" ->
      Some
        [ initialized "array_table" table;
          initialized "hash_table" table;
          initialized "packet_in" (packet T.nil_t (T.bnat_lit ~scalars 0));
          T.rule (T.app_t "subty_objectState" [ table ])
            (T.bool_t ~scalars true);
          T.rule (T.app_t "subty_objectState"
            [ packet (T.var_t "bits") (T.var_t "cursor") ])
            (T.bool_t ~scalars true);
          T.rule (T.app_t "subty_objectState"
            [ counters (T.var_t "counts") ])
            (T.bool_t ~scalars true) ]
      |> Option.map (fun basic ->
           basic @ counter_init ~scalars ~sym @ opaque_object_eq ~scalars)
  | "eval_extern_function_call" -> Some (verify_rules ~scalars ~sym)
  | "eval_extern_method_call" ->
      Some
        (packet_extract_rules ~scalars ~sym
        @ counter_update_rules ~scalars
        @ counter_method_rules ~scalars ~sym ~method_name:"increment"
            ~params:[ "index" ]
        @ counter_method_rules ~scalars ~sym ~method_name:"add"
            ~params:[ "index"; "value" ])
  | _ -> None

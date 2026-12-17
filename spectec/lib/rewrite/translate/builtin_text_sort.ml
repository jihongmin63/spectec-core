module R = Rewrite_system
module T = Ctrs_term

let rules ~scalars ~orig:_ ~sym name : R.rule list option =
  let open T in
  let x = var_t "x" and xs = var_t "xs" and y = var_t "y" in
  let k = var_t "k" and k2 = var_t "k2" and v = var_t "v" in
  let rest = var_t "rest" and acc = var_t "acc" in
  let helper suffix = sym ^ "_" ^ suffix in
  let app suffix args = app_t (helper suffix) args in
  let yes = bool_t ~scalars true and no = bool_t ~scalars false in
  match name with
  | "sort_" ->
      let pair a b = tuple_t [ a; b ] in
      Some
        [
          rule (app_t sym [ xs ]) (app "go" [ xs ]);
          rule (app "go" [ nil_t ]) nil_t;
          rule
            (app "go" [ cons_t (pair k v) rest ])
            (app "insert" [ pair k v; app "go" [ rest ] ]);
          rule (app "insert" [ x; nil_t ]) (cons_t x nil_t);
          rule_cond
            (app "insert" [ pair k v; cons_t (pair k2 y) rest ])
            (cons_t (pair k v) (cons_t (pair k2 y) rest))
            [ (leq_t k k2, yes) ];
          rule_cond
            (app "insert" [ pair k v; cons_t (pair k2 y) rest ])
            (cons_t (pair k2 y) (app "insert" [ pair k v; rest ]))
            [ (leq_t k k2, no) ];
        ]
  | "split_text" when scalars = Native -> Some []
  | "split_text" ->
      let c = var_t "c" and sep = var_t "sep" in
      Some
        [
          rule
            (app_t sym [ xs; cons_t sep nil_t ])
            (app "go" [ xs; sep; nil_t ]);
          rule (app "go" [ nil_t; sep; acc ])
            (cons_t (app "reverse" [ acc; nil_t ]) nil_t);
          rule_cond
            (app "go" [ cons_t c xs; sep; acc ])
            (cons_t (app "reverse" [ acc; nil_t ])
               (app "go" [ xs; sep; nil_t ]))
            [ (eq_t c sep, yes) ];
          rule_cond
            (app "go" [ cons_t c xs; sep; acc ])
            (app "go" [ xs; sep; cons_t c acc ])
            [ (eq_t c sep, no) ];
          rule (app "reverse" [ nil_t; acc ]) acc;
          rule
            (app "reverse" [ cons_t x xs; acc ])
            (app "reverse" [ xs; cons_t x acc ]);
        ]
  | "text_to_int" when scalars = Native -> Some []
  | "text_to_int" ->
      let base = var_t "base" and digit = var_t "digit" in
      let seen = var_t "seen" and neg = var_t "neg" and dec = var_t "dec" in
      let limit = var_t "limit" and next = var_t "next" in
      let zero = nat_lit ~scalars 0 in
      let n i = nat_lit ~scalars i in
      let b s = chr_t ~scalars (Char.code s) in
      let max_positive = binary_of_bigint (Bigint.of_string "4611686018427387904") in
      let max_unsigned = binary_of_bigint (Bigint.of_string "9223372036854775808") in
      let cap_pos = max_positive in
      let cap_neg = bsucc_t max_positive in
      let cap_nondec = max_unsigned in
      let run chars radix initial_seen negative decimal =
        app "digits"
          [ chars; n radix; zero; initial_seen; negative; decimal;
            app "limit" [ negative; decimal ] ]
      in
      let digit_rules =
        List.concat_map
          (fun (first, last, base_value) ->
            List.init (Char.code last - Char.code first + 1) (fun i ->
                rule
                  (app "digit" [ b (Char.chr (Char.code first + i)) ])
                  (n (base_value + i))))
          [ ('0', '9', 0); ('A', 'F', 10); ('a', 'f', 10) ]
      in
      let prefixes =
        List.concat_map
          (fun (radix, chars) ->
            List.map
              (fun c ->
                rule
                  (app "zero" [ cons_t (b c) rest; neg ])
                  (run rest radix no neg no))
              chars)
          [
            (16, [ 'x'; 'X' ]);
            (8, [ 'o'; 'O' ]);
            (2, [ 'b'; 'B' ]);
            (10, [ 'u'; 'U' ]);
          ]
      in
      Some
        ([
           rule (app_t sym [ cons_t (b '-') rest ])
             (app "start" [ rest; yes ]);
           rule (app_t sym [ cons_t (b '+') rest ])
             (app "start" [ rest; no ]);
           rule_cond
             (app_t sym [ cons_t x xs ])
             (app "start" [ cons_t x xs; no ])
             [ (eq_t x (b '-'), no); (eq_t x (b '+'), no) ];
           rule
             (app "start" [ cons_t (b '0') rest; neg ])
             (app "zero" [ rest; neg ]);
           rule_cond
             (app "start" [ cons_t x xs; neg ])
             (run (cons_t x xs) 10 no neg yes)
             [ (eq_t x (b '0'), no) ];
         ]
        @ prefixes
        @ [
            rule (app "zero" [ nil_t; neg ]) (app "finish" [ zero; neg; yes ]);
            rule_cond
              (app "zero" [ cons_t x xs; neg ])
              (run (cons_t x xs) 10 yes neg yes)
              (List.map
                 (fun c -> (eq_t x (b c), no))
                 [ 'x'; 'X'; 'o'; 'O'; 'b'; 'B'; 'u'; 'U' ]);
            rule (app "limit" [ no; yes ]) cap_pos;
            rule (app "limit" [ yes; yes ]) cap_neg;
            rule (app "limit" [ no; no ]) cap_nondec;
            rule (app "limit" [ yes; no ]) cap_nondec;
            rule
              (app "digits" [ nil_t; base; acc; yes; neg; dec; limit ])
              (app "finish" [ acc; neg; dec ]);
            rule
              (app "digits"
                 [ cons_t (b '_') rest; base; acc; yes; neg; dec; limit ])
              (app "digits" [ rest; base; acc; yes; neg; dec; limit ]);
            rule_cond
              (app "digits"
                 [ cons_t x xs; base; acc; seen; neg; dec; limit ])
              (app "digits" [ xs; base; next; yes; neg; dec; limit ])
              [
                (app "digit" [ x ], digit);
                (lt_t digit base, yes);
                (add_t (mul_t acc base) digit, next);
                (lt_t next limit, yes);
              ];
            rule (app "finish" [ acc; no; yes ]) (int_pos_t acc);
            rule (app "finish" [ acc; yes; yes ])
              (negate_int_t (int_pos_t acc));
            rule (app "finish" [ acc; no; no ]) (app "wrap" [ acc ]);
            rule_cond (app "finish" [ acc; yes; no ])
              (negate_int_t (int_pos_t acc))
              [ (lt_t acc cap_pos, yes) ];
            rule_cond (app "finish" [ acc; yes; no ])
              (sub_int_t (int_pos_t acc) (int_pos_t max_unsigned))
              [ (eq_t acc cap_pos, yes) ];
            rule_cond (app "finish" [ acc; yes; no ])
              (negate_int_t (app "wrap" [ acc ]))
              [ (lt_t cap_pos acc, yes) ];
            rule_cond (app "wrap" [ acc ]) (int_pos_t acc)
              [ (lt_t acc max_positive, yes) ];
            rule_cond (app "wrap" [ acc ])
              (sub_int_t (int_pos_t acc) (int_pos_t max_unsigned))
              [ (lt_t acc max_positive, no) ];
          ]
        @ digit_rules)
  | _ -> None

(* These lines are inserted by To_maude after the generated operator signatures.
   Each top-level builtin stays in the normal form on a failed condition, so an
   invalid parse or separator remains an observable partial result. *)
let native_delegations ~id ~intp ~txtp =
  let parse =
    [
      "  op textSortParse : String -> IntV .";
      "  op textSortPrefix : String Bool -> IntV .";
      "  op textSortDigits : String Nat Nat Bool Bool Bool -> IntV .";
      "  op textSortDigit : Nat Nat -> Nat .";
      "  op textSortLimit : Bool Bool -> Nat .";
      "  op textSortFinish : Nat Bool Bool -> IntV .";
      Printf.sprintf
        "  ceq %s = %s if %s := textSortParse(S:String) ."
        (id "$text_to_int" ^ "(" ^ txtp "S:String" ^ ")")
        (intp "I:Int") (intp "I:Int");
      "  ceq textSortParse(S:String) = textSortPrefix(substr(S:String, 1, length(S:String)), true) if length(S:String) > 0 /\\ substr(S:String, 0, 1) == \"-\" .";
      "  ceq textSortParse(S:String) = textSortPrefix(substr(S:String, 1, length(S:String)), false) if length(S:String) > 0 /\\ substr(S:String, 0, 1) == \"+\" .";
      "  eq textSortParse(S:String) = textSortPrefix(S:String, false) [owise] .";
      {|  ceq textSortPrefix(S:String, N:Bool) = textSortDigits(substr(S:String, 2, length(S:String)), 16, 0, false, N:Bool, false) if substr(S:String, 0, 2) == "0x" or substr(S:String, 0, 2) == "0X" .|};
      {|  ceq textSortPrefix(S:String, N:Bool) = textSortDigits(substr(S:String, 2, length(S:String)), 8, 0, false, N:Bool, false) if substr(S:String, 0, 2) == "0o" or substr(S:String, 0, 2) == "0O" .|};
      {|  ceq textSortPrefix(S:String, N:Bool) = textSortDigits(substr(S:String, 2, length(S:String)), 2, 0, false, N:Bool, false) if substr(S:String, 0, 2) == "0b" or substr(S:String, 0, 2) == "0B" .|};
      {|  ceq textSortPrefix(S:String, N:Bool) = textSortDigits(substr(S:String, 2, length(S:String)), 10, 0, false, N:Bool, false) if substr(S:String, 0, 2) == "0u" or substr(S:String, 0, 2) == "0U" .|};
      "  eq textSortPrefix(S:String, N:Bool) = textSortDigits(S:String, 10, 0, false, N:Bool, true) [owise] .";
      "  ceq textSortDigits(\"\", B:Nat, A:Nat, true, N:Bool, D:Bool) = textSortFinish(A:Nat, N:Bool, D:Bool) if A:Nat < textSortLimit(N:Bool, D:Bool) .";
      "  ceq textSortDigits(S:String, B:Nat, A:Nat, true, N:Bool, D:Bool) = textSortDigits(substr(S:String, 1, length(S:String)), B:Nat, A:Nat, true, N:Bool, D:Bool) if substr(S:String, 0, 1) == \"_\" .";
      "  ceq textSortDigits(S:String, B:Nat, A:Nat, Seen:Bool, N:Bool, D:Bool) = textSortDigits(substr(S:String, 1, length(S:String)), B:Nat, A:Nat * B:Nat + V:Nat, true, N:Bool, D:Bool) if length(S:String) > 0 /\\ V:Nat := textSortDigit(ascii(substr(S:String, 0, 1)), B:Nat) /\\ A:Nat * B:Nat + V:Nat < textSortLimit(N:Bool, D:Bool) .";
      "  ceq textSortDigit(C:Nat, B:Nat) = sd(C:Nat, 48) if 48 <= C:Nat /\\ C:Nat <= 57 /\\ sd(C:Nat, 48) < B:Nat .";
      "  ceq textSortDigit(C:Nat, B:Nat) = sd(C:Nat, 55) if 65 <= C:Nat /\\ C:Nat <= 70 /\\ sd(C:Nat, 55) < B:Nat .";
      "  ceq textSortDigit(C:Nat, B:Nat) = sd(C:Nat, 87) if 97 <= C:Nat /\\ C:Nat <= 102 /\\ sd(C:Nat, 87) < B:Nat .";
      "  eq textSortLimit(false, true) = 4611686018427387904 .";
      "  eq textSortLimit(true, true) = 4611686018427387905 .";
      "  eq textSortLimit(false, false) = 9223372036854775808 .";
      "  eq textSortLimit(true, false) = 9223372036854775808 .";
      Printf.sprintf "  eq textSortFinish(A:Nat, false, true) = %s ." (intp "A:Nat");
      Printf.sprintf "  eq textSortFinish(A:Nat, true, true) = %s ." (intp "- A:Nat");
      Printf.sprintf "  ceq textSortFinish(A:Nat, false, false) = %s if A:Nat < 4611686018427387904 ." (intp "A:Nat");
      Printf.sprintf "  ceq textSortFinish(A:Nat, false, false) = %s if 4611686018427387904 <= A:Nat ." (intp "A:Nat - 9223372036854775808");
      Printf.sprintf "  ceq textSortFinish(A:Nat, true, false) = %s if A:Nat <= 4611686018427387904 ." (intp "- A:Nat");
      Printf.sprintf "  ceq textSortFinish(A:Nat, true, false) = %s if 4611686018427387904 < A:Nat ." (intp "9223372036854775808 - A:Nat");
    ]
  in
  let split =
    [
      "  op textSortSplit : String String -> List .";
      "  op textSortPart : String -> Text .";
      Printf.sprintf "  ceq %s(%s, %s) = L:List if length(D:String) == 1 /\\ L:List := textSortSplit(S:String, D:String) ." (id "$split_text") (txtp "S:String") (txtp "D:String");
      Printf.sprintf "  ceq %s(nil, %s) = cons(nil, nil) if length(D:String) == 1 ." (id "$split_text") (txtp "D:String");
      "  ceq textSortSplit(S:String, D:String) = cons(textSortPart(substr(S:String, 0, I:Nat)), textSortSplit(substr(S:String, I:Nat + 1, length(S:String)), D:String)) if I:Nat := find(S:String, D:String, 0) .";
      "  ceq textSortSplit(S:String, D:String) = cons(textSortPart(S:String), nil) if find(S:String, D:String, 0) == notFound .";
      "  eq textSortPart(\"\") = nil .";
      Printf.sprintf "  eq textSortPart(S:String) = %s [owise] ." (txtp "S:String");
    ]
  in
  [ ("$text_to_int", (1, [], parse)); ("$split_text", (2, [], split)) ]

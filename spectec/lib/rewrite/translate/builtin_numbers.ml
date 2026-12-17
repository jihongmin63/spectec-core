(* Numeric P4 builtins in the structural scalar theory. Native execution uses
   To_maude's scalar delegations, so these binary-nat/int rules are omitted there. *)
module R = Rewrite_system
module T = Ctrs_term

let rules ~scalars ~orig:_ ~sym name : R.rule list option =
  let v = T.var_t in
  let app = T.app_t in
  let helper suffix = sym ^ "_" ^ suffix in
  let yes = T.bool_t ~scalars true and no = T.bool_t ~scalars false in
  let int n = T.int_lit ~scalars n and nat n = T.nat_lit ~scalars n in
  let a = v "a" and x = v "x" and xs = v "xs" in
  let w = v "w" and n = v "n" in
  let m = v "m" and l = v "l" and rhs = v "rhs" in
  let structural () =
    match name with
    | "sum_int" ->
        Some
          [
            T.rule (app sym [ T.nil_t ]) (int 0);
            T.rule (app sym [ T.cons_t x xs ])
              (T.add_int_t x (app sym [ xs ]));
          ]
    | "max_int" | "min_int" ->
        let walk = helper "walk" in
        let le = T.leq_int_t a x in
        let on_le, on_gt =
          if name = "max_int" then (x, a) else (a, x)
        in
        Some
          [
            (* The registered max_int raises on []; min_int follows the later
               upstream contract and returns 0 on []. *)
            T.rule (app sym [ T.cons_t x xs ]) (app walk [ x; xs ]);
            T.rule (app walk [ a; T.nil_t ]) a;
            T.rule_cond (app walk [ a; T.cons_t x xs ])
              (app walk [ on_le; xs ]) [ (le, yes) ];
            T.rule_cond (app walk [ a; T.cons_t x xs ])
              (app walk [ on_gt; xs ]) [ (le, no) ];
          ]
          |> Option.map (fun rs ->
                 if name = "min_int" then
                   T.rule (app sym [ T.nil_t ]) (int 0) :: rs
                 else rs)
    | "bits_to_int_unsigned" ->
        let walk = helper "walk" in
        let step bit =
          T.add_int_t (T.mul_int_t a (int 2)) (int bit)
        in
        Some
          [
            T.rule (app sym [ xs ]) (app walk [ int 0; xs ]);
            T.rule (app walk [ a; T.nil_t ]) a;
            T.rule (app walk [ a; T.cons_t yes xs ])
              (app walk [ step 1; xs ]);
            T.rule (app walk [ a; T.cons_t no xs ])
              (app walk [ step 0; xs ]);
          ]
    | "bits_to_int_signed" ->
        let unsigned bits = app "$bits_to_int_unsigned" [ bits ] in
        let bs bit = T.cons_t bit xs in
        Some
          [
            T.rule (app sym [ bs no ]) (unsigned (bs no));
            T.rule (app sym [ bs yes ])
              (T.sub_int_t (unsigned (bs yes))
                 (T.pow_int_t (int 2) (T.int_pos_t (T.len_t (bs yes)))));
            (* No [] rule: the registered interpreter raises. *)
          ]
    | "int_to_bits_unsigned" | "int_to_bits_signed" ->
        let walk = helper "walk" in
        let high = T.bpred_t w in
        let magnitude_bit =
          T.bmod_t
            (T.bdiv_t n (T.bpow_nat_t (T.bnat_lit ~scalars 2) high))
            (T.bnat_lit ~scalars 2)
        in
        let positive_bit = T.not_t (T.bis_zero_t magnitude_bit) in
        (* [int_neg n] denotes [-(n+1)] = [~n]. Its infinite two's
           complement bits are exactly the complement of [n]'s bits. *)
        let negative_bit = T.bis_zero_t magnitude_bit in
        Some
          [
            (* The width remains a nat. A width above 2048 is a partial
               outcome, including when the integer argument is zero. *)
            T.rule_cond (app sym [ w; n ]) (app walk [ w; n ])
              [ (T.leq_t w (nat 2048), yes) ];
            T.rule (app walk [ T.bzero_t; n ]) T.nil_t;
            T.rule_cond (app walk [ w; T.int_pos_t n ])
              (T.cons_t positive_bit (app walk [ high; T.int_pos_t n ]))
              [ (T.bis_zero_t w, no) ];
            T.rule_cond (app walk [ w; T.int_neg_t n ])
              (T.cons_t negative_bit (app walk [ high; T.int_neg_t n ]))
              [ (T.bis_zero_t w, no) ];
          ]
    | "bitacc_replace" ->
        let one = int 1 in
        let pow2 exponent = T.pow_int_t (int 2) exponent in
        let mask_hi = T.sub_int_t (pow2 (T.add_int_t m one)) one in
        let mask_lo = T.sub_int_t (pow2 l) one in
        let mask = app "$bneg" [ app "$bxor" [ mask_hi; mask_lo ] ] in
        Some
          [
            (* [rhs] is intentionally unmasked before XOR; this preserves the
               registered OCaml implementation even when it spills above [m]. *)
            T.rule_cond (app sym [ n; m; l; rhs ])
              (app "$bxor"
                 [ app "$band" [ n; mask ]; app "$shl" [ rhs; l ] ])
              [
                (T.leq_int_t (int 0) l, yes);
                (T.leq_int_t l m, yes);
                (T.leq_int_t l (int Stdlib.max_int), yes);
              ];
          ]
    | _ -> None
  in
  match scalars with
  | T.Structural -> structural ()
  | T.Native ->
      if
        List.mem name
          [
            "sum_int"; "max_int"; "min_int"; "bits_to_int_unsigned";
            "bits_to_int_signed"; "int_to_bits_unsigned";
            "int_to_bits_signed"; "bitacc_replace";
          ]
      then Some []
      else None

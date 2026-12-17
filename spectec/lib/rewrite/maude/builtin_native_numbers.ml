(* Execution-only counterparts of the structural numeric builtin rules.
   Empty max and signed bit lists, and invalid widths/indices, stay partial. *)
let delegations ~id ~natp ~intp ~boolp =
  let entry name arity lines = ("$" ^ name, (arity, [], lines)) in
  let call name args = id ("$" ^ name) ^ "(" ^ String.concat ", " args ^ ")" in
  let eq lhs rhs = "  eq " ^ lhs ^ " = " ^ rhs ^ " ." in
  let fold name empty combine =
    let h = id ("$" ^ name ^ "_native_fold") in
    entry name 1
      ([ "  op " ^ h ^ " : List Int -> Int ." ]
      @ (if empty then [ eq (call name [ "nil" ]) (intp "0") ] else [])
      @ [ eq (call name [ "cons(" ^ intp "I:Int" ^ ", L:List)" ])
            (intp (h ^ "(L:List, I:Int)"));
          eq (h ^ "(nil, I:Int)") "I:Int";
          eq (h ^ "(cons(" ^ intp "J:Int" ^ ", L:List), I:Int)")
            (h ^ "(L:List, " ^ combine ^ ")") ])
  in
  let bitfold name signed =
    let h = id ("$" ^ name ^ "_native_fold") in
    entry name 1
      ([ "  op " ^ h ^ " : List Int -> Int ." ]
      @ (if signed then
           [ eq (call name [ "cons(" ^ boolp "true" ^ ", L:List)" ])
               (intp (h ^ "(L:List, -1)"));
             eq (call name [ "cons(" ^ boolp "false" ^ ", L:List)" ])
               (intp (h ^ "(L:List, 0)")) ]
         else [ eq (call name [ "L:List" ]) (intp (h ^ "(L:List, 0)")) ])
      @ [ eq (h ^ "(nil, I:Int)") "I:Int";
          eq (h ^ "(cons(" ^ boolp "true" ^ ", L:List), I:Int)")
            (h ^ "(L:List, (2 * I:Int) + 1)");
          eq (h ^ "(cons(" ^ boolp "false" ^ ", L:List), I:Int)")
            (h ^ "(L:List, 2 * I:Int)") ])
  in
  let to_bits name =
    let h = id ("$" ^ name ^ "_native_bits") in
    entry name 2
      [ "  op " ^ h ^ " : Nat Int -> List .";
        "  ceq " ^ call name [ natp "W:Nat"; intp "I:Int" ] ^ " = "
        ^ h ^ "(W:Nat, I:Int) if W:Nat <= 2048 = true .";
        eq (h ^ "(0, I:Int)") "nil";
        eq (h ^ "(s(W:Nat), I:Int)")
          ("cons(" ^ boolp "((I:Int >> W:Nat) & 1) == 1" ^ ", "
          ^ h ^ "(W:Nat, I:Int))") ]
  in
  [ fold "sum_int" true "I:Int + J:Int";
    fold "max_int" false "max(I:Int, J:Int)";
    fold "min_int" true "min(I:Int, J:Int)";
    bitfold "bits_to_int_unsigned" false;
    bitfold "bits_to_int_signed" true;
    to_bits "int_to_bits_unsigned";
    to_bits "int_to_bits_signed";
    entry "bitacc_replace" 4
      [ "  ceq "
        ^ call "bitacc_replace"
            [ intp "N:Int"; intp "M:Nat"; intp "L:Nat"; intp "R:Int" ]
        ^ " = "
        ^ intp
            "(N:Int & ~ (((2 ^ (M:Nat + 1)) - 1) xor ((2 ^ L:Nat) - 1))) xor (R:Int << L:Nat)"
        ^ " if L:Nat <= M:Nat = true /\\ L:Nat <= 4611686018427387903 = true ." ] ]

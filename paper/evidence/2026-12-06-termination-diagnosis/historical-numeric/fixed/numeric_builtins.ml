module Builtins = Interp.Builtins
open Lang.Il
open Builtins

(* Built-in implementations *)

(* dec $shl(int, int) : int *)

let rec shl' (v : Bigint.t) (o : Bigint.t) : Bigint.t =
  if Bigint.(o > zero) then shl' Bigint.(v * (one + one)) Bigint.(o - one)
  else v

let shl ~at (base : Bigint.t) (offset : Bigint.t) : Value.t result =
  at |> ignore;
  Ok (Value.int (shl' base offset))

(* dec $shr(int, int) : int *)

let rec shr' (v : Bigint.t) (o : Bigint.t) : Bigint.t =
  if Bigint.(o > zero) then
    let v_shifted = Bigint.(v / (one + one)) in
    shr' v_shifted Bigint.(o - one)
  else v

let shr ~at (base : Bigint.t) (offset : Bigint.t) : Value.t result =
  at |> ignore;
  Ok (Value.int (shr' base offset))

(* dec $shr_arith(int, int, int) : int *)

let shr_arith ~at (base : Bigint.t) (offset : Bigint.t) (modulus : Bigint.t) :
    Value.t result =
  at |> ignore;
  let rec shr_arith' (v : Bigint.t) (o : Bigint.t) (m : Bigint.t) : Bigint.t =
    if Bigint.(o > zero) then
      let v_shifted = Bigint.((v / (one + one)) + m) in
      shr_arith' v_shifted Bigint.(o - one) m
    else v
  in
  Ok (Value.int (shr_arith' base offset modulus))

(* dec $pow2(nat) : int *)

let pow2' (w : Bigint.t) : Bigint.t = shl' Bigint.one w

let pow2 ~at (width : Bigint.t) : Value.t result =
  at |> ignore;
  Ok (Value.int (pow2' width))

(* dec $bitstr_to_int(int, int) : int *)

let rec bitstr_to_int' (w : Bigint.t) (n : Bigint.t) : Bigint.t =
  (* bit<0> has exactly one value, 0: at w = 0 the target interval
     [-2^(w-1), 2^(w-1)) is empty, so the correction below oscillates
     0 -> -1 -> 0 and `const bit<0> B = A + A;` diverges the typechecker. *)
  if Bigint.(w <= zero) then Bigint.zero
  else
    let two = Bigint.(one + one) in
    let w' = pow2' w in
    if Bigint.(n >= w' / two) then bitstr_to_int' w Bigint.(n - w')
    else if Bigint.(n < -(w' / two)) then bitstr_to_int' w Bigint.(n + w')
    else n

let bitstr_to_int ~at (width : Bigint.t) (bitstr : Bigint.t) : Value.t result =
  at |> ignore;
  Ok (Value.int (bitstr_to_int' width bitstr))

(* dec $int_to_bitstr(int, int) : int *)

let rec int_to_bitstr' (w : Bigint.t) (n : Bigint.t) : Bigint.t =
  let w' = pow2' w in
  if Bigint.(n >= w') then Bigint.(n % w')
  else if Bigint.(n < zero) then int_to_bitstr' w Bigint.(n + w')
  else n

let int_to_bitstr ~at (width : Bigint.t) (rawint : Bigint.t) : Value.t result =
  at |> ignore;
  Ok (Value.int (int_to_bitstr' width rawint))

let builtins = let open Builtins in [
 "pow2", Define.T0.a1 Arg.nat pow2;
 "bitstr_to_int", Define.T0.a2 Arg.int Arg.int bitstr_to_int;
 "int_to_bitstr", Define.T0.a2 Arg.int Arg.int int_to_bitstr;
]

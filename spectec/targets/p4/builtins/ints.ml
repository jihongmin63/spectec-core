open Lang.Il
open Builtins

(* dec $max_int(int* ) : int *)

(* The two missing aggregates follow the pinned later-upstream contract.
   In particular, an empty list has sum/minimum zero. *)
let sum ~at (nums : Bigint.t list) : Value.t result =
  at |> ignore;
  Ok (Value.int (List.fold_left Bigint.( + ) Bigint.zero nums))

let min ~at (nums : Bigint.t list) : Value.t result =
  at |> ignore;
  match nums with
  | [] -> Ok (Value.int Bigint.zero)
  | num :: nums -> Ok (Value.int (List.fold_left Bigint.min num nums))

let max ~at (nums : Bigint.t list) : Value.t result =
  match nums with
  | [] -> Error (Error.runtime at "max_int: the list is empty")
  | num :: nums -> Ok (Value.int (List.fold_left Bigint.max num nums))

let builtins =
  [
    ("sum_int", Define.T0.a1 (Arg.list_of Arg.int) sum);
    ("max_int", Define.T0.a1 (Arg.list_of Arg.int) max);
    ("min_int", Define.T0.a1 (Arg.list_of Arg.int) min);
  ]

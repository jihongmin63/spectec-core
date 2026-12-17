open Common.Annotated
module V = Lang.Il.Value
module T = Lang.Il.Typ
let at = Common.Location.Unknown
let registry = Builtins.make Builtins_p4.builtins
let i n = V.int (Bigint.of_int n)
let ints ns = V.list (T.int $ at) (List.map i ns)
let bits bs = V.list (T.bool $ at) (List.map V.bool bs)
let failures = ref 0
let count = ref 0
let observe label name args expected =
 incr count;
 let actual =
  try match registry.invoke ~callback:(fun _ _ _ -> failwith "unexpected callback") (name $ at) [] args with
  | Ok v -> "VALUE:" ^ V.to_string v
  | Error (Builtins.Error.RuntimeError _) -> "RUNTIME_ERROR"
  | Error (Builtins.Error.TypeError _) -> "TYPE_ERROR"
  | Error (Builtins.Error.ArityError _) -> "ARITY_ERROR"
  | Error (Builtins.Error.MissingImplError _) -> "MISSING_IMPLEMENTATION"
  with Failure msg -> "EXCEPTION:Failure(" ^ msg ^ ")"
 in
 let pass = actual = expected in
 if not pass then incr failures;
 Printf.printf "%s\t%s\t%s\t%s\t%b\n" label name actual expected pass
let () =
 Printf.printf "# OCaml %s int_size=%d\n" Sys.ocaml_version Sys.int_size;
 Printf.printf "case\tbuiltin\tobserved\texpected\tpass\n";
 observe "max-empty" "max_int" [ints []] "RUNTIME_ERROR";
 observe "max-negative" "max_int" [ints [-7;-3;-9]] "VALUE:-3";
 observe "max-single" "max_int" [ints [4]] "VALUE:4";
 observe "max-equal" "max_int" [ints [4;4]] "VALUE:4";
 observe "unsigned-empty" "bits_to_int_unsigned" [bits []] "VALUE:0";
 observe "unsigned-msb" "bits_to_int_unsigned" [bits [true;false;true]] "VALUE:5";
 observe "unsigned-leading-zero" "bits_to_int_unsigned" [bits [false;true]] "VALUE:1";
 observe "signed-empty" "bits_to_int_signed" [bits []] "RUNTIME_ERROR";
 observe "signed-zero" "bits_to_int_signed" [bits [false]] "VALUE:0";
 observe "signed-minus-one" "bits_to_int_signed" [bits [true]] "VALUE:-1";
 observe "signed-min" "bits_to_int_signed" [bits [true;false;false]] "VALUE:-4";
 observe "signed-positive" "bits_to_int_signed" [bits [false;true;true]] "VALUE:3";
 observe "replace-low" "bitacc_replace" [i 15;i 2;i 1;i 0] "VALUE:9";
 observe "replace-single" "bitacc_replace" [i 0;i 0;i 0;i 1] "VALUE:1";
 observe "replace-negative-base" "bitacc_replace" [i (-1);i 1;i 0;i 0] "VALUE:-4";
 observe "replace-unmasked-xor" "bitacc_replace" [i 8;i 1;i 0;i 8] "VALUE:0";
 observe "replace-negative-r" "bitacc_replace" [i 0;i 1;i 0;i (-1)] "VALUE:-1";
 observe "replace-negative-low" "bitacc_replace" [i 0;i 1;i (-1);i 0] "RUNTIME_ERROR";
 observe "replace-reversed" "bitacc_replace" [i 0;i 0;i 1;i 0] "RUNTIME_ERROR";
 List.iter (fun (label,input,output) -> observe label "text_to_int" [V.text input] output)
 ["text-decimal","17","VALUE:17";"text-negative","-3","VALUE:-3";
  "text-hex","0xff","VALUE:255";"text-binary","0b101","VALUE:5";
  "text-octal","0o10","VALUE:8";"text-underscore","1_2","VALUE:12";
  "text-empty","","EXCEPTION:Failure(int_of_string)";
  "text-junk","hello","EXCEPTION:Failure(int_of_string)";
  "text-leading-space"," 1","EXCEPTION:Failure(int_of_string)";
  "text-overflow",Bigint.(to_string (of_int max_int + one)),"EXCEPTION:Failure(int_of_string)";
  "text-max",string_of_int max_int,"VALUE:" ^ string_of_int max_int;
  "text-unsigned-wrap","0u" ^ Bigint.(to_string (of_int max_int + one)),"VALUE:" ^ string_of_int min_int];
 List.iter (fun name ->
   let absent = not (registry.is_builtin (name $ at)) in
   if not absent then incr failures;
   Printf.printf "# missing-original %s %b\n" name absent)
  ["sum_int";"min_int";"split_text";"sort_";"int_to_bits_unsigned";"int_to_bits_signed"];
 Printf.printf "# observations=%d failures=%d\n" !count !failures;
 if !failures <> 0 then exit 1

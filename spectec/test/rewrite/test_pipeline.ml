module R = Rewrite.Rewrite_system

let unwrap = function
  | Ok value -> value
  | Error _ -> failwith "spec load failed"

let check message condition = if not condition then failwith message

(* Start terms can contain values absent from every rule. Their constructors
   must still be declared, including the digits used by a character's code. *)
let check_input_constructors label module_text =
  let lines = String.split_on_char '\n' module_text in
  List.iter
    (fun declaration ->
      check
        (label ^ ": missing input constructor " ^ declaration)
        (List.mem ("  op " ^ declaration ^ " [ctor] .") lines))
    [
      "chr : NatV -> Val";
      "bzero : -> NatV";
      "bone : -> NatV";
      "bd0 : NatV -> NatV";
      "bd1 : NatV -> NatV";
      "int-pos : NatV -> IntV";
      "int-neg : NatV -> IntV";
      "true : -> BoolV";
      "false : -> BoolV";
      "nil : -> List";
      "cons : Val List -> List";
      "none : -> Opt";
      "some : Val -> Opt";
    ]

let () =
  let spec =
    Spectec.parse_spec_files [ "../../specs/impty/base/spec.spectec" ]
    |> unwrap |> Spectec.elaborate |> unwrap
  in
  let native = Rewrite.compile ~target:Rewrite.Execution spec in
  let analysis = Rewrite.compile ~target:Rewrite.Analysis spec in
  check "compilations must share their specialized spec"
    (native.spec == analysis.spec);
  let roots = Rewrite.def_symbols spec in
  check "lookup must be specialized before choosing slice roots"
    (List.mem "$lookup_id_type" roots && not (List.mem "$lookup" roots));
  List.iter
    (fun (compiled : Rewrite.compilation) ->
      let heads = R.defined_heads compiled.system in
      check "every declared slice root must name emitted rules"
        (List.for_all (fun root -> List.mem root heads) roots);
      check "the returned spec must describe the emitted names"
        (Rewrite.To_ctrs.def_symbols compiled.spec = roots);
      check "condition orientation must survive compilation"
        (R.orient_conds compiled.system = compiled.system))
    [ native; analysis ];
  check "analysis must retain the structural arithmetic rules"
    (List.mem "badd" (R.defined_heads analysis.system));
  check "MFE analysis reflects every impty owise rule"
    (not (List.exists (fun (r : R.rule) -> r.owise) analysis.system.rules));
  let full_view = Rewrite.Sorted_view.of_system analysis.spec analysis.system in
  let slice = R.slice analysis.system ~roots:[ "$lookup_id_type" ] in
  let slice_view =
    Rewrite.Sorted_view.of_system ~sig_rules:analysis.system.rules analysis.spec
      slice
  in
  check "slice must retain a separate record of global subsort edges"
    (full_view.emitted_subsorts = slice_view.global_subsorts);
  List.iter
    (fun r ->
      check "whole-system and slice rule typing must agree"
        (full_view.var_sorts r = slice_view.var_sorts r))
    slice.rules;
  Hashtbl.iter
    (fun sym sig_ ->
      check "whole-system and slice signatures must agree"
        (Hashtbl.find_opt slice_view.signatures sym = Some sig_))
    full_view.signatures;
  check "termination exports the analysis surface with every rhs variable bound"
    (Result.is_ok (Rewrite.Termination.trs_of_slice analysis.system));
  check "execution must delegate native arithmetic"
    (not (List.mem "badd" (R.defined_heads native.system)));
  let repeated = Rewrite.compile ~target:Rewrite.Execution native.spec in
  check "reusing a prepared spec must preserve its identity and rules"
    (repeated.spec == native.spec && repeated.system = native.system);
  check_input_constructors "impty structural execution"
    (Rewrite.To_mfe.module_of_system ~full_maude:false analysis.spec
       analysis.system);
  check_input_constructors "structural execution without prelude rules"
    (Rewrite.To_mfe.module_of_system ~full_maude:false analysis.spec
       (R.of_rules []));
  print_endline "test_pipeline: all tests passed"

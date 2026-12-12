module Al = Lang.Al
module R = Rewrite.Rewrite_system

let unwrap = function
  | Ok value -> value
  | Error _ -> failwith "spec load failed"

let check message condition = if not condition then failwith message

let spec_source =
  {|
syntax pair = PAIR nat nat
syntax row = ROW pair*
syntax tag = TAG nat
syntax entry = ENTRY nat tag*

var a : nat
var x : nat
var p : pair
var r : row
var e : entry

dec $rows_prem(nat*, nat**) : row*
def $rows_prem(a*, x**) = r*
  -- if (r = ROW (PAIR a x)*)*

dec $rows_exp(nat*, nat**) : row*
def $rows_exp(a*, x**) = (ROW (PAIR a x)*)*

dec $rows_nested_prem(nat*, nat**) : pair**
def $rows_nested_prem(a*, x**) = p**
  -- (if p = PAIR a x)**

dec $full_stream_prem(nat*) : entry*
def $full_stream_prem(x*) = e*
  -- if (e = ENTRY x (TAG x)*)*

dec $full_stream_exp(nat*) : entry*
def $full_stream_exp(x*) = (ENTRY x (TAG x)*)*
|}

let is_iter_helper sym = String.starts_with ~prefix:"$iter" sym

let rec collect_apps pred (term : R.term) : (string * R.term list) list =
  match term with
  | R.Var _ -> []
  | R.App (sym, args) ->
      let rest = List.concat_map (collect_apps pred) args in
      if pred sym then (sym, args) :: rest else rest

let rule_body_terms (rule : R.rule) : R.term list =
  rule.rhs :: List.concat_map (fun (l, r) -> [ l; r ]) rule.conds

let has_step_spine hd_var (args : R.term list) : bool =
  List.exists
    (function R.App ("cons", [ R.Var v; _ ]) -> v = hd_var | _ -> false)
    args

let check_all_iter_helpers_defined label (sys : R.t) =
  let defined = R.defined_heads sys in
  let referenced =
    List.concat_map R.refs_of_rule sys.rules
    |> List.filter is_iter_helper |> R.dedup_stable
  in
  List.iter
    (fun sym ->
      check
        (Printf.sprintf "%s: undefined iteration helper %s" label sym)
        (List.mem sym defined))
    referenced

(* Find the outer iteration helper's step rule in a single-function slice: the
   unique [$iter*] rule that destructures [cons(x__hd, _)] and invokes a
   distinct nested [$iter*] helper in its body or conditions. *)
let outer_step_and_nested_call label (slice : R.t) :
    R.rule * R.term list * string * R.term list =
  let matches =
    List.filter_map
      (fun (rule : R.rule) ->
        match rule.lhs with
        | R.App (outer_sym, lhs_args)
          when is_iter_helper outer_sym && has_step_spine "x__hd" lhs_args -> (
            let nested =
              List.concat_map
                (collect_apps (fun s -> is_iter_helper s && s <> outer_sym))
                (rule_body_terms rule)
              |> List.sort_uniq compare
            in
            match nested with
            | [ (inner_sym, inner_args) ] ->
                Some (rule, lhs_args, inner_sym, inner_args)
            | _ -> None)
        | _ -> None)
      slice.rules
  in
  match matches with
  | [ found ] -> found
  | _ ->
      failwith
        (Printf.sprintf
           "%s: expected one outer step rule calling a nested helper (found %d)"
           label (List.length matches))

let check_depth2_element_rebinding target_name (sys : R.t) root =
  let label = target_name ^ "/" ^ root in
  let slice = R.slice sys ~roots:[ root ] in
  check_all_iter_helpers_defined label slice;
  let _, lhs_args, inner_sym, inner_args =
    outer_step_and_nested_call label slice
  in
  check
    (label ^ ": outer step must pass element x__hd to nested helper")
    (inner_args = [ R.Var "a"; R.Var "x__hd" ]);
  check
    (label ^ ": outer helper must not capture full depth-2 stream x")
    (not (List.mem (R.Var "x") lhs_args));
  check
    (label ^ ": nested helper " ^ inner_sym ^ " must be defined in slice")
    (List.mem inner_sym (R.defined_heads slice))

let check_full_stream_reiteration target_name (sys : R.t) root =
  let label = target_name ^ "/" ^ root in
  let slice = R.slice sys ~roots:[ root ] in
  check_all_iter_helpers_defined label slice;
  let rule, lhs_args, inner_sym, inner_args =
    outer_step_and_nested_call label slice
  in
  check
    (label ^ ": outer helper must capture full stream x")
    (List.mem (R.Var "x") lhs_args);
  check
    (label ^ ": outer step must pass full stream x to nested helper")
    (inner_args = [ R.Var "x" ]);
  let entry_calls =
    List.concat_map
      (collect_apps (String.equal "variant_entry_ENTRY_2"))
      (rule_body_terms rule)
  in
  check
    (label ^ ": un-iterated occurrence in outer step must still rename to x__hd")
    (List.exists (fun (_, args) -> List.mem (R.Var "x__hd") args) entry_calls);
  check
    (label ^ ": nested helper " ^ inner_sym ^ " must be defined in slice")
    (List.mem inner_sym (R.defined_heads slice))

let () =
  let al : Al.spec =
    Spectec.parse_spec_source
      { filename = "<iter-depth>"; contents = spec_source }
    |> unwrap |> Spectec.elaborate_and_algorithmize |> unwrap
  in
  List.iter
    (fun (target_name, target) ->
      let compiled = Rewrite.compile ~target al in
      check_all_iter_helpers_defined target_name compiled.system;
      List.iter
        (check_depth2_element_rebinding target_name compiled.system)
        [ "$rows_prem"; "$rows_exp"; "$rows_nested_prem" ];
      List.iter
        (check_full_stream_reiteration target_name compiled.system)
        [ "$full_stream_prem"; "$full_stream_exp" ];
      if target = Rewrite.Analysis then
        check "analysis TRS export must have no extra variables"
          (Result.is_ok (Rewrite.Termination.trs_of_slice compiled.system)))
    [ ("execution", Rewrite.Execution); ("analysis", Rewrite.Analysis) ];
  print_endline "test_iter_depth: all tests passed"

module R = Rewrite_system
module MS = Maude_sorts

type t = {
  signatures : MS.sigs;
  subsorts : (string * string) list;
  emitted_subsorts : (string * string) list;
  global_subsorts : (string * string) list;
  inference_edges : (string * string) list;
  var_sorts : R.rule -> (string * string) list;
}

let of_system ?sig_rules (orig : Lang.Il.spec) (sys : R.t) =
  let orig = Defunctionalize.defunctionalize orig in
  let tenv = MS.type_env orig in
  let sig_rules = Option.value sig_rules ~default:sys.R.rules in
  let signatures, subsorts =
    MS.recover ~rules:sig_rules MS.Structural orig tenv
  in
  let inference_edges = MS.inference_edges subsorts in
  let hint = MS.var_hint_fn tenv (Var_hints.of_spec orig) in
  MS.predicate_domains ~edges:inference_edges ~hint signatures sig_rules;
  let ctors = MS.ctor_arities signatures orig in
  let emitted_edges rules =
    let ops = MS.dedup (MS.symbol_arities MS.Structural rules @ ctors) in
    let op_sigs =
      List.map
        (fun (sym, arity) -> (sym, MS.signature signatures sym arity))
        ops
    in
    subsorts @ MS.text_subsort_edge op_sigs
  in
  let emitted_subsorts = emitted_edges sys.rules in
  let global_subsorts = emitted_edges sig_rules in
  let sg sym arity = MS.signature signatures sym arity in
  let var_sorts r =
    let vs = MS.infer_var_sorts inference_edges sg (hint r) r in
    List.map
      (fun v -> (v, MS.sort_of_var vs v))
      (R.dedup_stable (R.vars_of_rule r))
  in
  {
    signatures;
    subsorts;
    emitted_subsorts;
    global_subsorts;
    inference_edges;
    var_sorts;
  }

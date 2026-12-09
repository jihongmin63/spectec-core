(** Checked injection export of an order-sorted analysis slice to ARI JOIN CTRS.
    Rejections retain the source rule in the diagnostic. *)
type export = {
  ari : string;
  rules : Rewrite_system.rule list;
  injection_rules : int;
}

val encode :
  max_rules:int ->
  signatures:Maude_sorts.sigs ->
  edges:(string * string) list ->
  var_sorts:(Rewrite_system.rule -> (string * string) list) ->
  Rewrite_system.t ->
  (export, string) result

val of_system :
  ?max_rules:int ->
  ?sig_rules:Rewrite_system.rule list ->
  Lang.Il.spec ->
  Rewrite_system.t ->
  (export, string) result

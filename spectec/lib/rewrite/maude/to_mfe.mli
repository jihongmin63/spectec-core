(** Emit a {!Rewrite_system.t} (the structural analysis system,
    {!Rewrite.compile}) as an {b order-sorted} Full-Maude module for the
    analysis tools: the MFE's Church-Rosser/Coherence checkers ({!Mfe}). *)

(** [module_of_system ?module_name ?prune_signature ?sig_rules orig sys]. [orig]
    is the algorithmized AL spec (for sort recovery); [sys] the structural CTRS.

    The module is wrapped in Full Maude's [(mod ... endm)] parens, needed for
    the MFE loops to accept it. [prune_signature] restricts the declared
    signature to what the rules use: the ops actually applied, the sorts they
    and the rule variable annotations name, and every sort on a subsort path
    between two kept sorts (dropping a path's interior would leave a slice
    ill-sorted; the [< Val] edges are excluded from that closure, or it would
    re-expand to the whole lattice). Pruning never touches the rules, so a
    checker's verdict is preserved; without it every slice carries the whole
    ~460-sort P4 signature.

    [sig_rules] are the rules the signature is recovered from (default: [sys]'s
    own) -- pass the whole system when [sys] is a slice, as {!Mfe.check} does.
*)
val module_of_system :
  ?module_name:string ->
  ?prune_signature:bool ->
  ?sig_rules:Rewrite_system.rule list ->
  Lang.Al.spec ->
  Rewrite_system.t ->
  string

(** [string_of_conds print ~bound conds] renders a rule's conditions, each
    [(s, t)] with [s] evaluated and [t] the pattern, in binding order. A pattern
    holding a variable not in [bound] (the lhs variables) and bound by no earlier
    pattern becomes the matching condition [t := s]; any other condition stays
    [s = t]. Without this, Maude reports the variable as used before it is
    bound, and the module falls outside the admissible class the CRC assumes. *)
val string_of_conds :
  (Rewrite_system.term -> string) ->
  bound:string list ->
  Rewrite_system.cond list ->
  string

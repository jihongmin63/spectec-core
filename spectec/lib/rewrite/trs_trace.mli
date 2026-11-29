(** Portable witnesses for {!Trs_run}; all positions and rule IDs are zero
    based. A digest binds the trace to the exact ordered rule pairs. *)
type document = {
  digest : string;
  start : Rewrite_system.term;
  witness : Trs_run.witness;
}

val parse_term : string -> (Rewrite_system.term, string) result
val rules_text : (Rewrite_system.term * Rewrite_system.term) list -> string

val encode :
  rules:(Rewrite_system.term * Rewrite_system.term) list ->
  start:Rewrite_system.term ->
  Trs_run.witness ->
  string

val decode : string -> (document, string) result

val replay :
  rules:(Rewrite_system.term * Rewrite_system.term) list ->
  document ->
  (Rewrite_system.term, string) result

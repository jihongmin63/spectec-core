(** Bounded construction of forward witnesses over the exact prepared TRS.
    Guidance selects existing producer candidates, source scopes and nested
    positions. Successful memo entries contain replayable paths and raw states,
    including gensym state. Search is incomplete: UNRESOLVED never proves
    non-reachability. *)
type t

type guidance = {
  positions : int option -> Rewrite_system.term -> (int list * int) list;
  candidates : int option -> Rewrite_system.term -> (int * int option) list;
  condition : int option -> producer:int -> consumer:int -> int option;
}

val with_guidance : t -> guidance -> t

type obligation = {
  scope : int option;
  producer : int;
  consumer : int;
  helper : Rewrite_system.term;
  subject : Rewrite_system.term;
  pattern : Rewrite_system.term;
}

type result = {
  frontier : Rewrite_system.term;
  frontier_scope : int option;
  witness : Trs_run.witness option;
  reason : string;
  seconds : float;
  visited : int;
  attempts : int;
  transitions : int;
  backtracks : int;
  cache_hits : int;
  hints_used : int;
  subtrace_hits : int;
  premise_scopes : int;
  position_hints : int;
  obligations : obligation list;
}

val create :
  rules:(Rewrite_system.term * Rewrite_system.term) list ->
  groups:Unravel.rule_origin list ->
  hints:(Rewrite_system.term -> int list) ->
  t

val find :
  t ->
  timeout:float ->
  max_states:int ->
  start:Rewrite_system.term ->
  accept:(Rewrite_system.term -> bool) ->
  result

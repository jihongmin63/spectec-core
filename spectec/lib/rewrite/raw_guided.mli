(** Bounded construction of forward witnesses over the exact prepared TRS. Hints
    reorder existing producer candidates only. Successful memo entries contain
    replayable paths and raw states, including gensym state. Search is
    incomplete: UNRESOLVED never proves non-reachability. *)
type t

type obligation = {
  producer : int;
  consumer : int;
  helper : Rewrite_system.term;
  subject : Rewrite_system.term;
  pattern : Rewrite_system.term;
}

type result = {
  witness : Trs_run.witness option;
  reason : string;
  seconds : float;
  visited : int;
  attempts : int;
  transitions : int;
  backtracks : int;
  cache_hits : int;
  hints_used : int;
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

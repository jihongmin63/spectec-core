(** Unrestricted ground rewriting of the exact plain rules prepared for a
    termination prover. No sorts, evaluation strategy, or added equations. *)
type t

(** Rule indices and child positions are zero based; [] is the root. *)
type step = { rule : int; position : int list }

type witness = { term : Rewrite_system.term; trace : step list }
type completion = Complete | State_limit | Time_limit

type result = {
  completion : completion;
  normal_forms : witness list;
  visited : int;
  expanded : int;
  transitions : int;
  seconds : float;
}

(** Index by (symbol, arity), retaining the input order and rule identity.
    Reject variable lhs and extra rhs variables. Overloaded arities are valid.
*)
val create :
  (Rewrite_system.term * Rewrite_system.term) list -> (t, string) Stdlib.result

val steps : t -> Rewrite_system.term -> (step * Rewrite_system.term) list

val replay :
  t ->
  start:Rewrite_system.term ->
  step list ->
  (Rewrite_system.term, string) Stdlib.result

(** Breadth-first search at every position with every matching rule. Visited
    states use raw structural equality. Complete means the reachable graph was
    exhausted, even if it has cycles; it is not a termination proof. A normal
    form can still contain a failed unraveling helper. Limits include the start
    state; timeout is seconds (0 disables it). Limits are checked during rule
    matching and traversal as well as between states. *)
val search :
  timeout:float -> max_states:int -> t -> start:Rewrite_system.term -> result

(** True when a term still contains a defined (symbol, arity), including an
    unraveling helper. Distinguishes stuck normal forms from constructor forms.
*)
val has_defined : t -> Rewrite_system.term -> bool

(** Structural encoding of relation inputs, appending the gensym seed exactly
    when the analysis system threads the relation. *)
val start_app :
  Lang.Al.spec ->
  Rewrite_system.t ->
  string ->
  Lang.Il.value list ->
  Rewrite_system.term

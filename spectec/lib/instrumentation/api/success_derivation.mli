(** Opt-in AL evaluator observations. Values and types are retained
    structurally; no printed-value parsing or target rewriting is performed
    here. *)
type source = {
  spec_digest : string;
  definition : int;
  candidate : int option;
  path : string list;
}

type binding = {
  id : Lang.Il.id;
  iters : Lang.Il.iter list;
  value : Lang.Il.value;
}

type snapshot = {
  values : binding list;
  types : (Lang.Il.id * (Lang.Il.tparam list * Lang.Il.deftyp)) list;
  functions : (Lang.Il.id * source option) list;
}

type callee = Function of string | Relation of string

type kind =
  | Call of {
      callee : callee;
      targs : Lang.Il.targ list;
      inputs : Lang.Il.value list;
    }
  | Candidate of int
  | Premise of Lang.Al.prem
  | Expression of Lang.Il.exp
  | Binding of Lang.Il.exp
  | Iteration of { iter : Lang.Il.iter; inputs : Lang.Il.var list; count : int }
  | Element of int

type outcome = Success | Failure | Exception of string

type cache_reference = {
  session : int;
  call_id : int;
  state_before : int;
  state_after : int;
}

type node = {
  node_id : int;
  parent : int option;
  source : source option;
  kind : kind;
  at : Common.Location.t;
  before : snapshot;
  after : snapshot;
  state_before : int;
  state_after : int;
  outcome : outcome;
  outputs : Lang.Il.value list;
  children : int list;
  cached : bool;
  cache_reference : cache_reference option;
}

type record = {
  spec_digest : string;
  session : int;
  roots : int list;
  nodes : node list;
  exit : outcome;
  discarded_nodes : int;
}

type t

(** Failed-candidate journals retain all successful call DAGs and their parent
    contexts and persistent state transitions, plus at most 128 independent
    failed diagnostic nodes by default. Discarded journal nodes are counted in
    [record.discarded_nodes]. *)
val create : spec:Lang.Al.spec -> t

val create_with_limit : spec:Lang.Al.spec -> max_failed_diagnostics:int -> t
val record : t -> record

(** [with_session] always restores the previous observer and retains partial
    diagnostics in [t] on exceptions, re-raising the original exception with its
    backtrace. Successful descendants of failed candidates remain archived but
    are absent from the candidate's committed [children]. *)
val with_session : t -> (unit -> 'a) -> 'a

val with_record : spec:Lang.Al.spec -> (unit -> 'a) -> 'a * record
val with_result_session : t -> (unit -> ('a, 'e) result) -> ('a, 'e) result

val with_result_record :
  spec:Lang.Al.spec -> (unit -> ('a, 'e) result) -> ('a, 'e) result * record

(** Structural archive audit, including real cache entry identity/output/state
    versions. Prior-session entries must be supplied in [archives]. Different
    current cache-hit state is preserved, not equated to the origin state. *)
val validate : ?archives:record list -> record -> (unit, string list) result

val enabled : unit -> bool
val empty_snapshot : snapshot

(** Evaluator hooks. They do no snapshot construction when disabled. *)
val source_of : 'a -> source option

val plain_expression : 'a Lang.Il.Expression.t -> Lang.Il.exp
val cached_snapshot : 'a -> (unit -> snapshot) -> snapshot
val current_source : unit -> source option
val definition_source : callee -> source option
val register_alias : 'a -> source option -> unit
val observed_rule : ordinal:int -> Lang.Al.rule -> Lang.Al.rule
val observed_clause : ordinal:int -> Lang.Al.clause -> Lang.Al.clause
val current_cache_reference : unit -> cache_reference option
val note_cache : cache_reference option -> unit

val observe :
  kind:(unit -> kind) ->
  source:(unit -> source option) ->
  at:Common.Location.t ->
  snapshot:(unit -> snapshot) ->
  state:(unit -> int) ->
  success:('a -> bool) ->
  after:('a -> snapshot) ->
  outputs:('a -> Lang.Il.value list) ->
  (unit -> 'a) ->
  'a

val observe_element :
  ?snapshot:(unit -> snapshot) ->
  ?success:('a -> bool) ->
  ?after:('a -> snapshot) ->
  int ->
  (unit -> 'a) ->
  'a

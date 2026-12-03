(** Opt-in compilation journal. Observation does not alter target rules. Rule
    identities use physical identity during compilation and ordered indices at
    export; structurally equal occurrences are never coalesced. *)
type source = {
  definition : int;
  candidate : int option;
  path : string list;
  name : string;
  at : Common.Location.t;
}

type node = {
  id : int;
  stage : string;
  parents : int list;
  sources : source list;
      (** Local source annotations. Derived nodes share these through [parents].
      *)
  substitutions : (string * string) list;
  recipes : (string * string list * Rewrite_system.term list) list;
  rule : Rewrite_system.rule option;
}

type journal = { nodes : node array; outputs : int list }
type mark

val mark : unit -> mark
val rollback : mark -> unit
val enabled : unit -> bool

val capture :
  Lang.Al.spec ->
  (unit -> 'a * Rewrite_system.t) ->
  'a * Rewrite_system.t * journal

val clone :
  stage:string ->
  parent:Lang.Al.def ->
  substitutions:(string * string) list ->
  Lang.Al.def ->
  Lang.Al.def

val source_rule :
  ?recipes:(string * string list * Rewrite_system.term list) list ->
  Lang.Al.def ->
  int ->
  Lang.Al.prem list ->
  Rewrite_system.rule ->
  Rewrite_system.rule

val with_definition :
  Lang.Al.def -> int option -> string list -> (unit -> 'a) -> 'a

val with_rules : Rewrite_system.rule list -> (unit -> 'a) -> 'a
val with_path : string list -> (unit -> 'a) -> 'a

val rewrite :
  string ->
  before:Rewrite_system.rule ->
  recipes:(string * string list * Rewrite_system.term list) list ->
  Rewrite_system.rule ->
  Rewrite_system.rule

val reuse : string -> Rewrite_system.rule list -> unit
val generated : string -> Rewrite_system.rule list -> Rewrite_system.rule list

val derive :
  string ->
  Rewrite_system.rule list ->
  Rewrite_system.rule list ->
  Rewrite_system.rule list

val map :
  string ->
  (Rewrite_system.rule -> Rewrite_system.rule) ->
  Rewrite_system.rule list ->
  Rewrite_system.rule list

val concat_map :
  string ->
  (Rewrite_system.rule -> Rewrite_system.rule list) ->
  Rewrite_system.rule list ->
  Rewrite_system.rule list

val system_map :
  string ->
  (Rewrite_system.t -> Rewrite_system.t) ->
  Rewrite_system.t ->
  Rewrite_system.t

(** Resolve reachable local origins on demand; exported journals retain the DAG.
*)
val sources : journal -> int -> source list

val output_ids : Rewrite_system.t -> int list

(** Persisted, independently auditable evaluator records. AST occurrences retain
    structural source IDs, locations and printer text; IL values retain every
    constructor, annotation and field/mixfix/list position through a shared DAG.
    This is a structural audit. Nominal/alias type meaning and whether the
    source actually produces these records require the independently regenerated
    spec and input; a content digest is an integrity checksum, not
    authentication. *)
module D = Instrumentation.Success_derivation

type t

(** [progress] observes phase entry for resource accounting; it does not alter
    the archive or its validation. *)
val encode :
  ?archives:D.record list ->
  ?progress:(string -> unit) ->
  D.record ->
  (string, string list) result

val decode : string -> (t, string list) result
val check : t -> (unit, string list) result
val digest : t -> string
val spec_digest : t -> string

(** Successful top-level Call roots, in the record's declared root order. Failed
    and exceptional partial records may have no roots; outputs retain their
    exact IL structure and annotations, with no canonicalization. *)
val root_outputs : t -> ((int * Lang.Il.value list) list, string list) result

(** Successful root Call identity, inputs and outputs, for binding an archive
    back to an independently parsed source input. *)
val root_calls :
  t ->
  ( (int * D.callee * Lang.Il.value list * Lang.Il.value list) list,
    string list )
  result

(** Streaming file IO; [save] independently loads and audits the written file.
    Both decode and audit retain their checksum and reference validation. *)
val save :
  ?archives:D.record list ->
  ?progress:(string -> unit) ->
  string ->
  D.record ->
  (unit, string list) result

val load : string -> (t, string list) result

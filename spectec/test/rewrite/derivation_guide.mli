module R = Rewrite.Rewrite_system

type t

val create :
  ?progress:(string -> unit) ->
  source:Lang.Al.spec ->
  compiled:Rewrite.compilation ->
  journal:Rewrite.Provenance.journal ->
  slice_indices:int array ->
  groups:Rewrite.Unravel.rule_origin list ->
  proof_ids:int list ->
  Instrumentation.Success_derivation.record ->
  t

val hints : t -> [ `Sorted | `Raw ] -> R.term -> int list
val encode : t -> string
val decode : string -> t
val statistics : t -> Yojson.Safe.t
val calls_for_rule : t -> [ `Sorted | `Raw ] -> int -> int list
val guidance : t -> Rewrite.Raw_guided.guidance
val scope_json : t -> int -> Yojson.Safe.t

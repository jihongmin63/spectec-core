(** CLI presentation for exact proof-TRS execution. A session caches prepared
    dependency slices across a P4 batch. *)
type t

val create : Rewrite.compilation -> t

val run :
  t ->
  timeout:float ->
  max_states:int ->
  trace_dir:string option ->
  rel:string option ->
  expected:(Lang.Il.value list, string) result option ->
  Rewrite.Rewrite_system.term ->
  string * int

val replay : t -> string -> string * int

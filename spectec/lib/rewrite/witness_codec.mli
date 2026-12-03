(** Length-delimited, version-neutral data encoding. Atom payloads may contain
    arbitrary bytes; no printed term or variable-name parsing is involved. *)
type t = Atom of string | List of t list

val encode : t -> string
val decode : string -> (t, string) result
val term : Rewrite_system.term -> t
val encode_terms : Rewrite_system.term list -> string
val to_term : t -> (Rewrite_system.term, string) result

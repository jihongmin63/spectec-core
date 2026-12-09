(** Ground, order-sorted certificates for the pure Analysis CTRS. No execution
    supplements or source values are used as rewrite steps. *)
module R = Rewrite_system

type operator = {
  symbol : string;
  arguments : string list;
  result : string;
  constructor : bool;
}

type signature = {
  sorts : string list;
  subsorts : (string * string) list;
  operators : operator list;
  variables : (string * string) list list;
}

type proof = { start : R.term; steps : step list; finish : R.term }

and step = {
  rule : int;
  position : int list;
  substitution : (string * R.term) list;
  conditions : join list;
}

and join = { left : proof; right : proof }

type certificate = {
  version : int;
  rules_digest : string;
  signature_digest : string;
  guide_digest : string;
  rules : R.rule list;
  signature : signature;
  proof : proof;
}

type obligation = {
  reason : string;
  subject : R.term;
  pattern : R.term option;
  rule : int option;
  condition : int option;
}

type outcome = {
  certificate : certificate option;
  reason : string;
  states : int;
  obligations : obligation list;
}

type t

(** [system] must be the complete Analysis system and [spec] the corresponding
    specialized compiler spec. Signature recovery uses all rules. *)
val create : spec:Lang.Al.spec -> system:R.t -> t

(** A slice with precisely the pruned CRC declarations, recovered from the
    complete system's [sig_rules]. No rules are added by this constructor. *)
val create_slice : spec:Lang.Al.spec -> sig_rules:R.rule list -> system:R.t -> t

val signature : t -> signature
val rules_digest : t -> string
val signature_digest : t -> string

(** Bounded, incomplete forward search; hints only reorder declared rules.
    Ground conditions admit two forward join paths. A condition introducing
    variables obtains them by matching its RHS against a proven LHS endpoint.
    Kind-only terms, ambiguous overloads, owise and sort changes requiring a
    wider or unrelated sort are unsupported and cannot produce a successful
    certificate. *)
val find :
  t ->
  guide_digest:string ->
  hints:(R.term -> int list) ->
  timeout:float ->
  max_states:int ->
  start:R.term ->
  accept:(R.term -> bool) ->
  outcome

(** These checks neither call the builder nor consult hints. The caller supplies
    the independently regenerated input and exact derivation digest. Endpoints
    must be ground, well-sorted constructor terms in this Analysis signature. *)
val check :
  t ->
  guide_digest:string ->
  start:R.term ->
  certificate ->
  (R.term, string) result

val check_term : t -> R.term -> (string, string) result
val check_value : t -> R.term -> (string, string) result
val encode : certificate -> string
val decode : string -> (certificate, string) result
val save : string -> certificate -> unit
val load : string -> (certificate, string) result

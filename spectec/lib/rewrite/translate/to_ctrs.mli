(** Which scalar theory the emitted rules target (defined in {!Ctrs_term}, where
    the mode-aware scalar leaf builders live).

    - [Structural]: self-contained scalars (binary nats, sign-magnitude ints,
      char-list texts, own booleans) with their hand-written prelude rules, for
      the analysis pipeline.
    - [Native]: scalar leaves are emitted directly as Maude's built-in wrappers
      ([nat]/[int]/[bool]/[txt]) and the structural scalar prelude rules
      ({!Prelude.scalar_rules}) are omitted, for the Maude execution backend. *)
type scalar_theory = Ctrs_term.scalar_theory = Structural | Native

(** Variant equality layout. [Adaptive] is the existing small-pair-table /
    large-case-index layout. [Pairwise] keeps type specialization but enumerates
    constructor pairs at every variant type, for controlled experiments. *)
type equality_encoding = Adaptive | Pairwise

(** Translate an elaborated IL spec into a CTRS ({!Rewrite_system.t}).

    The same spec supplies type definitions, relation signatures, function
    clauses, and relation rules. Use {!Pipeline.compile} to specialize an
    elaborated spec with higher-order or polymorphic calls first. [extra_defs]
    are additional definition rules added to the prunable pool. [scalars]
    selects the scalar theory (default [Structural]). *)
val of_spec :
  ?scalars:scalar_theory ->
  ?equality:equality_encoding ->
  ?extra_defs:Rewrite_system.rule list ->
  Lang.Il.spec ->
  Rewrite_system.t

(** The slice roots of [spec]: the CTRS symbol each top-level function/relation
    defines, in declaration order. *)
val def_symbols : Lang.Il.spec -> string list

(** Where a CTRS symbol came from: the name the SPEC declares it under, and the
    line that declares it. *)
type origin = { name : string; at : Common.Source.region }

(** [symbol_origins spec] maps each symbol the translation mints back to its
    declaration. The symbol spellings are lossy on purpose ([sanitize] turns [']
    into [_prime], [->] into [minus_gt]) and the type-derived families
    ([subty_]/[match_]/[variant_]/[field_]) name a type rather than a
    declaration, so a symbol read back out of a checker's output cannot
    otherwise be turned into the name the spec uses -- let alone into its source
    line. Give it the TRANSLATED spec ({!Pipeline.compile}), the one the slice
    was built from.

    Diagnostics only, and partial by construction: a symbol a later pass
    invented (an iteration helper, a monomorphized instance) has no declaration
    to point at, so a caller falls back on the CTRS spelling. *)
val symbol_origins : Lang.Il.spec -> (string, origin) Hashtbl.t

(** The constructor of a one-case variant type [name] in the spec: a builder
    wrapping its arguments in that case's [variant_<origin>_<mixop>] symbol.
    [None] when the name is undefined or not a single-case variant. *)
val single_case_ctor :
  Lang.Il.spec ->
  string ->
  (Rewrite_system.term list -> Rewrite_system.term) option

(** [case_ctor spec name case_sym]: the constructor of the case of (multi-case)
    variant type [name] whose generated symbol equals [case_sym]. [None] when
    [name] is undefined or has no such case. *)
val case_ctor :
  Lang.Il.spec ->
  string ->
  string ->
  (Rewrite_system.term list -> Rewrite_system.term) option

(** Equality AT a type: the term deciding whether two values of type [t] are
    equal. A named type reaches its own [eq_<T>], tuples and iterations their
    structural helpers, and each of those recurses through this dispatch on its
    component types; scalars and text keep the polymorphic [eq]. *)
val eq_pred :
  Lang.Il.typ' ->
  Rewrite_system.term ->
  Rewrite_system.term ->
  Rewrite_system.term

(** Membership at an element type ([mem_<T>]), deciding elements with {!eq_pred}
    rather than the polymorphic equality. *)
val mem_pred :
  Lang.Il.typ' ->
  Rewrite_system.term ->
  Rewrite_system.term ->
  Rewrite_system.term

(** Whether a collection builtin decides equality, and so needs one rule copy
    per compared type ({!Builtin}) instead of a single polymorphic one. *)
val builtin_compares : string -> bool

(** The symbol suffix the copy specialized at this compared type carries. Call
    sites and rule emission must agree on it, so it lives here. *)
val builtin_spec_suffix : Lang.Il.typ' -> string

(** Every (comparing collection builtin, compared type) the spec calls for, one
    entry per distinct specialization. *)
val builtin_specializations : Lang.Il.spec -> (string * Lang.Il.typ') list

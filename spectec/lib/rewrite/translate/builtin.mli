(** Backend-local CTRS rules for P4 builtins.

    These are the [builtin dec]s the interpreter implements natively in OCaml
    ([targets/p4/builtins/]) but which {!To_ctrs} emits no rules for, so a call
    to one stops the surrounding term in the Maude backend. Each is expressed as
    the structural recursion the interpreter does, over the [cons]/[nil] lists,
    [set]/[pair] constructors and [tuple] association pairs the spec already
    builds, reusing the prelude term helpers. Numeric, text/sort and eBPF
    state/callback rules are supplied by dedicated modules. Some scalar
    operations use Native Maude delegations on the execution path, while
    Analysis receives structural rules. The gensym ([$fresh_typeId]/[$fresh_tid]) is modeled
    separately by state threading ({!Gensym}). *)

(** The builtin rules the spec's [BuiltinDecD]s call for, plus the
    shared list helpers, as definition rules for {!To_ctrs.of_spec}'s
    [extra_defs] pool (pruned where unreached), with scalar leaves emitted in
    [~scalars]. The [Native] theory omits builtins implemented by scalar
    delegations in the Maude backend. [[]] when the spec declares no builtin,
    leaving such a spec (e.g. impty) untouched.
*)
val rules_of_builtins :
  scalars:Ctrs_term.scalar_theory -> Lang.Al.spec -> Rewrite_system.rule list

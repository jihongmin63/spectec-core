type target = Analysis | Execution

(** The specialized spec and the system compiled from it. Emitters, slice-root
    lookup, and value encoders must use this [spec]: specialization renames
    definitions, so their declarations are absent from the input AL. *)
type compilation = { spec : Lang.Al.spec; system : Rewrite_system.t }

(** Consume an algorithmized AL spec. Compile once: defunctionalize,
    monomorphize, translate with collection builtins, thread gensym state, and
    orient conditions as (evaluated, pattern). [Analysis] uses structural
    scalars and then reflects/folds guards for the MFE and plain termination
    export. [Execution] targets native Maude scalars directly. Analysis passes
    and their binding order are kept out of the other targets. *)
val compile : target:target -> Lang.Al.spec -> compilation

val compile_with_provenance :
  target:target -> Lang.Al.spec -> compilation * Provenance.journal

(** Specialized function/relation names in declaration order, without building a
    rewriting system. *)
val def_symbols : Lang.Al.spec -> string list

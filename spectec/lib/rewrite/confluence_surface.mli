(** Confluence-only completion of the structural Analysis system. This does not
    change [Pipeline.compile], termination preparation, or execution emitters.
*)
type t = { system : Rewrite_system.t; additions : Rewrite_system.rule list }

(** Append [isStuckHead(C(xs)) -> false] for exactly the value constructors
    declared by the full Analysis signature. Original rules keep their indices.
    No defined-head [true] equations, [owise], or recursive value test is added.
    A successful guard witnesses a constructor head, not a constructor normal
    form. Call before slicing; use [system.rules] for signature recovery. *)
val prepare : spec:Lang.Al.spec -> Rewrite_system.t -> t

(** Normalize a slice and retain the same completion, including when aggressive
    inlining introduces a guard into a previously guard-free slice. The existing
    normalization's proof obligations remain separate from this completion. *)
val normalize :
  t -> strategy:Crc_surface.strategy -> Rewrite_system.t -> Rewrite_system.t

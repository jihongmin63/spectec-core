(** The analysis signature and per-rule variable annotations recovered by the
    same path as the MFE emitter. [sig_rules] must be the whole system when
    [sys] is a slice. [emitted_subsorts] preserves the legacy slice emitter;
    [global_subsorts] is the edge set emitted for [sig_rules]. They can differ
    because the legacy [List < Text] edge depends on used operator signatures.
    External export must reject a lost global edge rather than change either
    interpretation silently. *)
type t = {
  signatures : Maude_sorts.sigs;
  subsorts : (string * string) list;
  emitted_subsorts : (string * string) list;
  global_subsorts : (string * string) list;
  inference_edges : (string * string) list;
  var_sorts : Rewrite_system.rule -> (string * string) list;
}

val of_system :
  ?sig_rules:Rewrite_system.rule list -> Lang.Il.spec -> Rewrite_system.t -> t

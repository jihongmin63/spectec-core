Analysis subcommands over the impty base spec: the termination TRS emitter,
the SCC module emitter, and the signature prune. Everything here is
translation-only (no Maude/AProVE), so the snapshots are stable.

  $ SPEC=../../specs/impty/base/spec.spectec

confluence has the same per-symbol structure; it needs --symbol or --all too
(neither, or both, is a usage error):

  $ spectec confluence $SPEC
  confluence needs --symbol NAME (repeatable) or --all
  [2]

  $ spectec confluence --all --symbol '$lookup_id_type' $SPEC
  confluence needs --symbol NAME (repeatable) or --all
  [2]

--prune-signature drops the op declarations the slice's rules never use; the
rule lines themselves are untouched:

  $ spectec rewrite --ctrs --symbol '$lookup_id_type' $SPEC | grep -c '^  op '
  reflect: subty expansion: 6 clause(s) -> 6 clone(s) (4 dead, 0 vacuous guard(s) dropped)
  reflect: no complement split for $lookup_id_type (conditional owise)
  reflect: no complement split for $lookup_id_value (conditional owise)
  reflect: 2 owise rule(s) reflected, 0 complement-enumerated, 0 kept
  35
  $ spectec rewrite --ctrs --symbol '$lookup_id_type' --prune-signature $SPEC | grep -c '^  op '
  reflect: subty expansion: 6 clause(s) -> 6 clone(s) (4 dead, 0 vacuous guard(s) dropped)
  reflect: no complement split for $lookup_id_type (conditional owise)
  reflect: no complement split for $lookup_id_value (conditional owise)
  reflect: 2 owise rule(s) reflected, 0 complement-enumerated, 0 kept
  20
  $ spectec rewrite --ctrs --symbol '$lookup_id_type' $SPEC | grep -E '^  c?eq ' > full.eqs
  reflect: subty expansion: 6 clause(s) -> 6 clone(s) (4 dead, 0 vacuous guard(s) dropped)
  reflect: no complement split for $lookup_id_type (conditional owise)
  reflect: no complement split for $lookup_id_value (conditional owise)
  reflect: 2 owise rule(s) reflected, 0 complement-enumerated, 0 kept
  $ spectec rewrite --ctrs --symbol '$lookup_id_type' --prune-signature $SPEC | grep -E '^  c?eq ' > pruned.eqs
  reflect: subty expansion: 6 clause(s) -> 6 clone(s) (4 dead, 0 vacuous guard(s) dropped)
  reflect: no complement split for $lookup_id_type (conditional owise)
  reflect: no complement split for $lookup_id_value (conditional owise)
  reflect: 2 owise rule(s) reflected, 0 complement-enumerated, 0 kept
  $ diff full.eqs pruned.eqs

rewrite --list-symbols lists the sliceable symbols (the names --symbol/--all
take); --sizes adds each slice's rule count, smallest first -- the cheap
tractability proxy that used to live on verify (stderr elided for a stable
snapshot):

  $ spectec rewrite --list-symbols $SPEC
  $lookup_id_type
  $lookup_id_value
  Check_expr
  Check_command
  Check_prog
  Eval_expr
  Eval_command
  Eval_prog
  Run_prog

  $ spectec rewrite --list-symbols --sizes $SPEC 2>/dev/null
  19	$lookup_id_type
  19	$lookup_id_value
  30	Check_expr
  36	Check_command
  37	Check_prog
  132	Eval_expr
  140	Eval_command
  141	Eval_prog
  163	Run_prog

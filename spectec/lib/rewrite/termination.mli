(** Termination of one analysis-CTRS slice, proved by unraveling ({!Unravel})
    plus a direct AProVE run ({!Aprove}) -- deliberately NOT routed through MTT,
    whose condition-variable encoding and hard-coded inner budget block exactly
    the proofs this path completes (the [Do not route termination through MTT]
    decision, CLAUDE.md).

    The slice is unraveled as-is: signature pruning is pointless here (the
    unraveling drops sorts and never reads the signature), and the emitted rules
    are the slice's own, so the chain is [slice -> TRS -> AProVE] with no module
    emission at all. Because the TRS over-approximates the sorted CTRS, [Yes]
    transfers to the original slice; every other verdict is only about the TRS.

    A check takes up to four paths, in order, and stops at the first [Yes]
    ({!path}). They are not settings of one run, and none of their unproven
    verdicts says anything about the others. Nor do their [Yes]es weigh the
    same: the two plain-TRS paths over-approximate the slice, so their [Yes] is
    the slice's, while [Integer_trs] and [Length_trs] prove a MODEL of it (see
    {!Itrs.of_system}) and their [Yes] is a statement about that model. A row
    tells the two apart by the path named in {!report.steps}, not by the
    verdict, which is spelled [YES] either way. *)

type verdict = Yes | No | Maybe | Timeout | Degenerate | Error of string

(** The proof paths, in the order {!check} tries them.

    - [Whole_trs] -- the whole slice as one plain TPDB TRS. What every
      termination column before 2026-08-20 measured, and still the path that
      answers for most symbols.
    - [Children] -- the open children of that run's own dependency-graph
      decomposition, each given the budget alone. A whole-system run shares one
      deadline across every child, so what its tree leaves open is a mix of
      "hard" and "never reached": on [Program_ok], 48 of the 75 children open
      after 3600s close standalone in a median 37s. Each child is asked as a
      standalone dependency-pair problem ({!Qdp.standalone}) and given the
      budget alone. Reports [Yes] only when every open child closed, which by
      the soundness of AProVE's [AND] node is the proof the whole run was after.
    - [Integer_trs] -- the whole slice on the integer surface ({!Itrs}), tried
      only where the slice actually computes arithmetic. It is what reaches the
      residue the other two cannot: a descent that lives inside the structural
      binary-digit layer is a linear fact here and a black box there.
    - [Length_trs] -- the same surface with the LIST layer lifted to lengths as
      well ({!Itrs.of_system}'s [norm]), for the descent that shortens a list
      rather than counting an integer down. It covers far fewer slices than the
      one before it -- a slice that destructures a list in a pattern, or calls a
      list operation with no closed form, is reported as an export [Error] and
      not proved -- so it is asked last and only where the integer surface has
      already failed. *)
type path = Whole_trs | Children | Integer_trs | Length_trs

(** What one path came back with. Kept per path rather than collapsed, because a
    failed split's own numbers ("48/75 closed, node 911 TIMEOUT") are the
    diagnostic the verdict alone does not carry. *)
type step = {
  path : path;
  verdict : verdict;
  secs : float;
      (** Wall clock until the path's answer: the proof tree of an AProVE run,
          or every child run of a split. *)
  total_secs : float;
      (** Everything the path spent, including an obligation capture past the
          proof tree. *)
  note : string;
}

type report = {
  verdict : verdict;
      (** [Yes] if any path answered [Yes]; otherwise the whole-system run's own
          verdict, since no other path refutes anything. Which path it was is in
          {!steps}, and it matters -- an [Integer_trs] [Yes] is about a model of
          the slice rather than the slice ({!Itrs.of_system}). *)
  stats : Unravel.stats option;
  secs : float option;
      (** [step.secs] of the ANSWERING path. [None] when no AProVE run happened.
      *)
  total_secs : float option;
      (** Sum of [step.total_secs] over every attempted path -- what the check
          cost, which [secs] alone does not say. *)
  proof : string option;
      (** {!Aprove.proof_tree} of the WHOLE-SYSTEM run -- the outline of the
          steps it took, which is what says how far an unproven symbol got, and
          which decomposition a split then worked on. Without it a [Timeout] row
          is a single word, and a symbol AProVE abandoned while still converting
          the system is indistinguishable from one it ranked all but the last
          dependency-pair problem of. (The integer path replaces it with its own
          tree when that is what answered; a split does not, since its answer is
          one tree per child and the whole run's is what names them.) *)
  steps : step list;  (** Every path taken, in order. *)
}

val string_of_verdict : verdict -> string
val string_of_path : path -> string

(** One step as a row cell: [children:YES(all children closed)@412.0s], with
    [(total=..s)] appended when the step spent visibly more than its [secs] (an
    obligation capture), without changing the five-column TSV shape. *)
val string_of_step : step -> string

(** Whether the whole-system run settled the slice, so no fallback path runs.
    Only [Yes] and [No] do: they are answers about the TRS. A run that ran out
    of budget before printing a verdict line is an [Error] indistinguishable
    from a crash, so [Error] falls through like [Maybe]. *)
val decisive : Aprove.verdict -> bool

val trs_of_slice : Rewrite_system.t -> (string * Unravel.stats, string) result

(** [check ?aprove_bin ?budget system]: [system] is the already-sliced CTRS
    ({!Rewrite_system.slice}). A slice with no rules is [Degenerate] (nothing to
    prove); an export failure is [Error] with no AProVE run. [aprove_bin] is
    {!Aprove.check}'s; [budget] is AProVE's own proof budget for each run a path
    makes. AProVE announces at its own deadline, so an unproven path costs the
    whole budget.

    [split_children] (default true) and [integer_retry] (default true) enable
    the two fallback paths. Both run only where the plain whole-system run left
    the slice unproven -- and [integer_retry] only where the slice computes
    arithmetic at all ({!Itrs.has_arithmetic}), since without it the integer
    surface re-proves the same system under another name. Both cost real time on
    a symbol that stays unproven: the whole-system run streams the open
    obligations after its proof tree, then the split pays one run per open
    child; the integer retry pays a run per integer surface. [step.secs] stops
    at the proof tree, while [step.total_secs] includes that capture tail.

    [roots] are the heads [system] was sliced from. Only the integer surface
    reads them, and only because it DELETES the arithmetic layer: see
    {!Itrs.of_system} for why a root inside that layer has to be named to
    survive its own replacement. *)
val check :
  ?aprove_bin:string ->
  ?budget:int ->
  ?split_children:bool ->
  ?integer_retry:bool ->
  roots:string list ->
  Rewrite_system.t ->
  report

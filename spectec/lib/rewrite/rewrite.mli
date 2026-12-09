module Rewrite_system = Rewrite_system
module Crc_surface = Crc_surface
module Confluence_surface = Confluence_surface
module To_ctrs = To_ctrs
module Maude_ident = Maude_ident
module To_maude = To_maude
module Maude_sorts = Maude_sorts
module To_mfe = To_mfe
module Maude_run = Maude_run
module Of_maude = Of_maude
module Mfe = Mfe
module Subproc = Subproc
module Unravel = Unravel
module Itrs = Itrs
module Solver = Solver
module Natt = Natt
module Termination_tools = Termination_tools
module Aprove = Aprove
module Termination = Termination
module Trs_run = Trs_run
module Trs_trace = Trs_trace
module Provenance = Provenance
module Raw_guided = Raw_guided
module Witness_codec = Witness_codec
module Sorted_certificate = Sorted_certificate

type target = Pipeline.target = Analysis | Execution

type compilation = Pipeline.compilation = {
  spec : Lang.Al.spec;
  system : Rewrite_system.t;
}

(** Compile an algorithmized AL spec for analysis or execution through the
    shared pipeline. Use the returned [spec] and [system] together for emission
    and start-term encoding; see {!Pipeline.compile} for the pass order. *)
val compile : target:target -> Lang.Al.spec -> compilation

val compile_with_provenance :
  target:target -> Lang.Al.spec -> compilation * Provenance.journal

(** Specialized slice roots in declaration order; does not build the system. *)
val def_symbols : Lang.Al.spec -> string list

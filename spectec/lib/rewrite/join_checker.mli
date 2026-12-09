(** Local stdin/stdout protocol for an ARI JOIN CTRS checker. The executable
    must accept the complete ARI problem on stdin and finish with a standalone
    verdict line. This protocol requires a real checker validation before it is
    claimed as an integration. *)
type verdict = Yes | No | Maybe | Timeout | Error

type result = {
  input : string;
  stdout : string;
  stderr : string;
  status : Unix.process_status;
  seconds : float;
  verdict : verdict;
  command : string list;
  executable_digest : string;
}

val string_of_verdict : verdict -> string
val parse_final : string -> verdict option

val run :
  cmd:string list ->
  input:string ->
  timeout:int ->
  (result, string) Stdlib.result

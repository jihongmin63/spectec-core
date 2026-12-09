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

let string_of_verdict = function
  | Yes -> "YES"
  | No -> "NO"
  | Maybe -> "MAYBE"
  | Timeout -> "TIMEOUT"
  | Error -> "ERROR"

let parse_final output =
  let lines =
    String.split_on_char '\n' output
    |> List.map String.trim
    |> List.filter (fun s -> s <> "")
  in
  let lower = String.lowercase_ascii output in
  if Subproc.contains lower "unsupported" || Subproc.contains lower "error" then
    None
  else
    match List.rev lines with
    | "YES" :: _ -> Some Yes
    | "NO" :: _ -> Some No
    | "MAYBE" :: _ -> Some Maybe
    | _ -> None

let run ~cmd ~input ~timeout =
  match cmd with
  | [] -> Stdlib.Error "join checker command is empty"
  | path :: _ -> (
      let path = Subproc.absolute path in
      try
        Unix.access path [ Unix.X_OK ];
        let cmd = path :: List.tl cmd in
        let executable_digest = Digest.file path |> Digest.to_hex in
        let raw, seconds =
          Subproc.timed (fun () ->
              Subproc.run_detailed ~env:None ~keep:None ~done_when:None ~cmd
                ~feed:input ~timeout ())
        in
        let verdict =
          if raw.timed_out then Timeout
          else if
            Subproc.contains (String.lowercase_ascii raw.stderr) "unsupported"
            || Subproc.contains (String.lowercase_ascii raw.stderr) "error"
          then Error
          else
            match raw.status with
            | Unix.WEXITED 0 ->
                Option.value (parse_final raw.output) ~default:Error
            | _ -> Error
        in
        Stdlib.Ok
          {
            input;
            stdout = raw.output;
            stderr = raw.stderr;
            status = raw.status;
            seconds;
            verdict;
            command = cmd;
            executable_digest;
          }
      with
      | Unix.Unix_error (error, _, _) ->
          Stdlib.Error
            (Printf.sprintf "join checker %s: %s" path
               (Unix.error_message error))
      | Sys_error message ->
          Stdlib.Error ("join checker " ^ path ^ ": " ^ message))

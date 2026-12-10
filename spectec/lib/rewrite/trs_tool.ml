type verdict = Yes | No | Maybe | Timeout | Error of string
type run = { verdict : verdict; stdout : string; stderr : string; secs : float }

let resolve ?explicit ~env ~candidates () =
  match explicit with
  | Some path -> path
  | None -> (
      match Sys.getenv_opt env with
      | Some path -> path
      | None -> (
          match List.find_opt Sys.file_exists candidates with
          | Some path -> path
          | None -> List.hd candidates))

let top_verdict output =
  match
    String.split_on_char '\n' output
    |> List.find_opt (fun s -> String.trim s <> "")
  with
  | None -> Error "no top-level verdict on stdout"
  | Some line -> (
      match String.trim line with
      | "YES" -> Yes
      | "NO" -> No
      | "MAYBE" -> Maybe
      | "TIMEOUT" -> Timeout
      | _ -> Error ("invalid top-level verdict: " ^ String.trim line))

let check ?(slack = 0) ~bin ~ext ~argv ~budget ~input () =
  if not (Sys.file_exists bin) then
    {
      verdict = Error ("tool binary not found: " ^ bin);
      stdout = "";
      stderr = "";
      secs = 0.;
    }
  else
    let file = Filename.temp_file "spectec_termination" ext in
    Fun.protect
      ~finally:(fun () -> try Sys.remove file with Sys_error _ -> ())
      (fun () ->
        let oc = open_out file in
        output_string oc input;
        close_out oc;
        let result =
          Subproc.run_separate ~cmd:(argv bin file budget)
            ~timeout:(budget + slack) ()
        in
        let verdict =
          match result.completion with
          | Subproc.Deadline -> Timeout
          | Natural (Unix.WEXITED 0) -> top_verdict result.stdout
          | Natural (Unix.WEXITED n) ->
              Error (Printf.sprintf "tool exited %d" n)
          | Natural (Unix.WSIGNALED n) ->
              Error (Printf.sprintf "tool signaled %d" n)
          | Natural (Unix.WSTOPPED n) ->
              Error (Printf.sprintf "tool stopped %d" n)
        in
        {
          verdict;
          stdout = result.stdout;
          stderr = result.stderr;
          secs = result.secs;
        })

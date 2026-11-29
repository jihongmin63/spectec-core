module R = Rewrite_system
module T = Trs_run

type document = { digest : string; start : R.term; witness : T.witness }

let ( let* ) = Result.bind

let rec print_term = function
  | R.Var v -> "?" ^ v
  | R.App (f, []) -> f
  | R.App (f, args) ->
      f ^ "(" ^ String.concat "," (List.map print_term args) ^ ")"

let parse_term text =
  let pos = ref 0 and n = String.length text in
  let space () =
    while !pos < n && List.mem text.[!pos] [ ' '; '\t'; '\n'; '\r' ] do
      incr pos
    done
  in
  let fail () = failwith (Printf.sprintf "invalid TRS term at byte %d" !pos) in
  let rec term () =
    space ();
    let first = !pos in
    while
      !pos < n
      && not (List.mem text.[!pos] [ '('; ')'; ','; ' '; '\t'; '\n'; '\r' ])
    do
      incr pos
    done;
    if !pos = first then fail ();
    let name = String.sub text first (!pos - first) in
    space ();
    if String.starts_with ~prefix:"?" name then (
      if String.length name = 1 then fail ();
      R.Var (String.sub name 1 (String.length name - 1)))
    else if !pos < n && text.[!pos] = '(' then (
      incr pos;
      space ();
      let rec args acc =
        let value = term () in
        space ();
        if !pos >= n then fail ();
        match text.[!pos] with
        | ',' ->
            incr pos;
            args (value :: acc)
        | ')' ->
            incr pos;
            List.rev (value :: acc)
        | _ -> fail ()
      in
      let parts =
        if !pos < n && text.[!pos] = ')' then (
          incr pos;
          [])
        else args []
      in
      R.App (name, parts))
    else R.App (name, [])
  in
  try
    let value = term () in
    space ();
    if !pos <> n then fail ();
    Ok value
  with Failure message -> Error message

let rules_text rules =
  String.concat "\n"
    (List.mapi
       (fun i (lhs, rhs) ->
         Printf.sprintf "%d\t%s\t%s" i (print_term lhs) (print_term rhs))
       rules)
  ^ "\n"

let digest rules = Digest.to_hex (Digest.string (rules_text rules))

let encode ~rules ~start (w : T.witness) =
  let steps =
    List.map
      (fun (s : T.step) ->
        Printf.sprintf "step\t%d\t%s" s.rule
          (String.concat "," (List.map string_of_int s.position)))
      w.trace
  in
  String.concat "\n"
    ([ "TRS-TRACE\t1\t" ^ digest rules; "start\t" ^ print_term start ]
    @ steps
    @ [ "end\t" ^ print_term w.term; "" ])

let decode text =
  let lines =
    String.split_on_char '\n' (String.trim text)
    |> List.map (String.split_on_char '\t')
  in
  let integer s =
    try Ok (int_of_string s) with Failure _ -> Error "invalid trace integer"
  in
  let rec ints = function
    | [] -> Ok []
    | s :: rest ->
        let* n = integer s in
        let* ns = ints rest in
        Ok (n :: ns)
  in
  let rec steps acc = function
    | [ [ "end"; term ] ] ->
        let* term = parse_term term in
        Ok { T.term; trace = List.rev acc }
    | [ "step"; r; p ] :: rest ->
        let* rule = integer r in
        let* position =
          if p = "" then Ok [] else ints (String.split_on_char ',' p)
        in
        steps ({ T.rule; position } :: acc) rest
    | _ -> Error "malformed or truncated TRS trace"
  in
  match lines with
  | [ "TRS-TRACE"; "1"; digest ] :: [ "start"; start ] :: rest ->
      let* start = parse_term start in
      let* witness = steps [] rest in
      Ok { digest; start; witness }
  | _ -> Error "expected TRS-TRACE version 1"

let replay ~rules doc =
  if digest rules <> doc.digest then Error "trace rules digest differs"
  else if R.vars_of_term doc.start <> [] then Error "trace start is not ground"
  else
    let* engine = T.create rules in
    let* final = T.replay engine ~start:doc.start doc.witness.trace in
    if final = doc.witness.term then Ok final
    else Error "trace final term differs"

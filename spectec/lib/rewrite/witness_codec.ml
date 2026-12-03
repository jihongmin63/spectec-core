type t = Atom of string | List of t list

let encode data =
  let b = Buffer.create 4096 in
  let rec put = function
    | Atom s ->
        Buffer.add_char b 'A';
        Buffer.add_string b (string_of_int (String.length s));
        Buffer.add_char b ':';
        Buffer.add_string b s
    | List xs ->
        Buffer.add_char b 'L';
        Buffer.add_string b (string_of_int (List.length xs));
        Buffer.add_char b ':';
        List.iter put xs
  in
  put data;
  Buffer.contents b

exception Invalid of string

let decode text =
  let offset = ref 0 and length = String.length text in
  let fail message =
    raise (Invalid (Printf.sprintf "%s at byte %d" message !offset))
  in
  let count () =
    let start = !offset in
    while !offset < length && text.[!offset] >= '0' && text.[!offset] <= '9' do
      incr offset
    done;
    if !offset = start || !offset >= length || text.[!offset] <> ':' then
      fail "invalid length";
    let n =
      try int_of_string (String.sub text start (!offset - start))
      with Failure _ -> fail "length overflow"
    in
    incr offset;
    if n > length - !offset then fail "truncated payload";
    n
  in
  let rec get depth =
    if depth > 10000 then fail "nesting limit";
    if !offset >= length then fail "unexpected end";
    let tag = text.[!offset] in
    incr offset;
    let n = count () in
    match tag with
    | 'A' ->
        let s = String.sub text !offset n in
        offset := !offset + n;
        Atom s
    | 'L' ->
        let rec items n acc =
          if n = 0 then List (List.rev acc)
          else
            let x = get (depth + 1) in
            items (n - 1) (x :: acc)
        in
        items n []
    | _ -> fail "unknown tag"
  in
  try
    let data = get 0 in
    if !offset <> length then fail "trailing bytes";
    Ok data
  with
  | Invalid message -> Error message
  | Stack_overflow -> Error "nesting overflow"

let rec term = function
  | Rewrite_system.Var name -> List [ Atom "var"; Atom name ]
  | Rewrite_system.App (name, args) ->
      List [ Atom "app"; Atom name; List (List.map term args) ]

(* Byte-identical to [encode (List (List.map term terms))], without first
   allocating an expanded codec tree for large, shared ground inputs. *)
let encode_terms terms =
  let b = Buffer.create 4096 in
  let atom text =
    Buffer.add_char b 'A';
    Buffer.add_string b (string_of_int (String.length text));
    Buffer.add_char b ':';
    Buffer.add_string b text
  in
  let list count =
    Buffer.add_char b 'L';
    Buffer.add_string b (string_of_int count);
    Buffer.add_char b ':'
  in
  let rec put = function
    | Rewrite_system.Var name ->
        list 2;
        atom "var";
        atom name
    | Rewrite_system.App (name, args) ->
        list 3;
        atom "app";
        atom name;
        list (List.length args);
        List.iter put args
  in
  list (List.length terms);
  List.iter put terms;
  Buffer.contents b

let to_term data =
  let rec parse = function
    | List [ Atom "var"; Atom name ] -> Rewrite_system.Var name
    | List [ Atom "app"; Atom name; List args ] ->
        Rewrite_system.App (name, List.map parse args)
    | _ -> raise (Invalid "invalid term encoding")
  in
  try Ok (parse data) with
  | Invalid message -> Error message
  | Stack_overflow -> Error "term nesting overflow"

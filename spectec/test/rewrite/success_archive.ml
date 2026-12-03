module D = Instrumentation.Success_derivation
module I = Lang.Il
module J = Yojson.Safe
module A = Common.Annotated
module L = Common.Location
module Atom = Lang.Xl.Atom
open Common.Annotated

(* This format audits structure and observed identities. It neither reconstructs
   ASTs from printer output nor claims to re-typecheck nominal values without
   the independently regenerated source specification. *)
type root_call = int * D.callee * I.value list * I.value list

type t = {
  payload : J.t;
  content_digest : string;
  mutable checked_roots : root_call list option;
}

exception Invalid of string

let fail s = raise (Invalid s)

let protect f =
  try Ok (f ()) with
  | Invalid s -> Error [ s ]
  | Stack_overflow -> Error [ "archive nesting limit" ]
  | Failure s | Invalid_argument s -> Error [ s ]

let obj xs = `Assoc xs
let arr xs = `List xs
let str s = `String s
let int n = `Int n
let option f = function None -> `Null | Some x -> f x

let rec canonical = function
  | `Assoc xs ->
      let sorted = List.sort (fun (a, _) (b, _) -> compare a b) xs in
      let rec unique = function
        | (a, _) :: ((b, _) :: _ as rest) ->
            if a = b then fail ("duplicate JSON field: " ^ a) else unique rest
        | _ -> ()
      in
      unique sorted;
      `Assoc (List.map (fun (k, v) -> (k, canonical v)) sorted)
  | `List xs -> `List (List.map canonical xs)
  | x -> x

(* Keep the canonical checksum bytes, without cloning the entire JSON tree or
   holding an additional payload-sized string. Per-object sorting also checks
   duplicate fields. The stream is unlinked before writing, including when the
   experiment supervisor later enforces its resource limit with SIGKILL. *)
let rec canonical_to_channel buf ch = function
  | `Assoc xs ->
      let xs = List.sort (fun (a, _) (b, _) -> compare a b) xs in
      output_char ch '{';
      let rec fields previous = function
        | [] -> ()
        | (key, value) :: rest ->
            if previous = Some key then fail ("duplicate JSON field: " ^ key);
            if Option.is_some previous then output_char ch ',';
            J.to_channel ~buf ch (`String key);
            output_char ch ':';
            canonical_to_channel buf ch value;
            fields (Some key) rest
      in
      fields None xs;
      output_char ch '}'
  | `List xs ->
      output_char ch '[';
      List.iteri
        (fun i value ->
          if i <> 0 then output_char ch ',';
          canonical_to_channel buf ch value)
        xs;
      output_char ch ']'
  | value -> J.to_channel ~buf ch value

let hash payload =
  let path, ch = Filename.open_temp_file "spectec-archive-digest" ".json" in
  let input =
    try open_in_bin path
    with exn ->
      close_out_noerr ch;
      Sys.remove path;
      raise exn
  in
  Fun.protect
    ~finally:(fun () ->
      close_out_noerr ch;
      close_in_noerr input;
      if Sys.file_exists path then Sys.remove path)
    (fun () ->
      Sys.remove path;
      canonical_to_channel (Buffer.create 256) ch payload;
      flush ch;
      Digest.to_hex (Digest.channel input (-1)))

let digest t = t.content_digest

let spec_digest t =
  Yojson.Safe.Util.(
    t.payload |> member "record" |> member "spec_digest" |> to_string)

let fields names = function
  | `Assoc xs ->
      if List.sort compare (List.map fst xs) <> List.sort compare names then
        fail ("invalid fields; expected " ^ String.concat "," names);
      fun name -> List.assoc name xs
  | _ -> fail "expected object"

let as_string = function `String s -> s | _ -> fail "expected string"
let as_int = function `Int n -> n | _ -> fail "expected integer"

let nonnegative j =
  let n = as_int j in
  if n < 0 then fail "negative identifier/count/state";
  n

let as_bool = function `Bool b -> b | _ -> fail "expected Boolean"
let as_list = function `List xs -> xs | _ -> fail "expected array"
let as_option f = function `Null -> None | x -> Some (f x)
let strings xs = arr (List.map str xs)
let ints xs = arr (List.map int xs)
let parse_ints j = List.map nonnegative (as_list j)

let unique label xs =
  let table = Hashtbl.create (List.length xs) in
  List.iter
    (fun x ->
      if Hashtbl.mem table x then fail ("duplicate " ^ label);
      Hashtbl.add table x ())
    xs

let check_iter = function
  | `String "list" -> I.List
  | `String "option" -> I.Opt
  | _ -> fail "invalid iterator"

let iter = function I.List -> str "list" | I.Opt -> str "option"

let position (p : L.pos) =
  obj [ ("line", int p.line); ("column", int p.column) ]

let location = function
  | L.Unknown -> obj [ ("tag", str "unknown") ]
  | L.File file -> obj [ ("tag", str "file"); ("file", str file) ]
  | L.Span { file; left; right } ->
      obj
        [
          ("tag", str "span");
          ("file", str file);
          ("left", position left);
          ("right", position right);
        ]

let parse_position j =
  let f = fields [ "line"; "column" ] j in
  { L.line = nonnegative (f "line"); column = nonnegative (f "column") }

let tag j =
  match j with
  | `Assoc xs ->
      as_string (try List.assoc "tag" xs with Not_found -> fail "missing tag")
  | _ -> fail "expected tagged object"

let parse_location j =
  match tag j with
  | "unknown" ->
      ignore ((fields [ "tag" ] j) "tag");
      L.Unknown
  | "file" ->
      let f = fields [ "tag"; "file" ] j in
      L.File (as_string (f "file"))
  | "span" ->
      let f = fields [ "tag"; "file"; "left"; "right" ] j in
      let left = parse_position (f "left")
      and right = parse_position (f "right") in
      (* Location.of_lexing preserves preprocessor coordinates even across a
         line reset. Source metadata is lossless; ordering is not a proof rule. *)
      L.Span { file = as_string (f "file"); left; right }
  | _ -> fail "invalid location"

let located f (x : 'a A.located) =
  obj [ ("at", location x.at); ("value", f x.it) ]

let parse_located f j =
  let g = fields [ "at"; "value" ] j in
  f (g "value") $ parse_location (g "at")

let identifier = located str
let parse_identifier = parse_located as_string

let atom_constants =
  Atom.
    [
      ("sub", Sub);
      ("sup", Sup);
      ("turnstile", Turnstile);
      ("tilesturn", Tilesturn);
      ("arrow", Arrow);
      ("arrow_sub", ArrowSub);
      ("double_arrow_sub", DoubleArrowSub);
      ("double_arrow_long", DoubleArrowLong);
      ("square_arrow", SqArrow);
      ("square_arrow_star", SqArrowStar);
      ("dot", Dot);
      ("dot2", Dot2);
      ("dot3", Dot3);
      ("semicolon", Semicolon);
      ("colon", Colon);
      ("colon_eq", ColonEq);
      ("tilde2", Tilde2);
      ("backslash", Backslash);
      ("langle", LAngle);
      ("rangle", RAngle);
      ("lparen", LParen);
      ("rparen", RParen);
      ("lbrack", LBrack);
      ("rbrack", RBrack);
      ("lbrace", LBrace);
      ("rbrace", RBrace);
    ]

let atom_body = function
  | Atom.Keyword s ->
      obj [ ("tag", str "keyword"); ("text", str (s :> string)) ]
  | Atom.Tag s -> obj [ ("tag", str "tag"); ("text", str (s :> string)) ]
  | Atom.Operator s ->
      obj [ ("tag", str "operator"); ("text", str (s :> string)) ]
  | a ->
      obj
        [ ("tag", str (fst (List.find (fun (_, b) -> a = b) atom_constants))) ]

let parse_atom_body j =
  match tag j with
  | ("keyword" | "tag" | "operator") as k ->
      let f = fields [ "tag"; "text" ] j in
      let s = as_string (f "text") in
      if k = "keyword" then Atom.keyword s
      else if k = "tag" then Atom.tag s
      else Atom.operator s
  | k -> (
      ignore ((fields [ "tag" ] j) "tag");
      match List.assoc_opt k atom_constants with
      | Some a -> a
      | None -> fail "unknown atom constructor")

let atom = located atom_body
let parse_atom = parse_located parse_atom_body

let mixfix f xs =
  arr
    (List.map
       (function
         | I.Mixfix.Atom a -> obj [ ("atom", atom a) ]
         | I.Mixfix.Arg a -> obj [ ("arg", f a) ])
       xs)

let parse_mixfix f j =
  List.map
    (function
      | `Assoc [ ("atom", a) ] -> I.Mixfix.Atom (parse_atom a)
      | `Assoc [ ("arg", a) ] -> I.Mixfix.Arg (f a)
      | _ -> fail "invalid mixfix entry")
    (as_list j)

let rec typ_body = function
  | I.BoolT -> obj [ ("tag", str "bool") ]
  | I.NumT `NatT -> obj [ ("tag", str "nat") ]
  | I.NumT `IntT -> obj [ ("tag", str "int") ]
  | I.TextT -> obj [ ("tag", str "text") ]
  | I.FuncT -> obj [ ("tag", str "function") ]
  | I.VarT { synid; targs } ->
      obj
        [
          ("tag", str "named");
          ("id", identifier synid);
          ("arguments", arr (List.map typ targs));
        ]
  | I.TupleT ts ->
      obj [ ("tag", str "tuple"); ("items", arr (List.map typ ts)) ]
  | I.IterT { typ = t; iter = i } ->
      obj [ ("tag", str "iteration"); ("element", typ t); ("iterator", iter i) ]

and typ t = located typ_body t

let rec parse_typ_body j =
  match tag j with
  | "bool" ->
      ignore ((fields [ "tag" ] j) "tag");
      I.BoolT
  | "nat" ->
      ignore ((fields [ "tag" ] j) "tag");
      I.NumT `NatT
  | "int" ->
      ignore ((fields [ "tag" ] j) "tag");
      I.NumT `IntT
  | "text" ->
      ignore ((fields [ "tag" ] j) "tag");
      I.TextT
  | "function" ->
      ignore ((fields [ "tag" ] j) "tag");
      I.FuncT
  | "named" ->
      let f = fields [ "tag"; "id"; "arguments" ] j in
      I.VarT
        {
          synid = parse_identifier (f "id");
          targs = List.map parse_typ (as_list (f "arguments"));
        }
  | "tuple" ->
      let f = fields [ "tag"; "items" ] j in
      I.TupleT (List.map parse_typ (as_list (f "items")))
  | "iteration" ->
      let f = fields [ "tag"; "element"; "iterator" ] j in
      I.IterT
        { typ = parse_typ (f "element"); iter = check_iter (f "iterator") }
  | _ -> fail "unknown type constructor"

and parse_typ j = parse_located parse_typ_body j

let source (s : D.source) =
  obj
    [
      ("spec_digest", str s.spec_digest);
      ("definition", int s.definition);
      ("candidate", option int s.candidate);
      ("path", strings s.path);
    ]

let parse_source spec j =
  let f = fields [ "spec_digest"; "definition"; "candidate"; "path" ] j in
  let spec_digest = as_string (f "spec_digest") in
  if spec_digest <> spec then fail "source spec digest mismatch";
  {
    D.spec_digest;
    definition = nonnegative (f "definition");
    candidate = as_option nonnegative (f "candidate");
    path = List.map as_string (as_list (f "path"));
  }

let ast at printed = obj [ ("at", location at); ("printed", str printed) ]

let check_ast j =
  let f = fields [ "at"; "printed" ] j in
  ignore (parse_location (f "at"));
  ignore (as_string (f "printed"))

let deftyp_body = function
  | I.OpaqueT -> obj [ ("tag", str "opaque") ]
  | I.PlainT t -> obj [ ("tag", str "plain"); ("type", typ t) ]
  | I.StructT fs ->
      obj
        [
          ("tag", str "struct");
          ( "fields",
            arr
              (List.map
                 (fun (a, t) -> obj [ ("atom", atom a); ("type", typ t) ])
                 fs) );
        ]
  | I.VariantT cs ->
      obj
        [
          ("tag", str "variant");
          ( "cases",
            arr
              (List.map
                 (fun (c : I.typcase) ->
                   obj
                     [
                       ("notation", located (mixfix typ) c.notation);
                       ( "origin",
                         located
                           (fun (o : I.typorigin') ->
                             obj
                               [
                                 ("id", identifier o.synid);
                                 ("arguments", arr (List.map typ o.targs));
                               ])
                           c.origin );
                       ( "hints",
                         arr
                           (List.map
                              (fun (h : I.hint) ->
                                obj
                                  [
                                    ("id", identifier h.hintid);
                                    ( "expression",
                                      ast h.hintexp.at
                                        (Lang.El.Print.string_of_exp h.hintexp)
                                    );
                                  ])
                              c.hints) );
                     ])
                 cs) );
        ]

let deftyp = located deftyp_body

let check_deftyp j =
  let check_body j =
    match tag j with
    | "opaque" -> ignore ((fields [ "tag" ] j) "tag")
    | "plain" ->
        let f = fields [ "tag"; "type" ] j in
        ignore (parse_typ (f "type"))
    | "struct" ->
        let f = fields [ "tag"; "fields" ] j in
        let keys =
          List.map
            (fun x ->
              let f = fields [ "atom"; "type" ] x in
              let a = parse_atom (f "atom") in
              ignore (parse_typ (f "type"));
              a.it)
            (as_list (f "fields"))
        in
        unique "struct type field" keys
    | "variant" ->
        let f = fields [ "tag"; "cases" ] j in
        List.iter
          (fun x ->
            let f = fields [ "notation"; "origin"; "hints" ] x in
            ignore (parse_located (parse_mixfix parse_typ) (f "notation"));
            ignore
              (parse_located
                 (fun j ->
                   let f = fields [ "id"; "arguments" ] j in
                   ignore (parse_identifier (f "id"));
                   List.iter
                     (fun x -> ignore (parse_typ x))
                     (as_list (f "arguments")))
                 (f "origin"));
            List.iter
              (fun j ->
                let f = fields [ "id"; "expression" ] j in
                ignore (parse_identifier (f "id"));
                check_ast (f "expression"))
              (as_list (f "hints")))
          (as_list (f "cases"))
    | _ -> fail "unknown definition type"
  in
  ignore (parse_located check_body j)

let outcome = function
  | D.Success -> obj [ ("tag", str "success") ]
  | D.Failure -> obj [ ("tag", str "failure") ]
  | D.Exception e -> obj [ ("tag", str "exception"); ("message", str e) ]

let parse_outcome j =
  match tag j with
  | "success" ->
      ignore ((fields [ "tag" ] j) "tag");
      D.Success
  | "failure" ->
      ignore ((fields [ "tag" ] j) "tag");
      D.Failure
  | "exception" ->
      let f = fields [ "tag"; "message" ] j in
      D.Exception (as_string (f "message"))
  | _ -> fail "unknown outcome"

module Value_identity = Hashtbl.Make (struct
  type t = I.value

  let equal a b = a == b
  let hash = Hashtbl.hash_param 4 16
end)

module Snapshot_identity = Hashtbl.Make (struct
  type t = D.snapshot

  let equal a b = a == b
  let hash = Hashtbl.hash_param 4 16
end)

type writer = {
  value_identity : int Value_identity.t;
  value_active : unit Value_identity.t;
  value_intern : (string, int) Hashtbl.t;
  mutable value_nodes : J.t list;
  mutable next_value : int;
  snapshot_identity : int Snapshot_identity.t;
  snapshot_intern : (string, int) Hashtbl.t;
  mutable snapshot_nodes : J.t list;
  mutable next_snapshot : int;
}

let writer () =
  {
    value_identity = Value_identity.create 4096;
    value_active = Value_identity.create 16;
    value_intern = Hashtbl.create 4096;
    value_nodes = [];
    next_value = 0;
    snapshot_identity = Snapshot_identity.create 1024;
    snapshot_intern = Hashtbl.create 1024;
    snapshot_nodes = [];
    next_snapshot = 0;
  }

let rec write_value w (v : I.value) =
  match Value_identity.find_opt w.value_identity v with
  | Some id -> int id
  | None ->
      if Value_identity.mem w.value_active v then
        fail "cyclic interpreter value";
      Value_identity.add w.value_active v ();
      let refs xs = arr (List.map (write_value w) xs) in
      let body =
        match v.it with
        | I.BoolV b -> obj [ ("tag", str "bool"); ("value", `Bool b) ]
        | I.NumV ((`Nat n | `Int n) as num) ->
            obj
              [
                ("tag", str (match num with `Nat _ -> "nat" | `Int _ -> "int"));
                ("decimal", str (Bigint.to_string n));
              ]
        | I.TextV s -> obj [ ("tag", str "text"); ("value", str s) ]
        | I.StructV fs ->
            obj
              [
                ("tag", str "struct");
                ( "fields",
                  arr
                    (List.map
                       (fun (a, v) ->
                         obj
                           [ ("atom", atom a); ("value_ref", write_value w v) ])
                       fs) );
              ]
        | I.CaseV xs ->
            obj [ ("tag", str "case"); ("mixfix", mixfix (write_value w) xs) ]
        | I.TupleV vs -> obj [ ("tag", str "tuple"); ("items", refs vs) ]
        | I.OptV v ->
            obj [ ("tag", str "option"); ("value", option (write_value w) v) ]
        | I.ListV vs -> obj [ ("tag", str "list"); ("items", refs vs) ]
        | I.FuncV id -> obj [ ("tag", str "function"); ("id", identifier id) ]
        | I.OpaqueV v -> fail ("UNSUPPORTED_OPAQUE_VALUE: " ^ I.Opaque.name v)
      in
      let data =
        obj
          [
            ("at", location v.at);
            ("vid", int v.note.vid);
            ("vhash", int v.note.vhash);
            ("type", typ_body v.note.typ);
            ("body", body);
          ]
      in
      let key = J.to_string (canonical data) in
      let id =
        match Hashtbl.find_opt w.value_intern key with
        | Some id -> id
        | None ->
            let id = w.next_value in
            w.next_value <- id + 1;
            Hashtbl.add w.value_intern key id;
            w.value_nodes <-
              obj [ ("id", int id); ("data", data) ] :: w.value_nodes;
            id
      in
      Value_identity.remove w.value_active v;
      Value_identity.add w.value_identity v id;
      int id

let write_snapshot w (s : D.snapshot) =
  match Snapshot_identity.find_opt w.snapshot_identity s with
  | Some id -> int id
  | None ->
      let data =
        obj
          [
            ( "bindings",
              arr
                (List.map
                   (fun (b : D.binding) ->
                     obj
                       [
                         ("id", identifier b.id);
                         ("iterations", arr (List.map iter b.iters));
                         ("value_ref", write_value w b.value);
                       ])
                   s.values) );
            ( "types",
              arr
                (List.map
                   (fun (id, (params, dt)) ->
                     obj
                       [
                         ("id", identifier id);
                         ("parameters", arr (List.map identifier params));
                         ("definition", deftyp dt);
                       ])
                   s.types) );
            ( "functions",
              arr
                (List.map
                   (fun (id, origin) ->
                     obj
                       [
                         ("id", identifier id); ("source", option source origin);
                       ])
                   s.functions) );
          ]
      in
      let key = J.to_string (canonical data) in
      let id =
        match Hashtbl.find_opt w.snapshot_intern key with
        | Some id -> id
        | None ->
            let id = w.next_snapshot in
            w.next_snapshot <- id + 1;
            Hashtbl.add w.snapshot_intern key id;
            w.snapshot_nodes <-
              obj [ ("id", int id); ("data", data) ] :: w.snapshot_nodes;
            id
      in
      Snapshot_identity.add w.snapshot_identity s id;
      int id

let callee = function
  | D.Function s -> obj [ ("kind", str "function"); ("name", str s) ]
  | D.Relation s -> obj [ ("kind", str "relation"); ("name", str s) ]

let premise_provenance (p : Lang.Al.prem) =
  match p.note with
  | None -> obj [ ("tag", str "none") ]
  | Some Lang.Al.Synthesized -> obj [ ("tag", str "synthesized") ]
  | Some (Lang.Al.Source original) ->
      obj
        [
          ("tag", str "source");
          ("ast", ast original.at (Lang.El.Print.string_of_prem original));
        ]

let check_premise_provenance j =
  match tag j with
  | "none" | "synthesized" -> ignore ((fields [ "tag" ] j) "tag")
  | "source" ->
      let f = fields [ "tag"; "ast" ] j in
      check_ast (f "ast")
  | _ -> fail "unknown premise provenance"

let write_kind w = function
  | D.Call { callee = c; targs; inputs } ->
      obj
        [
          ("tag", str "call");
          ("callee", callee c);
          ("type_arguments", arr (List.map typ targs));
          ("inputs", arr (List.map (write_value w) inputs));
        ]
  | D.Candidate n -> obj [ ("tag", str "candidate"); ("ordinal", int n) ]
  | D.Premise p ->
      obj
        [
          ("tag", str "premise");
          ("ast", ast p.at (Lang.Al.Print.string_of_prem p));
          ("provenance", premise_provenance p);
        ]
  | D.Expression e ->
      obj
        [
          ("tag", str "expression");
          ("ast", ast e.at (I.Print.string_of_exp e));
          ("type", typ_body e.note.typ);
        ]
  | D.Binding e ->
      obj
        [
          ("tag", str "binding");
          ("ast", ast e.at (I.Print.string_of_exp e));
          ("type", typ_body e.note.typ);
        ]
  | D.Iteration { iter = i; inputs; count } ->
      obj
        [
          ("tag", str "iteration");
          ("iterator", iter i);
          ( "inputs",
            arr
              (List.map
                 (fun (v : I.var) ->
                   obj
                     [
                       ("id", identifier v.varid);
                       ("type", typ v.typ);
                       ("iterations", arr (List.map iter v.iters));
                     ])
                 inputs) );
          ("count", int count);
        ]
  | D.Element n -> obj [ ("tag", str "element"); ("index", int n) ]

let write_reference (r : D.cache_reference) =
  obj
    [
      ("session", int r.session);
      ("call_id", int r.call_id);
      ("state_before", int r.state_before);
      ("state_after", int r.state_after);
    ]

let write_node w (n : D.node) =
  obj
    [
      ("id", int n.node_id);
      ("parent", option int n.parent);
      ("source", option source n.source);
      ("kind", write_kind w n.kind);
      ("at", location n.at);
      ("before_snapshot", write_snapshot w n.before);
      ("after_snapshot", write_snapshot w n.after);
      ("state_before", int n.state_before);
      ("state_after", int n.state_after);
      ("outcome", outcome n.outcome);
      ("outputs", arr (List.map (write_value w) n.outputs));
      ("children", ints n.children);
      ("cached", `Bool n.cached);
      ("cache_reference", option write_reference n.cache_reference);
    ]

let write_record w (r : D.record) =
  obj
    [
      ("spec_digest", str r.spec_digest);
      ("session", int r.session);
      ("roots", ints r.roots);
      ("nodes", arr (List.map (write_node w) r.nodes));
      ("exit", outcome r.exit);
      ("discarded_nodes", int r.discarded_nodes);
    ]

let encode_unchecked ?(archives = []) ~progress ~render record =
  let rec validate_all = function
    | [] -> Ok ()
    | (r : D.record) :: rest -> (
        let others =
          List.filter
            (fun (a : D.record) -> a.session <> r.session)
            (record :: archives)
        in
        match D.validate ~archives:others r with
        | Error e -> Error e
        | Ok () -> validate_all rest)
  in
  match D.validate ~archives record with
  | Error e -> Error e
  | Ok () -> (
      match validate_all archives with
      | Error e -> Error e
      | Ok () ->
          protect (fun () ->
              progress "write-record";
              let w = writer () in
              let archived = List.map (write_record w) archives in
              let current = write_record w record in
              let payload =
                obj
                  [
                    ("record", current);
                    ("archives", arr archived);
                    ("values", arr (List.rev w.value_nodes));
                    ("snapshots", arr (List.rev w.snapshot_nodes));
                  ]
              in
              progress "hash";
              let content_digest = hash payload in
              progress "write-json";
              render
                (obj
                   [
                     ("schema_version", int 1);
                     ("content_digest", str content_digest);
                     ("payload", payload);
                   ])))

let decode_json j =
  protect (fun () ->
      let f = fields [ "schema_version"; "content_digest"; "payload" ] j in
      if as_int (f "schema_version") <> 1 then
        fail "unsupported archive schema version";
      let payload = f "payload"
      and content_digest = as_string (f "content_digest") in
      if hash payload <> content_digest then
        fail "archive content digest mismatch";
      { payload; content_digest; checked_roots = None })

let decode bytes =
  try decode_json (J.from_string bytes)
  with Yojson.Json_error e -> Error [ e ]

let load path =
  try decode_json (J.from_file path) with Yojson.Json_error e -> Error [ e ]

let rec check_value_type (v : I.value) expected =
  match (expected, v.it) with
  | I.VarT _, _ ->
      () (* Nominal representation needs the external source spec. *)
  | I.BoolT, I.BoolV _ | I.TextT, I.TextV _ | I.FuncT, I.FuncV _ -> ()
  | I.NumT `IntT, I.NumV _ -> ()
  | I.NumT `NatT, I.NumV (`Nat n | `Int n)
    when Bigint.compare n Bigint.zero >= 0 ->
      ()
  | I.TupleT ts, I.TupleV vs when List.length ts = List.length vs ->
      List.iter2 (fun t v -> check_value_type v t.it) ts vs
  | I.IterT { typ; iter = I.List }, I.ListV vs ->
      List.iter (fun v -> check_value_type v typ.it) vs
  | I.IterT { typ; iter = I.Opt }, I.OptV x ->
      Option.iter (fun v -> check_value_type v typ.it) x
  | _ -> fail "value constructor disagrees with direct type annotation"

let parse_values j =
  let entries = as_list j in
  let data = Array.make (List.length entries) None in
  List.iteri
    (fun index j ->
      let f = fields [ "id"; "data" ] j in
      if nonnegative (f "id") <> index then
        fail "value DAG IDs must be dense and ordered";
      let f = fields [ "at"; "vid"; "vhash"; "type"; "body" ] (f "data") in
      let child j =
        let id = nonnegative j in
        if id >= index then
          fail "value DAG has forward/cyclic/missing reference";
        match data.(id) with
        | Some v -> v
        | None -> fail "missing value DAG node"
      in
      let body = f "body" in
      let it =
        match tag body with
        | "bool" ->
            let b = fields [ "tag"; "value" ] body in
            I.BoolV (as_bool (b "value"))
        | ("nat" | "int") as k ->
            let b = fields [ "tag"; "decimal" ] body in
            let raw = as_string (b "decimal") in
            let n = Bigint.of_string raw in
            if Bigint.to_string n <> raw then
              fail "noncanonical integer literal";
            if k = "nat" && Bigint.compare n Bigint.zero < 0 then
              fail "negative natural value";
            I.NumV (if k = "nat" then `Nat n else `Int n)
        | "text" ->
            let b = fields [ "tag"; "value" ] body in
            I.TextV (as_string (b "value"))
        | "struct" ->
            let b = fields [ "tag"; "fields" ] body in
            let fs =
              List.map
                (fun j ->
                  let b = fields [ "atom"; "value_ref" ] j in
                  (parse_atom (b "atom"), child (b "value_ref")))
                (as_list (b "fields"))
            in
            unique "struct field" (List.map (fun ((a : I.atom), _) -> a.it) fs);
            I.StructV fs
        | "case" ->
            let b = fields [ "tag"; "mixfix" ] body in
            I.CaseV (parse_mixfix child (b "mixfix"))
        | ("tuple" | "list") as k ->
            let b = fields [ "tag"; "items" ] body in
            let vs = List.map child (as_list (b "items")) in
            if k = "tuple" then I.TupleV vs else I.ListV vs
        | "option" ->
            let b = fields [ "tag"; "value" ] body in
            I.OptV (as_option child (b "value"))
        | "function" ->
            let b = fields [ "tag"; "id" ] body in
            I.FuncV (parse_identifier (b "id"))
        | "opaque" -> fail "UNSUPPORTED_OPAQUE_VALUE"
        | _ -> fail "unknown value constructor"
      in
      let note =
        {
          I.vid = nonnegative (f "vid");
          vhash = as_int (f "vhash");
          typ = parse_typ_body (f "type");
        }
      in
      let v = it $$ (parse_location (f "at"), note) in
      if I.Value.hash_of it <> note.vhash then
        fail "value hash metadata mismatch";
      check_value_type v note.typ;
      data.(index) <- Some v)
    entries;
  Array.map (function Some v -> v | None -> fail "missing value") data

let value_ref values j =
  let id = nonnegative j in
  if id >= Array.length values then fail "missing value reference";
  values.(id)

let parse_snapshots spec values j =
  let entries = as_list j in
  List.iteri
    (fun index j ->
      let f = fields [ "id"; "data" ] j in
      if nonnegative (f "id") <> index then
        fail "snapshot IDs must be dense and ordered";
      let f = fields [ "bindings"; "types"; "functions" ] (f "data") in
      let bindings =
        List.map
          (fun j ->
            let f = fields [ "id"; "iterations"; "value_ref" ] j in
            let id = parse_identifier (f "id") in
            let dimensions = List.map check_iter (as_list (f "iterations")) in
            ignore (value_ref values (f "value_ref"));
            (id.it, dimensions))
          (as_list (f "bindings"))
      in
      unique "binding key and iteration dimensions" bindings;
      let types =
        List.map
          (fun j ->
            let f = fields [ "id"; "parameters"; "definition" ] j in
            let id = parse_identifier (f "id") in
            let params = List.map parse_identifier (as_list (f "parameters")) in
            unique "type parameter" (List.map (fun (id : I.id) -> id.it) params);
            check_deftyp (f "definition");
            id.it)
          (as_list (f "types"))
      in
      unique "type binding" types;
      let functions =
        List.map
          (fun j ->
            let f = fields [ "id"; "source" ] j in
            let id = parse_identifier (f "id") in
            ignore (as_option (parse_source spec) (f "source"));
            id.it)
          (as_list (f "functions"))
      in
      unique "function binding" functions)
    entries;
  List.length entries

type saved_call = {
  callee : D.callee;
  targs : I.targ list;
  inputs : I.value list;
}

type saved_kind =
  | KCall of saved_call
  | KCandidate of int
  | KIteration of I.iter * int
  | KElement of int
  | KOther

type saved_node = {
  id : int;
  parent : int option;
  source : D.source;
  kind : saved_kind;
  before : int;
  after : int;
  state_before : int;
  state_after : int;
  outcome : D.outcome;
  outputs : I.value list;
  children : int list;
  cached : bool;
  reference : D.cache_reference option;
}

type saved_record = {
  spec : string;
  session : int;
  roots : int list;
  nodes : saved_node list;
  exit : D.outcome;
  discarded : int;
}

let parse_callee j =
  let f = fields [ "kind"; "name" ] j in
  match as_string (f "kind") with
  | "function" -> D.Function (as_string (f "name"))
  | "relation" -> D.Relation (as_string (f "name"))
  | _ -> fail "invalid call kind"

let parse_kind values j =
  match tag j with
  | "call" ->
      let f = fields [ "tag"; "callee"; "type_arguments"; "inputs" ] j in
      KCall
        {
          callee = parse_callee (f "callee");
          targs = List.map parse_typ (as_list (f "type_arguments"));
          inputs = List.map (value_ref values) (as_list (f "inputs"));
        }
  | "candidate" ->
      let f = fields [ "tag"; "ordinal" ] j in
      KCandidate (nonnegative (f "ordinal"))
  | "premise" ->
      let f = fields [ "tag"; "ast"; "provenance" ] j in
      check_ast (f "ast");
      check_premise_provenance (f "provenance");
      KOther
  | "expression" | "binding" ->
      let f = fields [ "tag"; "ast"; "type" ] j in
      check_ast (f "ast");
      ignore (parse_typ_body (f "type"));
      KOther
  | "iteration" ->
      let f = fields [ "tag"; "iterator"; "inputs"; "count" ] j in
      let inputs =
        List.map
          (fun j ->
            let f = fields [ "id"; "type"; "iterations" ] j in
            let id = parse_identifier (f "id") in
            ignore (parse_typ (f "type"));
            (id.it, List.map check_iter (as_list (f "iterations"))))
          (as_list (f "inputs"))
      in
      unique "iteration input" inputs;
      KIteration (check_iter (f "iterator"), nonnegative (f "count"))
  | "element" ->
      let f = fields [ "tag"; "index" ] j in
      KElement (nonnegative (f "index"))
  | _ -> fail "unknown observation node kind"

let parse_reference j =
  let f = fields [ "session"; "call_id"; "state_before"; "state_after" ] j in
  {
    D.session = nonnegative (f "session");
    call_id = nonnegative (f "call_id");
    state_before = nonnegative (f "state_before");
    state_after = nonnegative (f "state_after");
  }

let parse_record values snapshots j =
  let f =
    fields
      [ "spec_digest"; "session"; "roots"; "nodes"; "exit"; "discarded_nodes" ]
      j
  in
  let spec = as_string (f "spec_digest") in
  let snapshot j =
    let id = nonnegative j in
    if id >= snapshots then fail "missing snapshot reference";
    id
  in
  let parse_node j =
    let n =
      fields
        [
          "id";
          "parent";
          "source";
          "kind";
          "at";
          "before_snapshot";
          "after_snapshot";
          "state_before";
          "state_after";
          "outcome";
          "outputs";
          "children";
          "cached";
          "cache_reference";
        ]
        j
    in
    ignore (parse_location (n "at"));
    let source =
      match as_option (parse_source spec) (n "source") with
      | Some source -> source
      | None -> fail "observation has no structural source"
    in
    {
      id = nonnegative (n "id");
      parent = as_option nonnegative (n "parent");
      source;
      kind = parse_kind values (n "kind");
      before = snapshot (n "before_snapshot");
      after = snapshot (n "after_snapshot");
      state_before = nonnegative (n "state_before");
      state_after = nonnegative (n "state_after");
      outcome = parse_outcome (n "outcome");
      outputs = List.map (value_ref values) (as_list (n "outputs"));
      children = parse_ints (n "children");
      cached = as_bool (n "cached");
      reference = as_option parse_reference (n "cache_reference");
    }
  in
  {
    spec;
    session = nonnegative (f "session");
    roots = parse_ints (f "roots");
    nodes = List.map parse_node (as_list (f "nodes"));
    exit = parse_outcome (f "exit");
    discarded = nonnegative (f "discarded_nodes");
  }

let rec same_value (a : I.value) (b : I.value) =
  if a == b then true
  else
    match (a.it, b.it) with
    | I.BoolV a, I.BoolV b -> a = b
    | I.NumV a, I.NumV b -> Lang.Xl.Num.eq a b
    | I.TextV a, I.TextV b -> a = b
    | I.StructV a, I.StructV b ->
        List.equal
          (fun ((x : I.atom), a) ((y : I.atom), b) ->
            x.it = y.it && same_value a b)
          a b
    | I.CaseV a, I.CaseV b -> I.Mixfix.eq ~eq_arg:same_value a b
    | I.TupleV a, I.TupleV b | I.ListV a, I.ListV b -> List.equal same_value a b
    | I.OptV a, I.OptV b -> Option.equal same_value a b
    | I.FuncV a, I.FuncV b -> a.it = b.it
    | _ -> false

let audit t =
  if hash t.payload <> t.content_digest then
    fail "archive content digest mismatch";
  let f = fields [ "record"; "archives"; "values"; "snapshots" ] t.payload in
  let primary_json = f "record" in
  let primary_fields =
    fields
      [ "spec_digest"; "session"; "roots"; "nodes"; "exit"; "discarded_nodes" ]
      primary_json
  in
  let spec = as_string (primary_fields "spec_digest") in
  let values = parse_values (f "values") in
  let snapshots = parse_snapshots spec values (f "snapshots") in
  let primary = parse_record values snapshots primary_json in
  let archives =
    List.map (parse_record values snapshots) (as_list (f "archives"))
  in
  let records = primary :: archives in
  unique "session" (List.map (fun r -> r.session) records);
  let sessions = Hashtbl.create (List.length records) in
  List.iter
    (fun r ->
      if r.spec <> spec then fail "cache archive spec digest mismatch";
      ignore r.discarded;
      let nodes = Hashtbl.create (List.length r.nodes) in
      List.iter
        (fun n ->
          if Hashtbl.mem nodes n.id then fail "duplicate observation ID";
          Hashtbl.add nodes n.id n)
        r.nodes;
      Hashtbl.add sessions r.session nodes)
    records;
  let lookup r id =
    match Hashtbl.find_opt (Hashtbl.find sessions r.session) id with
    | Some n -> n
    | None -> fail "missing observation reference"
  in
  List.iter
    (fun r ->
      unique "root reference" r.roots;
      if r.exit = D.Success && r.roots = [] then
        fail "successful run has no invocation root";
      List.iter
        (fun id ->
          let n = lookup r id in
          match (n.kind, n.parent, n.outcome) with
          | KCall _, None, D.Success -> ()
          | _ -> fail "invalid successful invocation root")
        r.roots;
      List.iter
        (fun n ->
          ignore n.before;
          ignore n.after;
          if n.state_before > n.state_after then
            fail "state version moved backwards";
          unique "committed child" n.children;
          if n.children <> List.sort compare n.children then
            fail "committed children reordered";
          if n.outcome <> D.Success && n.children <> [] then
            fail "failed frame committed children";
          (match n.kind with
          | KCandidate ordinal when n.source.candidate <> Some ordinal ->
              fail "candidate source ordinal mismatch"
          | KIteration (I.Opt, count) when count > 1 ->
              fail "option iteration has more than one element"
          | _ -> ());
          Option.iter
            (fun id ->
              if id >= n.id then
                fail "observation parent is cyclic or not earlier";
              let parent = lookup r id in
              if
                n.state_before < parent.state_before
                || n.state_after > parent.state_after
              then fail "child state versions outside parent frame";
              if
                n.outcome = D.Success && parent.outcome = D.Success
                && not (List.mem n.id parent.children)
              then fail "successful child omitted from committed parent";
              match (n.kind, parent.kind) with
              | KElement index, KIteration (_, count) when index < count -> ()
              | KElement _, _ ->
                  fail "element has no matching iteration group/index"
              | _ -> ())
            n.parent;
          (match (n.kind, n.parent, n.outcome) with
          | KCall _, None, D.Success when not (List.mem n.id r.roots) ->
              fail "successful root omitted"
          | KElement _, None, _ -> fail "orphan iteration element"
          | _ -> ());
          List.iter
            (fun id ->
              let child = lookup r id in
              if child.parent <> Some n.id || child.outcome <> D.Success then
                fail "invalid committed child")
            n.children;
          (match (n.kind, n.outcome) with
          | KIteration (_, count), D.Success ->
              let elements =
                List.filter_map
                  (fun id ->
                    match (lookup r id).kind with
                    | KElement i -> Some i
                    | _ -> None)
                  n.children
              in
              if
                List.length elements <> count
                || not
                     (List.for_all
                        (fun (i, j) -> i = j)
                        (List.mapi (fun i j -> (i, j)) elements))
              then fail "successful iteration has missing/reordered elements"
          | _ -> ());
          match (n.cached, n.reference) with
          | false, None -> ()
          | false, Some _ -> fail "uncached observation carries cache reference"
          | true, None -> fail "cache hit has no successful origin"
          | true, Some reference ->
              if
                reference.session > r.session
                || (reference.session = r.session && reference.call_id >= n.id)
              then fail "cache origin is cyclic or in the future";
              let table =
                match Hashtbl.find_opt sessions reference.session with
                | Some t -> t
                | None -> fail "missing cache session"
              in
              let original =
                match Hashtbl.find_opt table reference.call_id with
                | Some n -> n
                | None -> fail "missing cache origin"
              in
              if n.outcome <> D.Success || original.outcome <> D.Success then
                fail "unsuccessful cache hit/origin";
              if n.state_before <> n.state_after then
                fail "cache hit changed state";
              if
                original.state_before <> reference.state_before
                || original.state_after <> reference.state_after
              then fail "cache reference state versions disagree with origin";
              (match (n.kind, original.kind) with
              | KCall a, KCall b
                when a.callee = b.callee && a.targs = b.targs
                     && List.equal same_value a.inputs b.inputs ->
                  ()
              | _ -> fail "cache call arguments disagree with origin");
              if not (List.equal same_value n.outputs original.outputs) then
                fail "cache output disagrees with origin")
        r.nodes)
    records;
  primary

(* [t] is abstract and its JSON is immutable. Both decode and audit verify
   the content digest. Cache only roots from a completed structural audit. *)
let checked_roots t =
  match t.checked_roots with
  | Some roots -> roots
  | None ->
      let r = audit t in
      let roots =
        List.map
          (fun id ->
            let n = List.find (fun n -> n.id = id) r.nodes in
            match n.kind with
            | KCall call -> (id, call.callee, call.inputs, n.outputs)
            | _ -> fail "root is not a Call")
          r.roots
      in
      t.checked_roots <- Some roots;
      roots

let check t = protect (fun () -> ignore (checked_roots t))

let root_outputs t =
  protect (fun () ->
      List.map (fun (id, _, _, outputs) -> (id, outputs)) (checked_roots t))

let root_calls t = protect (fun () -> checked_roots t)

let encode ?archives ?(progress = fun _ -> ()) record =
  match encode_unchecked ?archives ~progress ~render:J.to_string record with
  | Error e -> Error e
  | Ok bytes -> (
      progress "decode";
      match decode bytes with
      | Error e -> Error e
      | Ok archive -> (
          progress "check";
          match check archive with Error e -> Error e | Ok () -> Ok bytes))

let save ?archives ?(progress = fun _ -> ()) path record =
  let render j =
    let ch =
      open_out_gen
        [ Open_wronly; Open_creat; Open_excl; Open_binary ]
        0o644 path
    in
    Fun.protect ~finally:(fun () -> close_out ch) (fun () -> J.to_channel ch j)
  in
  match encode_unchecked ?archives ~progress ~render record with
  | Error e -> Error e
  | Ok () -> (
      progress "write-release";
      Gc.full_major ();
      progress "decode";
      match load path with
      | Error e -> Error e
      | Ok t ->
          progress "check";
          check t)

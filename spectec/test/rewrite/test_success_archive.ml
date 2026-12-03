module A = Success_archive
module D = Instrumentation.Success_derivation
module I = Lang.Il
module V = I.Value
module J = Yojson.Safe
module U = Yojson.Safe.Util
module Atom = Lang.Xl.Atom
open Common.Annotated

let at =
  Common.Location.Span
    {
      file = "fixture\000.spectec";
      left = { line = 2; column = 3 };
      right = { line = 2; column = 9 };
    }

let id s = s $ at
let atom a = a $ at
let nat n = V.nat (Bigint.of_int n)

let source candidate path : D.source =
  { spec_digest = "fixture-spec"; definition = 0; candidate; path }

let shared = V.list (I.NumT `NatT $ at) [ nat 1; nat 2 ]
let f = V.func (id "actual-function")
let g = V.func (id "other-function")

let case =
  V.Make.case (I.Typ.var "caseType" [])
    [
      I.Mixfix.Atom (atom (Atom.tag "META"));
      I.Mixfix.Atom (atom (Atom.keyword "BOX"));
      I.Mixfix.Arg (V.opt (I.TextT $ at) (Some (V.text "\000\n\"\\")));
      I.Mixfix.Atom (atom (Atom.operator "+"));
      I.Mixfix.Atom (atom Atom.Arrow);
    ]

let structure =
  V.record "recordType"
    [ (atom (Atom.keyword "Z"), case); (atom (Atom.tag "A"), shared) ]

let output =
  {
    (V.tuple
       [
         shared;
         shared;
         f;
         g;
         V.text "\000\n\"\\";
         V.bool true;
         V.int (Bigint.of_string "-123456789012345678901234567890");
         structure;
         V.opt (I.TextT $ at) None;
         V.list (I.FuncT $ at) [];
       ])
    with
    at;
  }

let variant : I.typcase =
  {
    notation =
      [
        I.Mixfix.Atom (atom (Atom.keyword "BOX"));
        I.Mixfix.Arg (I.NumT `NatT $ at);
      ]
      $ at;
    origin = { I.synid = id "caseType"; targs = [ I.TextT $ at ] } $ at;
    hints = [];
  }

let snapshot : D.snapshot =
  {
    values = [ { D.id = id "xs"; iters = [ I.List ]; value = shared } ];
    types =
      [
        (id "T", ([ id "A" ], I.PlainT (I.Typ.var "A" [] $ at) $ at));
        ( id "S",
          ([], I.StructT [ (atom (Atom.keyword "FIELD"), I.TextT $ at) ] $ at)
        );
        (id "C", ([], I.VariantT [ variant ] $ at));
      ];
    functions = [ (id "f", Some (source None [])); (id "external", None) ];
  }

let node node_id parent kind outcome children : D.node =
  {
    node_id;
    parent;
    source =
      Some
        (source
           (match kind with D.Candidate i -> Some i | _ -> None)
           [ "occurrence"; string_of_int node_id ]);
    kind;
    at;
    before = snapshot;
    after = snapshot;
    state_before = 0;
    state_after = 0;
    outcome;
    outputs = [ output ];
    children;
    cached = false;
    cache_reference = None;
  }

let call : D.kind =
  D.Call
    {
      callee = D.Relation "Root";
      targs = [ I.NumT `NatT $ at ];
      inputs = [ shared ];
    }

let expression : I.exp =
  I.Expression.BoolE true $$ (at, { I.Expression.typ = I.BoolT; annot = () })

let premise : Lang.Al.prem =
  Lang.Al.IfPr { cond = expression; role = Lang.Al.Guard } $$ (at, None)

let root = node 0 None call D.Success [ 3; 4; 5; 6; 7; 12 ]
let failed = node 1 (Some 0) (D.Candidate 0) D.Failure []

let origin =
  node 2 (Some 1)
    (D.Call { callee = D.Function "child"; targs = []; inputs = [ shared; f ] })
    D.Success []

let hit =
  {
    (node 3 (Some 0) origin.kind D.Success []) with
    cached = true;
    cache_reference =
      Some { D.session = 1; call_id = 2; state_before = 0; state_after = 0 };
  }

let iteration count =
  D.Iteration
    {
      iter = I.List;
      inputs =
        [ { I.varid = id "xs"; typ = I.NumT `NatT $ at; iters = [ I.List ] } ];
      count;
    }

let nodes =
  [
    root;
    failed;
    origin;
    hit;
    node 4 (Some 0) (D.Expression expression) D.Success [];
    node 5 (Some 0) (D.Binding expression) D.Success [];
    node 6 (Some 0) (D.Premise premise) D.Success [];
    node 7 (Some 0) (iteration 2) D.Success [ 8; 10 ];
    node 8 (Some 7) (D.Element 0) D.Success [ 9 ];
    node 9 (Some 8) (D.Binding expression) D.Success [];
    node 10 (Some 7) (D.Element 1) D.Success [ 11 ];
    node 11 (Some 10) (D.Binding expression) D.Success [];
    node 12 (Some 0) (iteration 0) D.Success [];
  ]

let record : D.record =
  {
    spec_digest = "fixture-spec";
    session = 1;
    roots = [ 0 ];
    nodes;
    exit = D.Success;
    discarded_nodes = 4;
  }

let get_ok = function Ok x -> x | Error es -> failwith (String.concat "\n" es)
let rejected x = assert (Result.is_error x)

let write path text =
  let oc = open_out_bin path in
  output_string oc text;
  close_out oc

let read path =
  let ic = open_in_bin path in
  let text = really_input_string ic (in_channel_length ic) in
  close_in ic;
  text

let () =
  if Array.length Sys.argv = 3 && Sys.argv.(1) = "--check" then (
    let a = get_ok (A.decode (read Sys.argv.(2))) in
    assert (A.check a = Ok ());
    assert (get_ok (A.root_outputs a) = [ (0, [ output ]) ]);
    assert (
      get_ok (A.root_calls a)
      = [ (0, D.Relation "Root", [ shared ], [ output ]) ]);
    print_endline "independent archive process: passed";
    exit 0)

let bytes = lazy (get_ok (A.encode record))
let json () = J.from_string (Lazy.force bytes)
let member = U.member

let set key value = function
  | `Assoc xs ->
      `Assoc (List.map (fun (k, v) -> (k, if k = key then value else v)) xs)
  | _ -> assert false

let map_array f = function
  | `List xs -> `List (List.mapi f xs)
  | _ -> assert false

let change_record f payload = set "record" (f (member "record" payload)) payload

let change_nodes f record =
  set "nodes" (map_array f (member "nodes" record)) record

let change_node id f =
  change_record (change_nodes (fun i n -> if i = id then f n else n))

let change_values id f payload =
  set "values"
    (map_array
       (fun i n -> if i = id then set "data" (f (member "data" n)) n else n)
       (member "values" payload))
    payload

let rec canonical = function
  | `Assoc xs ->
      `Assoc (List.map (fun (k, v) -> (k, canonical v)) (List.sort compare xs))
  | `List xs -> `List (List.map canonical xs)
  | x -> x

let reseal payload =
  `Assoc
    [
      ("schema_version", `Int 1);
      ( "content_digest",
        `String
          (Digest.to_hex (Digest.string (J.to_string (canonical payload)))) );
      ("payload", payload);
    ]

let reject_payload payload =
  match A.decode (J.to_string (reseal payload)) with
  | Error _ -> ()
  | Ok a -> rejected (A.check a)

let () =
  assert (D.validate record = Ok ());
  let archive = get_ok (A.decode (Lazy.force bytes)) in
  assert (A.check archive = Ok ());
  assert (get_ok (A.root_outputs archive) = [ (0, [ output ]) ]);
  assert (
    get_ok (A.root_calls archive)
    = [ (0, D.Relation "Root", [ shared ], [ output ]) ]);
  let recovered = List.hd (snd (List.hd (get_ok (A.root_outputs archive)))) in
  (match recovered.it with
  | I.TupleV (a :: b :: _) -> assert (a == b)
  | _ -> assert false);
  let j = json () in
  assert (member "schema_version" j = `Int 1);
  let payload = member "payload" j in
  (* Independent legacy encoder pins the persisted canonical checksum bytes. *)
  assert (member "content_digest" j = member "content_digest" (reseal payload));
  assert (A.spec_digest archive = "fixture-spec");
  reject_payload
    (change_node 7
       (fun n ->
         set "kind" (set "count" (`Int 1_000_000_000) (member "kind" n)) n)
       payload);
  assert (List.length (U.to_list (member "snapshots" payload)) = 1);
  let path = Filename.temp_file "success-archive" ".json" in
  write path (Lazy.force bytes);
  assert (
    Sys.command
      (Filename.quote Sys.executable_name ^ " --check " ^ Filename.quote path)
    = 0);
  Sys.remove path;
  print_endline
    "test_success_archive: lossless values, shared DAG and separate process \
     passed"

let () =
  (* Preprocessor line directives can move the right lexer position backwards.
     Location.of_lexing deliberately preserves both coordinates. *)
  let pos line column =
    {
      Lexing.pos_fname = "expanded.p4";
      pos_lnum = line;
      pos_bol = 0;
      pos_cnum = column;
    }
  in
  let reversed = Common.Location.of_lexing (pos 90 8, pos 4 2) in
  let shifted =
    {
      record with
      nodes =
        List.map (fun (n : D.node) -> { n with at = reversed }) record.nodes;
    }
  in
  let text = get_ok (A.encode shifted) in
  assert (A.check (get_ok (A.decode text)) = Ok ());
  let nodes =
    J.from_string text |> member "payload" |> member "record" |> member "nodes"
    |> U.to_list
  in
  let stored = member "at" (List.hd nodes) in
  assert (member "line" (member "left" stored) = `Int 90);
  assert (member "line" (member "right" stored) = `Int 4)

let () =
  let j = json () and payload = member "payload" (json ()) in
  let bad = change_record (set "roots" (`List [ `Int 999 ])) payload in
  rejected (A.decode (J.to_string (set "payload" bad j)));
  reject_payload bad;
  reject_payload (change_node 1 (set "id" (`Int 0)) payload);
  reject_payload (change_node 0 (set "parent" (`Int 2)) payload);
  reject_payload (change_node 1 (set "children" (`List [ `Int 2 ])) payload);
  reject_payload (change_node 0 (set "children" (`List [])) payload);
  reject_payload (change_node 3 (set "outputs" (`List [])) payload);
  reject_payload
    (change_node 3
       (fun n -> set "kind" (set "inputs" (`List []) (member "kind" n)) n)
       payload);
  reject_payload (change_node 3 (set "state_after" (`Int 1)) payload);
  reject_payload
    (change_node 3
       (fun n ->
         set "cache_reference"
           (set "state_after" (`Int 9) (member "cache_reference" n))
           n)
       payload);
  reject_payload
    (change_node 3
       (fun n ->
         set "cache_reference"
           (set "session" (`Int 99) (member "cache_reference" n))
           n)
       payload);
  reject_payload
    (change_node 3
       (fun n ->
         set "cache_reference"
           (set "call_id" (`Int 3) (member "cache_reference" n))
           n)
       payload);
  reject_payload (change_node 0 (set "before_snapshot" (`Int 42)) payload);
  reject_payload
    (change_node 0
       (fun n ->
         set "source"
           (set "spec_digest" (`String "other") (member "source" n))
           n)
       payload);
  reject_payload
    (change_node 1
       (fun n -> set "kind" (set "ordinal" (`Int 3) (member "kind" n)) n)
       payload);
  reject_payload
    (change_node 7
       (fun n -> set "kind" (set "count" (`Int 3) (member "kind" n)) n)
       payload);
  reject_payload
    (change_node 8
       (fun n -> set "kind" (set "index" (`Int 4) (member "kind" n)) n)
       payload);
  let values = U.to_list (member "values" payload) in
  let function_ids =
    List.filter_map
      (fun n ->
        let b = member "body" (member "data" n) in
        if member "tag" b = `String "function" then
          Some (U.to_int (member "id" n))
        else None)
      values
  in
  let other =
    List.find
      (fun i ->
        let b = member "body" (member "data" (List.nth values i)) in
        member "value" (member "id" b) = `String "other-function")
      function_ids
  in
  reject_payload
    (change_node 3
       (fun n ->
         let kind = member "kind" n in
         let inputs = U.to_list (member "inputs" kind) in
         set "kind" (set "inputs" (`List [ List.hd inputs; `Int other ]) kind) n)
       payload);
  let first = 0 in
  reject_payload
    (change_values first
       (set "body" (`Assoc [ ("tag", `String "made-up") ]))
       payload);
  reject_payload
    (change_values first
       (set "type" (`Assoc [ ("tag", `String "bool") ]))
       payload);
  reject_payload
    (change_values first
       (fun n -> set "vhash" (`Int (U.to_int (member "vhash" n) lxor 1)) n)
       payload);
  let tuple =
    List.find
      (fun n ->
        member "tag" (member "body" (member "data" n)) = `String "tuple")
      values
  in
  let tid = U.to_int (member "id" tuple) in
  reject_payload
    (change_values tid
       (fun n ->
         set "body" (set "items" (`List [ `Int tid ]) (member "body" n)) n)
       payload);
  rejected (A.decode (J.to_string (set "schema_version" (`Int 2) j)));
  rejected
    (A.decode
       (String.sub (Lazy.force bytes) 0 (String.length (Lazy.force bytes) - 1)));
  rejected
    (A.decode
       "{\"schema_version\":1,\"schema_version\":1,\"content_digest\":\"x\",\"payload\":null}");
  print_endline
    "test_success_archive: resealed tampering and malformed references rejected"

let () =
  let partial = { record with roots = []; nodes = []; exit = D.Failure } in
  let a = get_ok (A.decode (get_ok (A.encode partial))) in
  assert (A.check a = Ok () && A.root_outputs a = Ok []);
  let exceptional =
    {
      partial with
      nodes =
        [
          {
            root with
            outcome = D.Exception "sentinel";
            children = [];
            outputs = [];
          };
        ];
      exit = D.Exception "sentinel";
    }
  in
  assert (A.check (get_ok (A.decode (get_ok (A.encode exceptional)))) = Ok ());
  let effected =
    {
      record with
      nodes =
        List.map
          (fun (n : D.node) ->
            match n.node_id with
            | 0 -> { n with state_after = 4 }
            | 1 | 2 -> { n with state_after = 1 }
            | 3 ->
                {
                  n with
                  state_before = 4;
                  state_after = 4;
                  cache_reference =
                    Some
                      {
                        D.session = 1;
                        call_id = 2;
                        state_before = 0;
                        state_after = 1;
                      };
                }
            | _ -> { n with state_before = 4; state_after = 4 })
          record.nodes;
    }
  in
  assert (A.check (get_ok (A.decode (get_ok (A.encode effected)))) = Ok ());
  let warm =
    {
      record with
      session = 2;
      nodes = [ { hit with node_id = 0; parent = None } ];
    }
  in
  rejected (A.encode warm);
  assert (
    A.check (get_ok (A.decode (get_ok (A.encode ~archives:[ record ] warm))))
    = Ok ());
  let opaque =
    I.Opaque.make_typdef ~name:"secret" ~compare:Int.compare ~hash:Hashtbl.hash
  in
  let opaque_value = V.opaque opaque 4 in
  let unsupported =
    {
      record with
      nodes = [ { root with children = []; outputs = [ opaque_value ] } ];
    }
  in
  (match A.encode unsupported with
  | Error [ message ] ->
      assert (String.starts_with ~prefix:"UNSUPPORTED_OPAQUE_VALUE" message)
  | _ -> assert false);
  rejected (A.encode { record with nodes = List.tl record.nodes });
  print_endline
    "test_success_archive: failure/exception, persistent state, warm caches \
     and opaque rejection passed"

let () =
  let path = Filename.temp_file "archive-stream" ".json" in
  Sys.remove path;
  Fun.protect
    ~finally:(fun () -> if Sys.file_exists path then Sys.remove path)
    (fun () ->
      get_ok (A.save path record);
      assert (read path = Lazy.force bytes);
      let loaded = get_ok (A.load path) in
      get_ok (A.check loaded);
      assert (get_ok (A.root_calls loaded) = get_ok (A.root_calls loaded));
      let payload =
        member "payload" (json ())
        |> change_node 0 (set "children" (`List [ `Int 999999 ]))
      in
      write path (J.to_string (reseal payload));
      (* A fresh load must audit the changed file, even after a previous load
       cached its checked roots. The new file has a valid content checksum. *)
      let changed = get_ok (A.load path) in
      rejected (A.check changed);
      write path "{truncated";
      rejected (A.load path));
  print_endline
    "test_success_archive: streamed bytes and resealed on-disk reference \
     attack checked"

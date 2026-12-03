open Common.Annotated
module R = Rewrite.Rewrite_system
module P = Rewrite.Provenance
module D = Instrumentation.Success_derivation
module C = Rewrite.Witness_codec
module J = Yojson.Safe.Util

type entry = {
  head : string;
  input_digest : string;
  stateful : bool;
  sorted : int list;
  raw : int list;
  calls : int list;
}

type t = {
  entries : entry list;
  missing : (int * string) list;
  exact : (string * string * bool, entry) Hashtbl.t;
  fallback : (string, int list * int list) Hashtbl.t;
  mutable exact_hits : int;
  mutable fallback_hits : int;
}

let unique xs = List.sort_uniq Int.compare xs

let digest_args args =
  C.List (List.map C.term args) |> C.encode |> Digest.string |> Digest.to_hex

let initialize entries missing =
  let exact = Hashtbl.create 4096 and fallback = Hashtbl.create 1024 in
  List.iter
    (fun e ->
      let key = (e.head, e.input_digest, e.stateful) in
      let e =
        match Hashtbl.find_opt exact key with
        | None -> e
        | Some old ->
            {
              e with
              sorted = unique (old.sorted @ e.sorted);
              raw = unique (old.raw @ e.raw);
              calls = unique (old.calls @ e.calls);
            }
      in
      Hashtbl.replace exact key e;
      let s, r =
        Option.value (Hashtbl.find_opt fallback e.head) ~default:([], [])
      in
      Hashtbl.replace fallback e.head (unique (s @ e.sorted), unique (r @ e.raw)))
    entries;
  { entries; missing; exact; fallback; exact_hits = 0; fallback_hits = 0 }

module Values = Hashtbl.Make (struct
  type t = Lang.Il.value

  let equal a b = a == b
  let hash (a : Lang.Il.value) = a.note.vhash
end)

let create ~source ~compiled ~journal ~slice_indices ~groups (record : D.record)
    =
  (match D.validate record with
  | Ok () -> ()
  | Error es -> failwith (String.concat "; " es));
  let rules = Array.of_list compiled.Rewrite.system.rules in
  let raw = Hashtbl.create 32768 in
  List.iter
    (fun (g : Rewrite.Unravel.rule_origin) ->
      Hashtbl.add raw slice_indices.(g.source_rule) g.first_trs_rule)
    groups;
  let by_source = Hashtbl.create 4096 in
  let source = Array.of_list source in
  let clone_memo = Hashtbl.create 4096 in
  let rec clone_arguments id =
    match Hashtbl.find_opt clone_memo id with
    | Some xs -> xs
    | None ->
        let n = journal.P.nodes.(id) in
        let xs =
          n.substitutions
          @
          match n.parents with first :: _ -> clone_arguments first | [] -> []
        in
        Hashtbl.add clone_memo id xs;
        xs
  in
  (* Follow the principal input lineage. Sibling parents explain generated
     guards but must not relabel the original rule's selected candidate. *)
  let memo = Hashtbl.create 262144 in
  let rec origin id =
    match Hashtbl.find_opt memo id with
    | Some x -> x
    | None ->
        let n = journal.P.nodes.(id) in
        let src =
          if n.stage = "To_ctrs.source" then
            List.find_opt
              (fun (s : P.source) -> s.path = [] && s.candidate <> None)
              n.sources
          else match n.parents with first :: _ -> origin first | [] -> None
        in
        Hashtbl.add memo id src;
        src
  in
  List.iteri
    (fun i id ->
      match (origin id, rules.(i).R.lhs) with
      | Some { definition; candidate = Some candidate; _ }, R.App (head, args)
        ->
          let key = (definition, candidate) in
          Hashtbl.replace by_source key
            ((i, head, List.length args, clone_arguments id)
            :: Option.value (Hashtbl.find_opt by_source key) ~default:[])
      | _ -> ())
    journal.outputs;
  let nodes = Hashtbl.create (List.length record.nodes) in
  List.iter (fun (n : D.node) -> Hashtbl.add nodes n.node_id n) record.nodes;
  let rec selected (n : D.node) =
    match n.kind with
    | D.Candidate i when n.outcome = D.Success -> Some i
    | D.Call _ when n.cached -> (
        match n.cache_reference with
        | Some r when r.session = record.session ->
            selected_call (Hashtbl.find nodes r.call_id)
        | _ -> None)
    | _ -> selected_call n
  and selected_call n =
    List.find_map
      (fun id ->
        let child = Hashtbl.find nodes id in
        match child.D.kind with D.Candidate _ -> selected child | _ -> None)
      n.D.children
  in
  let values = Values.create 8192 in
  let encode v =
    match Values.find_opt values v with
    | Some t -> t
    | None ->
        let t =
          Rewrite.To_maude.encode_value ~scalars:Structural compiled.spec v
        in
        Values.add values v t;
        t
  in
  let missing = ref [] in
  let entries =
    List.concat_map
      (fun (n : D.node) ->
        match (n.kind, n.outcome, n.source) with
        | D.Call { inputs; targs; _ }, D.Success, Some src -> (
            try
              match selected n with
              | None ->
                  []
                  (* Builtins have no source candidate; their real target rules remain searchable. *)
              | Some candidate ->
                  let choices =
                    Option.value
                      (Hashtbl.find_opt by_source (src.definition, candidate))
                      ~default:[]
                  in
                  if choices = [] then
                    missing :=
                      (n.node_id, "no target source candidate") :: !missing;
                  let tparams, params =
                    match source.(src.definition).it with
                    | Lang.Al.DecD { tparams; params; _ } ->
                        (tparams, Some params)
                    | _ -> ([], None)
                  in
                  let type_args =
                    if List.length tparams = List.length targs then
                      List.map2
                        (fun (id : Lang.Il.id) t ->
                          ("type:" ^ id.it, Lang.Il.Print.string_of_typ t))
                        tparams targs
                    else failwith "source type argument arity"
                  in
                  let inputs, def_args =
                    match params with
                    | None -> (inputs, [])
                    | Some params ->
                        if List.length params <> List.length inputs then
                          failwith "source function argument arity";
                        let values, defs =
                          List.fold_left2
                            (fun (vs, ds) (p : Lang.Il.param) v ->
                              match (p.it, v.it) with
                              | Lang.Il.DefP _, Lang.Il.FuncV id ->
                                  (vs, ds @ [ id.it ])
                              | Lang.Il.DefP _, _ ->
                                  failwith "unresolved function argument"
                              | _ -> (vs @ [ v ], ds))
                            ([], []) params inputs
                        in
                        ( values,
                          List.mapi
                            (fun i name ->
                              ("def-argument:" ^ string_of_int i, name))
                            defs )
                  in
                  let actual_args = type_args @ def_args in
                  let choices =
                    List.filter
                      (fun (_, _, _, substitutions) ->
                        List.for_all
                          (fun (key, value) ->
                            List.assoc_opt key actual_args = Some value)
                          substitutions)
                      choices
                  in
                  if choices = [] then
                    missing :=
                      ( n.node_id,
                        "no specialization matching observed type/function \
                         arguments" )
                      :: !missing;
                  let args = List.map encode inputs in
                  let input_digest = digest_args args in
                  List.filter_map
                    (fun (i, head, arity, _) ->
                      if
                        arity <> List.length args
                        && arity <> List.length args + 1
                      then None
                      else
                        Some
                          {
                            head;
                            input_digest;
                            stateful = arity = List.length args + 1;
                            sorted = [ i ];
                            raw = Option.to_list (Hashtbl.find_opt raw i);
                            calls = [ n.node_id ];
                          })
                    choices
            with exn ->
              missing := (n.node_id, Printexc.to_string exn) :: !missing;
              [])
        | _ -> [])
      record.nodes
  in
  initialize entries (List.rev !missing)

let hints t target = function
  | R.Var _ -> []
  | R.App (head, _) when not (Hashtbl.mem t.fallback head) -> []
  | R.App (head, args) -> (
      let direct = Hashtbl.find_opt t.exact (head, digest_args args, false) in
      let entry =
        match (direct, args) with
        | Some _, _ -> direct
        | None, [] -> None
        | None, _ ->
            let prefix = List.rev (List.tl (List.rev args)) in
            Hashtbl.find_opt t.exact (head, digest_args prefix, true)
      in
      match entry with
      | Some e -> (
          t.exact_hits <- t.exact_hits + 1;
          match target with `Sorted -> e.sorted | `Raw -> e.raw)
      | None -> (
          match Hashtbl.find_opt t.fallback head with
          | None -> []
          | Some (s, r) -> (
              t.fallback_hits <- t.fallback_hits + 1;
              match target with `Sorted -> s | `Raw -> r)))

let ints xs = `List (List.map (fun i -> `Int i) xs)

let encode t =
  Yojson.Safe.to_string
    (`Assoc
       [
         ("version", `Int 1);
         ( "entries",
           `List
             (List.map
                (fun e ->
                  `Assoc
                    [
                      ("head", `String e.head);
                      ("inputs", `String e.input_digest);
                      ("stateful", `Bool e.stateful);
                      ("sorted", ints e.sorted);
                      ("raw", ints e.raw);
                      ("calls", ints e.calls);
                    ])
                t.entries) );
         ( "missing",
           `List
             (List.map (fun (i, s) -> `List [ `Int i; `String s ]) t.missing) );
       ])

let decode text =
  let j = Yojson.Safe.from_string text in
  if J.(member "version" j |> to_int) <> 1 then failwith "guide version";
  let entries =
    J.(member "entries" j |> to_list)
    |> List.map (fun j ->
           let get key = J.member key j in
           let ids key = J.to_list (get key) |> List.map J.to_int in
           {
             head = J.to_string (get "head");
             input_digest = J.to_string (get "inputs");
             stateful = J.to_bool (get "stateful");
             sorted = ids "sorted";
             raw = ids "raw";
             calls = ids "calls";
           })
  in
  let missing =
    J.(member "missing" j |> to_list)
    |> List.map (function
         | `List [ `Int i; `String s ] -> (i, s)
         | _ -> failwith "guide missing")
  in
  initialize entries missing

let statistics t =
  `Assoc
    [
      ("entries", `Int (List.length t.entries));
      ("exact_keys", `Int (Hashtbl.length t.exact));
      ("unmapped_calls", `Int (List.length t.missing));
      ("exact_hits", `Int t.exact_hits);
      ("fallback_hits", `Int t.fallback_hits);
    ]

let calls_for_rule t target id =
  List.concat_map
    (fun e ->
      if List.mem id (match target with `Sorted -> e.sorted | `Raw -> e.raw)
      then e.calls
      else [])
    t.entries
  |> unique

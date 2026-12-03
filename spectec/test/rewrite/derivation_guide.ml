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

type scope = {
  id : int;
  kind : string;
  index : int;
  path : string list;
  location : string;
  iterations : (int * int) list;
  children : int list;
  origin : int option;
  state_before : int;
  state_after : int;
}

type condition = {
  producer : int;
  consumer : int;
  route : Condition_routes.route;
}

type t = {
  scopes : (int, scope) Hashtbl.t;
  conditions : (int * int, condition) Hashtbl.t;
  by_call : (int, entry list) Hashtbl.t;
  mutable scoped_hits : int;
  mutable iteration_hits : int;
  mutable cache_origins : int;
  entries : entry list;
  missing : (int * string) list;
  exact : (string * string * bool, entry) Hashtbl.t;
  fallback : (string, int list * int list) Hashtbl.t;
  digest_args : R.term list -> string;
  mutable exact_hits : int;
  mutable fallback_hits : int;
}

let unique xs = List.sort_uniq Int.compare xs

(* Content-address children once. Shared contexts otherwise get printed again
   at every recorded call, quadratic in the size of a growing environment. *)
module Terms = Hashtbl.Make (struct
  type t = R.term

  let equal a b = a == b
  let hash = Hashtbl.hash_param 4 8
end)

let digester () =
  let memo = Terms.create 65536 in
  let rec term t =
    match Terms.find_opt memo t with
    | Some digest -> digest
    | None ->
        let key =
          match t with
          | R.Var v -> C.encode_terms [ R.Var v ]
          | R.App (f, args) ->
              C.encode_terms
                [ R.App (f, List.map (fun t -> R.Var (term t)) args) ]
        in
        let digest = Digest.to_hex (Digest.string key) in
        Terms.add memo t digest;
        digest
  in
  fun args -> term (R.App ("guide-arguments", args))

let initialize entries missing scopes conditions =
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
  let scope_table = Hashtbl.create (List.length scopes)
  and condition_table = Hashtbl.create (List.length conditions)
  and by_call = Hashtbl.create 8192 in
  List.iter (fun (s : scope) -> Hashtbl.add scope_table s.id s) scopes;
  List.iter
    (fun (c : condition) ->
      Hashtbl.add condition_table (c.producer, c.consumer) c)
    conditions;
  List.iter
    (fun e ->
      List.iter
        (fun call ->
          Hashtbl.replace by_call call
            (e :: Option.value (Hashtbl.find_opt by_call call) ~default:[]))
        e.calls)
    entries;
  {
    entries;
    missing;
    exact;
    fallback;
    scopes = scope_table;
    conditions = condition_table;
    by_call;
    scoped_hits = 0;
    iteration_hits = 0;
    cache_origins = 0;
    digest_args = digester ();
    exact_hits = 0;
    fallback_hits = 0;
  }

let create ?(progress = fun _ -> ()) ~source ~compiled ~journal ~slice_indices
    ~groups ~proof_ids (record : D.record) =
  (match D.validate record with
  | Ok () -> ()
  | Error es -> failwith (String.concat "; " es));
  progress "index";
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
  progress "calls";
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
  let encode =
    Rewrite.To_maude.value_encoder ~scalars:Structural compiled.spec
  in
  let digest_args = digester () in
  let missing = ref [] in
  let count = ref 0 in
  let entries =
    List.concat_map
      (fun (n : D.node) ->
        if !count mod 20000 = 0 then progress ("nodes-" ^ string_of_int !count);
        incr count;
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
  progress "subtraces";
  let interesting (n : D.node) =
    n.outcome = D.Success
    &&
    match n.kind with
    | D.Call _ | D.Candidate _ | D.Premise _ | D.Iteration _ | D.Element _ ->
        true
    | _ -> false
  in
  let rec children id =
    let n = Hashtbl.find nodes id in
    if interesting n then [ id ] else List.concat_map children n.children
  in
  let ancestry = Hashtbl.create 4096 in
  let rec iterations id =
    match Hashtbl.find_opt ancestry id with
    | Some xs -> xs
    | None ->
        let n = Hashtbl.find nodes id in
        let xs = Option.fold ~none:[] ~some:iterations n.parent in
        let xs =
          match n.kind with D.Element i -> xs @ [ (id, i) ] | _ -> xs
        in
        Hashtbl.add ancestry id xs;
        xs
  in
  let scopes =
    List.filter_map
      (fun (n : D.node) ->
        if not (interesting n) then None
        else
          let kind, index =
            match n.kind with
            | D.Call _ -> ("call", 0)
            | D.Candidate i -> ("candidate", i)
            | D.Premise _ -> ("premise", 0)
            | D.Iteration { count; _ } -> ("iteration", count)
            | D.Element i -> ("element", i)
            | _ -> assert false
          in
          Some
            {
              id = n.node_id;
              kind;
              index;
              path =
                Option.fold ~none:[]
                  ~some:(fun (s : D.source) -> s.path)
                  n.source;
              location = Common.Location.to_string n.at;
              iterations = iterations n.node_id;
              children = List.concat_map children n.children;
              origin =
                Option.bind n.cache_reference (fun r ->
                    if r.session = record.session then Some r.call_id else None);
              state_before = n.state_before;
              state_after = n.state_after;
            })
      record.nodes
  in
  let routes = Condition_routes.create journal in
  let proof_ids = Array.of_list proof_ids in
  let conditions =
    List.concat_map
      (fun (g : Rewrite.Unravel.rule_origin) ->
        let rs = routes proof_ids.(g.source_rule) in
        List.mapi
          (fun slot index ->
            {
              producer = g.first_trs_rule;
              consumer = g.first_trs_rule + slot + 1;
              route =
                (if index < Array.length rs then rs.(index)
                 else Condition_routes.unknown);
            })
          g.condition_order)
      groups
  in
  progress "initialize";
  initialize entries (List.rev !missing) scopes conditions

let hints t target = function
  | R.Var _ -> []
  | R.App (head, _) when not (Hashtbl.mem t.fallback head) -> []
  | R.App (head, args) -> (
      let direct = Hashtbl.find_opt t.exact (head, t.digest_args args, false) in
      let entry =
        match (direct, args) with
        | Some _, _ -> direct
        | None, [] -> None
        | None, _ ->
            let prefix = List.rev (List.tl (List.rev args)) in
            Hashtbl.find_opt t.exact (head, t.digest_args prefix, true)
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
         ("version", `Int 2);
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
         ( "scopes",
           `List
             (Hashtbl.to_seq_values t.scopes
             |> List.of_seq
             |> List.sort (fun a b -> Int.compare a.id b.id)
             |> List.map (fun s ->
                    `Assoc
                      [
                        ("id", `Int s.id);
                        ("kind", `String s.kind);
                        ("index", `Int s.index);
                        ("path", `List (List.map (fun x -> `String x) s.path));
                        ("location", `String s.location);
                        ( "iterations",
                          `List
                            (List.map
                               (fun (id, i) -> ints [ id; i ])
                               s.iterations) );
                        ("children", ints s.children);
                        ( "origin",
                          match s.origin with None -> `Null | Some i -> `Int i
                        );
                        ("state_before", `Int s.state_before);
                        ("state_after", `Int s.state_after);
                      ])) );
         ( "conditions",
           `List
             (Hashtbl.to_seq_values t.conditions
             |> List.of_seq
             |> List.sort (fun a b ->
                    compare (a.producer, a.consumer) (b.producer, b.consumer))
             |> List.map (fun c ->
                    `Assoc
                      [
                        ("producer", `Int c.producer);
                        ("consumer", `Int c.consumer);
                        ( "paths",
                          `List
                            (List.map
                               (fun path ->
                                 `List (List.map (fun x -> `String x) path))
                               c.route.paths) );
                        ( "stages",
                          `List (List.map (fun x -> `String x) c.route.stages)
                        );
                        ("missing", `Bool c.route.missing);
                      ])) );
         ( "missing",
           `List
             (List.map (fun (i, s) -> `List [ `Int i; `String s ]) t.missing) );
       ])

let decode text =
  let j = Yojson.Safe.from_string text in
  if J.(member "version" j |> to_int) <> 2 then failwith "guide version";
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
  let scopes =
    J.(member "scopes" j |> to_list)
    |> List.map (fun j ->
           let get k = J.member k j in
           {
             id = J.to_int (get "id");
             kind = J.to_string (get "kind");
             index = J.to_int (get "index");
             path = J.to_list (get "path") |> List.map J.to_string;
             location = J.to_string (get "location");
             iterations =
               J.to_list (get "iterations")
               |> List.map (function
                    | `List [ `Int id; `Int i ] -> (id, i)
                    | _ -> failwith "guide iteration");
             children = J.to_list (get "children") |> List.map J.to_int;
             origin =
               (match get "origin" with
               | `Null -> None
               | x -> Some (J.to_int x));
             state_before = J.to_int (get "state_before");
             state_after = J.to_int (get "state_after");
           })
  in
  let conditions =
    J.(member "conditions" j |> to_list)
    |> List.map (fun j ->
           {
             producer = J.(member "producer" j |> to_int);
             consumer = J.(member "consumer" j |> to_int);
             route =
               {
                 Condition_routes.paths =
                   J.(
                     member "paths" j |> to_list
                     |> List.map (fun x -> to_list x |> List.map to_string));
                 stages = J.(member "stages" j |> to_list |> List.map to_string);
                 missing = J.(member "missing" j |> to_bool);
               };
           })
  in
  let t = initialize entries missing scopes conditions in
  if Hashtbl.length t.scopes <> List.length scopes then
    failwith "duplicate guide scope";
  List.iter
    (fun s ->
      List.iter
        (fun id ->
          if (not (Hashtbl.mem t.scopes id)) || id <= s.id then
            failwith "invalid guide child")
        s.children;
      Option.iter
        (fun id ->
          if (not (Hashtbl.mem t.scopes id)) || id >= s.id then
            failwith "invalid guide cache origin")
        s.origin)
    scopes;
  let visiting = Hashtbl.create 4096 and checked = Hashtbl.create 4096 in
  let rec walk id =
    if Hashtbl.mem visiting id then failwith "cyclic guide subtrace";
    if not (Hashtbl.mem checked id) then (
      Hashtbl.add visiting id ();
      let scope = Hashtbl.find t.scopes id in
      List.iter walk scope.children;
      Option.iter walk scope.origin;
      Hashtbl.remove visiting id;
      Hashtbl.add checked id ())
  in
  List.iter (fun s -> walk s.id) scopes;
  List.iter
    (fun e ->
      List.iter
        (fun id ->
          match Hashtbl.find_opt t.scopes id with
          | Some s when s.kind = "call" -> ()
          | _ -> failwith "missing guide call")
        e.calls)
    entries;
  t

let statistics t =
  `Assoc
    [
      ("scopes", `Int (Hashtbl.length t.scopes));
      ("condition_routes", `Int (Hashtbl.length t.conditions));
      ( "unmapped_conditions",
        `Int
          (Hashtbl.fold
             (fun _ c n -> if c.route.missing then n + 1 else n)
             t.conditions 0) );
      ("scoped_hits", `Int t.scoped_hits);
      ("iteration_hits", `Int t.iteration_hits);
      ("cache_origins", `Int t.cache_origins);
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

let guidance t =
  let rec body id =
    let s = Hashtbl.find t.scopes id in
    match s.origin with
    | Some origin ->
        t.cache_origins <- t.cache_origins + 1;
        body origin
    | None -> s
  in
  let frontier = Hashtbl.create 8192 in
  let rec calls id =
    match Hashtbl.find_opt frontier id with
    | Some xs -> xs
    | None ->
        let s = body id in
        let xs =
          List.concat_map
            (fun child ->
              let c = Hashtbl.find t.scopes child in
              if c.kind = "call" then [ child ] else calls child)
            s.children
        in
        Hashtbl.add frontier id xs;
        xs
  in
  (* Folding moves earlier producers into later conditions. After entering a
     nested call, retain its enclosing committed subtraces for those prerequisites
     and for the siblings that remain at other target positions. *)
  let parents = Hashtbl.create (Hashtbl.length t.scopes) in
  Hashtbl.iter
    (fun id s ->
      List.iter (fun child -> Hashtbl.replace parents child id) s.children)
    t.scopes;
  let inherited = Hashtbl.create 8192 in
  let rec scope_calls id =
    match Hashtbl.find_opt inherited id with
    | Some xs -> xs
    | None ->
        let own = id :: calls id in
        let outer =
          Option.fold ~none:[] ~some:scope_calls (Hashtbl.find_opt parents id)
        in
        let seen = Hashtbl.create 32 in
        let xs =
          List.filter
            (fun id ->
              if Hashtbl.mem seen id then false
              else (
                Hashtbl.add seen id ();
                true))
            (own @ outer)
        in
        Hashtbl.add inherited id xs;
        xs
  in
  let candidates scope subject =
    match subject with
    | R.Var _ -> []
    | R.App (head, args) -> (
        if not (Hashtbl.mem t.fallback head) then []
        else
          let d = t.digest_args args in
          let ds =
            lazy
              (match List.rev args with
              | [] -> ""
              | _ :: rest -> t.digest_args (List.rev rest))
          in
          let matches e =
            e.head = head
            && e.input_digest = if e.stateful then Lazy.force ds else d
          in
          let choices =
            match scope with
            | None ->
                let exact stateful digest =
                  Option.to_list
                    (Hashtbl.find_opt t.exact (head, digest, stateful))
                  |> List.concat_map (fun e -> e.calls)
                in
                exact false d @ exact true (Lazy.force ds)
            | Some id -> scope_calls id
          in
          let found =
            List.find_map
              (fun id ->
                let es =
                  Option.value (Hashtbl.find_opt t.by_call id) ~default:[]
                  |> List.filter matches
                in
                if es = [] then None else Some (id, es))
              choices
          in
          match found with
          | None -> []
          | Some (id, es) ->
              t.scoped_hits <- t.scoped_hits + 1;
              ignore (body id);
              if (Hashtbl.find t.scopes id).iterations <> [] then
                t.iteration_hits <- t.iteration_hits + 1;
              List.concat_map
                (fun e -> List.map (fun r -> (r, Some id)) e.raw)
                es)
  in
  let condition scope ~producer ~consumer =
    match (scope, Hashtbl.find_opt t.conditions (producer, consumer)) with
    | Some id, Some c when not c.route.missing -> (
        let root = body id in
        let rec premises id =
          let s = body id in
          if s.kind = "premise" && List.mem s.path c.route.paths then [ id ]
          else if s.kind = "call" && id <> root.id then []
          else List.concat_map premises s.children
        in
        match premises root.id with [ id ] -> Some id | _ -> scope)
    | _ -> scope
  in
  let live = Terms.create 65536 in
  let rec relevant term =
    match Terms.find_opt live term with
    | Some b -> b
    | None ->
        let b =
          match term with
          | R.Var _ -> false
          | R.App (head, args) ->
              Hashtbl.mem t.fallback head || List.exists relevant args
        in
        Terms.add live term b;
        b
  in
  let positions scope term =
    let allowed = Option.map scope_calls scope in
    let found = ref [] in
    let rec walk rev_path term =
      if relevant term then
        match term with
        | R.Var _ -> ()
        | R.App (head, args) ->
            if rev_path <> [] && Hashtbl.mem t.fallback head then (
              let exact stateful args =
                match
                  Hashtbl.find_opt t.exact (head, t.digest_args args, stateful)
                with
                | None -> ()
                | Some e -> (
                    let ids =
                      match allowed with
                      | None -> e.calls
                      | Some ids ->
                          List.filter (fun id -> List.mem id e.calls) ids
                    in
                    match ids with
                    | [] -> ()
                    | id :: _ -> found := (id, List.rev rev_path) :: !found)
              in
              exact false args;
              match List.rev args with
              | [] -> ()
              | _ :: rest -> exact true (List.rev rest));
            List.iteri (fun i child -> walk (i :: rev_path) child) args
    in
    walk [] term;
    List.sort_uniq compare !found |> List.map (fun (id, pos) -> (pos, id))
  in
  { Rewrite.Raw_guided.candidates; condition; positions }

let scope_json t id =
  match Hashtbl.find_opt t.scopes id with
  | None -> `Null
  | Some s ->
      `Assoc
        [
          ("node", `Int id);
          ("kind", `String s.kind);
          ("index", `Int s.index);
          ("path", `List (List.map (fun x -> `String x) s.path));
          ("location", `String s.location);
          ( "iterations",
            `List (List.map (fun (id, i) -> ints [ id; i ]) s.iterations) );
          ("state_before", `Int s.state_before);
          ("state_after", `Int s.state_after);
          ( "cache_origin",
            match s.origin with None -> `Null | Some i -> `Int i );
        ]

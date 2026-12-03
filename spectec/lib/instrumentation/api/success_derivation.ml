(** Opt-in AL evaluator observations. Values and types are retained
    structurally; no printed-value parsing or target rewriting is performed
    here. *)
type source = {
  spec_digest : string;
  definition : int;
  candidate : int option;
  path : string list;
}

type binding = {
  id : Lang.Il.id;
  iters : Lang.Il.iter list;
  value : Lang.Il.value;
}

type snapshot = {
  values : binding list;
  types : (Lang.Il.id * (Lang.Il.tparam list * Lang.Il.deftyp)) list;
  functions : (Lang.Il.id * source option) list;
}

type callee = Function of string | Relation of string

type kind =
  | Call of {
      callee : callee;
      targs : Lang.Il.targ list;
      inputs : Lang.Il.value list;
    }
  | Candidate of int
  | Premise of Lang.Al.prem
  | Expression of Lang.Il.exp
  | Binding of Lang.Il.exp
  | Iteration of { iter : Lang.Il.iter; inputs : Lang.Il.var list; count : int }
  | Element of int

type outcome = Success | Failure | Exception of string

type cache_reference = {
  session : int;
  call_id : int;
  state_before : int;
  state_after : int;
}

type node = {
  node_id : int;
  parent : int option;
  source : source option;
  kind : kind;
  at : Common.Location.t;
  before : snapshot;
  after : snapshot;
  state_before : int;
  state_after : int;
  outcome : outcome;
  outputs : Lang.Il.value list;
  children : int list;
  cached : bool;
  cache_reference : cache_reference option;
}

type record = {
  spec_digest : string;
  session : int;
  roots : int list;
  nodes : node list;
  exit : outcome;
  discarded_nodes : int;
}

module Il = Lang.Il
module Al = Lang.Al
open Common.Annotated

(* Identity keys retain original AST objects. No coercion back from [Obj.t] is
   used; equality is physical so duplicate/anonymous syntax stays distinct. *)
module Identity = Hashtbl.Make (struct
  type t = Obj.t

  let equal a b = a == b
  let hash a = Hashtbl.hash_param 8 32 a
end)

type frame = {
  id : int;
  source_id : source option;
  kind_ : kind;
  at_ : Common.Location.t;
  archive_before : node list;
  before_ : snapshot;
  state_before_ : int;
  state : unit -> int;
  mutable committed : int list;
  mutable cached_ : bool;
  mutable reference : cache_reference option;
}

type t = {
  digest : string;
  session_id : int;
  sources : source Identity.t;
  expressions : Il.exp Identity.t;
  snapshots : snapshot Identity.t;
  definitions : (callee, source) Hashtbl.t;
  rules : (int * int, Al.rule * Al.rule) Hashtbl.t;
  clauses : (int * int, Al.clause * Al.clause) Hashtbl.t;
  mutable next : int;
  mutable stack : frame list;
  mutable archive : node list;
  mutable roots_ : int list;
  mutable exit_ : outcome;
  diagnostic_limit : int;
  mutable diagnostics : int;
  mutable discarded : int;
}

let active : t option ref = ref None
let next_session = ref 0
let empty_snapshot = { values = []; types = []; functions = [] }
let enabled () = Option.is_some !active

let rec path_exps (p : _ Il.Expression.path) =
  match p.it with
  | RootP -> []
  | DotP (p, _) -> path_exps p
  | IdxP (p, e) -> path_exps p @ [ e ]
  | SliceP (p, e, n) -> path_exps p @ [ e; n ]

let subexps (e : _ Il.Expression.t) =
  match e.it with
  | BoolE _ | NumE _ | TextE _ | VarE _ | OptE None -> []
  | UnE (_, _, e)
  | UpCastE (_, e)
  | DownCastE (_, e)
  | SubE (e, _)
  | MatchE (e, _)
  | LenE e
  | DotE (e, _)
  | OptE (Some e)
  | IterE (e, _) ->
      [ e ]
  | BinE (_, _, a, b)
  | CmpE (_, _, a, b)
  | ConsE (a, b)
  | CatE (a, b)
  | MemE (a, b)
  | IdxE (a, b) ->
      [ a; b ]
  | TupleE es | ListE es -> es
  | CaseE ne -> Il.Mixfix.args ne
  | StrE fs -> List.map snd fs
  | SliceE (a, b, c) -> [ a; b; c ]
  | UpdE (a, p, b) -> (a :: path_exps p) @ [ b ]
  | CallE (_, _, args) ->
      List.filter_map
        (fun (a : _ Il.Expression.arg) ->
          match a.it with ExpA e -> Some e | DefA _ -> None)
        args

let create_with_limit ~spec ~max_failed_diagnostics =
  if max_failed_diagnostics < 0 then
    invalid_arg "Success_derivation.create_with_limit: negative limit";
  let digest =
    Digest.to_hex
      (Digest.string (Marshal.to_string spec [ Marshal.No_sharing ]))
  in
  incr next_session;
  let t =
    {
      digest;
      session_id = !next_session;
      sources = Identity.create 1024;
      expressions = Identity.create 1024;
      snapshots = Identity.create 1024;
      definitions = Hashtbl.create 128;
      rules = Hashtbl.create 128;
      clauses = Hashtbl.create 128;
      next = 0;
      stack = [];
      archive = [];
      roots_ = [];
      exit_ = Success;
      diagnostic_limit = max_failed_diagnostics;
      diagnostics = 0;
      discarded = 0;
    }
  in
  let add node source = Identity.replace t.sources (Obj.repr node) source in
  let rec expression source (e : Il.exp) =
    add e source;
    Identity.replace t.expressions (Obj.repr e) e;
    List.iteri
      (fun i e ->
        expression
          { source with path = source.path @ [ "child"; string_of_int i ] }
          e)
      (subexps e)
  in
  let expressions source label es =
    List.iteri
      (fun i e ->
        expression
          { source with path = source.path @ [ label; string_of_int i ] }
          e)
      es
  in
  let rec premise source (p : Al.prem) =
    add p source;
    match p.it with
    | IterPr (inner, _) ->
        premise { source with path = source.path @ [ "body" ] } inner
    | RelPr { notexp; _ } | RelAssertPr { call = { notexp; _ }; _ } ->
        expressions source "arg" (Il.Mixfix.args notexp)
    | IfPr { cond; _ } ->
        expression { source with path = source.path @ [ "condition" ] } cond
    | LetPr (l, r) ->
        expression { source with path = source.path @ [ "lhs" ] } l;
        expression { source with path = source.path @ [ "rhs" ] } r
    | DebugPr e -> expression { source with path = source.path @ [ "debug" ] } e
    | ElsePr -> ()
  in
  let premises source ps =
    List.iteri
      (fun i p ->
        premise { source with path = [ "premise"; string_of_int i ] } p)
      ps
  in
  (* Distinct syntax occurrences may share the exact same original AST object.
     Observation-only syntax copies give each occurrence a unique physical key;
     no value construction, normalization or evaluator policy changes occur. *)
  let copy_exp e = Il.Expression.map_annotations (fun _ -> ()) e in
  let rec copy_prem (p : Al.prem) =
    let it =
      match p.it with
      | RelPr call ->
          Al.RelPr { call with notexp = Il.Mixfix.map copy_exp call.notexp }
      | RelAssertPr { call; expect } ->
          Al.RelAssertPr
            {
              call = { call with notexp = Il.Mixfix.map copy_exp call.notexp };
              expect;
            }
      | IfPr { cond; role } -> Al.IfPr { cond = copy_exp cond; role }
      | LetPr (l, r) -> Al.LetPr (copy_exp l, copy_exp r)
      | IterPr (p, iter) -> Al.IterPr (copy_prem p, iter)
      | DebugPr e -> Al.DebugPr (copy_exp e)
      | ElsePr -> Al.ElsePr
    in
    { p with it }
  in
  let copy_rule (r : Al.rule) =
    {
      r with
      it =
        {
          r.it with
          concl = Il.Mixfix.map copy_exp r.it.concl;
          prems = List.map copy_prem r.it.prems;
        };
    }
  in
  let copy_clause (c : Al.clause) =
    let args =
      List.map
        (fun (a : Il.arg) ->
          match a.it with
          | ExpA e -> { a with it = Il.Expression.ExpA (copy_exp e) }
          | DefA _ -> a)
        c.it.args
    in
    {
      c with
      it =
        {
          Al.args;
          body = copy_exp c.it.body;
          prems = List.map copy_prem c.it.prems;
        };
    }
  in
  let index_rule source (r : Al.rule) =
    add r source;
    expressions source "conclusion" (Il.Mixfix.args r.it.concl);
    premises source r.it.prems
  in
  let index_clause source (c : Al.clause) =
    add c source;
    expressions source "argument"
      (List.filter_map
         (fun (a : Il.arg) ->
           match a.it with ExpA e -> Some e | DefA _ -> None)
         c.it.args);
    expression { source with path = [ "body" ] } c.it.body;
    premises source c.it.prems
  in
  List.iteri
    (fun definition (d : Al.def) ->
      let source =
        { spec_digest = digest; definition; candidate = None; path = [] }
      in
      add d source;
      match d.it with
      | RelD { relid; rules; _ } ->
          Hashtbl.replace t.definitions (Relation relid.it) source;
          List.iteri
            (fun i (r : Al.rule) ->
              let source = { source with candidate = Some i } in
              index_rule source r;
              let copy = copy_rule r in
              index_rule source copy;
              Hashtbl.add t.rules (definition, i) (r, copy))
            rules
      | DecD { defid; clauses; _ } ->
          Hashtbl.replace t.definitions (Function defid.it) source;
          List.iteri
            (fun i (c : Al.clause) ->
              let source = { source with candidate = Some i } in
              index_clause source c;
              let copy = copy_clause c in
              index_clause source copy;
              Hashtbl.add t.clauses (definition, i) (c, copy))
            clauses
      | BuiltinDecD { defid; _ } ->
          Hashtbl.replace t.definitions (Function defid.it) source
      | TypD _ -> ())
    spec;
  t

let create ~spec = create_with_limit ~spec ~max_failed_diagnostics:128

let plain_expression e =
  match !active with
  | Some t -> (
      match Identity.find_opt t.expressions (Obj.repr e) with
      | Some original -> original
      | None -> Il.Expression.map_annotations (fun _ -> ()) e)
  | None -> Il.Expression.map_annotations (fun _ -> ()) e

let cached_snapshot key make =
  match !active with
  | None -> make ()
  | Some t -> (
      let key = Obj.repr key in
      match Identity.find_opt t.snapshots key with
      | Some snapshot -> snapshot
      | None ->
          let snapshot = make () in
          Identity.add t.snapshots key snapshot;
          snapshot)

let source_of x =
  match !active with
  | None -> None
  | Some t -> Identity.find_opt t.sources (Obj.repr x)

let current_source () =
  match !active with Some { stack = f :: _; _ } -> f.source_id | _ -> None

let definition_source callee =
  match !active with
  | None -> None
  | Some t -> Hashtbl.find_opt t.definitions callee

let observed_candidate table ordinal original =
  match !active with
  | Some ({ stack = { source_id = Some source; _ } :: _; _ } as t) -> (
      match Hashtbl.find_opt (table t) (source.definition, ordinal) with
      | Some (expected, copy) when expected == original -> copy
      | _ -> original)
  | _ -> original

let observed_rule ~ordinal original =
  observed_candidate (fun t -> t.rules) ordinal original

let observed_clause ~ordinal original =
  observed_candidate (fun t -> t.clauses) ordinal original

let register_alias x = function
  | None -> ()
  | Some source -> (
      match !active with
      | None -> ()
      | Some t -> Identity.replace t.sources (Obj.repr x) source)

let record t =
  if t.stack <> [] then
    invalid_arg "Success_derivation.record: evaluation frames remain open";
  {
    spec_digest = t.digest;
    session = t.session_id;
    roots = List.rev t.roots_;
    nodes = List.sort (fun a b -> Int.compare a.node_id b.node_id) t.archive;
    exit = t.exit_;
    discarded_nodes = t.discarded;
  }

let with_session t f =
  if t.stack <> [] then
    invalid_arg "Success_derivation.with_session: collector already active";
  let previous = !active in
  active := Some t;
  match f () with
  | result ->
      active := previous;
      result
  | exception exn ->
      let bt = Printexc.get_raw_backtrace () in
      t.exit_ <- Exception (Printexc.to_string exn);
      t.stack <- [];
      active := previous;
      Printexc.raise_with_backtrace exn bt

let with_record ~spec f =
  let t = create ~spec in
  let result = with_session t f in
  (result, record t)

let with_result_session t f =
  let result = with_session t f in
  (match (result, t.exit_) with
  | Error _, Success -> t.exit_ <- Failure
  | _ -> ());
  result

let with_result_record ~spec f =
  let t = create ~spec in
  let result = with_result_session t f in
  (result, record t)

(* A failed candidate never commits its journal. Retain successful invocations
   (including cache origins), their complete proof DAGs and causal parent
   frames. A bounded number of other failed nodes carries local diagnostics. *)
let compact_failed_candidate t frame =
  let rec split acc rest =
    if rest == frame.archive_before then (List.rev acc, rest)
    else
      match rest with
      | [] -> failwith "Success_derivation: archive transaction boundary lost"
      | node :: rest -> split (node :: acc) rest
  in
  let local, previous = split [] t.archive in
  let nodes = Hashtbl.create (List.length local) in
  List.iter (fun node -> Hashtbl.add nodes node.node_id node) local;
  let retained = Hashtbl.create (List.length local) in
  let rec keep id =
    if not (Hashtbl.mem retained id) then
      match Hashtbl.find_opt nodes id with
      | None -> ()
      | Some node -> (
          Hashtbl.add retained id ();
          List.iter keep node.children;
          Option.iter keep node.parent;
          match node.cache_reference with
          | Some r when r.session = t.session_id -> keep r.call_id
          | _ -> ())
  in
  List.iter
    (fun node ->
      match (node.kind, node.outcome) with
      | Call _, Success -> keep node.node_id
      | _ when node.state_before <> node.state_after -> keep node.node_id
      | _ -> ())
    local;
  List.iter
    (fun node ->
      if
        node.outcome <> Success
        && (not (Hashtbl.mem retained node.node_id))
        && t.diagnostics < t.diagnostic_limit
      then (
        t.diagnostics <- t.diagnostics + 1;
        keep node.node_id))
    local;
  let kept =
    List.filter (fun node -> Hashtbl.mem retained node.node_id) local
  in
  t.discarded <- t.discarded + List.length local - List.length kept;
  t.archive <- List.fold_right (fun node tail -> node :: tail) kept previous;
  Identity.clear t.snapshots

let current_cache_reference () =
  match !active with
  | Some { session_id; stack = f :: _; _ } ->
      Some
        {
          session = session_id;
          call_id = f.id;
          state_before = f.state_before_;
          state_after = f.state ();
        }
  | _ -> None

let note_cache reference =
  match !active with
  | Some { stack = f :: _; _ } ->
      f.cached_ <- true;
      f.reference <- reference
  | _ -> ()

let observe ~kind ~source ~at ~snapshot ~state ~success ~after ~outputs f =
  match !active with
  | None -> f ()
  | Some t -> (
      let id = t.next in
      t.next <- id + 1;
      let parent_id = match t.stack with p :: _ -> Some p.id | [] -> None in
      let frame =
        {
          id;
          source_id = source ();
          kind_ = kind ();
          at_ = at;
          archive_before = t.archive;
          before_ = snapshot ();
          state_before_ = state ();
          state;
          committed = [];
          cached_ = false;
          reference = None;
        }
      in
      t.stack <- frame :: t.stack;
      let close outcome after outputs =
        t.stack <- List.tl t.stack;
        let node =
          {
            node_id = id;
            parent = parent_id;
            source = frame.source_id;
            kind = frame.kind_;
            at;
            before = frame.before_;
            after;
            state_before = frame.state_before_;
            state_after = state ();
            outcome;
            outputs;
            children =
              (if outcome = Success then List.rev frame.committed else []);
            cached = frame.cached_;
            cache_reference = frame.reference;
          }
        in
        t.archive <- node :: t.archive;
        (match (frame.kind_, outcome) with
        | Candidate _, (Failure | Exception _) ->
            compact_failed_candidate t frame
        | _ -> ());
        match (outcome, t.stack) with
        | Success, parent :: _ -> parent.committed <- id :: parent.committed
        | Success, [] -> t.roots_ <- id :: t.roots_
        | _, [] -> t.exit_ <- outcome
        | _ -> ()
      in
      match f () with
      | result ->
          close
            (if success result then Success else Failure)
            (after result) (outputs result);
          result
      | exception exn ->
          let bt = Printexc.get_raw_backtrace () in
          (try close (Exception (Printexc.to_string exn)) (snapshot ()) []
           with _ -> ());
          Printexc.raise_with_backtrace exn bt)

let observe_element ?snapshot ?(success = fun _ -> true) ?after index f =
  match !active with
  | Some { stack = parent :: _; _ } ->
      observe
        ~kind:(fun () -> Element index)
        ~source:(fun () -> parent.source_id)
        ~at:parent.at_
        ~snapshot:(Option.value snapshot ~default:(fun () -> parent.before_))
        ~state:parent.state ~success
        ~after:
          (Option.value after ~default:(fun _ ->
               Option.fold ~none:parent.before_ ~some:(fun f -> f ()) snapshot))
        ~outputs:(fun _ -> [])
        f
  | _ -> f ()

let validate ?(archives = []) (record : record) =
  let errors = ref [] in
  let error message = errors := message :: !errors in
  let index (r : record) =
    let table = Hashtbl.create (List.length r.nodes) in
    List.iter
      (fun n ->
        if Hashtbl.mem table n.node_id then
          error
            (Printf.sprintf "duplicate node %d in session %d" n.node_id
               r.session);
        Hashtbl.replace table n.node_id n)
      r.nodes;
    table
  in
  let current = index record in
  if record.exit = Success && record.roots = [] then
    error "successful run has no invocation root";
  let sessions = Hashtbl.create (List.length archives + 1) in
  Hashtbl.add sessions record.session current;
  List.iter
    (fun r ->
      if r.spec_digest <> record.spec_digest then
        error "cache archive spec digest mismatch";
      if Hashtbl.mem sessions r.session then error "duplicate archive session"
      else Hashtbl.add sessions r.session (index r))
    archives;
  List.iter
    (fun id ->
      match Hashtbl.find_opt current id with
      | Some { kind = Call _; parent = None; outcome = Success; _ } -> ()
      | _ -> error (Printf.sprintf "invalid successful root %d" id))
    record.roots;
  List.iter
    (fun n ->
      Option.iter
        (fun id ->
          if id >= n.node_id || not (Hashtbl.mem current id) then
            error
              (Printf.sprintf "node %d has missing or invalid parent %d"
                 n.node_id id))
        n.parent;
      List.iter
        (fun id ->
          match Hashtbl.find_opt current id with
          | Some child
            when child.parent = Some n.node_id && child.outcome = Success ->
              ()
          | _ ->
              error
                (Printf.sprintf "node %d has invalid committed child %d"
                   n.node_id id))
        n.children;
      (match n.outcome with
      | Success -> ()
      | _ -> if n.children <> [] then error "failed frame committed children");
      (match n.source with
      | Some source when source.spec_digest <> record.spec_digest ->
          error "source spec digest mismatch"
      | None ->
          error (Printf.sprintf "node %d has no structural source" n.node_id)
      | _ -> ());
      match (n.cached, n.cache_reference) with
      | false, None -> ()
      | false, Some _ -> error "uncached node carries cache reference"
      | true, None ->
          error
            "cache entry predates observation: successful origin unavailable"
      | true, Some reference -> (
          let origin =
            Option.bind (Hashtbl.find_opt sessions reference.session)
              (fun table -> Hashtbl.find_opt table reference.call_id)
          in
          match origin with
          | Some ({ kind = Call original; outcome = Success; _ } as origin) ->
              if
                origin.state_before <> reference.state_before
                || origin.state_after <> reference.state_after
              then error "cache reference state versions disagree with origin";
              if n.state_before <> n.state_after then
                error "cache hit changed state";
              (match n.kind with
              | Call current
                when current.callee = original.callee
                     && current.targs = original.targs
                     && List.equal Il.Value.eq current.inputs original.inputs ->
                  ()
              | _ -> error "cache entry call arguments disagree with origin");
              if not (List.equal Il.Value.eq n.outputs origin.outputs) then
                error "cache entry result disagrees with origin"
          | _ -> error "missing successful cache origin"))
    record.nodes;
  match List.rev !errors with [] -> Ok () | errors -> Error errors

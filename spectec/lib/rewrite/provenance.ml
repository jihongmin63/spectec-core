open Common.Annotated
module R = Rewrite_system

type source = {
  definition : int;
  candidate : int option;
  path : string list;
  name : string;
  at : Common.Location.t;
}

type node = {
  id : int;
  stage : string;
  parents : int list;
  sources : source list;
  substitutions : (string * string) list;
  recipes : (string * string list * R.term list) list;
  rule : R.rule option;
}

type journal = { nodes : node array; outputs : int list }

module Rules = Hashtbl.Make (struct
  type t = R.rule

  let equal a b = a == b
  let hash = Hashtbl.hash
end)

module Defs = Hashtbl.Make (struct
  type t = Lang.Al.def

  let equal a b = a == b
  let hash = Hashtbl.hash
end)

type change =
  | Rule of R.rule * int option
  | Definition of Lang.Al.def * int option

type session = {
  mutable next : int;
  mutable nodes : node list;
  mutable scope : int list;
  mutable undo : (int * change) list;
  by_id : (int, node) Hashtbl.t;
  rules : int Rules.t;
  defs : int Defs.t;
}

let current : session option ref = ref None
let enabled () = Option.is_some !current

type mark = (session * int) option

let mark () = Option.map (fun s -> (s, s.next)) !current

let rollback = function
  | None -> ()
  | Some (s, next) ->
      if
        not
          (Option.fold ~none:false ~some:(fun current -> current == s) !current)
      then invalid_arg "provenance rollback outside its session";
      let restore = function
        | Rule (r, None) -> Rules.remove s.rules r
        | Rule (r, Some id) -> Rules.replace s.rules r id
        | Definition (d, None) -> Defs.remove s.defs d
        | Definition (d, Some id) -> Defs.replace s.defs d id
      in
      let rec undo = function
        | (id, change) :: rest when id >= next ->
            restore change;
            undo rest
        | rest -> rest
      in
      s.undo <- undo s.undo;
      for id = next to s.next - 1 do
        Hashtbl.remove s.by_id id
      done;
      s.nodes <- List.filter (fun n -> n.id < next) s.nodes;
      s.next <- next

let set_rule s rule id =
  s.undo <- (id, Rule (rule, Rules.find_opt s.rules rule)) :: s.undo;
  Rules.replace s.rules rule id

let set_def s def id =
  s.undo <- (id, Definition (def, Defs.find_opt s.defs def)) :: s.undo;
  Defs.replace s.defs def id

let node s id = Hashtbl.find s.by_id id

let emit ?(recipes = []) s ~stage ~parents ~sources ~substitutions ~rule =
  let id = s.next in
  s.next <- id + 1;
  let node = { id; stage; parents; sources; substitutions; recipes; rule } in
  s.nodes <- node :: s.nodes;
  Hashtbl.add s.by_id id node;
  id

let inherited s parents =
  let seen = Hashtbl.create 16 in
  let rec collect id =
    if Hashtbl.mem seen id then []
    else (
      Hashtbl.add seen id ();
      let n = node s id in
      if n.sources <> [] then n.sources else List.concat_map collect n.parents)
  in
  List.concat_map collect parents |> List.sort_uniq compare

let unique ids =
  List.fold_left
    (fun acc id -> if List.mem id acc then acc else acc @ [ id ])
    [] ids

let rule_id s rule =
  match Rules.find_opt s.rules rule with
  | Some id -> id
  | None -> failwith ("unregistered provenance parent: " ^ R.string_of_rule rule)

let def_id s def =
  match Defs.find_opt s.defs def with
  | Some id -> id
  | None -> failwith "unregistered provenance source definition"

let with_scope s parents f =
  let old = s.scope in
  s.scope <- parents;
  Fun.protect ~finally:(fun () -> s.scope <- old) f

let with_rules rules f =
  match !current with
  | None -> f ()
  | Some s -> with_scope s (List.map (rule_id s) rules) f

let with_definition d candidate path f =
  match !current with
  | None -> f ()
  | Some s ->
      let parents = [ def_id s d ] in
      let sources =
        List.map (fun src -> { src with candidate; path }) (inherited s parents)
      in
      let id =
        emit s ~stage:"source.scope" ~parents ~sources ~substitutions:[]
          ~rule:None
      in
      with_scope s [ id ] f

let with_path path f =
  match !current with
  | None -> f ()
  | Some s ->
      let parents = s.scope in
      let sources =
        List.map
          (fun src -> { src with path = src.path @ path })
          (inherited s parents)
      in
      let id =
        emit s ~stage:"source.occurrence" ~parents ~sources ~substitutions:[]
          ~rule:None
      in
      with_scope s [ id ] f

let def_name (d : Lang.Al.def) =
  match d.it with
  | DecD { defid; _ } | BuiltinDecD { defid; _ } -> defid.it
  | RelD { relid; _ } -> relid.it
  | TypD { synid; _ } -> synid.it

let clone ~stage ~parent ~substitutions child =
  (match !current with
  | None -> ()
  | Some s ->
      let parents = [ def_id s parent ] in
      let id =
        emit s ~stage ~parents ~sources:(inherited s parents) ~substitutions
          ~rule:None
      in
      set_def s child id);
  child

let source_rule ?(recipes = []) d candidate prems rule =
  (match !current with
  | None -> ()
  | Some s ->
      let parents = [ def_id s d ] in
      let roots = inherited s parents in
      let sources =
        List.concat_map
          (fun src ->
            { src with candidate = Some candidate; path = [] }
            :: List.mapi
                 (fun i (p : Lang.Al.prem) ->
                   {
                     src with
                     candidate = Some candidate;
                     path = [ "premise"; string_of_int i ];
                     at = p.at;
                   })
                 prems)
          roots
      in
      let id =
        emit ~recipes s ~stage:"To_ctrs.source" ~parents ~sources
          ~substitutions:[] ~rule:(Some rule)
      in
      set_rule s rule id);
  rule

let derive stage before after =
  (match !current with
  | None -> ()
  | Some s ->
      (* Inner transforms may already have registered [after]. Preserve those
       recipe nodes instead of skipping them in the outer pass wrapper. *)
      let inputs = List.map (rule_id s) before @ s.scope in
      (* Source origins are stored once and referenced through the parent DAG.
       Copying transitive sibling origins into every pass node is quadratic on
       P4 reflection. Local source nodes retain their occurrence annotations. *)
      let sources = [] in
      List.iter
        (fun rule ->
          let parents =
            unique (inputs @ Option.to_list (Rules.find_opt s.rules rule))
          in
          let id =
            emit s ~stage ~parents ~sources ~substitutions:[] ~rule:(Some rule)
          in
          set_rule s rule id)
        after);
  after

let generated stage rules = derive stage [] rules

let rewrite stage ~before ~recipes after =
  (match !current with
  | None -> ()
  | Some s ->
      let parents = [ rule_id s before ] in
      let id =
        emit ~recipes s ~stage ~parents ~sources:[] ~substitutions:[]
          ~rule:(Some after)
      in
      set_rule s after id);
  after

let reuse stage rules = ignore (derive stage rules rules)

let map stage f rules =
  if not (enabled ()) then List.map f rules
  else
    List.map
      (fun r ->
        let out = f r in
        ignore (derive stage [ r ] [ out ]);
        out)
      rules

let concat_map stage f rules =
  if not (enabled ()) then List.concat_map f rules
  else
    List.concat_map
      (fun r ->
        let out = f r in
        derive stage [ r ] out)
      rules

let system_map stage f before =
  let after = f before in
  if enabled () then (
    if List.length before.R.rules <> List.length after.R.rules then
      invalid_arg ("provenance cardinality changed: " ^ stage);
    List.iter2
      (fun a b -> ignore (derive stage [ a ] [ b ]))
      before.R.rules after.R.rules);
  after

let capture spec f =
  let previous = !current in
  let s =
    {
      next = 0;
      nodes = [];
      scope = [];
      undo = [];
      by_id = Hashtbl.create 262144;
      rules = Rules.create 65536;
      defs = Defs.create 1024;
    }
  in
  List.iteri
    (fun definition (d : Lang.Al.def) ->
      let src =
        {
          definition;
          candidate = None;
          path = [];
          name = def_name d;
          at = d.at;
        }
      in
      let id =
        emit s ~stage:"source" ~parents:[] ~sources:[ src ] ~substitutions:[]
          ~rule:None
      in
      set_def s d id)
    spec;
  current := Some s;
  Fun.protect
    ~finally:(fun () -> current := previous)
    (fun () ->
      let value, system = f () in
      let outputs =
        List.map
          (fun r ->
            match Rules.find_opt s.rules r with
            | Some id -> id
            | None -> failwith ("missing provenance: " ^ R.string_of_rule r))
          system.R.rules
      in
      (value, system, { nodes = Array.of_list (List.rev s.nodes); outputs }))

let sources (journal : journal) id =
  let seen = Hashtbl.create 16 in
  let rec collect id =
    if Hashtbl.mem seen id then []
    else (
      Hashtbl.add seen id ();
      let n = journal.nodes.(id) in
      if n.sources <> [] then n.sources else List.concat_map collect n.parents)
  in
  collect id |> List.sort_uniq compare

let output_ids system =
  match !current with
  | None -> invalid_arg "output_ids outside capture"
  | Some s -> List.map (rule_id s) system.R.rules

module R = Rewrite_system

type step = { rule : int; position : int list }
type witness = { term : R.term; trace : step list }
type completion = Complete | State_limit | Time_limit

type result = {
  completion : completion;
  normal_forms : witness list;
  visited : int;
  expanded : int;
  transitions : int;
  seconds : float;
}

type t = {
  rules : (R.term * R.term) array;
  index : (string * int, int list) Hashtbl.t;
}

let create rules =
  let rec validate = function
    | [] -> Ok ()
    | (R.Var _, _) :: _ -> Error "TRS rule has a variable lhs"
    | (lhs, rhs) :: rest ->
        let bound = R.vars_of_term lhs in
        if List.exists (fun v -> not (List.mem v bound)) (R.vars_of_term rhs)
        then Error "TRS rule has an unbound rhs variable"
        else validate rest
  in
  Result.map
    (fun () ->
      let index = Hashtbl.create 127 in
      List.iteri
        (fun i (lhs, _) ->
          match lhs with
          | R.Var _ -> assert false
          | R.App (f, args) ->
              let key = (f, List.length args) in
              let old = Option.value (Hashtbl.find_opt index key) ~default:[] in
              Hashtbl.replace index key (i :: old))
        rules;
      Hashtbl.filter_map_inplace (fun _ ids -> Some (List.rev ids)) index;
      { rules = Array.of_list rules; index })
    (validate rules)

let rec match_term check env pattern subject =
  check ();
  match (pattern, subject) with
  | R.Var v, _ -> (
      match List.assoc_opt v env with
      | None -> Some ((v, subject) :: env)
      | Some old -> if old = subject then Some env else None)
  | R.App (f, ps), R.App (g, ss) when f = g && List.length ps = List.length ss
    ->
      List.fold_left2
        (fun env p s -> Option.bind env (fun env -> match_term check env p s))
        (Some env) ps ss
  | _ -> None

let iter_steps ?(check = fun () -> ()) t term emit =
  let rec visit rev_position rebuild subject =
    check ();
    match subject with
    | R.Var _ -> ()
    | R.App (f, args) ->
        let ids =
          Option.value
            (Hashtbl.find_opt t.index (f, List.length args))
            ~default:[]
        in
        List.iter
          (fun rule ->
            check ();
            let lhs, rhs = t.rules.(rule) in
            match match_term check [] lhs subject with
            | None -> ()
            | Some env ->
                emit
                  { rule; position = List.rev rev_position }
                  (rebuild (R.subst env rhs)))
          ids;
        List.iteri
          (fun i arg ->
            visit (i :: rev_position)
              (fun replacement ->
                rebuild
                  (R.App
                     ( f,
                       List.mapi
                         (fun j a -> if i = j then replacement else a)
                         args )))
              arg)
          args
  in
  visit [] Fun.id term

let steps t term =
  let found = ref [] in
  iter_steps t term (fun step term -> found := (step, term) :: !found);
  List.rev !found

let replay t ~start trace =
  let apply term step =
    if step.rule < 0 || step.rule >= Array.length t.rules then
      Error "trace rule index out of range"
    else
      let rec at term = function
        | [] -> (
            let lhs, rhs = t.rules.(step.rule) in
            match match_term (fun () -> ()) [] lhs term with
            | None -> Error "trace rule does not match"
            | Some env -> Ok (R.subst env rhs))
        | i :: rest -> (
            match term with
            | R.App (f, args) when i >= 0 && i < List.length args ->
                Result.map
                  (fun replacement ->
                    R.App
                      ( f,
                        List.mapi
                          (fun j a -> if i = j then replacement else a)
                          args ))
                  (at (List.nth args i) rest)
            | _ -> Error "trace position out of range")
      in
      at term step.position
  in
  List.fold_left
    (fun term step -> Result.bind term (fun term -> apply term step))
    (Ok start) trace

let rec has_defined t = function
  | R.Var _ -> false
  | R.App (f, args) ->
      Hashtbl.mem t.index (f, List.length args)
      || List.exists (has_defined t) args

type node = { value : R.term; parent : (node * step) option }

let witness node =
  let rec go acc node =
    match node.parent with
    | None -> acc
    | Some (parent, step) -> go (step :: acc) parent
  in
  { term = node.value; trace = go [] node }

exception Limit of completion

let search ~timeout ~max_states t ~start =
  if max_states < 1 then invalid_arg "max_states must be positive";
  if (not (Float.is_finite timeout)) || timeout < 0. then
    invalid_arg "timeout must be finite and nonnegative";
  if R.vars_of_term start <> [] then
    invalid_arg "TRS search requires a ground start term";
  let started = Unix.gettimeofday () in
  let check () =
    if timeout > 0. && Unix.gettimeofday () -. started >= timeout then
      raise (Limit Time_limit)
  in
  let visited = Hashtbl.create (min max_states 4096) in
  let queue = Queue.create () in
  let add node =
    Hashtbl.add visited node.value ();
    Queue.add node queue
  in
  add { value = start; parent = None };
  let normal_forms = ref [] and expanded = ref 0 and transitions = ref 0 in
  let completion =
    try
      while not (Queue.is_empty queue) do
        check ();
        let node = Queue.take queue in
        let reducible = ref false in
        iter_steps ~check t node.value (fun step value ->
            reducible := true;
            incr transitions;
            check ();
            if not (Hashtbl.mem visited value) then (
              if Hashtbl.length visited >= max_states then
                raise (Limit State_limit);
              add { value; parent = Some (node, step) }));
        incr expanded;
        if not !reducible then normal_forms := witness node :: !normal_forms
      done;
      Complete
    with Limit reason -> reason
  in
  {
    completion;
    normal_forms = List.rev !normal_forms;
    visited = Hashtbl.length visited;
    expanded = !expanded;
    transitions = !transitions;
    seconds = Unix.gettimeofday () -. started;
  }

let start_app spec system rel values =
  let args =
    List.map (To_maude.encode_value ~scalars:Ctrs_term.Structural spec) values
  in
  let args =
    if List.mem (R.sanitize rel) (Gensym.effectful_syms system) then
      args @ [ Ctrs_term.text_t ~scalars:Structural Gensym.seed_text ]
    else args
  in
  R.App (R.sanitize rel, args)

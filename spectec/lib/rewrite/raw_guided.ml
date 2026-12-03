module R = Rewrite_system
module T = Trs_run

type guidance = {
  positions : int option -> R.term -> (int list * int) list;
  candidates : int option -> R.term -> (int * int option) list;
  condition : int option -> producer:int -> consumer:int -> int option;
}

type obligation = {
  scope : int option;
  producer : int;
  consumer : int;
  helper : R.term;
  subject : R.term;
  pattern : R.term;
}

type result = {
  frontier : R.term;
  frontier_scope : int option;
  witness : T.witness option;
  reason : string;
  seconds : float;
  visited : int;
  attempts : int;
  transitions : int;
  backtracks : int;
  cache_hits : int;
  hints_used : int;
  subtrace_hits : int;
  premise_scopes : int;
  position_hints : int;
  obligations : obligation list;
}

type t = {
  rules : (R.term * R.term) array;
  replay : T.t;
  index : (string * int, int list) Hashtbl.t;
  groups : (int, int) Hashtbl.t;
  hints : R.term -> int list;
  guidance : guidance option;
  cache : (R.term, T.witness list) Hashtbl.t;
  defined : (string * int, unit) Hashtbl.t;
  live : (R.term, bool) Hashtbl.t;
}

let create ~rules ~groups ~hints =
  let replay =
    match T.create rules with Ok t -> t | Error e -> invalid_arg e
  in
  let rules = Array.of_list rules in
  let index = Hashtbl.create 2048 and counts = Hashtbl.create 32768 in
  let covered = Array.make (Array.length rules) false in
  List.iter
    (fun (g : Unravel.rule_origin) ->
      if
        g.rule_count < 1 || g.first_trs_rule < 0
        || g.first_trs_rule + g.rule_count > Array.length rules
      then invalid_arg "invalid producer range";
      for i = g.first_trs_rule to g.first_trs_rule + g.rule_count - 1 do
        if covered.(i) then invalid_arg "overlapping producer ranges";
        covered.(i) <- true
      done;
      Hashtbl.add counts g.first_trs_rule g.rule_count;
      match fst rules.(g.first_trs_rule) with
      | R.Var _ -> assert false
      | R.App (f, args) ->
          let key = (f, List.length args) in
          Hashtbl.replace index key
            (g.first_trs_rule
            :: Option.value (Hashtbl.find_opt index key) ~default:[]))
    groups;
  if Array.exists not covered then
    invalid_arg "producer ranges do not cover exact rules";
  Hashtbl.filter_map_inplace (fun _ ids -> Some (List.rev ids)) index;
  let defined = Hashtbl.create 4096 in
  Array.iter
    (fun (lhs, _) ->
      match lhs with
      | R.App (f, args) -> Hashtbl.replace defined (f, List.length args) ()
      | _ -> ())
    rules;
  {
    rules;
    replay;
    index;
    groups = counts;
    hints;
    guidance = None;
    cache = Hashtbl.create 4096;
    defined;
    live = Hashtbl.create 4096;
  }

let with_guidance t guidance = { t with guidance = Some guidance }

exception Limit of string

let find t ~timeout ~max_states ~start ~accept =
  if (not (Float.is_finite timeout)) || timeout < 0. || max_states < 1 then
    invalid_arg "invalid guided budget";
  if R.vars_of_term start <> [] then invalid_arg "guided start must be ground";
  let started = Unix.gettimeofday () in
  let frontier = ref start and frontier_scope = ref None in
  let seen = Hashtbl.create 4096
  and attempts = ref 0
  and transitions = ref 0
  and backtracks = ref 0
  and cache_hits = ref 0
  and position_hints = ref 0
  and subtrace_hits = ref 0
  and premise_scopes = ref 0
  and hints_used = ref 0
  and pending = ref []
  and failed = ref []
  and limited = ref [] in
  let check () =
    if timeout > 0. && Unix.gettimeofday () -. started >= timeout then
      raise (Limit "TIME_LIMIT");
    if Hashtbl.length seen >= max_states then raise (Limit "STATE_LIMIT")
  in
  let visit term scope =
    check ();
    frontier := term;
    frontier_scope := scope;
    Hashtbl.replace seen term ()
  in
  let rec matching env p s =
    check ();
    match (p, s) with
    | R.Var v, _ -> (
        match List.assoc_opt v env with
        | None -> Some ((v, s) :: env)
        | Some old -> if old = s then Some env else None)
    | R.App (f, ps), R.App (g, ss) when f = g && List.length ps = List.length ss
      ->
        List.fold_left2
          (fun env p s -> Option.bind env (fun env -> matching env p s))
          (Some env) ps ss
    | _ -> None
  in
  let apply rid subject =
    check ();
    incr transitions;
    let lhs, rhs = t.rules.(rid) in
    Option.map (fun env -> R.subst env rhs) (matching [] lhs subject)
  in
  let step rid position = { T.rule = rid; position } in
  let rec live subject =
    match Hashtbl.find_opt t.live subject with
    | Some b -> b
    | None ->
        let b =
          match subject with
          | R.Var _ -> false
          | R.App (f, args) ->
              Hashtbl.mem t.defined (f, List.length args)
              || List.exists live args
        in
        Hashtbl.replace t.live subject b;
        b
  in
  let remember start (w : T.witness) =
    let old = Option.value (Hashtbl.find_opt t.cache start) ~default:[] in
    if
      List.length old < 8
      && not (List.exists (fun (x : T.witness) -> x.trace = w.trace) old)
    then Hashtbl.replace t.cache start (old @ [ w ]);
    w
  in
  let singleton term trace = Seq.return { T.term; trace } in
  let rec reach start accept active path skip_zero scope () =
    check ();
    if List.mem start path then Seq.Nil
    else (
      visit start scope;
      let zero =
        if (not skip_zero) && accept start then singleton start []
        else Seq.empty
      in
      let more =
        Seq.flat_map
          (fun (w : T.witness) ->
            let rec scan current rev_prefix = function
              | [] -> Seq.empty
              | s :: rest ->
                  fun () ->
                    check ();
                    let current =
                      match T.replay t.replay ~start:current [ s ] with
                      | Ok term -> term
                      | Error e -> failwith ("constructed invalid path: " ^ e)
                    in
                    visit current scope;
                    incr transitions;
                    let rev_prefix = s :: rev_prefix in
                    let here =
                      if accept current then
                        singleton current (List.rev rev_prefix)
                      else Seq.empty
                    in
                    Seq.append here (scan current rev_prefix rest) ()
            in
            let tail_scope =
              match (t.guidance, w.trace) with
              | Some g, first :: _ -> (
                  let rec at term = function
                    | [] -> Some term
                    | i :: rest -> (
                        match term with
                        | R.App (_, args) ->
                            Option.bind (List.nth_opt args i) (fun child ->
                                at child rest)
                        | _ -> None)
                  in
                  match
                    Option.bind (at start first.T.position) (fun subject ->
                        List.assoc_opt first.rule (g.candidates scope subject))
                  with
                  | Some chosen -> chosen
                  | None -> scope)
              | _ -> scope
            in
            Seq.append (scan start [] w.trace)
              (Seq.map
                 (fun (tail : T.witness) ->
                   { tail with trace = w.trace @ tail.trace })
                 (reach w.term accept active (start :: path) true tail_scope)))
          (reductions start active scope)
      in
      Seq.append zero more ())
  and reductions subject active scope () =
    check ();
    if not (live subject) then Seq.Nil
    else
      let cached =
        Option.value (Hashtbl.find_opt t.cache subject) ~default:[]
      in
      let cached_seq =
        Seq.filter_map
          (fun (w : T.witness) ->
            check ();
            (* A cached macro cannot re-enter an active producer on the same term. *)
            match w.trace with
            | first :: _ when not (List.mem (first.rule, subject) active) -> (
                match T.replay t.replay ~start:subject w.trace with
                | Ok term when term = w.term ->
                    incr cache_hits;
                    Some w
                | _ -> failwith "corrupt internal proof cache")
            | _ -> None)
          (List.to_seq cached)
      in
      let ids =
        match subject with
        | R.Var _ -> []
        | R.App (f, args) ->
            Option.value
              (Hashtbl.find_opt t.index (f, List.length args))
              ~default:[]
      in
      let choices =
        match t.guidance with
        | None -> []
        | Some g -> g.candidates scope subject
      in
      if choices <> [] then incr subtrace_hits;
      let hints = List.map fst choices @ t.hints subject in
      if hints <> [] then incr hints_used;
      let rank rid =
        let rec go n = function
          | [] -> max_int
          | h :: hs -> if h = rid then n else go (n + 1) hs
        in
        go 0 hints
      in
      let ids =
        List.stable_sort (fun a b -> Int.compare (rank a) (rank b)) ids
      in
      let roots =
        Seq.flat_map
          (fun rid ->
            fun () ->
             check ();
             incr attempts;
             if List.mem (rid, subject) active then Seq.Nil
             else
               match apply rid subject with
               | None -> Seq.Nil
               | Some after ->
                   let count = Hashtbl.find t.groups rid in
                   let paths =
                     if count = 1 then singleton after [ step rid [] ]
                     else
                       Seq.map
                         (fun (w : T.witness) ->
                           { w with trace = step rid [] :: w.trace })
                         (chain after (rid + 1) (rid + count)
                            ((rid, subject) :: active) rid
                            (match List.assoc_opt rid choices with
                            | Some c -> c
                            | None -> scope))
                   in
                   Seq.map (remember subject) paths ())
          (List.to_seq ids)
      in
      let children =
        match subject with
        | R.Var _ -> Seq.empty
        | R.App (f, args) ->
            List.mapi
              (fun i arg ->
                Seq.map
                  (fun (w : T.witness) ->
                    {
                      T.term =
                        R.App
                          ( f,
                            List.mapi
                              (fun j a -> if i = j then w.term else a)
                              args );
                      trace =
                        List.map
                          (fun (s : T.step) ->
                            { s with position = i :: s.position })
                          w.trace;
                    })
                  (reductions arg active scope))
              args
            |> List.to_seq |> Seq.concat
      in
      let scheduled =
        match t.guidance with
        | None -> Seq.empty
        | Some g ->
            let rec at term = function
              | [] -> Some term
              | i :: rest -> (
                  match term with
                  | R.App (_, args) ->
                      Option.bind (List.nth_opt args i) (fun t -> at t rest)
                  | _ -> None)
            in
            let rec replace term path value =
              match (term, path) with
              | _, [] -> value
              | R.App (f, args), i :: rest ->
                  R.App
                    ( f,
                      List.mapi
                        (fun j t -> if i = j then replace t rest value else t)
                        args )
              | _ -> invalid_arg "invalid scheduled position"
            in
            Seq.flat_map
              (fun (position, call) ->
                fun () ->
                 check ();
                 if position = [] then Seq.Nil
                 else
                   match at subject position with
                   | None -> Seq.Nil
                   | Some sub ->
                       incr position_hints;
                       Seq.map
                         (fun (w : T.witness) ->
                           {
                             T.term = replace subject position w.term;
                             trace =
                               List.map
                                 (fun (s : T.step) ->
                                   { s with position = position @ s.position })
                                 w.trace;
                           })
                         (reductions sub active (Some call))
                         ())
              (List.to_seq (g.positions scope subject))
      in
      let uncached =
        if hints = [] || (t.guidance <> None && choices = []) then
          Seq.append children roots
        else Seq.append roots children
      in
      Seq.append cached_seq
        (Seq.filter
           (fun (w : T.witness) ->
             not
               (List.exists
                  (fun (old : T.witness) -> old.trace = w.trace)
                  cached))
           (Seq.append scheduled uncached))
        ()
  and chain helper consumer last active producer scope () =
    check ();
    match (helper, fst t.rules.(consumer)) with
    | R.App (h, subject :: carried), R.App (_, pattern :: _) ->
        let wrap s = R.App (h, s :: carried) in
        let accepts s =
          Option.is_some (matching [] (fst t.rules.(consumer)) (wrap s))
        in
        let condition_scope =
          match t.guidance with
          | None -> scope
          | Some g -> g.condition scope ~producer ~consumer
        in
        if condition_scope <> scope then incr premise_scopes;
        let obligation =
          {
            scope = condition_scope;
            producer;
            consumer;
            helper;
            subject;
            pattern;
          }
        in
        let paths = reach subject accepts active [] false condition_scope in
        let succeeded = ref false in
        let guarded seq () =
          pending := obligation :: !pending;
          match seq () with
          | next ->
              pending := List.tl !pending;
              next
          | exception (Limit _ as e) ->
              if !limited = [] then limited := List.rev !pending;
              pending := List.tl !pending;
              raise e
          | exception e ->
              pending := List.tl !pending;
              raise e
        in
        let paths =
          Seq.flat_map
            (fun (w : T.witness) ->
              match apply consumer (wrap w.term) with
              | None -> failwith "consumer changed after successful match"
              | Some after ->
                  let prefix =
                    List.map
                      (fun (s : T.step) ->
                        { s with position = 0 :: s.position })
                      w.trace
                    @ [ step consumer [] ]
                  in
                  if consumer + 1 = last then (
                    succeeded := true;
                    singleton after prefix)
                  else
                    Seq.map
                      (fun (tail : T.witness) ->
                        succeeded := true;
                        { tail with trace = prefix @ tail.trace })
                      (chain after (consumer + 1) last active producer scope))
            paths
        in
        let rec finished seq () =
          match guarded seq () with
          | Seq.Nil ->
              if not !succeeded then (
                incr backtracks;
                if List.length !failed < 32 then failed := obligation :: !failed);
              Seq.Nil
          | Seq.Cons (w, rest) -> Seq.Cons (w, finished rest)
        in
        finished paths ()
    | _ -> failwith "invalid unraveling consumer shape"
  in
  let witness, reason =
    try
      match reach start accept [] [] false None () with
      | Seq.Nil -> (None, "UNRESOLVED")
      | Seq.Cons (w, _) -> (Some w, "WITNESS_FOUND")
    with Limit reason -> (None, reason)
  in
  {
    witness;
    frontier = !frontier;
    frontier_scope = !frontier_scope;
    reason;
    seconds = Unix.gettimeofday () -. started;
    visited = Hashtbl.length seen;
    attempts = !attempts;
    transitions = !transitions;
    backtracks = !backtracks;
    cache_hits = !cache_hits;
    hints_used = !hints_used;
    subtrace_hits = !subtrace_hits;
    premise_scopes = !premise_scopes;
    position_hints = !position_hints;
    obligations = (if !limited <> [] then !limited else List.rev !failed);
  }

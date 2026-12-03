(* Source paths carried through occurrence recipes. Missing composite origins
   remain empty; the caller falls back to the enclosing successful subtrace. *)
module P = Rewrite.Provenance
module R = Rewrite.Rewrite_system

type route = { paths : string list list; stages : string list; missing : bool }

let unknown = { paths = []; stages = []; missing = true }
let unique xs = List.sort_uniq compare xs

let merge a b =
  {
    paths = unique (a.paths @ b.paths);
    stages = unique (a.stages @ b.stages);
    missing = a.missing || b.missing;
  }

let rec contains needle t =
  needle = t
  ||
  match t with
  | R.Var _ -> false
  | R.App (_, ts) -> List.exists (contains needle) ts

let create (journal : P.journal) =
  let memo = Hashtbl.create 32768 in
  let rec routes id =
    match Hashtbl.find_opt memo id with
    | Some rs -> rs
    | None ->
        let n = journal.nodes.(id) in
        let rule = n.rule in
        let parents =
          List.filter (fun i -> journal.nodes.(i).rule <> None) n.parents
        in
        let parent =
          match List.rev parents with
          | last :: _ when journal.nodes.(last).rule == rule -> Some last
          | _ -> List.nth_opt parents 0
        in
        (* Option blocks differ even when the contained rule is shared. *)
        let parent =
          match (rule, List.rev parents) with
          | Some r, last :: _
            when match journal.nodes.(last).rule with
                 | Some p -> r == p
                 | _ -> false ->
              Some last
          | _ -> parent
        in
        let old = Option.fold ~none:[||] ~some:routes parent in
        let before = Option.bind parent (fun i -> journal.nodes.(i).rule) in
        let get i =
          if i >= 0 && i < Array.length old then old.(i) else unknown
        in
        let rs =
          match rule with
          | None -> [||]
          | Some r ->
              Array.of_list
                (List.mapi
                   (fun i cond ->
                     match before with
                     | Some p when p.conds = r.conds -> get i
                     | Some p
                       when List.length p.conds = List.length r.conds
                            && List.for_all2
                                 (fun (a, b) (c, d) ->
                                   (a = c && b = d) || (a = d && b = c))
                                 p.conds r.conds ->
                         get i
                     | Some p -> (
                         let matches =
                           List.mapi (fun i c -> (i, c)) p.conds
                           |> List.filter (fun (_, c) -> c = cond)
                         in
                         match matches with [ (i, _) ] -> get i | _ -> unknown)
                     | None when n.stage = "To_ctrs.helper" ->
                         let paths =
                           P.sources journal id
                           |> List.map (fun (s : P.source) -> s.path)
                           |> unique
                         in
                         { paths; stages = [ n.stage ]; missing = paths = [] }
                     | None -> unknown)
                   r.conds)
        in
        let set i route =
          if i >= 0 && i < Array.length rs then rs.(i) <- route
        in
        let edits =
          List.filter
            (fun (tag, _, _) ->
              tag = "condition-edit" || tag = "condition-insert")
            n.recipes
        in
        (if edits <> [] then
           let rec splice i remove repl = function
             | xs when i = 0 -> repl @ if remove then List.tl xs else xs
             | x :: xs -> x :: splice (i - 1) remove repl xs
             | [] -> []
           in
           let mapped =
             List.fold_left
               (fun mapped -> function
                 | ( "condition-edit",
                     "condition" :: i :: "replacement-count" :: count :: _,
                     _ ) ->
                     let i = int_of_string i and count = int_of_string count in
                     let original =
                       Option.value (List.nth_opt mapped i) ~default:unknown
                     in
                     splice i true (List.init count (fun _ -> original)) mapped
                 | "condition-insert", "condition" :: i :: _, _ ->
                     splice (int_of_string i) false [ unknown ] mapped
                 | _ -> mapped)
               (Array.to_list old) edits
           in
           if List.length mapped = Array.length rs then List.iteri set mapped);
        List.iter
          (function
            | "source-condition", path, _ ->
                let rec split acc = function
                  | "local" :: _ :: "retained" :: slots -> (List.rev acc, slots)
                  | x :: xs -> split (x :: acc) xs
                  | [] -> ([], [])
                in
                let path, slots = split [] path in
                List.iter
                  (fun i ->
                    set (int_of_string i)
                      {
                        paths = [ path ];
                        stages = [ n.stage ];
                        missing = false;
                      })
                  slots
            | "rebound", [ "condition"; i ], _ ->
                set (int_of_string i) (get (int_of_string i))
            | "condition-order", order, _ | "kept-conditions", order, _ ->
                List.iteri (fun i old -> set i (get (int_of_string old))) order
            | "condition-map", "old" :: i :: "new" :: slots, _ ->
                List.iter
                  (fun slot -> set (int_of_string slot) (get (int_of_string i)))
                  slots
            | "fold", [ "condition"; index; "variable"; _ ], [ replacement ] ->
                let index = int_of_string index in
                let retained =
                  Array.to_list old
                  |> List.mapi (fun i r -> (i, r))
                  |> List.filter (fun (i, _) -> i <> index)
                  |> List.map snd
                in
                let guard = Array.length rs - List.length retained in
                if guard = 0 || guard = 1 then (
                  if guard = 1 then set 0 (get index);
                  List.iteri (fun i r -> set (i + guard) r) retained;
                  Option.iter
                    (fun r ->
                      List.iteri
                        (fun i (l, r) ->
                          if contains replacement l || contains replacement r
                          then set i (merge rs.(i) (get index)))
                        r.R.conds)
                    rule)
            | "state-hoist", path, terms ->
                let route =
                  match path with
                  | "condition" :: i :: _ -> get (int_of_string i)
                  | "rhs" :: _ -> { unknown with paths = [ [ "body" ] ] }
                  | _ -> unknown
                in
                let pair =
                  match List.rev terms with
                  | r :: l :: _ -> Some (l, r)
                  | _ -> None
                in
                Option.iter
                  (fun r ->
                    List.iteri
                      (fun i c -> if Some c = pair then set i route)
                      r.R.conds)
                  rule
            | "unmapped-condition-origin", "condition" :: i :: _, _ ->
                set (int_of_string i) unknown
            | _ -> ())
          n.recipes;
        Array.iteri
          (fun i r ->
            rs.(i) <- { r with stages = unique (n.stage :: r.stages) })
          rs;
        Hashtbl.add memo id rs;
        rs
  in
  routes

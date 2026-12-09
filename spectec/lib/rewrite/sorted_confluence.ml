module R = Rewrite_system
module MS = Maude_sorts

type export = { ari : string; rules : R.rule list; injection_rules : int }

exception Unsupported of string

let reject message = raise (Unsupported message)

let all_terms (r : R.rule) =
  r.lhs :: r.rhs :: List.concat_map (fun (a, b) -> [ a; b ]) r.conds

let rec symbol_arities = function
  | R.Var _ -> []
  | R.App (f, args) ->
      (f, List.length args) :: List.concat_map symbol_arities args

let source_symbols sys =
  List.sort_uniq compare
    (List.concat_map
       (fun r -> List.concat_map symbol_arities (all_terms r))
       sys.R.rules)

let subsort_relation sorts edges =
  let next = Hashtbl.create (List.length sorts) in
  List.iter
    (fun (a, b) ->
      Hashtbl.replace next a
        (b :: Option.value (Hashtbl.find_opt next a) ~default:[]))
    edges;
  let closure = Hashtbl.create (List.length sorts * 8) in
  List.iter
    (fun origin ->
      let rec visit s =
        if not (Hashtbl.mem closure (origin, s)) then (
          Hashtbl.add closure (origin, s) ();
          List.iter visit (Option.value (Hashtbl.find_opt next s) ~default:[]))
      in
      visit origin)
    sorts;
  fun a b -> Hashtbl.mem closure (a, b)

let choose_prefix symbols =
  let rec choose i =
    let prefix = "__sort_inj_" ^ string_of_int i ^ "_" in
    if List.exists (fun (s, _) -> String.starts_with ~prefix s) symbols then
      choose (i + 1)
    else prefix
  in
  choose 0

let serialize ~decls rules =
  let syms =
    List.sort_uniq compare (decls @ source_symbols (R.of_rules rules))
  in
  let names =
    List.mapi (fun i (sym, arity) -> ((sym, arity), "f" ^ string_of_int i)) syms
  in
  let vars =
    List.sort_uniq String.compare (List.concat_map R.vars_of_rule rules)
    |> List.mapi (fun i v -> (v, "v" ^ string_of_int i))
  in
  let rec term = function
    | R.Var v -> List.assoc v vars
    | R.App (sym, args) ->
        let name = List.assoc (sym, List.length args) names in
        if args = [] then name
        else "(" ^ name ^ " " ^ String.concat " " (List.map term args) ^ ")"
  in
  let line (r : R.rule) =
    "(rule " ^ term r.lhs ^ " " ^ term r.rhs
    ^ String.concat ""
        (List.map (fun (a, b) -> " (= " ^ term a ^ " " ^ term b ^ ")") r.conds)
    ^ ")\n"
  in
  "(format CTRS join)\n"
  ^ String.concat ""
      (List.map
         (fun ((_, arity), name) ->
           "(fun " ^ name ^ " " ^ string_of_int arity ^ ")\n")
         names)
  ^ String.concat "" (List.map line rules)

let encode ~max_rules ~signatures ~edges ~var_sorts (sys : R.t) =
  try
    if max_rules <= 0 then reject "max_rules must be positive";
    if List.length sys.rules > max_rules then
      reject
        (Printf.sprintf "source has %d rules, limit %d" (List.length sys.rules)
           max_rules);
    let source = source_symbols sys in
    let declarations =
      Hashtbl.to_seq signatures |> List.of_seq
      |> List.map (fun (sym, (args, _)) -> (sym, List.length args))
    in
    List.iter
      (fun (f, arity) ->
        match Hashtbl.find_opt signatures f with
        | Some (args, _) when List.length args = arity -> ()
        | Some (args, _) ->
            reject
              (Printf.sprintf
                 "symbol %s: arity %d, recovered signature arity %d" f arity
                 (List.length args))
        | None -> reject (Printf.sprintf "symbol %s: no recovered signature" f))
      source;
    let source_names = List.map fst declarations in
    if
      List.length source_names
      <> List.length (List.sort_uniq String.compare source_names)
    then reject "overloaded source symbol";
    let used_sorts =
      MS.val_sort
      :: (List.concat_map
            (fun (f, arity) ->
              let args, res = MS.signature signatures f arity in
              res :: args)
            declarations
         @ List.concat_map (fun r -> List.map snd (var_sorts r)) sys.rules)
      |> List.sort_uniq String.compare
    in
    let sorts =
      List.sort_uniq String.compare
        (used_sorts @ List.concat_map (fun (a, b) -> [ a; b ]) edges)
    in
    let edges =
      List.sort_uniq compare (edges @ List.map (fun s -> (s, MS.val_sort)) sorts)
      |> List.filter (fun (a, b) -> a <> b)
    in
    let sub = subsort_relation sorts edges in
    List.iter
      (fun (a, b) ->
        if sub b a then reject (Printf.sprintf "subsort cycle: %s < %s" a b))
      edges;
    let pairs =
      List.concat_map
        (fun a ->
          List.filter_map
            (fun b -> if a <> b && sub a b then Some (a, b) else None)
            sorts)
        sorts
    in
    if List.length pairs > max_rules * 20 then
      reject
        (Printf.sprintf "injection signature has %d pairs, limit %d"
           (List.length pairs) (max_rules * 20));
    let prefix = choose_prefix declarations in
    let inj a b =
      if a = b then reject "identity injection requested";
      prefix
      ^ string_of_int (List.find_index (fun x -> x = (a, b)) pairs |> Option.get)
    in
    let wrap a b t =
      if a = b then t
      else if sub a b then R.App (inj a b, [ t ])
      else
        reject
          (Printf.sprintf
             "sort %s is not below %s (Maude kind-level term requires a \
              kind-complete translation)"
             a b)
    in
    let signature f arity =
      match Hashtbl.find_opt signatures f with
      | Some (args, _) when List.length args = arity ->
          MS.signature signatures f arity
      | _ -> reject (Printf.sprintf "missing signature for %s/%d" f arity)
    in
    (* In this fragment every erased target term is a source [Val] term:
       source operators accept [Val] at every argument, and no source rule
       asks for a narrower variable. Thus even an arbitrary substitution for
       a condition-only variable (including malformed injection wrappers)
       erases to a well-sorted source substitution. Rewriting and JOIN
       witnesses reflect by induction on their finite derivations; injection
       composition erases to identity. Check the WHOLE declared signature,
       since an extra variable may contain a symbol unused by the slice. *)
    let erasure_total =
      Hashtbl.fold
        (fun _ (args, _) ok -> ok && List.for_all (( = ) MS.val_sort) args)
        signatures true
      && List.for_all
           (fun r ->
             List.for_all (fun (_, sort) -> sort = MS.val_sort) (var_sorts r))
           sys.rules
    in
    let encode_rule (r : R.rule) =
      let fail message = reject message in
      if r.owise then fail "owise attribute is unsupported";
      let lhs_vars = R.dedup_stable (R.vars_of_term r.lhs) in
      let declared = var_sorts r in
      List.iter
        (fun v ->
          if not (List.mem_assoc v declared) then fail ("missing sort for " ^ v))
        (R.dedup_stable (R.vars_of_rule r));
      let extras =
        List.filter (fun (v, _) -> not (List.mem v lhs_vars)) declared
      in
      List.iter
        (fun (v, sort) ->
          let count =
            List.fold_left
              (fun n (a, b) -> n + R.count_var v a + R.count_var v b)
              0 r.conds
          in
          let safe =
            erasure_total
            || R.count_var v r.rhs = 0
               && count = 1
               && List.exists
                    (fun (a, b) ->
                      match (a, b) with
                      | R.Var x, t when x = v ->
                          let inferred = function
                            | R.Var w -> List.assoc w declared
                            | R.App (f, args) ->
                                snd (signature f (List.length args))
                          in
                          sub (inferred t) sort
                          && List.for_all
                               (fun w -> List.mem w lhs_vars)
                               (R.vars_of_term t)
                      | t, R.Var x when x = v ->
                          let inferred = function
                            | R.Var w -> List.assoc w declared
                            | R.App (f, args) ->
                                snd (signature f (List.length args))
                          in
                          sub (inferred t) sort
                          && List.for_all
                               (fun w -> List.mem w lhs_vars)
                               (R.vars_of_term t)
                      | _ -> false)
                    r.conds
          in
          if not safe then
            fail ("condition-only variable " ^ v ^ " can escape its sort"))
        extras;
      let lhs_choices =
        List.map
          (fun v ->
            let bound = List.assoc v declared in
            let choices = List.filter (fun s -> sub s bound) sorts in
            (v, choices))
          lhs_vars
      in
      let rec specialize env = function
        | [] -> [ env ]
        | (v, choices) :: rest ->
            let suffixes = specialize env rest in
            if List.length choices * List.length suffixes > max_rules then
              fail
                (Printf.sprintf "variable specialization exceeds %d rules"
                   max_rules);
            List.concat_map
              (fun s -> List.map (fun env -> (v, s) :: env) suffixes)
              choices
      in
      let substitutions = specialize extras lhs_choices in
      List.map
        (fun env ->
          let sort v = List.assoc v env in
          let rec term expected = function
            | R.Var v -> wrap (sort v) expected (R.Var v)
            | R.App (f, xs) ->
                let args, result = signature f (List.length xs) in
                let encoded = R.App (f, List.map2 term args xs) in
                wrap result expected encoded
          in
          let head_sort =
            match r.lhs with
            | R.Var _ -> fail "variable left-hand side"
            | R.App (f, args) -> snd (signature f (List.length args))
          in
          let lhs = term head_sort r.lhs in
          let rhs = term head_sort r.rhs in
          let conds =
            List.map
              (fun (a, b) -> (term MS.val_sort a, term MS.val_sort b))
              r.conds
          in
          { R.lhs; rhs; conds; owise = false })
        substitutions
    in
    let encoded_rev, encoded_count =
      List.fold_left
        (fun (acc, count) r ->
          let clones =
            try encode_rule r
            with Unsupported message ->
              reject (R.string_of_rule r ^ ": " ^ message)
          in
          let count = count + List.length clones in
          if count > max_rules then
            reject
              (Printf.sprintf "specialization %d rules exceeds limit %d" count
                 max_rules);
          (List.rev_append clones acc, count))
        ([], 0) sys.rules
    in
    let encoded = List.rev encoded_rev in
    let composition_count =
      List.fold_left
        (fun total b ->
          let below =
            List.length (List.filter (fun a -> a <> b && sub a b) sorts)
          in
          let above =
            List.length (List.filter (fun c -> c <> b && sub b c) sorts)
          in
          total + (below * above))
        0 sorts
    in
    if encoded_count + composition_count > max_rules then
      reject
        (Printf.sprintf "expansion %d rules exceeds limit %d"
           (encoded_count + composition_count)
           max_rules);
    let composition =
      List.concat_map
        (fun a ->
          List.concat_map
            (fun b ->
              List.filter_map
                (fun c ->
                  if a <> b && b <> c && sub a b && sub b c then
                    Some
                      ( R.App (inj b c, [ R.App (inj a b, [ R.Var "__x" ]) ]),
                        R.App (inj a c, [ R.Var "__x" ]) )
                  else None)
                sorts)
            sorts)
        sorts
      |> List.map (fun (lhs, rhs) -> { R.lhs; rhs; conds = []; owise = false })
    in
    let rules = encoded @ composition in
    if List.length rules > max_rules then
      reject
        (Printf.sprintf "expansion %d rules exceeds limit %d"
           (List.length rules) max_rules);
    let ari = serialize ~decls:declarations rules in
    Ok { ari; rules; injection_rules = List.length composition }
  with Unsupported message -> Error message

let of_system ?(max_rules = 10000) ?sig_rules orig sys =
  let view = Sorted_view.of_system ?sig_rules orig sys in
  match
    List.find_opt
      (fun edge -> not (List.mem edge view.emitted_subsorts))
      view.global_subsorts
  with
  | Some (lower, upper) ->
      Error
        (Printf.sprintf
           "slice omits global subsort %s < %s; cannot preserve the full \
            analysis signature with the legacy slice ordering"
           lower upper)
  | None ->
      let signatures = Hashtbl.copy view.signatures in
      (* The analysis emitter itself falls back to [Val -> Val] for this
         ruleless guard. Preserve that exact declaration; other missing symbols
         remain errors, since a silent generic fallback could change matching. *)
      if not (Hashtbl.mem signatures "isStuckHead") then
        Hashtbl.add signatures "isStuckHead" ([ MS.val_sort ], MS.val_sort);
      encode ~max_rules ~signatures ~edges:view.emitted_subsorts
        ~var_sorts:view.var_sorts sys

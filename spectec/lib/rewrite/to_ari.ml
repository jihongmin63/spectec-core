module R = Rewrite_system

(* Separate prefixes make symbol and variable namespaces disjoint. Hex encoding
   is injective even for names outside the TPDB identifier alphabet. *)
let identifier prefix name =
  let b = Buffer.create ((String.length name * 2) + 2) in
  Buffer.add_string b prefix;
  String.iter (fun c -> Printf.bprintf b "%02x" (Char.code c)) name;
  Buffer.contents b

let of_unraveled (u : Unravel.unraveled) :
    (string * Unravel.stats, string) result =
  let exception Invalid of string in
  try
    let arities = Hashtbl.create 256 in
    let variables = Hashtbl.create 256 in
    let rec visit = function
      | R.Var v -> Hashtbl.replace variables v ()
      | R.App (f, args) ->
          let arity = List.length args in
          if arity > 254 then
            raise
              (Invalid
                 (Printf.sprintf
                    "UNSUPPORTED: ARI symbol %s has arity %d (>254)" f arity));
          (match Hashtbl.find_opt arities f with
          | Some n when n <> arity ->
              raise
                (Invalid
                   (Printf.sprintf "ARI inconsistent arity for %s: %d and %d" f
                      n arity))
          | _ -> Hashtbl.replace arities f arity);
          List.iter visit args
    in
    List.iter
      (fun (lhs, rhs) ->
        (match lhs with
        | R.Var _ -> raise (Invalid "ARI variable left-hand side")
        | _ -> ());
        let left = R.vars_of_term lhs in
        List.iter
          (fun v ->
            if not (List.mem v left) then
              raise (Invalid ("ARI unbound right-hand variable: " ^ v)))
          (R.vars_of_term rhs);
        visit lhs;
        visit rhs)
      u.unconditional;
    let rec term = function
      | R.Var v -> identifier "v_" v
      | R.App (f, []) -> identifier "f_" f
      | R.App (f, args) ->
          "("
          ^ String.concat " " (identifier "f_" f :: List.map term args)
          ^ ")"
    in
    let b = Buffer.create 4096 in
    Buffer.add_string b "(format TRS)\n";
    Hashtbl.fold (fun f n acc -> (f, n) :: acc) arities []
    |> List.sort compare
    |> List.iter (fun (f, n) ->
           Printf.bprintf b "(fun %s %d)\n" (identifier "f_" f) n);
    List.iter
      (fun (lhs, rhs) ->
        Printf.bprintf b "(rule %s %s)\n" (term lhs) (term rhs))
      u.unconditional;
    Ok
      ( Buffer.contents b,
        {
          Unravel.eqs = 0;
          rules = List.length u.unconditional;
          chain_steps = u.steps;
          vars = Hashtbl.length variables;
          owise = u.dropped_owise;
        } )
  with Invalid msg -> Error msg

let of_system (system : R.t) =
  match Unravel.unconditional_rules system with
  | Error msg -> Error msg
  | Ok u -> (
      match of_unraveled u with
      | Error msg -> Error msg
      | Ok (text, stats) ->
          Ok (text, { stats with Unravel.eqs = List.length system.rules }))

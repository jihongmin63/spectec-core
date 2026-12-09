module R = Rewrite_system
module T = Ctrs_term

type t = { system : R.t; additions : R.rule list }

let prepare ~spec system =
  let view = To_mfe.analysis_signature spec system in
  let additions =
    view.operators
    |> List.filter_map (fun (symbol, (args, _), ctor) ->
           if ctor then Some (symbol, List.length args) else None)
    |> List.sort_uniq compare
    |> List.map (fun (symbol, arity) ->
           let args =
             List.init arity (fun i -> T.var_t ("stuck_arg" ^ string_of_int i))
           in
           T.rule (T.app_t "isStuckHead" [ T.app_t symbol args ]) T.false_t)
  in
  let existing =
    List.filter (fun r -> R.defined_head r = Some "isStuckHead") system.R.rules
  in
  if List.exists (fun r -> not (List.mem r additions)) existing then
    invalid_arg "Confluence_surface.prepare: conflicting isStuckHead definition";
  let missing = List.filter (fun r -> not (List.mem r existing)) additions in
  { system = R.of_rules (system.rules @ missing); additions }

let normalize t ~strategy slice =
  let normalized = Crc_surface.crc_normalize ~strategy slice in
  if
    List.exists
      (fun r -> List.mem "isStuckHead" (R.refs_of_rule r))
      normalized.R.rules
  then
    let existing =
      List.filter
        (fun r -> R.defined_head r = Some "isStuckHead")
        normalized.rules
    in
    R.of_rules
      (normalized.rules
      @ List.filter (fun r -> not (List.mem r existing)) t.additions)
  else normalized

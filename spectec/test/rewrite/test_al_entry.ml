open Common.Annotated
module Al = Lang.Al
module Il = Lang.Il
module R = Rewrite.Rewrite_system

let unwrap = function
  | Ok value -> value
  | Error _ -> failwith "spec load failed"

let check message condition = if not condition then failwith message

let map_clause f (spec : Al.spec) : Al.spec =
  List.map
    (fun (def : Al.def) ->
      match def.it with
      | Al.DecD d ->
          { def with it = Al.DecD { d with clauses = List.map f d.clauses } }
      | _ -> def)
    spec

let choose_rule target spec =
  let compiled = Rewrite.compile ~target spec in
  match
    List.filter
      (fun (rule : R.rule) ->
        match rule.lhs with R.App ("$choose", _) -> true | _ -> false)
      compiled.system.rules
  with
  | [ rule ] -> rule
  | _ -> failwith "expected one $choose rule"

let () =
  let el =
    Spectec.parse_spec_source
      {
        filename = "<al-entry>";
        contents =
          "dec $choose(bool) : bool\ndef $choose(bool) = false\n  -- if bool\n";
      }
    |> unwrap
  in
  let al : Al.spec = Spectec.elaborate_and_algorithmize el |> unwrap in
  let body_changed =
    map_clause
      (fun (clause : Al.clause) ->
        let body = { clause.it.body with it = Il.Expression.BoolE true } in
        { clause with it = { clause.it with body } })
      al
  in
  List.iter
    (fun target ->
      let original = choose_rule target al in
      let changed = choose_rule target body_changed in
      check "AL output edits must reach the CTRS" (original.rhs <> changed.rhs);
      check "an output edit must preserve the rule's head and conditions"
        (original.lhs = changed.lhs && original.conds = changed.conds))
    [ Rewrite.Analysis; Rewrite.Execution ];
  let condition_changed =
    map_clause
      (fun (clause : Al.clause) ->
        let prems =
          List.map
            (fun (prem : Al.prem) ->
              match prem.it with
              | Al.IfPr p ->
                  {
                    prem with
                    it =
                      Al.IfPr
                        {
                          p with
                          cond = { p.cond with it = Il.Expression.BoolE false };
                        };
                  }
              | _ -> prem)
            clause.it.prems
        in
        { clause with it = { clause.it with prems } })
      al
  in
  let original = choose_rule Rewrite.Execution al in
  let changed = choose_rule Rewrite.Execution condition_changed in
  check "AL condition edits must reach the CTRS"
    (original.conds <> changed.conds);
  check "a condition edit must preserve the rule's head and output"
    (original.lhs = changed.lhs && original.rhs = changed.rhs);
  check "the AL false guard must remain an evaluated false-to-true condition"
    (changed.conds
    = [
        ( R.App ("bool", [ R.App ("false", []) ]),
          R.App ("bool", [ R.App ("true", []) ]) );
      ]);
  let binding_added =
    map_clause
      (fun (clause : Al.clause) ->
        let body =
          { clause.it.body with it = Il.Expression.VarE ("result" $ clause.at) }
        in
        let value = { body with it = Il.Expression.BoolE true } in
        let binder =
          Al.LetPr (body, value) $$ (clause.at, Some Al.Synthesized)
        in
        { clause with it = { clause.it with body; prems = [ binder ] } })
      al
  in
  let bound = choose_rule Rewrite.Execution binding_added in
  check "an AL-only LetPr must bind the output through a matching condition"
    (bound.rhs = R.Var "result"
    && bound.conds
       = [ (R.App ("bool", [ R.App ("true", []) ]), R.Var "result") ]);
  print_endline "test_al_entry: all tests passed"

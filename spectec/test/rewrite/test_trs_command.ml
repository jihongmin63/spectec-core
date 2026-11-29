module R = Rewrite.Rewrite_system
module C = Rewrite_cli.Trs_command

let app f args = R.App (f, args)
let const f = app f []
let check msg b = if not b then failwith msg
let ok = function Ok x -> x | Error _ -> failwith "fixture failed"

let il =
  Spectec.parse_spec_source
    {
      filename = "<trs-command>";
      contents =
        {|
relation Answer : nat |- nat
  hint(input %0)
rule Answer : nat |- 1
|};
    }
  |> ok |> Spectec.elaborate_and_algorithmize |> ok

let base = Rewrite.compile ~target:Rewrite.Analysis il
let n = Lang.Il.Value.nat Bigint.one
let start = app "Answer" [ const "bzero" ]
let lhs = app "Answer" [ R.Var "x" ]
let rule rhs = { R.lhs; rhs; conds = []; owise = false }

let run ?(max_states = 30) rules expected =
  let compiled = { base with Rewrite.system = R.of_rules rules } in
  C.run (C.create compiled) ~timeout:0. ~max_states ~trace_dir:None
    ~rel:(Some "Answer") ~expected start

let summary text =
  String.split_on_char '\n' text
  |> List.find (String.starts_with ~prefix:"trs-summary\t")
  |> String.split_on_char '\t'

let () =
  let text, code = run [ rule (const "bone") ] (Some (Ok [ n ])) in
  check "complete match exits zero"
    (code = 0 && List.nth (summary text) 2 = "true");
  let text, code =
    run [ rule (const "bone"); rule (const "bzero") ] (Some (Ok [ n ]))
  in
  check "match and different independently retained"
    (code = 1
    && List.nth (summary text) 2 = "true"
    && List.nth (summary text) 3 = "true");
  let text, code = run [ rule (const "unknown") ] (Some (Ok [ n ])) in
  check "decode errors fail" (code = 1 && List.nth (summary text) 6 = "1");
  let text, code =
    run [ rule (const "bone") ] (Some (Error "interpreter failed"))
  in
  check "interpreter errors fail independently"
    (code = 1
    && List.nth (summary text) 7 = "ERROR"
    && List.nth (summary text) 4 = "1");
  let loop =
    {
      R.lhs = const "loop";
      rhs = app "g" [ const "loop" ];
      conds = [];
      owise = false;
    }
  in
  let text, code =
    run ~max_states:7
      [ rule (const "bone"); rule (const "loop"); loop ]
      (Some (Ok [ n ]))
  in
  check "found match with incomplete search exits three"
    (code = 3
    && List.nth (summary text) 2 = "true"
    && List.nth (summary text) 1 = "STATE_LIMIT");
  let text, code =
    run ~max_states:7
      [ rule (const "bzero"); rule (const "loop"); loop ]
      (Some (Ok [ n ]))
  in
  check "observed difference outranks incomplete search"
    (code = 1 && List.nth (summary text) 3 = "true");
  let bad =
    { (rule (const "bzero")) with R.conds = [ (const "false", const "true") ] }
  in
  let text, code = run [ bad; rule (const "bone") ] (Some (Ok [ n ])) in
  check "failed helper beside successful result is allowed"
    (code = 0 && List.nth (summary text) 5 = "1");
  let text, code = run [ bad ] (Some (Ok [ n ])) in
  check "complete no result fails" (code = 1 && List.nth (summary text) 4 = "0");
  print_endline "test_trs_command: all tests passed"

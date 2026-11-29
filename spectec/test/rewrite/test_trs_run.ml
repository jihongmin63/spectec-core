module R = Rewrite.Rewrite_system
module T = Rewrite.Trs_run

let app f xs = R.App (f, xs)
let a = app "a" []
let b = app "b" []
let x = R.Var "x"
let check msg yes = if not yes then failwith msg
let ok = function Ok x -> x | Error msg -> failwith msg
let runner rules = T.create rules |> ok

let search ?(max_states = 100) ?(timeout = 0.) rules start =
  T.search ~max_states ~timeout (runner rules) ~start

let terms r = List.map (fun (w : T.witness) -> w.term) r.T.normal_forms

let () =
  let r = runner [ (app "same" [ x; x ], a); (app "same" [ x ], b) ] in
  check "repeated variable must agree" (T.steps r (app "same" [ a; b ]) = []);
  check "matching repetition"
    (List.map snd (T.steps r (app "same" [ a; a ])) = [ a ]);
  check "arity overload" (List.map snd (T.steps r (app "same" [ a ])) = [ b ]);
  check "substitution"
    (List.map snd (T.steps (runner [ (app "id" [ x ], x) ]) (app "id" [ b ]))
    = [ b ]);
  check "unbound rhs rejected" (Result.is_error (T.create [ (a, x) ]));
  let f = app "f" [] in
  let rules =
    [
      (f, app "u_1" [ app "false" [] ]); (f, a); (app "u_1" [ app "true" [] ], b);
    ]
  in
  let result = search rules f in
  check "failed condition branch does not mask success"
    (List.mem a (terms result));
  check "failed branch retained as normal form"
    (List.mem (app "u_1" [ app "false" [] ]) (terms result));
  check "finite graph exhausted" (result.completion = T.Complete);
  let result = search [ (f, a); (f, b) ] f in
  check "both different normal forms found" (terms result = [ a; b ]);
  let rules = [ (app "f" [ x ], a); (b, app "c" []) ] in
  let start = app "f" [ b ] in
  let engine = runner rules in
  check "all positions"
    (List.map (fun (s, _) -> s.T.position) (T.steps engine start)
    = [ []; [ 0 ] ]);
  let result = T.search ~max_states:100 ~timeout:0. engine ~start in
  List.iter
    (fun (w : T.witness) ->
      check "trace replays" (T.replay engine ~start w.trace = Ok w.term))
    result.normal_forms;
  check "invalid trace rejected"
    (Result.is_error (T.replay engine ~start [ { T.rule = 1; position = [] } ]));
  let cycle = search [ (a, b); (b, a) ] a in
  check "cycle dedup exhausts reachable graph"
    (cycle.completion = T.Complete && cycle.visited = 2 && terms cycle = []);
  let grow = [ (a, app "g" [ a ]) ] in
  let limited = search ~max_states:4 grow a in
  check "state budget including start"
    (limited.completion = T.State_limit && limited.visited = 4);
  let timed = search ~timeout:1e-9 grow a in
  check "time budget" (timed.completion = T.Time_limit);
  let partial =
    search ~max_states:5 [ (f, a); (f, app "g" [ b ]); (b, app "g" [ b ]) ] f
  in
  check "a match does not claim completion"
    (List.mem a (terms partial) && partial.completion = T.State_limit);
  check "state limit boundary can finish"
    ((search ~max_states:2 [ (a, b) ] a).completion = T.Complete);
  let module Trace = Rewrite.Trs_trace in
  let witness = { T.term = a; trace = [ { T.rule = 0; position = [] } ] } in
  let rules = [ (f, a) ] in
  let doc = Trace.encode ~rules ~start:f witness |> Trace.decode |> ok in
  check "serialized trace replays" (Trace.replay ~rules doc = Ok a);
  check "changed proof rules rejected"
    (Result.is_error (Trace.replay ~rules:[ (f, b) ] doc));
  check "changed final term rejected"
    (Result.is_error
       (Trace.replay ~rules { doc with witness = { witness with term = b } }));
  check "truncated trace rejected"
    (Result.is_error (Trace.decode "TRS-TRACE\t1\tx\nstart\tf\n"));
  check "parse ground term"
    (Trace.parse_term " f(a, g(b)) " = Ok (app "f" [ a; app "g" [ b ] ]));
  check "trailing garbage rejected"
    (Result.is_error (Trace.parse_term "f(a) trailing"));
  let raw_forms =
    search [ (f, app "bzero" []); (f, app "bd0" [ app "bzero" [] ]) ] f
  in
  check "raw distinct states never canonicalized"
    (raw_forms.visited = 3 && List.length raw_forms.normal_forms = 2);
  print_endline "test_trs_run: all tests passed"

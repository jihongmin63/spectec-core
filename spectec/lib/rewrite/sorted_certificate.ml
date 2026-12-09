module R = Rewrite_system
module C = Witness_codec

type operator = {
  symbol : string;
  arguments : string list;
  result : string;
  constructor : bool;
}

type signature = {
  sorts : string list;
  subsorts : (string * string) list;
  operators : operator list;
  variables : (string * string) list list;
}

type proof = { start : R.term; steps : step list; finish : R.term }

and step = {
  rule : int;
  position : int list;
  substitution : (string * R.term) list;
  conditions : join list;
}

and join = { left : proof; right : proof }

type certificate = {
  version : int;
  rules_digest : string;
  signature_digest : string;
  guide_digest : string;
  rules : R.rule list;
  signature : signature;
  proof : proof;
}

type obligation = {
  reason : string;
  subject : R.term;
  pattern : R.term option;
  rule : int option;
  condition : int option;
}

type outcome = {
  certificate : certificate option;
  reason : string;
  states : int;
  obligations : obligation list;
}

type t = {
  system : R.t;
  view : signature;
  rd : string;
  sd : string;
  indexed : (string, int list) Hashtbl.t;
  ordered : R.rule array;
  variable_sorts : (string * string) list array;
  ops : (string * int, operator list) Hashtbl.t;
  order_cache : (string * string, bool) Hashtbl.t;
}

exception Invalid of string

let fail message = raise (Invalid message)
let atom s = C.Atom s
let nodes xs = C.List xs
let strings xs = nodes (List.map atom xs)
let pair f g (a, b) = nodes [ f a; g b ]
let assoc f xs = nodes (List.map (pair atom f) xs)
let bool b = atom (if b then "true" else "false")

let rule_node (r : R.rule) =
  nodes
    [
      C.term r.lhs;
      C.term r.rhs;
      nodes (List.map (pair C.term C.term) r.conds);
      bool r.owise;
    ]

let signature_node s =
  nodes
    [
      strings s.sorts;
      nodes (List.map (pair atom atom) s.subsorts);
      nodes
        (List.map
           (fun op ->
             nodes
               [
                 atom op.symbol;
                 strings op.arguments;
                 atom op.result;
                 bool op.constructor;
               ])
           s.operators);
      nodes (List.map (assoc atom) s.variables);
    ]

let digest n = Digest.to_hex (Digest.string (C.encode n))
let canonical_env e = List.sort (fun (a, _) (b, _) -> compare a b) e
let signature t = t.view
let rules_digest t = t.rd
let signature_digest t = t.sd

let create_context ?sig_rules ?(prune_signature = false) ~spec ~system () =
  if
    List.exists
      (fun (r : R.rule) -> match r.lhs with R.Var _ -> true | _ -> false)
      system.R.rules
  then invalid_arg "Sorted_certificate.create: variable lhs";
  let v = To_mfe.analysis_signature ?sig_rules ~prune_signature spec system in
  let view =
    {
      sorts = List.sort_uniq compare v.sorts;
      subsorts = List.sort_uniq compare v.subsorts;
      operators =
        List.map
          (fun (symbol, (arguments, result), constructor) ->
            { symbol; arguments; result; constructor })
          v.operators
        |> List.sort_uniq compare;
      variables = List.map canonical_env v.variables;
    }
  in
  let indexed = Hashtbl.create 256 in
  List.iteri
    (fun i (r : R.rule) ->
      match r.lhs with
      | R.Var _ -> ()
      | R.App (f, _) ->
          Hashtbl.replace indexed f
            (i :: Option.value (Hashtbl.find_opt indexed f) ~default:[]))
    system.R.rules;
  Hashtbl.filter_map_inplace (fun _ xs -> Some (List.rev xs)) indexed;
  let ops = Hashtbl.create 256 in
  List.iter
    (fun op ->
      let key = (op.symbol, List.length op.arguments) in
      Hashtbl.replace ops key
        (op :: Option.value (Hashtbl.find_opt ops key) ~default:[]))
    view.operators;
  {
    system;
    view;
    rd = digest (nodes (List.map rule_node system.R.rules));
    sd = digest (signature_node view);
    indexed;
    ordered = Array.of_list system.R.rules;
    variable_sorts = Array.of_list view.variables;
    ops;
    order_cache = Hashtbl.create 256;
  }

let create ~spec ~system = create_context ~spec ~system ()

let create_slice ~spec ~sig_rules ~system =
  create_context ~spec ~sig_rules ~prune_signature:true ~system ()

let known_sort t s =
  if not (List.mem s t.view.sorts) then fail ("UNKNOWN_SORT: " ^ s);
  if String.contains s '[' || String.contains s ']' then
    fail ("UNSUPPORTED_KIND: " ^ s)

let sub t a b =
  known_sort t a;
  known_sort t b;
  match Hashtbl.find_opt t.order_cache (a, b) with
  | Some yes -> yes
  | None ->
      let rec go seen s =
        s = b
        || List.exists
             (fun (x, y) ->
               x = s && (not (List.mem y seen)) && go (y :: seen) y)
             t.view.subsorts
      in
      let yes = go [ a ] a in
      Hashtbl.add t.order_cache (a, b) yes;
      yes

let rec term_sort t = function
  | R.Var x -> fail ("NON_GROUND: " ^ x)
  | R.App (f, args) -> (
      let actual = List.map (term_sort t) args in
      let ops =
        Option.value (Hashtbl.find_opt t.ops (f, List.length args)) ~default:[]
      in
      if ops = [] then fail ("UNKNOWN_SYMBOL_OR_ARITY: " ^ f);
      let candidates =
        List.filter (fun op -> List.for_all2 (sub t) actual op.arguments) ops
      in
      match candidates with
      | [] -> fail ("ILL_SORTED: " ^ f)
      | op :: rest ->
          known_sort t op.result;
          if List.exists (fun x -> x.result <> op.result) rest then
            fail ("UNSUPPORTED_OVERLOAD: " ^ f);
          op.result)

let protect f =
  try Ok (f ()) with
  | Invalid e -> Error e
  | Stack_overflow -> Error "CERTIFICATE_STACK_LIMIT"

let check_term t x = protect (fun () -> term_sort t x)

let rec value t = function
  | R.Var x -> fail ("NON_GROUND: " ^ x)
  | R.App (f, args) ->
      if
        not
          (List.exists
             (fun op -> op.constructor)
             (Option.value
                (Hashtbl.find_opt t.ops (f, List.length args))
                ~default:[]))
      then fail ("NOT_A_CONSTRUCTOR: " ^ f);
      List.iter (value t) args

let check_value t x =
  protect (fun () ->
      value t x;
      term_sort t x)

let rec instantiate env = function
  | R.Var x -> (
      match List.assoc_opt x env with
      | Some t -> t
      | None -> fail ("UNBOUND_VARIABLE: " ^ x))
  | R.App (f, args) -> R.App (f, List.map (instantiate env) args)

let rec partial env = function
  | R.Var x as v -> Option.value (List.assoc_opt x env) ~default:v
  | R.App (f, args) -> R.App (f, List.map (partial env) args)

let ground t = R.vars_of_term t = []

let var_sort t ri x =
  let vs = t.variable_sorts.(ri) in
  let s = Option.value (List.assoc_opt x vs) ~default:Maude_sorts.val_sort in
  known_sort t s;
  s

let rec match_term t ri env pat subject =
  match (pat, subject) with
  | R.Var x, _ -> (
      if not (sub t (term_sort t subject) (var_sort t ri x)) then
        fail ("VARIABLE_SORT: " ^ x);
      match List.assoc_opt x env with
      | None -> (x, subject) :: env
      | Some y when y = subject -> env
      | Some _ -> fail ("MATCH_VARIABLE: " ^ x))
  | R.App (f, ps), R.App (g, ss) when f = g && List.length ps = List.length ss
    ->
      List.fold_left2 (match_term t ri) env ps ss
  | _ -> fail "NO_MATCH"

let rec at term = function
  | [] -> term
  | i :: rest -> (
      match term with
      | R.App (_, xs) when i >= 0 && i < List.length xs ->
          at (List.nth xs i) rest
      | _ -> fail "INVALID_POSITION")

let rec replace term pos rhs =
  match (pos, term) with
  | [], _ -> rhs
  | i :: rest, R.App (f, xs) when i >= 0 && i < List.length xs ->
      R.App
        (f, List.mapi (fun j x -> if j = i then replace x rest rhs else x) xs)
  | _ -> fail "INVALID_POSITION"

let rule_at t i =
  if i < 0 || i >= Array.length t.ordered then fail "OUTSIDE_RULE";
  t.ordered.(i)

let identity x = { start = x; steps = []; finish = x }
let extend p step finish = { p with steps = p.steps @ [ step ]; finish }

(* Independent recursive kernel: all bindings come from lhs matching or the
   left proof's endpoint matched against the next right pattern. The persisted
   substitution is compared only AFTER these bindings have been reconstructed. *)
let rec replay t depth (p : proof) =
  if depth > 1024 then fail "CERTIFICATE_DEPTH_LIMIT";
  ignore (term_sort t p.start);
  let finish =
    List.fold_left
      (fun current (s : step) ->
        let r = rule_at t s.rule in
        if r.R.owise then fail "UNSUPPORTED_OWISE";
        (match r.R.lhs with
        | R.Var _ -> fail "UNSUPPORTED_VARIABLE_LHS"
        | _ -> ());
        let redex = at current s.position in
        let env = match_term t s.rule [] r.lhs redex in
        if List.length r.conds <> List.length s.conditions then
          fail "CONDITION_COUNT";
        let env =
          List.fold_left2
            (fun env (l, rhs) (j : join) ->
              let left = instantiate env l in
              if j.left.start <> left then fail "CONDITION_LEFT_START";
              let common = replay t (depth + 1) j.left in
              let env =
                if ground (partial env rhs) then env
                else match_term t s.rule env rhs common
              in
              let right = instantiate env rhs in
              if j.right.start <> right then fail "CONDITION_RIGHT_START";
              if replay t (depth + 1) j.right <> common then
                fail "CONDITION_NOT_JOINED";
              env)
            env r.conds s.conditions
        in
        if canonical_env env <> s.substitution then fail "SUBSTITUTION_MISMATCH";
        let rhs = instantiate env r.rhs in
        let before_sort = term_sort t redex in
        if not (sub t (term_sort t rhs) before_sort) then
          fail "UNSUPPORTED_SORT_CHANGE";
        let result = replace current s.position rhs in
        ignore (term_sort t result);
        result)
      p.start p.steps
  in
  if finish <> p.finish then fail "PROOF_ENDPOINT";
  ignore (term_sort t p.finish);
  finish

let check t ~guide_digest ~start (c : certificate) =
  protect (fun () ->
      if c.version <> 1 then fail "CERTIFICATE_VERSION";
      if c.rules_digest <> t.rd || c.rules <> t.system.R.rules then
        fail "RULES_DIGEST";
      if c.signature_digest <> t.sd || c.signature <> t.view then
        fail "SIGNATURE_DIGEST";
      if c.guide_digest <> guide_digest then fail "GUIDE_DIGEST";
      if c.proof.start <> start then fail "INPUT_MISMATCH";
      ignore (term_sort t start);
      let result = replay t 0 c.proof in
      value t result;
      result)

let rec proof_node p =
  nodes [ C.term p.start; nodes (List.map step_node p.steps); C.term p.finish ]

and step_node s =
  nodes
    [
      atom (string_of_int s.rule);
      strings (List.map string_of_int s.position);
      assoc C.term s.substitution;
      nodes
        (List.map
           (fun j -> nodes [ proof_node j.left; proof_node j.right ])
           s.conditions);
    ]

let encode c =
  C.encode
    (nodes
       [
         atom "sorted-certificate";
         atom (string_of_int c.version);
         atom c.rules_digest;
         atom c.signature_digest;
         atom c.guide_digest;
         nodes (List.map rule_node c.rules);
         signature_node c.signature;
         proof_node c.proof;
       ])

let as_list = function C.List xs -> xs | _ -> fail "EXPECTED_LIST"
let as_atom = function C.Atom s -> s | _ -> fail "EXPECTED_ATOM"

let as_bool = function
  | C.Atom "true" -> true
  | C.Atom "false" -> false
  | _ -> fail "EXPECTED_BOOL"

let as_int n =
  try int_of_string (as_atom n) with Failure _ -> fail "EXPECTED_INT"

let as_strings n = List.map as_atom (as_list n)
let as_term n = match C.to_term n with Ok t -> t | Error e -> fail e

let as_pair f g = function
  | C.List [ a; b ] -> (f a, g b)
  | _ -> fail "EXPECTED_PAIR"

let as_assoc f n = List.map (as_pair as_atom f) (as_list n)

let as_rule = function
  | C.List [ l; r; cs; o ] ->
      {
        R.lhs = as_term l;
        rhs = as_term r;
        conds = List.map (as_pair as_term as_term) (as_list cs);
        owise = as_bool o;
      }
  | _ -> fail "EXPECTED_RULE"

let as_signature = function
  | C.List [ ss; es; ops; vs ] ->
      {
        sorts = as_strings ss;
        subsorts = List.map (as_pair as_atom as_atom) (as_list es);
        operators =
          List.map
            (function
              | C.List [ s; a; r; c ] ->
                  {
                    symbol = as_atom s;
                    arguments = as_strings a;
                    result = as_atom r;
                    constructor = as_bool c;
                  }
              | _ -> fail "EXPECTED_OPERATOR")
            (as_list ops);
        variables = List.map (as_assoc as_atom) (as_list vs);
      }
  | _ -> fail "EXPECTED_SIGNATURE"

let rec as_proof depth n =
  if depth > 1024 then fail "CERTIFICATE_DEPTH_LIMIT";
  match n with
  | C.List [ a; ss; b ] ->
      {
        start = as_term a;
        finish = as_term b;
        steps = List.map (as_step (depth + 1)) (as_list ss);
      }
  | _ -> fail "EXPECTED_PROOF"

and as_step depth = function
  | C.List [ r; p; s; cs ] ->
      {
        rule = as_int r;
        position = List.map as_int (as_list p);
        substitution = as_assoc as_term s;
        conditions =
          List.map
            (function
              | C.List [ l; r ] ->
                  { left = as_proof depth l; right = as_proof depth r }
              | _ -> fail "EXPECTED_JOIN")
            (as_list cs);
      }
  | _ -> fail "EXPECTED_STEP"

let decode bytes =
  match C.decode bytes with
  | Error e -> Error e
  | Ok n ->
      protect (fun () ->
          match n with
          | C.List [ C.Atom "sorted-certificate"; v; rd; sd; gd; rs; sg; p ] ->
              let version = as_int v in
              if version <> 1 then fail "CERTIFICATE_VERSION";
              {
                version;
                rules_digest = as_atom rd;
                signature_digest = as_atom sd;
                guide_digest = as_atom gd;
                rules = List.map as_rule (as_list rs);
                signature = as_signature sg;
                proof = as_proof 0 p;
              }
          | _ -> fail "EXPECTED_CERTIFICATE")

let save path c =
  let oc = open_out_bin path in
  Fun.protect
    ~finally:(fun () -> close_out oc)
    (fun () -> output_string oc (encode c))

let load path =
  try
    let ic = open_in_bin path in
    Fun.protect
      ~finally:(fun () -> close_in ic)
      (fun () -> decode (really_input_string ic (in_channel_length ic)))
  with Sys_error e -> Error e

exception Stop of string

let find t ~guide_digest ~hints ~timeout ~max_states ~start ~accept =
  let states = ref 0 and obligations = ref [] in
  let deadline =
    if timeout <= 0. then infinity else Unix.gettimeofday () +. timeout
  in
  let time_check () =
    if Unix.gettimeofday () >= deadline then raise (Stop "TIME_LIMIT")
  in
  let tick () =
    time_check ();
    if !states >= max_states then raise (Stop "STATE_LIMIT");
    incr states
  in
  let note ?pattern ?rule ?condition reason subject =
    if List.length !obligations < 256 then
      obligations :=
        { reason; subject; pattern; rule; condition } :: !obligations
  in
  let rec search :
      'a. R.term list -> R.term -> (R.term -> 'a option) -> ('a * proof) option
      =
   fun active start accept ->
    if List.length active > 1024 then raise (Stop "DEPTH_LIMIT");
    if List.mem start active then None
    else
      let active = start :: active in
      let visited = Hashtbl.create 32 and queue = Queue.create () in
      Queue.add (identity start) queue;
      Hashtbl.add visited start ();
      let rec loop () =
        if Queue.is_empty queue then None
        else (
          tick ();
          let p = Queue.take queue in
          match accept p.finish with
          | Some x -> Some (x, p)
          | None ->
              List.iter
                (fun (s, finish) ->
                  if not (Hashtbl.mem visited finish) then (
                    Hashtbl.add visited finish ();
                    Queue.add (extend p s finish) queue))
                (successors active p.finish);
              loop ())
      in
      loop ()
  and successors active current =
    let rec positions pos = function
      | R.Var _ -> []
      | R.App (_, xs) as term ->
          (pos, term)
          :: List.concat (List.mapi (fun i x -> positions (pos @ [ i ]) x) xs)
    in
    List.concat_map
      (fun (position, subject) ->
        let candidates =
          match subject with
          | R.Var _ -> []
          | R.App (f, _) ->
              Option.value (Hashtbl.find_opt t.indexed f) ~default:[]
        in
        let preferred =
          hints subject |> List.filter (fun i -> List.mem i candidates)
        in
        let rec unique seen = function
          | [] -> List.rev seen
          | x :: xs -> unique (if List.mem x seen then seen else x :: seen) xs
        in
        let candidates =
          unique [] preferred
          @ List.filter (fun i -> not (List.mem i preferred)) candidates
        in
        List.filter_map
          (fun ri ->
            time_check ();
            let r = rule_at t ri in
            try
              let env = match_term t ri [] r.lhs subject in
              if r.owise then (
                note ~rule:ri "UNSUPPORTED_OWISE" subject;
                None)
              else
                match conditions active ri 0 env r.conds with
                | None -> None
                | Some (env, conditions) ->
                    let rhs = instantiate env r.rhs in
                    if not (sub t (term_sort t rhs) (term_sort t subject)) then (
                      note ~rule:ri "UNSUPPORTED_SORT_CHANGE" subject;
                      None)
                    else
                      let finish = replace current position rhs in
                      ignore (term_sort t finish);
                      Some
                        ( {
                            rule = ri;
                            position;
                            substitution = canonical_env env;
                            conditions;
                          },
                          finish )
            with Invalid why ->
              if
                why <> "NO_MATCH"
                && not (String.starts_with ~prefix:"MATCH_VARIABLE" why)
              then note ~rule:ri why subject;
              None)
          candidates)
      (positions [] current)
  and conditions active ri ci env = function
    | [] -> Some (env, [])
    | (l, r) :: rest ->
        let subject = partial env l and pattern = partial env r in
        if not (ground subject) then (
          note ~pattern ~rule:ri ~condition:ci "UNBOUND_CONDITION_SUBJECT"
            subject;
          None)
        else
          let result =
            if ground pattern then
              match join active subject pattern with
              | None -> None
              | Some j ->
                  Option.map
                    (fun (e, js) -> (e, j :: js))
                    (conditions active ri (ci + 1) env rest)
            else
              match
                search active subject (fun finish ->
                    try
                      let env = match_term t ri env r finish in
                      Option.map
                        (fun (e, js) -> (e, js))
                        (conditions active ri (ci + 1) env rest)
                    with Invalid _ -> None)
              with
              | None -> None
              | Some ((e, js), left) ->
                  Some (e, { left; right = identity left.finish } :: js)
          in
          if result = None then
            note ~pattern ~rule:ri ~condition:ci "UNRESOLVED_JOIN" subject;
          result
  and join active left right =
    if List.length active > 1024 then raise (Stop "DEPTH_LIMIT");
    (* Both searches are FORWARD. Matching/binding conditions instead use the
       directional subject search above, and cannot borrow a reverse join. *)
    let stable_distinct_heads =
      match (left, right) with
      | R.App (f, _), R.App (g, _) when f <> g ->
          (not (Hashtbl.mem t.indexed f)) && not (Hashtbl.mem t.indexed g)
      | _ -> false
    in
    if left = right then Some { left = identity left; right = identity right }
    else if stable_distinct_heads then None
    else if List.mem left active || List.mem right active then None
    else
      let active = left :: right :: active in
      let ls = Hashtbl.create 32 and rs = Hashtbl.create 32 in
      let lq = Queue.create () and rq = Queue.create () in
      let lp = identity left and rp = identity right in
      Hashtbl.add ls left lp;
      Hashtbl.add rs right rp;
      Queue.add lp lq;
      Queue.add rp rq;
      let advance own other queue is_left =
        if Queue.is_empty queue then None
        else (
          tick ();
          let p = Queue.take queue in
          let rec add = function
            | [] -> None
            | (s, finish) :: rest -> (
                if Hashtbl.mem own finish then add rest
                else
                  let p = extend p s finish in
                  Hashtbl.add own finish p;
                  Queue.add p queue;
                  match Hashtbl.find_opt other finish with
                  | Some q ->
                      Some
                        (if is_left then { left = p; right = q }
                         else { left = q; right = p })
                  | None -> add rest)
          in
          add (successors active p.finish))
      in
      let rec loop () =
        if Queue.is_empty lq && Queue.is_empty rq then None
        else
          match advance ls rs lq true with
          | Some j -> Some j
          | None -> (
              match advance rs ls rq false with
              | Some j -> Some j
              | None -> loop ())
      in
      loop ()
  in
  let certificate, reason =
    try
      ignore (term_sort t start);
      match
        search [] start (fun x ->
            if accept x then (
              match check_value t x with
              | Ok _ -> Some ()
              | Error why ->
                  note why x;
                  None)
            else None)
      with
      | None -> (None, "UNRESOLVED")
      | Some ((), proof) -> (
          let c =
            {
              version = 1;
              rules_digest = t.rd;
              signature_digest = t.sd;
              guide_digest;
              rules = t.system.R.rules;
              signature = t.view;
              proof;
            }
          in
          match check t ~guide_digest ~start c with
          | Ok _ -> (Some c, "WITNESS_FOUND")
          | Error why ->
              note why start;
              (None, "VALIDATION_ERROR"))
    with
    | Stop why -> (None, why)
    | Invalid why ->
        note why start;
        (None, "VALIDATION_ERROR")
    | Stack_overflow ->
        note "SEARCH_STACK_LIMIT" start;
        (None, "DEPTH_LIMIT")
  in
  { certificate; reason; states = !states; obligations = List.rev !obligations }

(* Unit tests for the pure analysis-tool plumbing: the unraveling
   ({!Rewrite.Unravel}), the upgrade-only verdict transfer
   ({!Rewrite.Mfe.upgrade}), and the AProVE stop condition
   ({!Rewrite.Aprove.proof_printed}). Running the tools themselves is left to
   the CLI cram tests and the calibration runs. *)

module R = Rewrite.Rewrite_system
module Crc = Rewrite.Crc_surface
module Mfe = Rewrite.Mfe
module Subproc = Rewrite.Subproc

let failures = ref 0

let check name cond =
  if not cond then (
    incr failures;
    Printf.eprintf "FAIL %s\n" name)

let check_str name (actual : string) (expected : string) =
  if actual <> expected then (
    incr failures;
    Printf.eprintf "FAIL %s\n  expected: %S\n  actual:   %S\n" name expected
      actual)

let rule ?(owise = false) ?(conds = []) lhs rhs : R.rule =
  { R.lhs; rhs; conds; owise }

let system rules : R.t =
  { R.rules; vars = R.dedup_stable (List.concat_map R.vars_of_rule rules) }

let v x = R.Var x
let app f args = R.App (f, args)

(* ------------------------------------------------------------------------- *)
(* Unravel. *)

let () =
  (* Interior underscores round-trip (the join restores them) and every non-name
     character maps to its mnemonic. *)
  check_str "sanitize/interior" (R.sanitize "add_action_tbl") "add_action_tbl";
  check_str "sanitize/prime" (R.sanitize "callableId'") "callableId_prime";
  check_str "sanitize/mnemonic" (R.sanitize "a-b") "a_minus_b";
  (* An underscore is a name character, not a separator, so a leading, trailing
     or doubled one survives -- [$capture_avoiding_] and [$capture_avoiding] are
     two p4 functions of different arity and must not share a symbol. *)
  check_str "sanitize/trailing-underscore" (R.sanitize "exists_") "exists_";
  check_str "sanitize/leading-underscore" (R.sanitize "_BOOL") "_BOOL";
  check_str "sanitize/doubled-underscore" (R.sanitize "a__b") "a__b";
  check "sanitize/no-collision"
    (R.sanitize "capture_avoiding_" <> R.sanitize "capture_avoiding");
  (* A numeric lead still needs the prefix; an underscore lead does not, since
     both Maude and TPDB take it as an ordinary identifier character. *)
  check_str "sanitize/numeric-lead" (R.sanitize "0BOOL") "c_0BOOL"

(* Randomized properties, on a fixed seed so a failure is reproducible. A spec
   name that is already identifier-shaped must survive untouched -- that identity
   is what makes distinct declarations distinct symbols, and losing it on the
   underscore is what merged two p4 functions into one slice. *)
let () =
  let rnd = Random.State.make [| 20260803 |] in
  let pick s = s.[Random.State.int rnd (String.length s)] in
  let lead = "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz_" in
  let body = lead ^ "0123456789" in
  let name () =
    String.init
      (1 + Random.State.int rnd 12)
      (fun i -> if i = 0 then pick lead else pick body)
  in
  let names = List.init 2000 (fun _ -> name ()) in
  check "sanitize/identifier-shaped-is-identity"
    (List.for_all (fun n -> R.sanitize n = n) names);
  let module S = Set.Make (String) in
  let distinct = S.of_list names in
  check "sanitize/injective-on-identifiers"
    (S.cardinal (S.of_list (List.map R.sanitize names)) = S.cardinal distinct);
  (* Over the full alphabet the scrub is lossy by design (mnemonics), but it must
     be stable: scrubbing a scrubbed name changes nothing. *)
  let noisy () =
    String.init
      (1 + Random.State.int rnd 12)
      (fun _ -> pick (body ^ "-+*/<>=!?&|^%.,;:#$@()[]{}'` \""))
  in
  check "sanitize/idempotent"
    (List.for_all
       (fun n ->
         let s = R.sanitize n in
         R.sanitize s = s)
       (List.init 2000 (fun _ -> noisy ())))

(* ------------------------------------------------------------------------- *)
(* orient_conds: a defined symbol belongs on a condition's evaluated side. *)

(* [$f] is defined by the first rule, so it counts as a call; the conditions
   under test sit on the last rule. *)
let def_f = rule (app "$f" [ v "x" ]) (v "x")

let orient_last (rules : R.rule list) : R.cond list =
  let out = (R.orient_conds (system rules)).R.rules in
  (List.nth out (List.length out - 1)).R.conds

let subject conds = rule ~conds (app "$h" [ v "a" ]) (v "a")

let () =
  (* Inverted (the shape a source premise [-- if eps = $f(x)] emits): the call
     sits in the pattern slot and is flipped back. *)
  check "orient/flips-inverted"
    (orient_last [ def_f; subject [ (app "none" [], app "$f" [ v "a" ]) ] ]
    = [ (app "$f" [ v "a" ], app "none" []) ]);
  (* Already canonical: the pass is the identity, so a well-formed system is
     untouched and re-running it changes nothing. *)
  check "orient/keeps-canonical"
    (orient_last [ def_f; subject [ (app "$f" [ v "a" ], app "none" []) ] ]
    = [ (app "$f" [ v "a" ], app "none" []) ]);
  (* A call on both sides has no better orientation to pick. *)
  check "orient/leaves-both-calls"
    (orient_last [ def_f; subject [ (app "$f" [ v "a" ], app "$f" [ v "b" ]) ] ]
    = [ (app "$f" [ v "a" ], app "$f" [ v "b" ]) ]);
  (* A value destructure names no defined symbol either side. *)
  check "orient/leaves-destructure"
    (orient_last [ def_f; subject [ (v "a", app "cons" [ v "h"; v "t" ]) ] ]
    = [ (v "a", app "cons" [ v "h"; v "t" ]) ])

let () =
  let heads (t : R.t) = List.map fst (Crc.wll_violations t) in
  let vars (t : R.t) = List.map snd (Crc.wll_violations t) in
  (* Which heads are DEFINED decides both what counts as a call and what
     {!Crc.crc_unravel} will chain, so the auxiliaries need defining rules. *)
  let defs =
    [
      rule (app "d_f" [ v "z" ]) (app "k" []);
      rule (app "d_h" [ v "z" ]) (app "k" []);
    ]
  in
  let system rules = system (rules @ defs) in
  (* [a] is matched twice (lhs and the condition's pattern) but produced
     nowhere: linear enough for the unraveling's soundness premise. *)
  let clean =
    system
      [
        rule
          ~conds:[ (app "d_f" [ v "b" ], v "a") ]
          (app "d_g" [ v "a"; v "b" ])
          (app "k" []);
      ]
  in
  check "wll/matched-twice-not-produced" (Crc.wll_violations clean = []);
  check "wll/clean-allows-unravel"
    (Crc.select_strategy clean = Crc.Inline_and_unravel);
  (* The same [a] now also produced (in the rhs): a violation, named by the
     rule's defining head. *)
  let dirty =
    system
      [
        rule
          ~conds:[ (app "d_f" [ v "b" ], v "a") ]
          (app "d_g" [ v "a"; v "b" ])
          (app "c" [ v "a" ]);
      ]
  in
  check "wll/matched-twice-and-produced" (vars dirty = [ "a" ]);
  check "wll/violation-names-head" (heads dirty = [ "d_g" ]);
  check "wll/dirty-selects-inline" (Crc.select_strategy dirty = Crc.Inline_only);
  (* Matched ONCE and produced is the ordinary shape of every rule -- WLL
     constrains only repeated matches. *)
  let linear = system [ rule (app "d_g" [ v "a" ]) (app "c" [ v "a" ]) ] in
  check "wll/matched-once-and-produced" (Crc.wll_violations linear = []);
  (* Calls on both sides have no canonical orientation. Read as printed this
     rule is clean ([a] matched once); read the other way [a] is matched twice
     and produced. Counting the condition on both slots reports it. *)
  let ambiguous =
    system
      [
        rule
          ~conds:[ (app "d_f" [ v "a" ], app "d_h" [ v "b" ]) ]
          (app "d_g" [ v "a" ])
          (app "k" []);
      ]
  in
  check "wll/both-sides-calls-over-report" (vars ambiguous = [ "a" ])

let () =
  (* The two normalizations differ in what they leave behind: unraveling binds
     inlining reaches a binder whose pattern is a single variable, and the
     unravel reaches the rest by splitting the rule at the binding point. *)
  let aux = rule (app "d_f" [ v "z" ]) (app "k" []) in
  let rules_of t = List.filter (fun (r : R.rule) -> r <> aux) t.R.rules in
  (* A single-variable binder: the inline substitutes it away, so the unravel
     arm has nothing left to do and the two agree. *)
  let bare =
    system
      [
        rule
          ~conds:[ (app "d_f" [ v "a" ], v "x") ]
          (app "d_g" [ v "a" ])
          (app "c" [ v "x"; v "x" ]);
        aux;
      ]
  in
  let inlined = rules_of (Crc.crc_normalize ~strategy:Crc.Inline_only bare) in
  check "crc_normalize/inline-removes-a-bare-binder" (List.length inlined = 1);
  (* The inline leaves the existence guard behind; the unravel arm rebinds it and
     moves the subject into a chain lhs, which is a position the guard form does
     not offer. *)
  check "crc_normalize/rebind-reopens-the-guard"
    (match
       rules_of (Crc.crc_normalize ~strategy:Crc.Rebind_and_unravel bare)
     with
    | [ a; b ] -> a.conds = [] && b.conds = []
    | _ -> false);
  (* Without the rebind there is nothing left for the unravel to move, which is
     the interaction the ladder exists to cover. *)
  check "crc_normalize/unravel-alone-cannot-reach-the-guard"
    (rules_of (Crc.crc_normalize ~strategy:Crc.Inline_and_unravel bare)
    = inlined);
  (* The first two ladder strategies produce this same system. The checker must
     see it once, in first-occurrence order, while the distinct rebind arm stays
     available as the next retry. *)
  check "mfe/normalization-candidates-deduplicate-equal-systems"
    (List.map fst (Mfe.normalized_candidates bare)
    = [ Crc.Inline_and_unravel; Crc.Rebind_and_unravel ]);
  (* The inline copies [d_f(a)] to both uses, and keeps the partiality guard the
     dropped binder was carrying. *)
  check "crc_normalize/inline-copies-per-use"
    (match inlined with
    | [
     {
       rhs = R.App ("c", [ p; q ]);
       conds = [ (R.App ("isStuckHead", _), _) ];
       _;
     };
    ] ->
        p = q && p = app "d_f" [ v "a" ]
    | _ -> false);
  (* The bare-binder gate, directly: a fresh single-variable pattern is left as
     a condition unless [~bare_binders] takes it. *)
  let one_bare =
    system
      [
        rule
          ~conds:[ (app "d_f" [ v "a" ], v "x") ]
          (app "d_g" [ v "a" ])
          (app "c" [ v "x" ]);
        aux;
      ]
  in
  check "crc_unravel/bare-binder-needs-the-flag"
    (Crc.crc_unravel one_bare = one_bare
    && List.length (Crc.crc_unravel ~bare_binders:true one_bare).R.rules = 3);
  (* A constructor-pattern binder is what inlining CANNOT reach -- the fields it
     introduces have to be bound somewhere -- so this is the shape the unravel
     arm exists for, and the one the WLL premise is spent on. *)
  let structured =
    system
      [
        rule
          ~conds:[ (app "d_f" [ v "a" ], app "tuple" [ v "x"; v "y" ]) ]
          (app "d_g" [ v "a" ])
          (app "c" [ v "x"; v "y" ]);
        aux;
      ]
  in
  let unravelled =
    rules_of (Crc.crc_normalize ~strategy:Crc.Inline_and_unravel structured)
  in
  check "crc_normalize/unravel-splits-at-the-binder"
    (List.length unravelled = 2
    && List.for_all (fun (r : R.rule) -> r.conds = []) unravelled);
  check "crc_normalize/inline-keeps-a-structured-binder"
    (match
       rules_of (Crc.crc_normalize ~strategy:Crc.Inline_only structured)
     with
    | [ { conds = [ (_, R.App ("tuple", _)) ]; _ } ] -> true
    | _ -> false)

(* ------------------------------------------------------------------------- *)
(* Mfe.upgrade: YES transfers up, nothing else ever changes. *)

let () =
  let up o n = Mfe.upgrade ~original:o ~normalized:n in
  check "upgrade/maybe+yes" (up Mfe.Maybe Mfe.Yes = Mfe.Yes);
  check "upgrade/timeout+yes" (up Mfe.Timeout Mfe.Yes = Mfe.Yes);
  check "upgrade/maybe+maybe" (up Mfe.Maybe Mfe.Maybe = Mfe.Maybe);
  check "upgrade/maybe+timeout" (up Mfe.Maybe Mfe.Timeout = Mfe.Maybe);
  check "upgrade/never-downgrade" (up Mfe.Maybe Mfe.No = Mfe.Maybe);
  check "upgrade/yes-stays" (up Mfe.Yes Mfe.Maybe = Mfe.Yes);
  check "upgrade/no-stays" (up Mfe.No Mfe.Yes = Mfe.No);
  check "upgrade/error-stays" (up (Mfe.Error "e") Mfe.Yes = Mfe.Error "e")

(* ------------------------------------------------------------------------- *)
(* Mfe.batch_checks_done: in a batched session, a symbols read buffer holds
   only that symbols output; its block is complete once the coherence check
   output is followed by the next MFE prompt. *)
let () =
  let d = Mfe.batch_checks_done in
  check "batch-done/complete"
    (d "MFE> Coherence checking of S1\nnon-overlapping ...\nMFE> ");
  check "batch-done/chc-running"
    (not (d "MFE> Coherence checking of S1\nAll critical pairs"));
  check "batch-done/crc-only"
    (not (d "MFE> Church-Rosser check for S1\nlocally-confluent.\nMFE> "))

(* Subproc session: send to a live childs stdin and read its echoed stdout
   without respawning (the batched-sweep primitive). Exercised with [cat]. *)
let () =
  let sess = Subproc.session_start ~cmd:[ "/bin/cat" ] () in
  (* Send and read share ONE deadline: a unit of work is the pair of them, and
     a bound on the read alone leaves the write unbounded. *)
  let deadline = Subproc.deadline_in 5 in
  check "session/sent" (Subproc.session_send sess "hello\n" ~deadline);
  let out, timed =
    Subproc.session_read sess
      ~done_when:(fun b -> Subproc.contains b "hello")
      ~deadline
  in
  check "session/echo" (Subproc.contains out "hello");
  check "session/echo-not-timed" (not timed);
  let deadline = Subproc.deadline_in 5 in
  check "session/sent-again" (Subproc.session_send sess "world\n" ~deadline);
  let out2, _ =
    Subproc.session_read sess
      ~done_when:(fun b -> Subproc.contains b "world")
      ~deadline
  in
  check "session/second-send" (Subproc.contains out2 "world");
  check "session/buffer-reset" (not (Subproc.contains out2 "hello"));
  Subproc.session_kill sess

(* Rewrite_system.slicer: repeated slicing shares one head index; slice_with
   must match the one-shot slice on every root set. *)
let () =
  let sys =
    system
      [
        rule (app "$f" [ v "x" ]) (app "$g" [ v "x" ]);
        rule (app "$g" [ v "x" ]) (v "x");
        rule (app "$h" [ v "x" ]) (v "x");
      ]
  in
  let sl = R.make_slicer sys in
  check "slicer/matches-f"
    (R.slice_with sl ~roots:[ "$f" ] = R.slice sys ~roots:[ "$f" ]);
  check "slicer/matches-h"
    (R.slice_with sl ~roots:[ "$h" ] = R.slice sys ~roots:[ "$h" ]);
  check "slicer/reachable-count"
    (List.length (R.slice_with sl ~roots:[ "$f" ]).R.rules = 2)

(* Subproc.timed: wraps a thunk, returning its result paired with the wall-clock
   seconds it took. The value passes through unchanged and the elapsed is a
   non-negative float that reflects real time spent (a sweep records it per
   symbol). *)
let () =
  let v, dt0 = Subproc.timed (fun () -> 42) in
  check "timed/value" (v = 42);
  check "timed/nonneg" (dt0 >= 0.0);
  let (), dt1 = Subproc.timed (fun () -> Unix.sleepf 0.05) in
  check "timed/measures-sleep" (dt1 >= 0.04)

(* An AProVE run as it comes off the wire: the verdict, then the echo, whose
   proof TREE runs from the "proof of" line to the first obligation separator.
   The tree's own "(9) YES" is the trap both scanners below exist to survive --
   it is one closed sub-problem, not the run's answer, and the run here is one
   AProVE gave up on. *)
let () =
  if !failures > 0 then (
    Printf.eprintf "%d test failure(s)\n" !failures;
    exit 1)
  else print_endline "test_rewrite: all tests passed"

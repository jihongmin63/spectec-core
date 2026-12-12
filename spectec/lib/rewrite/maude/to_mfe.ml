open Lang.Al
module R = Rewrite_system
module MI = Maude_ident
module MS = Maude_sorts

(** Emit a {!Rewrite_system.t} (the structural analysis system,
    {!Rewrite.compile}) as an {b order-sorted} Full-Maude system module for the
    Maude Formal Environment (Church-Rosser + Coherence checkers).

    This is the analysis counterpart of {!To_maude}: it recovers each operator's
    IL sort via the shared {!Maude_sorts} (so the MFE reasons over the spec's
    real sorts instead of one universal [Term], which yields fewer spurious
    critical pairs), but keeps the {e structural} scalar theory -- own binary
    nats, sign-magnitude ints, char-list texts, own booleans -- because the CTRS
    prelude rules that implement those scalars are present in the analysis
    system (unlike {!To_maude}, which drops them and delegates to Maude's
    built-ins).

    Differences from {!To_maude} (deliberately no shared emitter):
    - structural scalar constructors ([zero]/[succ]/[int_pos]/[int_neg]/[true]/
      [false]) are declared instead of the native [nat]/[int]/[bool]/[txt]
      wrappers, and nothing is imported ([set include BOOL off .] so the
      module's own [true]/[false]/[and]/[not] stand);
    - conditions keep the order {!Crc_surface.order_conds} gave them (binding
      order, so a condition's evaluated side only uses variables an earlier
      pattern bound); a condition whose pattern binds a new variable is printed
      as the matching condition [t := s], every other one as [s = t] (the MFE
      analyses the equations; it does not need {!To_maude}'s [=>] scheduling,
      [isStuckHead] guards, delegation equations, or owise totalization);
    - the module is wrapped in Full-Maude [(mod ... endm)] parens. *)

let buf_line b s =
  Buffer.add_string b s;
  Buffer.add_char b '\n'

(* A rule's conditions [s = t] ([s] evaluated, [t] the pattern), in the binding
   order {!Crc_surface.order_conds} gave them. A pattern holding a variable not
   bound yet -- by the lhs ([bound]) or an earlier pattern -- is printed as the
   matching condition [t := s]: written [s = t] it uses that variable before
   binding it, which Maude reports ("variable ... is used before it is bound")
   and which takes the module out of the admissible class the CRC assumes. A
   pattern with no new variable stays an equational condition [s = t]. *)
let string_of_conds (print : R.term -> string) ~(bound : string list)
    (conds : R.cond list) : string =
  let _, parts =
    List.fold_left
      (fun (bound, parts) (s, t) ->
        let fresh =
          List.filter (fun v -> not (List.mem v bound)) (R.vars_of_term t)
        in
        if fresh = [] then (bound, (print s ^ " = " ^ print t) :: parts)
        else (fresh @ bound, (print t ^ " := " ^ print s) :: parts))
      (bound, []) conds
  in
  String.concat " /\\ " (List.rev parts)

(* One rule as [eq]/[ceq] -- the analysis surface is purely equational (every
   SpecTecx relation is input-moded, hence functional). [owise] renders
   SpecTec's [ElsePr] as the equation attribute. *)
let print_rule vs (r : R.rule) : string =
  let lhs = MS.print_term Structural vs r.R.lhs
  and rhs = MS.print_term Structural vs r.R.rhs in
  let kw = if r.R.conds = [] then "eq" else "ceq" in
  let attr = if r.R.owise then " [owise]" else "" in
  let head = kw ^ " " ^ lhs ^ " = " ^ rhs in
  match r.R.conds with
  | [] -> head ^ attr ^ " ."
  | cs ->
      head ^ " if "
      ^ string_of_conds (MS.print_term Structural vs)
          ~bound:(R.vars_of_term r.R.lhs) cs
      ^ attr ^ " ."

(* Signature pruning: keep only the ops the rules apply, the sorts those ops
   and the rules' variable annotations name, and every sort on a subsort path
   between two kept sorts. The interior of a path must survive (a rule may
   pass a term to a distant position via a two-step chain; pruning the middle
   sort leaves the slice ill-sorted, "no parse" -- P4 has 286 such chains),
   but the closure must not follow the [< Val] edges, or it re-expands to the
   whole lattice ([Val] tops every sort). Rules are untouched, so a checker's
   verdict is preserved. The signature-side counterpart of {!To_ctrs}'s rule
   pruning ([prune_unused]). *)
let prune_signature_view ~sg ~(used : (string * int) list) ~typed_rules
    ~(inj_pairs : (string * string) list) ~(sorts : string list) =
  let used_sigs = MS.dedup (List.map (fun (s, n) -> (s, sg s n)) used) in
  let annot =
    List.concat_map
      (fun (r, vs) -> List.map (MS.sort_of_var vs) (R.vars_of_rule r))
      typed_rules
  in
  let needed =
    MS.dedup
      (MS.val_sort
      :: (List.concat_map (fun (_, (args, res)) -> res :: args) used_sigs
         @ List.filter (fun s -> List.mem s sorts) annot))
  in
  let edges = List.filter (fun (_, b) -> b <> MS.val_sort) inj_pairs in
  let reach step =
    let seen = Hashtbl.create 64 in
    let rec go s =
      if not (Hashtbl.mem seen s) then (
        Hashtbl.replace seen s ();
        List.iter go (step s))
    in
    List.iter go needed;
    seen
  in
  let above =
    reach (fun s ->
        List.filter_map (fun (a, b) -> if a = s then Some b else None) edges)
  and below =
    reach (fun s ->
        List.filter_map (fun (a, b) -> if b = s then Some a else None) edges)
  in
  let keep s =
    List.mem s needed || (Hashtbl.mem above s && Hashtbl.mem below s)
  in
  ( used_sigs,
    List.filter (fun (a, b) -> keep a && keep b) inj_pairs,
    List.filter keep sorts )

(* Emit the order-sorted analysis module. [orig] is the elaborated IL spec (for
   sort recovery); [sys] is the structural CTRS ({!Rewrite.compile}). The
   module is wrapped in Full Maude's [(mod ... endm)] parens, needed for the
   MFE's CRC/ChC loop to accept it as a term. Signature pruning is documented
   in to_mfe.mli. *)
let module_of_system ?(module_name = "SPEC") ?(prune_signature = false)
    ?sig_rules (orig : spec) (sys : R.t) : string =
  (* [sys] is built from the defunctionalized spec ({!Pipeline}), so signature
     recovery and variable hints must read the same form. *)
  let orig = Defunctionalize.defunctionalize orig in
  let tenv = MS.type_env orig in
  (* Signatures are recovered from [sig_rules] -- the WHOLE system, even when
     [sys] is a slice: a predicate's domain is the join of its call sites
     ({!Maude_sorts.predicate_domains}), and a slice keeps only the callees, so
     recovering it from the slice would declare a narrower domain than the
     system it is a slice OF. *)
  let sig_rules = Option.value sig_rules ~default:sys.R.rules in
  let tbl, inj_subsorts = MS.recover ~rules:sig_rules Structural orig tenv in
  let edges = MS.inference_edges inj_subsorts in
  let var_hints = Var_hints.of_spec orig in
  let hint = MS.var_hint_fn tenv var_hints in
  MS.predicate_domains ~edges ~hint tbl sig_rules;
  let sg0 sym arity = MS.signature tbl sym arity in
  (* CRC normalization introduces the chain operators [crcu<id>]/[crck<id>] that
     {!Crc_surface.crc_unravel} builds. They are not IL symbols, so [tbl] has
     no signature and [sg0] defaults them to all-[Val] -- which widens every
     chain-step pattern variable to [Val] and costs the CRC spurious overlaps.
     Recover a real signature for each from the emitted rules:
       - [crck<id>(v..)] is a keep container: its argument sorts are its carried
         variables' inferred sorts, its result the shared fresh sort [CrcKeep];
       - [crcu<id>(s, k)] is a chain step: [s]'s sort as the first argument,
         [CrcKeep] as the second, the chained head's result sort as the range.
     A carried variable is typed authoritatively in its PRODUCER rule -- the one
     rewriting TO [crcu<id>]: [f(..) = crcu0(..)] still carries the original head
     [f] (so its real hints/arg sorts apply), and a deeper step
     [crcu i (..) = crcu (i+1) (..)] is well-typed only once the smaller-id
     operators already have real sorts. So fill [crc_sigs] in ascending id order
     (= level order: {!Crc_surface.crc_unravel} gives level-0 groups the
     lowest ids) with [sg] consulting the table as it grows, resolving each
     step's dependencies first. This narrowing is sound exactly as the rest of
     the order-sorted encoding is: a carried variable keeps the sort of the value
     it actually holds (its binding site), so no real critical pair is lost, only
     spurious ones. Inert when no crcu/crck is present ([crc_sigs] empty, [sg] =
     [sg0]) -- a no-flag or inline-only run is byte-identical. *)
  let crc_sigs : (string, string list * string) Hashtbl.t = Hashtbl.create 16 in
  let sg sym arity =
    match Hashtbl.find_opt crc_sigs sym with
    | Some (a, r) when List.length a = arity -> (a, r)
    | _ -> sg0 sym arity
  in
  let crc_keep = "CrcKeep" in
  let starts p s =
    String.length s >= String.length p && String.sub s 0 (String.length p) = p
  in
  let int_suffix s =
    try int_of_string (String.sub s 4 (String.length s - 4)) with _ -> 0
  in
  let is_producer u = function
    | R.App (f, [ _; R.App (k, _) ]) -> f = u && starts "crck" k
    | _ -> false
  in
  let crcu_ids =
    List.filter_map
      (fun (r : R.rule) ->
        match r.R.rhs with
        | R.App (f, [ _; R.App (k, _) ]) when starts "crcu" f && starts "crck" k
          ->
            Some f
        | _ -> None)
      sys.R.rules
    |> List.sort_uniq (fun a b -> compare (int_suffix a) (int_suffix b))
  in
  List.iter
    (fun u ->
      match
        List.filter (fun (r : R.rule) -> is_producer u r.R.rhs) sys.R.rules
      with
      | [] -> ()
      | prods ->
          let typed =
            List.map
              (fun r -> (r, MS.infer_var_sorts edges sg (hint r) r))
              prods
          in
          let r0, r0_vs = List.hd typed in
          let k_name, kargs, subj =
            match r0.R.rhs with
            | R.App (_, [ s; R.App (kk, ka) ]) -> (kk, ka, s)
            | _ -> assert false
          in
          (* crck<id> argument sorts: the meet over producers of each carried
             variable's inferred sort (all siblings sharing a chain type it
             identically, so the meet only guards against a forwarded-but-here-
             untyped occurrence). *)
          let karg_sort i =
            List.fold_left
              (fun cur (_, vs) ->
                match List.nth kargs i with
                | R.Var v -> MS.meet edges cur (MS.sort_of_var vs v)
                | t -> MS.meet edges cur (MS.result_sort sg t))
              MS.val_sort typed
          in
          Hashtbl.replace crc_sigs k_name
            (List.mapi (fun i _ -> karg_sort i) kargs, crc_keep);
          let subj_sort =
            match subj with
            | R.Var v -> MS.sort_of_var r0_vs v
            | t -> MS.result_sort sg t
          in
          Hashtbl.replace crc_sigs u
            ([ subj_sort; crc_keep ], MS.result_sort sg r0.R.lhs))
    crcu_ids;
  (* Symbols to declare ops for: those used in the rules, plus all IL
     constructors and struct accessors. The built-in value constructors are
     deliberately left out: adding constructors changes the domain of the
     checkers' obligations. *)
  let used = MS.symbol_arities Structural sys.R.rules in
  let ctor_arities = MS.ctor_arities tbl orig in
  let ops = MS.dedup (used @ ctor_arities) in
  (* Only the [Text]-typed [cat]/[len] signatures: {!Mfe.check}'s CRC/ChC
     results for the existing spec are established with them in place. *)
  let op_sigs = MS.dedup (List.map (fun (s, n) -> (s, sg s n)) ops) in
  let inj_subsorts = inj_subsorts @ MS.text_subsort_edge op_sigs in
  (* Sorts named by op signatures AND the endpoints of every injection edge (a
     union type surfaces only as a subsort super, so list it too). No built-in
     sorts here -- the structural theory imports nothing. *)
  let edge_sorts = List.concat_map (fun (a, b) -> [ a; b ]) inj_subsorts in
  let mentioned =
    MS.dedup
      (List.concat_map (fun (_, (args, res)) -> res :: args) op_sigs
      @ edge_sorts)
  in
  let sorts = MS.dedup (MS.val_sort :: mentioned) in
  (* Per-rule variable sorts, computed once: the rule printer below needs them,
     and the signature prune needs the sorts the printed annotations name. *)
  let typed_rules =
    List.map (fun r -> (r, MS.infer_var_sorts edges sg (hint r) r)) sys.R.rules
  in
  let inj_pairs = MS.dedup inj_subsorts in
  let op_sigs, inj_pairs, sorts =
    if not prune_signature then (op_sigs, inj_pairs, sorts)
    else prune_signature_view ~sg ~used ~typed_rules ~inj_pairs ~sorts
  in
  let defined_heads = R.defined_heads sys in
  let b = Buffer.create 4096 in
  (* The module declares its own booleans and operators. *)
  buf_line b "set include BOOL off .";
  buf_line b "";
  buf_line b ("(mod " ^ module_name ^ " is");
  let non_val = List.filter (fun s -> s <> MS.val_sort) sorts in
  buf_line b ("  sorts " ^ String.concat " " non_val ^ " " ^ MS.val_sort ^ " .");
  if non_val <> [] then
    buf_line b
      ("  subsorts " ^ String.concat " " non_val ^ " < " ^ MS.val_sort ^ " .");
  List.iter
    (fun (sub, super) -> buf_line b ("  subsort " ^ sub ^ " < " ^ super ^ " ."))
    inj_pairs;
  buf_line b "";
  (* The constructor/defined split ({!Maude_sorts.ctor_attr}). [or]/[and] are
     defined symbols, so the two attributes below never compete for the same
     declaration (Maude would need them in one bracket group if they did). *)
  let ctor_attr = MS.ctor_attr Structural orig ~defined:defined_heads in
  List.iter
    (fun (sym, (args, res)) ->
      let dom = if args = [] then "" else String.concat " " args ^ " " in
      buf_line b
        ("  op " ^ MI.id sym ^ " : " ^ dom ^ "-> " ^ res ^ ctor_attr sym ^ " ."))
    (List.sort compare op_sigs);
  buf_line b "";
  List.iter (fun (r, vs) -> buf_line b ("  " ^ print_rule vs r)) typed_rules;
  (* Full Maude's parenthesized form closes with [)], no trailing [.]. *)
  buf_line b "endm)";
  Buffer.contents b

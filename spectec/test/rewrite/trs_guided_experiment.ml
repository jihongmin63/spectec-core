(* Standalone experiment: no runner supplements enter the proof rule list. *)
module R = Rewrite.Rewrite_system
module T = Rewrite.Trs_run
module Trace = Rewrite.Trs_trace
module Decode = Rewrite.Of_maude
module U = Rewrite.Unravel

let ok = function Ok x -> x | Error message -> failwith message
let ensure message yes = if not yes then failwith message

let spectec_ok = function
  | Ok x -> x
  | Error error ->
      failwith
        (Spectec.Diagnostic.Render.render_bag
           ~ansi:Spectec.Diagnostic.Ansi.plain
           (Spectec.Error.to_diagnostics error))

let read path =
  let ch = open_in_bin path in
  Fun.protect
    ~finally:(fun () -> close_in ch)
    (fun () -> really_input_string ch (in_channel_length ch))

let write path text =
  let ch =
    open_out_gen [ Open_wronly; Open_creat; Open_excl; Open_binary ] 0o644 path
  in
  Fun.protect
    ~finally:(fun () -> close_out ch)
    (fun () -> output_string ch text)

let show values =
  String.concat ", " (List.map Lang.Il.Print.string_of_value values) ^ "\n"

(* Keep JSON strings independent of the ambiguous diagnostic term printer.
   Escape every JSON control byte; leave UTF-8 bytes intact. *)
let json_string value =
  let b = Buffer.create (String.length value + 2) in
  Buffer.add_char b '"';
  String.iter
    (function
      | '"' -> Buffer.add_string b "\\\""
      | '\\' -> Buffer.add_string b "\\\\"
      | c when Char.code c < 0x20 ->
          Buffer.add_string b (Printf.sprintf "\\u%04x" (Char.code c))
      | c -> Buffer.add_char b c)
    value;
  Buffer.add_char b '"';
  Buffer.contents b

let rec json_term = function
  | R.Var name -> "[\"var\"," ^ json_string name ^ "]"
  | R.App (name, children) ->
      "[\"app\"," ^ json_string name ^ ",["
      ^ String.concat "," (List.map json_term children)
      ^ "]]"

let rules_json rules =
  "["
  ^ String.concat ",\n"
      (List.map
         (fun (lhs, rhs) -> "[" ^ json_term lhs ^ "," ^ json_term rhs ^ "]")
         rules)
  ^ "]\n"

let digest text = Digest.to_hex (Digest.string text)
let file_digest path = Digest.to_hex (Digest.file path)
let canonical = Decode.canonicalize
let equal a b = Lang.Il.Eq.eq_values (canonical a) (canonical b)

let trace_commands ~compact ~root_trace =
  String.concat "\n"
    ([
       "set print with aliases off .";
       "set print mixfix off .";
       "set trace select off .";
       "set trace condition on .";
       (if compact then "set trace substitution off ."
        else "set trace substitution on .");
       (if compact then "set trace whole off ." else "set trace whole on .");
     ]
    @ (if compact then [ "set trace body off ." ] else [])
    @ (if root_trace then
         [ "trace select Program-ok ."; "set trace select on ." ]
       else [])
    @ [ "set trace on ."; "" ])

let sorted_script ~module_text ~start ~compact ~root_trace =
  module_text ^ "\n"
  ^ trace_commands ~compact ~root_trace
  ^ "reduce in SPEC : " ^ start ^ " .\nquit\n"

let whitespace = function ' ' | '\t' | '\r' | '\n' -> true | _ -> false

let normalized_space text =
  String.to_seq text
  |> Seq.filter (fun c -> not (whitespace c))
  |> String.of_seq

let checked_sorted_result ~log ~saved =
  let lines = String.split_on_char '\n' log in
  let nonempty = List.filter (fun line -> String.trim line <> "") lines in
  ensure "sorted log is truncated (missing final Bye.)"
    (match List.rev nonempty with
    | last :: _ -> String.trim last = "Bye."
    | [] -> false);
  let results = List.filter (String.starts_with ~prefix:"result ") lines in
  ensure "sorted log must contain exactly one result" (List.length results = 1);
  let header = List.hd results in
  let colon =
    match String.index_opt header ':' with
    | Some i when i > String.length "result " -> i
    | _ -> failwith "malformed sorted result header"
  in
  let first =
    String.sub header (colon + 1) (String.length header - colon - 1)
  in
  let rec after_header = function
    | [] -> []
    | line :: rest -> if line = header then rest else after_header rest
  in
  let rec continuation acc = function
    | line :: rest
      when String.length line > 0 && (line.[0] = ' ' || line.[0] = '\t') ->
        continuation (line :: acc) rest
    | _ -> List.rev acc
  in
  let term =
    String.concat "\n" (first :: continuation [] (after_header lines))
  in
  (* Structural object syntax has no native string literals. Parsing before
     whitespace comparison rejects incomplete or token-split result terms. *)
  ignore (Trace.parse_term term |> ok);
  ignore (Trace.parse_term saved |> ok);
  ensure "saved sorted result differs from sorted log result"
    (normalized_space term = normalized_space saved);
  term

type prepared = {
  compiled : Rewrite.compilation;
  start : R.term;
  sorted_start : string;
  sliced : R.t;
  proof_sliced : R.t;
  problem : Rewrite.Termination.problem;
  provenance : U.rule_origin list;
  analysis_indices : int array;
  expected : Lang.Il.value list;
}

let prepare p4 include_dir specs =
  let spec = Rewrite_cli.Common.load_spec specs |> spectec_ok in
  let frontend = Rewrite_cli.P4_frontend.get () |> spectec_ok in
  let input = frontend.parse ~includes:[ include_dir ] p4 |> spectec_ok in
  let expected =
    frontend.typecheck ~spec_al:spec ~includes:[ include_dir ] p4 |> spectec_ok
  in
  let compiled = Rewrite.compile ~target:Rewrite.Analysis spec in
  let start =
    T.start_app compiled.spec compiled.system "Program_ok" [ input ]
  in
  let sliced = R.slice compiled.system ~roots:(R.heads_of_term start) in
  let problem = Rewrite.Termination.prepare sliced |> ok in
  let proof_sliced = Rewrite.Termination.proof_surface sliced in
  let unraveled = U.unconditional_rules proof_sliced |> ok in
  ensure "provenance changed exact ordered proof rules"
    (unraveled.unconditional = problem.input.rules);
  (* Slice keeps the original record identities and declaration order. Never
     recover this identity by structural equality: duplicate equations exist. *)
  let remaining = ref sliced.rules in
  let indices = ref [] in
  List.iteri
    (fun index rule ->
      match !remaining with
      | first :: rest when first == rule ->
          indices := index :: !indices;
          remaining := rest
      | _ -> ())
    compiled.system.rules;
  ensure "slice no longer preserves original rule identities" (!remaining = []);
  let sorted_start =
    Rewrite.To_mfe.start_app compiled.spec compiled.system "Program_ok"
      [ input ]
  in
  {
    compiled;
    start;
    sorted_start;
    sliced;
    proof_sliced;
    problem;
    provenance = unraveled.provenance;
    analysis_indices = Array.of_list (List.rev !indices);
    expected;
  }

let provenance_text p =
  "analysis_rule\tfirst_trs_rule\trule_count\tcondition_order\n"
  ^ String.concat ""
      (List.map
         (fun (g : U.rule_origin) ->
           Printf.sprintf "%d\t%d\t%d\t%s\n"
             p.analysis_indices.(g.source_rule)
             g.first_trs_rule g.rule_count
             (String.concat "," (List.map string_of_int g.condition_order)))
         p.provenance)

let conditions_text p =
  let analysis = Array.of_list p.sliced.rules in
  let proof = Array.of_list p.proof_sliced.rules in
  "analysis_rule\tanalysis_condition\tscheduled_slot\tproducer\tconsumer\tanalysis_subject\tanalysis_pattern\tproof_subject\tproof_pattern\n"
  ^ String.concat ""
      (List.concat_map
         (fun (g : U.rule_origin) ->
           let original = Array.of_list analysis.(g.source_rule).conds in
           let restored = Array.of_list proof.(g.source_rule).conds in
           ensure "proof surface changed condition cardinality"
             (Array.length original = Array.length restored);
           List.mapi
             (fun slot condition ->
               let subject, pattern = original.(condition) in
               let proof_subject, proof_pattern = restored.(condition) in
               Printf.sprintf "%d\t%d\t%d\t%d\t%d\t%s\t%s\t%s\t%s\n"
                 p.analysis_indices.(g.source_rule)
                 condition slot (g.first_trs_rule + slot)
                 (g.first_trs_rule + slot + 1)
                 (R.string_of_term subject) (R.string_of_term pattern)
                 (R.string_of_term proof_subject)
                 (R.string_of_term proof_pattern))
             g.condition_order)
         p.provenance)

let symbol_map_text p =
  let symbols =
    List.concat_map R.refs_of_rule p.compiled.system.rules
    @ R.heads_of_term p.start
    @ List.concat_map
        (fun (l, r) -> R.heads_of_term l @ R.heads_of_term r)
        p.problem.input.rules
    |> List.sort_uniq String.compare
  in
  let reverse = Hashtbl.create (List.length symbols) in
  String.concat ""
    (List.map
       (fun raw ->
         let maude = Rewrite.Maude_ident.id raw in
         (match Hashtbl.find_opt reverse maude with
         | Some other when other <> raw ->
             failwith ("non-injective Maude symbol map: " ^ other ^ " / " ^ raw)
         | _ -> Hashtbl.replace reverse maude raw);
         raw ^ "\t" ^ maude ^ "\n")
       symbols)

let metadata_text p p4 include_dir specs =
  String.concat "\n"
    ([
       "format\tTRS-GUIDED-EXPERIMENT-1";
       "timezone\tAsia/Seoul";
       "p4\t" ^ p4;
       "p4_digest\t" ^ file_digest p4;
       "include\t" ^ include_dir;
       "rules_digest\t" ^ digest (Trace.rules_text p.problem.input.rules);
       "analysis_rules\t" ^ string_of_int (List.length p.compiled.system.rules);
       "slice_rules\t" ^ string_of_int (List.length p.sliced.rules);
       "trs_rules\t" ^ string_of_int (List.length p.problem.input.rules);
     ]
    @ List.concat_map
        (fun spec -> [ "spec\t" ^ spec; "spec_digest\t" ^ file_digest spec ])
        specs
    @ [ "" ])

let export ~compact ~root_trace out p4 include_dir specs =
  ensure "export requires a fresh output directory" (not (Sys.file_exists out));
  let begun = Unix.gettimeofday () in
  let p = prepare p4 include_dir specs in
  let symbols = symbol_map_text p in
  let module_text =
    Rewrite.To_mfe.module_of_system ~full_maude:false ~rule_labels:true
      p.compiled.spec p.compiled.system
  in
  Unix.mkdir out 0o755;
  let save name = write (Filename.concat out name) in
  save "start.term" (R.string_of_term p.start ^ "\n");
  save "rules.tsv" (Trace.rules_text p.problem.input.rules);
  save "rules.json" (rules_json p.problem.input.rules);
  save "proof.trs" p.problem.input.tpdb;
  save "provenance.tsv" (provenance_text p);
  save "conditions.tsv" (conditions_text p);
  save "symbol-map.tsv" symbols;
  save "sorted-start.term" (p.sorted_start ^ "\n");
  save "sorted.maude"
    (sorted_script ~module_text ~start:p.sorted_start ~compact ~root_trace);
  save "interp.txt" (show (canonical p.expected));
  save "metadata.tsv" (metadata_text p p4 include_dir specs);
  Printf.printf "export=OK\nrules=%d\nseconds=%.6f\n%!"
    (List.length p.problem.input.rules)
    (Unix.gettimeofday () -. begun)

let checked_sorted_bundle p ~get p4 include_dir specs =
  ensure "bundle input identity differs from current input"
    (get "metadata.tsv" = metadata_text p p4 include_dir specs);
  ensure "bundle start differs from re-encoded input"
    (ok (Trace.parse_term (get "start.term")) = p.start);
  ensure "bundle sorted start differs from re-encoded input"
    (String.trim (get "sorted-start.term") = p.sorted_start);
  let module_text =
    Rewrite.To_mfe.module_of_system ~full_maude:false ~rule_labels:true
      p.compiled.spec p.compiled.system
  in
  let saved_script = get "sorted.maude" in
  ensure "saved sorted module or commands differ from current input"
    (List.exists
       (fun (compact, root_trace) ->
         saved_script
         = sorted_script ~module_text ~start:p.sorted_start ~compact ~root_trace)
       [ (false, false); (true, false); (true, true) ]);
  let sorted_term =
    checked_sorted_result ~log:(get "sorted.log")
      ~saved:(get "sorted-result.txt")
  in
  ensure "saved interpreter result differs from current interpreter"
    (get "interp.txt" = show (canonical p.expected));
  let sorted =
    Decode.values_of_result p.compiled.spec ~rel:"Program_ok"
      ~system:p.compiled.system sorted_term
  in
  ensure "sorted result differs from interpreter" (equal sorted p.expected);
  sorted

let verify out p4 include_dir specs =
  let begun = Unix.gettimeofday () in
  let p = prepare p4 include_dir specs in
  let get name = read (Filename.concat out name) in
  ensure "bundle rules differ from exact prepared rules"
    (get "rules.tsv" = Trace.rules_text p.problem.input.rules);
  ensure "bundle structural JSON rules differ from exact prepared rules"
    (get "rules.json" = rules_json p.problem.input.rules);
  ensure "bundle proof TRS differs from exact prepared TRS"
    (get "proof.trs" = p.problem.input.tpdb);
  ensure "bundle provenance differs from current input"
    (get "provenance.tsv" = provenance_text p);
  ensure "bundle condition provenance differs from current input"
    (get "conditions.tsv" = conditions_text p);
  ensure "bundle symbol map differs from current input"
    (get "symbol-map.tsv" = symbol_map_text p);
  let sorted = checked_sorted_bundle p ~get p4 include_dir specs in
  let doc = Trace.decode (get "witness.trace") |> ok in
  ensure "trace start differs from re-encoded input" (doc.start = p.start);
  let term = Trace.replay ~rules:p.problem.input.rules doc |> ok in
  let engine = T.create p.problem.input.rules |> ok in
  ensure "witness contains a defined symbol" (not (T.has_defined engine term));
  ensure "witness is not a raw normal form" (T.steps engine term = []);
  let actual =
    Decode.values_of_term p.compiled.spec ~rel:"Program_ok"
      ~system:p.compiled.system term
  in
  ensure "TRS result differs from interpreter" (equal actual p.expected);
  ensure "TRS result differs from sorted result" (equal actual sorted);
  Printf.printf
    "verify=OK\n\
     reencoded_start=OK\n\
     exact_rules=OK\n\
     replay=OK\n\
     constructor_normal_form=OK\n\
     interpreter_match=OK\n\
     sorted_match=OK\n\
     sorted_module=OK\n\
     sorted_log=OK\n\
     steps=%d\n\
     seconds=%.6f\n\
     %!"
    (List.length doc.witness.trace)
    (Unix.gettimeofday () -. begun)

let check_sorted out p4 include_dir specs =
  let begun = Unix.gettimeofday () in
  let p = prepare p4 include_dir specs in
  let get name = read (Filename.concat out name) in
  ignore (checked_sorted_bundle p ~get p4 include_dir specs);
  Printf.printf
    "check_sorted=OK\n\
     sorted_module=OK\n\
     sorted_log=OK\n\
     sorted_interpreter_match=OK\n\
     seconds=%.6f\n\
     %!"
    (Unix.gettimeofday () -. begun)

let () =
  try
    match Array.to_list Sys.argv with
    | [ _; "log-fixture"; log; result ] ->
        ignore (checked_sorted_result ~log:(read log) ~saved:(read result));
        print_endline "log=OK"
    | [ _; "json-fixture" ] ->
        let name =
          "(typedExpressionIR, typedExpressionIR)' "
          ^ String.init 8 (fun i ->
                Char.chr (List.nth [ 34; 92; 10; 9; 13; 8; 0; 31 ] i))
        in
        print_string
          (rules_json [ (R.App ("fixture", [ R.Var name ]), R.Var name) ])
    | _ :: command :: out :: p4 :: include_dir :: (_ :: _ as specs) -> (
        match command with
        | "export" ->
            export ~compact:false ~root_trace:false out p4 include_dir specs
        | "export-compact" ->
            export ~compact:true ~root_trace:false out p4 include_dir specs
        | "export-root-trace" ->
            export ~compact:true ~root_trace:true out p4 include_dir specs
        | "verify" -> verify out p4 include_dir specs
        | "check-sorted" -> check_sorted out p4 include_dir specs
        | _ ->
            failwith
              "expected export, export-compact, export-root-trace, verify, or \
               check-sorted")
    | _ ->
        failwith
          "usage: trs_guided_experiment \
           (export|export-compact|export-root-trace|verify|check-sorted) OUT \
           P4 INCLUDE SPEC..."
  with Failure message | Sys_error message | Decode.Parse_error message ->
    Printf.eprintf "error=%s\n%!" message;
    exit 1

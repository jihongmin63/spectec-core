(* Target state and builtin bindings copied unchanged from spectec/targets/p4/p4.ml. *)
module Audit_target : Interp.Target.S = struct
  let builtins = Builtins_p4.builtins @ Builtins_p4.Ebpf.builtins
  let opaque_types = Builtins_p4.Ebpf.opaque_types

  (* The cache drops the result of a call that advanced [tid_counter], unless
     [is_impure_func] or [is_impure_rel] accepts the callee's name. *)
  let tid_counter = ref 0
  let state_version = tid_counter

  let with_state f =
    let previous_tid_counter = !tid_counter in
    tid_counter := 0;
    let fresh_tid () =
      let tid = "FRESH__" ^ string_of_int !tid_counter in
      incr tid_counter;
      tid
    in
    Fun.protect
      (fun () -> Builtins_p4.Fresh.GlobalTidProvider.with_provider fresh_tid f)
      ~finally:(fun () -> tid_counter := previous_tid_counter)

  (* The cache stores the result of a call to one of these functions or
     relations even when the call advanced [tid_counter]. *)
  let is_impure_func = function
    | "bound" | "merge_constraint" | "merge_constraint'" | "nestable_struct"
    | "nestable_struct_in_header" | "find_map" ->
        true
    | _ -> false

  let is_impure_rel = function
    | "Cast_expl" | "Cast_impl" | "Type_wf" | "Type_alpha" -> true
    | _ -> false
end
module V = Lang.Il.Value
open Common.Annotated
exception Bounded_stop
let constructor_limit = ref 32
let selected = ref ""
let check_inputs = ref (fun (_ : string) (_ : V.t list) -> ())
let checked_inputs = ref 0
let constructor_entries = ref 0
let constructor_exits = ref 0
let all_entries = ref 0
let fingerprints = ref []
let path_lengths = ref []
let field_name a = Lang.Xl.Atom.to_string a.it
let previous_projection : V.t list option ref = ref None
let projected_value (v : V.t) =
  match v.it with
  | Lang.Il.StructV fields when List.exists (fun (a, _) -> field_name a = "PATH") fields ->
      let kept = List.filter (fun (a, _) -> field_name a <> "PATH") fields in
      V.Make.record v.note.typ kept
  | _ -> v
let normalized_value v = V.to_string (projected_value v)
let path_length inputs =
  List.find_map (fun (v : V.t) -> match v.it with
    | Lang.Il.StructV fields -> List.find_map (fun (a, v) ->
        if field_name a = "PATH" then Some (List.length (V.get_list v)) else None) fields
    | _ -> None) inputs
module Observer = struct
  let static_dependencies = []
  let init ~spec:_ = ()
  let handle_value = None
  let finish () = ()
  let handle = function
    | Instrumentation.Event.Rel_enter { id; inputs; _ } ->
      !check_inputs id inputs;
      incr checked_inputs;
      incr all_entries;
      Printf.printf "REL_ENTER\t%s\n%!" id;
      if id = !selected then List.iteri (fun i v -> Printf.printf "TARGET_INPUT\t%d\t%s\n%!" i (V.to_string v)) inputs;
      if id = "Constructor_call" then begin
        incr constructor_entries;
        let projection = List.map projected_value inputs in
        let equal_previous = match !previous_projection with
          | None -> false
          | Some previous -> List.length previous = List.length projection && List.for_all2 V.eq previous projection in
        previous_projection := Some projection;
        Printf.printf "PROJECTION_EQUAL_PREVIOUS\t%b\n%!" equal_previous;
        let normalized = String.concat "\n" (List.map normalized_value inputs) in
        let fingerprint = Digest.to_hex (Digest.string normalized) in
        fingerprints := fingerprint :: !fingerprints;
        let path = Option.value (path_length inputs) ~default:(-1) in
        path_lengths := path :: !path_lengths;
        Printf.printf "CONSTRUCTOR\t%d\texits=%d\tpath_length=%d\twithout_PATH=%s\n%!" !constructor_entries !constructor_exits path fingerprint;
        List.iteri (fun i v -> Printf.printf "CONSTRUCTOR_INPUT\t%d\t%d\t%s\n%!" !constructor_entries i (V.to_string v)) inputs;
        if !constructor_entries >= !constructor_limit then raise Bounded_stop
      end
    | Instrumentation.Event.Rel_exit { id; success; _ } ->
      if id = "Constructor_call" then incr constructor_exits;
      Printf.printf "REL_EXIT\t%s\t%b\n%!" id success
    | Instrumentation.Event.Rule_enter { id; rule_id; _ } ->
      Printf.printf "RULE_ENTER\t%s\t%s\n%!" id rule_id
    | _ -> ()
end
let error e =
  e |> Spectec.Error.to_diagnostics
  |> Spectec.Diagnostic.Render.render_bag ~ansi:Spectec.Diagnostic.Ansi.plain
let get = function Ok x -> x | Error e -> failwith (error e)
let interp_get = function Ok x -> x | Error e ->
  failwith (e |> Interp.error_to_diagnostic |> Spectec.Diagnostic.Bag.singleton
    |> Spectec.Diagnostic.Render.render_bag ~ansi:Spectec.Diagnostic.Ansi.plain)
let main () =
  let specdir = Sys.argv.(1) and witness = Sys.argv.(2) and wrapper = Sys.argv.(3) in
  selected := Sys.argv.(4);
  let mode = if Array.length Sys.argv > 5 then Sys.argv.(5) else "IL" in
  if Array.length Sys.argv > 6 then constructor_limit := int_of_string Sys.argv.(6);
  let files = Spectec.collect_spec_files specdir @ [witness] in
  let spec = Spectec.parse_spec_files files |> get |> Spectec.elaborate_and_algorithmize |> get in
  let type_defs = List.filter_map (fun (d : Lang.Al.def) -> match d.it with
    | Lang.Al.TypD {synid; tparams; deftyp} -> Some (synid.it, (tparams, deftyp))
    | _ -> None) spec in
  let rel_types = List.filter_map (fun (d : Lang.Al.def) -> match d.it with
    | Lang.Al.RelD {relid; reltyp; _} -> Some (relid.it, Lang.Il.Mode.inputs reltyp.it)
    | _ -> None) spec in
  let opaque_types = match Interp.Opaque_types.make Audit_target.opaque_types with
    | Ok x -> x | Error e -> failwith e in
  check_inputs := (fun id inputs ->
    match Interp.Value_typecheck.check_values ~opaque_types
      ~find_typdef_opt:(fun id -> List.assoc_opt id.it type_defs)
      ~typs:(List.assoc id rel_types) inputs with
    | Ok () -> ()
    | Error e -> failwith ("INPUT_TYPE_ERROR " ^ id ^ ": " ^ e));
  Printf.printf "COMPILED\t%d\t%s\n%!" (List.length files) mode;
  let sl = lazy (Spectec.structure spec) in
  let ispec = if mode = "IL" then Instrumentation.Static.IlSpec spec else SlSpec (Lazy.force sl) in
  let config : Instrumentation.Handler.Config.t = {
    name="nontermination-audit"; modes=[`IL; `SL]; handler=(module Observer);
    output=Instrumentation.Output.stdout } in
  let eval () = Interp.with_target_state (module Audit_target) (fun state ->
    let context = (if mode = "IL" then Interp.context_of_il_spec state spec
                   else Interp.context_of_sl_spec state (Lazy.force sl)) |> interp_get in
    match Interp.eval_rel context ~rel:wrapper ~values:[] with
    | Ok values -> Printf.printf "RESULT\tRETURNED\t%s\n%!" (String.concat "; " (List.map V.to_string values))
    | Error e -> Printf.printf "RESULT\tEVALUATION_ERROR\n%s\n%!"
        (e |> Interp.error_to_diagnostic |> Spectec.Diagnostic.Bag.singleton
          |> Spectec.Diagnostic.Render.render_bag ~ansi:Spectec.Diagnostic.Ansi.plain)) in
  (try Instrumentation.with_instrumentation [config] ispec eval
   with Bounded_stop -> Printf.printf "RESULT\tBOUNDED_REPEAT\n%!");
  Printf.printf "INPUT_CHECKS\t%d\n%!" !checked_inputs;
  Printf.printf "COUNTS\tconstructor_entries=%d\tconstructor_exits=%d\trelation_entries=%d\n%!" !constructor_entries !constructor_exits !all_entries;
  Printf.printf "FINGERPRINTS\t%s\n%!" (String.concat "," (List.rev !fingerprints));
  Printf.printf "PATH_LENGTHS\t%s\n%!" (String.concat "," (List.map string_of_int (List.rev !path_lengths)))
let () = try main () with e -> Printf.eprintf "HARNESS_ERROR\t%s\n%!" (Printexc.to_string e); exit 2

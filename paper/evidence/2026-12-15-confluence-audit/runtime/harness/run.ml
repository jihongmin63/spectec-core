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
let selected = "partition_parameterListIR"
let check_inputs = ref (fun (_ : V.t list) -> ())
let checks = ref 0
module Observer = struct
  let static_dependencies = []
  let init ~spec:_ = ()
  let handle_value = None
  let finish () = ()
  let handle = function
    | Instrumentation.Event.Func_enter {id; inputs; _} when id = selected ->
      !check_inputs inputs; incr checks;
      Printf.printf "INPUT_TYPECHECK\tOK\n%!";
      List.iteri (fun i v -> Printf.printf "INPUT\t%d\t%s\n%!" i (V.to_string v)) inputs
    | Instrumentation.Event.Func_exit {id; output; _} when id = selected ->
      Option.iter (fun v -> Printf.printf "FUNCTION_RESULT\t%s\n%!" (V.to_string v)) output
    | Instrumentation.Event.Clause_enter {id; clause_idx; _} when id = selected ->
      Printf.printf "CLAUSE_ENTER\t%d\n%!" clause_idx
    | Instrumentation.Event.Clause_exit {id; clause_idx; success; _} when id = selected ->
      Printf.printf "CLAUSE_EXIT\t%d\t%b\n%!" clause_idx success
    | _ -> ()
end
let error e = e |> Spectec.Error.to_diagnostics |> Spectec.Diagnostic.Render.render_bag ~ansi:Spectec.Diagnostic.Ansi.plain
let get = function Ok x -> x | Error e -> failwith (error e)
let interp_get = function Ok x -> x | Error e -> failwith (e |> Interp.error_to_diagnostic |> Spectec.Diagnostic.Bag.singleton |> Spectec.Diagnostic.Render.render_bag ~ansi:Spectec.Diagnostic.Ansi.plain)
let main () =
 let specdir=Sys.argv.(1) and witness=Sys.argv.(2) and wrapper=Sys.argv.(3) and mode=Sys.argv.(4) and selection=Sys.argv.(5) in
 let deterministic = Sys.argv.(6) = "true" in
 let spec = Spectec.parse_spec_files (Spectec.collect_spec_files specdir @ [witness]) |> get |> Spectec.elaborate_and_algorithmize |> get in
 let type_defs = List.filter_map (fun (d:Lang.Al.def) -> match d.it with Lang.Al.TypD {synid;tparams;deftyp} -> Some(synid.it,(tparams,deftyp)) | _ -> None) spec in
 let types = List.find_map (fun (d:Lang.Al.def) -> match d.it with Lang.Al.DecD {defid;params;_} when defid.it=selected -> Some(List.map (fun (p:Lang.Il.param) -> match p.it with Lang.Il.ExpP t -> t | _ -> failwith "unexpected parameter") params) | _ -> None) spec |> Option.get in
 let opaque_types = match Interp.Opaque_types.make Audit_target.opaque_types with Ok x -> x | Error e -> failwith e in
 check_inputs := (fun inputs -> match Interp.Value_typecheck.check_values ~opaque_types ~find_typdef_opt:(fun id -> List.assoc_opt id.it type_defs) ~typs:types inputs with Ok () -> () | Error e -> failwith ("INPUT_TYPE_ERROR "^e));
 let spec = if selection="all" then spec else List.map (fun (d:Lang.Al.def) -> match d.it with
  | Lang.Al.DecD ({defid;clauses;_} as f) when defid.it=selected ->
    let selected_idx=int_of_string selection in
    let kept=List.filteri (fun i _ -> i=0 || i=selected_idx) clauses in
    Printf.printf "BRANCH_OBSERVER\tkept original clauses 0,%d; bodies and premises unchanged\n%!" selected_idx;
    {d with it=Lang.Al.DecD {f with clauses=kept}}
  | _ -> d) spec in
 Printf.printf "CONFIG\tmode=%s\tclauses=%s\tdeterminism=%b\n%!" mode selection deterministic;
 let sl=lazy (Spectec.structure spec) in
 let ispec=if mode="IL" then Instrumentation.Static.IlSpec spec else SlSpec(Lazy.force sl) in
 let config:Instrumentation.Handler.Config.t={name="confluence-audit";modes=[`IL;`SL];handler=(module Observer);output=Instrumentation.Output.stdout} in
 Instrumentation.with_instrumentation [config] ispec (fun () -> Interp.with_target_state (module Audit_target) (fun state ->
  let context=(if mode="IL" then Interp.context_of_il_spec ~check_determinism:deterministic state spec else Interp.context_of_sl_spec ~check_determinism:deterministic state (Lazy.force sl)) |> interp_get in
  match Interp.eval_rel context ~rel:wrapper ~values:[] with
  | Ok values -> Printf.printf "RESULT\tRETURNED\t%s\n%!" (String.concat "; " (List.map V.to_string values))
  | Error e -> Printf.printf "RESULT\tEVALUATION_ERROR\n%s\n%!" (e |> Interp.error_to_diagnostic |> Spectec.Diagnostic.Bag.singleton |> Spectec.Diagnostic.Render.render_bag ~ansi:Spectec.Diagnostic.Ansi.plain)));
 Printf.printf "INPUT_CHECKS\t%d\n%!" !checks
let () = try main () with e -> Printf.eprintf "HARNESS_ERROR\t%s\n%!" (Printexc.to_string e);exit 2

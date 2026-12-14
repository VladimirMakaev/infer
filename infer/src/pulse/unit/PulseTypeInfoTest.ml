(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

open! IStd
open PulseBasicInterface
open PulseDomainInterface

let class_name =
  Typ.Name.Cpp.from_qual_name Typ.NoTemplate ~is_union:false
    (QualifiedCppName.of_list ["std"; "type_info"])


let object_typ = Typ.mk_struct class_name

let reference_typ = Typ.mk_ptr ~ptr_kind:Pk_lvalue_reference object_typ

let path = PathContext.initial

let location = Location.dummy

let with_setup f =
  let tenv = Tenv.create () in
  let procname = Procname.from_string_c_fun "type_info_test" in
  let attributes = ProcAttributes.default (SourceFile.invalid "type_info_test") procname in
  let analysis_data : PulseSummary.t Absint.InterproceduralAnalysis.t =
    { proc_desc= Procdesc.from_proc_attributes attributes
    ; tenv
    ; err_log= Absint.Errlog.empty ()
    ; analyze_dependency=
        (fun ?specialization:_ _ -> Logging.die InternalError "unexpected dependency")
    ; add_errlog= (fun _ _ -> Logging.die InternalError "unexpected foreign error log") }
  in
  let saved_state = AnalysisGlobalState.save () in
  Exn.protect
    ~finally:(fun () -> AnalysisGlobalState.restore saved_state)
    ~f:(fun () ->
      PulseContext.with_context_for_testing ~proc_desc:analysis_data.proc_desc ~tenv ~f:(fun () ->
          f analysis_data (AbductiveDomain.mk_initial tenv attributes) ) )


let arg typ exp value = {FuncArg.typ; exp; arg_payload= ValueOrigin.unknown value}

let run ?(call_flags = CallFlags.default)
    (analysis_data : PulseSummary.t Absint.InterproceduralAnalysis.t) astate callee_procname ret_typ
    args =
  let ret_id = Ident.create_fresh Ident.knormal in
  let data : PulseModelsImport.model_data =
    { analysis_data
    ; dispatch_call_eval_args=
        (fun _ _ _ _ _ _ _ _ _ _ -> Logging.die InternalError "unexpected delegated call")
    ; path
    ; location
    ; callee_procname
    ; ret= (ret_id, ret_typ)
    ; call_flags }
  in
  let model = PulseModels.dispatch analysis_data.tenv callee_procname args |> Option.value_exn in
  let results, _ = model data astate NonDisjDomain.bottom in
  (ret_id, results)


let continuing = function
  | [PulseResult.Ok (ExecutionDomain.ContinueProgram astate)] ->
      astate
  | _ ->
      Logging.die InternalError "expected exactly one successful model state"


let result_value ret_id astate = PulseOperations.read_id ret_id astate |> Option.value_exn

let sat_ok = function
  | Sat (PulseResult.Ok value) ->
      value
  | _ ->
      Logging.die InternalError "expected satisfiable successful state"


let permits_int astate value integer =
  match PulseArithmetic.and_eq_int value (IntLit.of_int integer) astate with
  | Sat (PulseResult.Ok _) ->
      true
  | _ ->
      false


(* How the frontend passes an evaluated operand: as a reference when it is accessed, or with the
   type of the pointer it is reached through when typeid throws std::bad_typeid if that pointer is
   null. *)
type operand_kind = Accessed | Through_pointer

let operand_object_typ =
  Typ.mk_struct
    (Typ.Name.Cpp.from_qual_name Typ.NoTemplate ~is_union:false
       (QualifiedCppName.of_list ["Polymorphic"]) )


let operand kind value =
  let ptr_kind =
    match kind with Accessed -> Typ.Pk_lvalue_reference | Through_pointer -> Typ.Pk_pointer
  in
  arg (Typ.mk_ptr ~ptr_kind operand_object_typ) (Exp.Var (Ident.create_fresh Ident.knormal)) value


(* the frontend's call, which returns the address of the [std::type_info] object; [caught] when a
   handler of the procedure receives its exception *)
let run_typeid ?(caught = false) analysis_data astate operand_opt =
  let size =
    Exp.Sizeof
      {typ= object_typ; nbytes= None; dynamic_length= None; subtype= Subtype.exact; nullable= false}
  in
  let size_arg = arg StdTyp.void size (AbstractValue.mk_fresh (), ValueHistory.epoch) in
  let operands =
    Option.value_map operand_opt ~default:[] ~f:(fun (kind, value) -> [operand kind value])
  in
  run
    ~call_flags:{CallFlags.default with cf_bad_typeid_caught= caught}
    analysis_data astate BuiltinDecl.__cxx_typeid (Typ.mk_ptr object_typ) (size_arg :: operands)


let typeid ?operand analysis_data astate =
  let ret_id, results = run_typeid analysis_data astate operand in
  let astate = continuing results in
  (astate, result_value ret_id astate)


let method_name method_name =
  Procname.ObjC_Cpp
    (Procname.ObjC_Cpp.make class_name method_name (CPPMethod None) Typ.NoTemplate [])


let receiver value = arg reference_typ (Exp.Var (Ident.create_fresh Ident.knormal)) value

let continuing_states results =
  List.filter_map results ~f:(function
    | PulseResult.Ok (ExecutionDomain.ContinueProgram astate) ->
        Some astate
    | _ ->
        None )


let typeid_results ?caught analysis_data astate kind value =
  snd (run_typeid ?caught analysis_data astate (Some (kind, value)))


let null_operand astate =
  (* Evaluate the literal as the caller does, including its invalid-address attribute. *)
  PulseOperations.eval path Read location (Exp.Const (Cint IntLit.zero)) astate |> sat_ok


let has_errors = function
  | PulseResult.Recoverable (_, errors) ->
      not (List.is_empty errors)
  | FatalError _ ->
      true
  | Ok _ ->
      false


let is_exception = function
  | PulseResult.Ok (ExecutionDomain.ExceptionRaised _) ->
      true
  | _ ->
      false


let name analysis_data astate descriptor =
  let ret_id, results =
    run analysis_data astate (method_name "name") (Typ.mk_ptr StdTyp.char) [receiver descriptor]
  in
  let astate = continuing results in
  (astate, result_value ret_id astate)


let equal analysis_data astate left right =
  let ret_id, results =
    run analysis_data astate (method_name "operator==") StdTyp.int [receiver left; receiver right]
  in
  let astate = continuing results in
  (* Nondeterministic model returns are materialized lazily when the caller reads them. *)
  PulseOperations.eval_ident ret_id astate


let%test "descriptor is non-null without asserting an exact implementation type" =
  with_setup (fun data astate ->
      let astate, (descriptor, _) = typeid data astate in
      (not (permits_int astate descriptor 0))
      && Option.is_none (PulseArithmetic.get_dynamic_type descriptor astate) )


let%test "name storage is stable, non-null, and readable" =
  with_setup (fun data astate ->
      let astate, descriptor = typeid data astate in
      let astate, first_name = name data astate descriptor in
      let astate, second_name = name data astate descriptor in
      let readable =
        match PulseOperations.check_addr_access path Read location first_name astate with
        | PulseResult.Ok _ ->
            true
        | _ ->
            false
      in
      readable
      && (not (permits_int astate (fst first_name) 0))
      && AbductiveDomain.is_known_equal astate (fst first_name) (fst second_name) )


let%test "a descriptor compares equal to its own reference" =
  with_setup (fun data astate ->
      let astate, descriptor = typeid data astate in
      let astate, result = equal data astate descriptor descriptor in
      permits_int astate (fst result) 1 && not (permits_int astate (fst result) 0) )


let%test "separate descriptors retain both possible type identity results" =
  with_setup (fun data astate ->
      let astate, left = typeid data astate in
      let astate, right = typeid data astate in
      let astate, result = equal data astate left right in
      permits_int astate (fst result) 0 && permits_int astate (fst result) 1 )


let%test "an evaluated operand retains its stored value" =
  with_setup (fun data astate ->
      let operand = (AbstractValue.mk_fresh (), ValueHistory.epoch) in
      let astate = PulseArithmetic.and_positive (fst operand) astate |> sat_ok in
      let stored = (AbstractValue.mk_fresh (), ValueHistory.epoch) in
      let astate = PulseArithmetic.and_eq_int (fst stored) (IntLit.of_int 42) astate |> sat_ok in
      let astate =
        PulseOperations.write_deref path location ~ref:operand ~obj:stored astate
        |> PulseResult.ok_exn
      in
      let astate, _ = typeid ~operand:(Through_pointer, operand) data astate in
      let astate, read_back =
        PulseOperations.eval_access path Read location operand Dereference astate
        |> PulseResult.ok_exn
      in
      let read_back = fst read_back in
      permits_int astate read_back 42 && not (permits_int astate read_back 0) )


let%test "a null pointer operand continues without an access error or an exception" =
  with_setup (fun data astate ->
      let astate, operand = null_operand astate in
      match typeid_results data astate Through_pointer operand with
      | [PulseResult.Ok (ExecutionDomain.ContinueProgram _)] ->
          true
      | _ ->
          false )


let%test "an unknown pointer operand continues as one state that keeps the null case" =
  with_setup (fun data astate ->
      (* a handler of a caller may catch the exception: no pruning, and no state of its own *)
      let operand = (AbstractValue.mk_fresh (), ValueHistory.epoch) in
      let results = typeid_results data astate Through_pointer operand in
      (not (List.exists results ~f:is_exception))
      &&
      match continuing_states results with
      | [astate] ->
          permits_int astate (fst operand) 0
      | _ ->
          false )


let%test "a caught null pointer operand throws bad_typeid instead of being accessed" =
  with_setup (fun data astate ->
      let astate, operand = null_operand astate in
      match typeid_results ~caught:true data astate Through_pointer operand with
      | [result] ->
          is_exception result
      | _ ->
          false )


let%test "a caught pointer operand that may be null continues as one state" =
  with_setup (fun data astate ->
      (* a state for the exception would take a disjunct from the paths that continue *)
      let operand = (AbstractValue.mk_fresh (), ValueHistory.epoch) in
      let results = typeid_results ~caught:true data astate Through_pointer operand in
      (not (List.exists results ~f:is_exception))
      &&
      match continuing_states results with
      | [astate] ->
          permits_int astate (fst operand) 0
      | _ ->
          false )


let%test "a null operand not reached through a pointer is an access error" =
  with_setup (fun data astate ->
      let astate, operand = null_operand astate in
      let results = typeid_results data astate Accessed operand in
      List.exists results ~f:has_errors && not (List.exists results ~f:is_exception) )


let%test "a deleted object reached through a pointer is an access error" =
  with_setup (fun data astate ->
      let operand = (AbstractValue.mk_fresh (), ValueHistory.epoch) in
      let astate = PulseArithmetic.and_positive (fst operand) astate |> sat_ok in
      let astate =
        PulseOperations.invalidate path PulseOperations.UntraceableAccess location
          Invalidation.CppDelete operand astate
      in
      let results = typeid_results data astate Through_pointer operand in
      List.exists results ~f:has_errors && not (List.exists results ~f:is_exception) )


let%test "test context is restored after a failure" =
  let saved_proc = PulseContext.proc_desc () in
  let saved_tenv = PulseContext.tenv () in
  let saved_widths = PulseContext.integer_widths () in
  let attributes =
    ProcAttributes.default
      (SourceFile.invalid "type_info_context_test")
      (Procname.from_string_c_fun "type_info_context_test")
  in
  let raised =
    try
      PulseContext.with_context_for_testing ~proc_desc:(Procdesc.from_proc_attributes attributes)
        ~tenv:(Tenv.create ()) ~f:(fun () -> raise Stdlib.Exit )
    with Stdlib.Exit -> true
  in
  raised
  && Option.equal phys_equal saved_proc (PulseContext.proc_desc ())
  && Option.equal phys_equal saved_tenv (PulseContext.tenv ())
  && Option.equal IntegerWidths.equal saved_widths (PulseContext.integer_widths ())

(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

open! IStd
module L = Logging
module IRAttributes = Attributes
open PulseBasicInterface
open PulseDomainInterface
open PulseOperationResult.Import
open PulseModelsImport

let value = Fieldname.make PulseOperations.pulse_model_type "__infer_backing_pointer"

let value_access = Access.FieldAccess value

let to_internal_value ?(access = value_access) path mode location value astate =
  PulseOperations.eval_access path mode location value access astate


let to_internal_value_deref ?access path mode location value astate =
  let* astate, pointer = to_internal_value ?access path Read location value astate in
  PulseOperations.eval_access path mode location pointer Dereference astate


let write_value ?access path location this ~value ~desc astate =
  let* astate, pointer = to_internal_value ?access path Read location this astate in
  let value_hist = (fst value, Hist.add_call path location desc (snd value)) in
  let+ astate = PulseOperations.write_deref path location ~ref:pointer ~obj:value_hist astate in
  (astate, (pointer, value_hist))


let assign_value_nullptr ?access ?nullable_origin path location this ~desc astate =
  let=* astate, (pointer, value) =
    write_value ?access path location this
      ~value:(AbstractValue.mk_fresh (), ValueHistory.epoch)
      ~desc astate
  in
  let++ astate = PulseArithmetic.and_eq_int (fst value) IntLit.zero astate in
  (* [nullable_origin] records WHY this pointer is null: which listed callee returned it. The
     MANAGED pointer is what the caller goes on to test and dereference -- through [get],
     [operator bool], a comparison with nullptr, or a copy -- so attaching the origin to it, and
     not to the smart pointer object, is what lets it survive all of those without each of them
     having to know about it. Callers that are not a nullable return pass nothing and are
     unchanged. *)
  let astate =
    Option.value_map nullable_origin ~default:astate ~f:(fun attribute ->
        AddressAttributes.add_one (fst value) attribute astate )
  in
  PulseOperations.invalidate path
    (MemoryAccess {pointer; access= Dereference; hist_obj_default= snd value})
    location (ConstantDereference IntLit.zero) value astate


let dereference this ~desc : model_no_non_disj =
 fun {path; location; ret= ret_id, _} astate ->
  let<*> astate, ((value_addr, value_hist) as value) =
    to_internal_value_deref path Write location this astate
  in
  (* Check dereference to show an error at the callsite of `operator*()` or `operator->()` *)
  let<+> astate, _ = PulseOperations.eval_access path Write location value Dereference astate in
  PulseOperations.write_id ret_id (value_addr, Hist.add_call path location desc value_hist) astate


let get this ~desc : model_no_non_disj =
 fun {path; location; ret= ret_id, _} astate ->
  let<+> astate, (value_addr, value_hist) =
    to_internal_value_deref path Read location this astate
  in
  PulseOperations.write_id ret_id (value_addr, Hist.add_call path location desc value_hist) astate


let at this index ~desc : model_no_non_disj =
 fun {path; location; ret} astate ->
  let event = Hist.call_event path location desc in
  let<*> astate, internal_array =
    PulseOperations.eval_deref_access path Read location this value_access astate
  in
  let<+> astate, (addr, hist) =
    PulseOperations.eval_access path Read location internal_array
      (ArrayAccess (StdTyp.void, fst index))
      astate
  in
  PulseOperations.write_id (fst ret) (addr, Hist.add_event event hist) astate


let swap this other ~desc : model_no_non_disj =
 fun {path; location} astate ->
  let<*> astate, this_value = to_internal_value_deref path Read location this astate in
  let<*> astate, other_value = to_internal_value_deref path Read location other astate in
  let<*> astate, _ = write_value path location this ~value:other_value ~desc astate in
  let<+> astate, _ = write_value path location other ~value:this_value ~desc astate in
  astate


(** [this] compared to null: on the null branch, the managed pointer is marked as compared to null
    as in the prune of a raw pointer. [result] gives the value returned on each branch. *)
let check_null this ~(result : is_null:bool -> AbstractValue.t -> AbductiveDomain.t -> _) ~desc :
    model_no_non_disj =
 fun {path; location; ret= ret_id, _} astate ->
  let<*> astate, pointer = to_internal_value path Read location this astate in
  let<*> astate, (value_addr, value_hist) =
    PulseOperations.eval_access path Write location pointer Dereference astate
  in
  let return ~is_null astate =
    let astate, ret_addr = result ~is_null value_addr astate in
    PulseOperations.write_id ret_id (ret_addr, Hist.single_call path location desc) astate
    |> Basic.ok_continue
  in
  let null =
    let compared_to_null = Invalidation.ComparedToNullInThisProcedure location in
    let event = ValueHistory.Invalidated (compared_to_null, location, path.PathContext.timestamp) in
    (* checking the pointer does not modify it *)
    let astate =
      AbductiveDomain.add_event_to_value_origin ~written:false path location event
        (ValueOrigin.InMemory {src= pointer; access= Dereference; dest= (value_addr, value_hist)})
        astate
      |> AddressAttributes.invalidate
           (value_addr, ValueHistory.sequence event value_hist)
           compared_to_null location
    in
    let<**> astate = PulseArithmetic.prune_eq_zero value_addr astate in
    return ~is_null:true astate
  in
  let non_null =
    let<**> astate = PulseArithmetic.prune_positive value_addr astate in
    return ~is_null:false astate
  in
  null @ non_null


let operator_bool this ~desc : model_no_non_disj =
  check_null this ~desc ~result:(fun ~is_null:_ value_addr astate -> (astate, value_addr))


(** [operator==] and [operator!=] between a smart pointer and [nullptr], in either order *)
let compare_with_nullptr ~equal this ~desc : model_no_non_disj =
  check_null this ~desc ~result:(fun ~is_null _ astate ->
      PulseArithmetic.absval_of_int astate
        (if Bool.equal is_null equal then IntLit.one else IntLit.zero) )


let find_element_type_common matchers tenv typ =
  match (Typ.strip_ptr typ).desc with
  | Tstruct name ->
      Tenv.find_map_supers tenv name ~f:(fun name _ -> matchers () name)
  | _ ->
      None


(* A custom deleter is a function pointer or an object of a class with a call operator. A
   [unique_ptr] keeps a function pointer in its [deleter] field, which stands for the deleter object
   otherwise. A [shared_ptr] keeps its deleter in the [deleter] field of its control block, i.e. of
   the cell holding its reference count, so that copies share it. *)
let deleter_access =
  Access.FieldAccess (Fieldname.make PulseOperations.pulse_model_type "__infer_backing_deleter")


let write_deleter path location this deleter astate =
  let* astate, field = PulseOperations.eval_access path Read location this deleter_access astate in
  PulseOperations.write_deref path location ~ref:field ~obj:deleter astate


let read_deleter path location this astate =
  PulseOperations.eval_deref_access path Read location this deleter_access astate


(** the type of the pointer managed by a smart pointer to [elem_typ], and how [std::default_delete]
    disposes of it *)
let pointer_type_and_delete (elem_typ : Typ.t) =
  match elem_typ.desc with
  | Tarray {elt} ->
      (Typ.mk_ptr elt, Invalidation.CppDeleteArray)
  | _ ->
      (Typ.mk_ptr elem_typ, Invalidation.CppDelete)


(** the call operator of [class_name], or of one of its superclasses, to call on a pointer of type
    [pointer_typ]: the only one, or the one taking exactly that type if it is overloaded *)
let find_call_operator tenv class_name ~pointer_typ =
  Tenv.find_map_supers tenv class_name ~f:(fun _ struct_opt ->
      let call_operators =
        Option.value_map struct_opt ~default:[] ~f:(fun {Struct.methods} ->
            List.filter_map methods ~f:(fun {Struct.name} ->
                if String.equal (Procname.get_method name) "operator()" then
                  match IRAttributes.load_formal_types name with
                  | [_this; formal] ->
                      Some (name, formal)
                  | _ ->
                      None
                else None ) )
      in
      match call_operators with
      | [(call_operator, _)] ->
          Some call_operator
      | _ ->
          List.find_map call_operators ~f:(fun (call_operator, formal) ->
              Option.some_if (Typ.equal_ignore_quals formal pointer_typ) call_operator ) )


let type_erased_function =
  QualifiedCppName.Match.of_fuzzy_qual_names ["folly::Function"; "std::function"]


(** the call operator to run a deleter of class [class_name] on a pointer of type [pointer_typ], if
    the deleter has no state: our deleter objects do not keep track of fields, of lambda captures,
    or of the callable wrapped by a type-erased function *)
let find_deleter_call_operator tenv class_name ~pointer_typ =
  let is_type_erased =
    match class_name with
    | Typ.CppClass {name} ->
        QualifiedCppName.Match.match_qualifiers type_erased_function name
    | _ ->
        false
  in
  let has_fields () =
    Tenv.mem_supers tenv class_name ~f:(fun _ struct_opt ->
        Option.exists struct_opt ~f:(fun {Struct.fields} -> not (List.is_empty fields)) )
  in
  if is_type_erased || has_fields () then None
  else
    find_call_operator tenv class_name ~pointer_typ
    |> Option.filter ~f:(fun call_operator ->
        Option.for_all (IRAttributes.load call_operator) ~f:(fun {ProcAttributes.captured} ->
            List.is_empty captured ) )


(* We need expressions corresponding to the values we pass to [free_or_delete] or to deleters. We
   don't have them so we create fake ones from fresh variables instead.

   One day we may need to store the [fake_ident] -> [value] into the stack of the abstract state too
   so that if something tries to re-evaluate the fake exp they will get the right value. *)
let mk_fake_arg value typ =
  { FuncArg.arg_payload= ValueOrigin.unknown value
  ; exp= Exp.Var (Ident.create_fresh Ident.kprimed)
  ; typ }


(** call [deleter] on [pointer]: either the function it points to or the call operator of its class.
    A deleter we cannot resolve is an unknown call, which may release the pointer. *)
let apply_custom_deleter ~desc deleter (pointer, pointer_typ) : model =
 fun {analysis_data; dispatch_call_eval_args; path; location; ret} astate non_disj ->
  let call_operator class_name obj =
    find_deleter_call_operator analysis_data.tenv class_name ~pointer_typ
    |> Option.map ~f:(fun callee ->
        (callee, [mk_fake_arg obj (Typ.mk_ptr (Typ.mk_struct class_name))]) )
  in
  let callee_and_args, astate =
    match deleter with
    | `Value ((value, _) as deleter) -> (
      match PulseArithmetic.get_dynamic_type value astate with
      | Some {typ= {desc= Tstruct (CFunction csig)}} ->
          (Some (Procname.C csig, []), astate)
      | Some {typ= {desc= Tstruct class_name}} ->
          (call_operator class_name deleter, astate)
      | _ ->
          (* callers may know what a function pointer coming from them points to *)
          (None, AbductiveDomain.add_need_dynamic_type_specialization value astate) )
    | `Object (class_name, obj) ->
        (call_operator class_name obj, astate)
    | `Unknown ->
        (None, astate)
  in
  match callee_and_args with
  | Some (callee, args) ->
      let pointer_arg =
        match List.last (IRAttributes.load_formal_types callee) with
        | Some formal_typ when Typ.is_reference formal_typ ->
            (* the deleter expects the address of a cell holding the pointer *)
            let copy = (AbstractValue.mk_fresh (), snd pointer) in
            let=* astate =
              PulseOperations.write_deref path location ~ref:copy ~obj:pointer astate
            in
            let++ astate = PulseArithmetic.and_positive (fst copy) astate in
            (astate, mk_fake_arg copy formal_typ)
        | _ ->
            Sat (Ok (astate, mk_fake_arg pointer pointer_typ))
      in
      bind_sat_result non_disj pointer_arg (fun (astate, pointer_arg) ->
          dispatch_call_eval_args analysis_data path ret (Const (Cfun callee))
            (args @ [pointer_arg]) location CallFlags.default astate non_disj (Some callee) )
  | None ->
      let astates =
        let<++> astate =
          PulseCallOperations.unknown_call analysis_data.tenv path location (Model desc) None ~ret
            ~actuals:[(pointer, pointer_typ)]
            ~formals_opt:None astate
        in
        astate
      in
      (astates, non_disj)


module SharedPtr = struct
  let count = Fieldname.make PulseOperations.pulse_model_type "__infer_backing_count"

  let count_access = Access.FieldAccess count

  let managed_field =
    Fieldname.make PulseOperations.pulse_model_type "__infer_shared_managed_pointer"


  let managed_access = Access.FieldAccess managed_field

  let to_internal_count ?(access = count_access) path mode location value astate =
    PulseOperations.eval_access path mode location value access astate


  let to_internal_count_deref ?access path mode location value astate =
    let* astate, pointer = to_internal_count ?access path Read location value astate in
    PulseOperations.eval_access path mode location pointer Dereference astate


  let delete_internal_count path location this ~desc astate =
    let call_event = Hist.call_event path location desc in
    let+ astate, (value_addr, value_hist) = to_internal_count path Read location this astate in
    let value_addr_hist = (value_addr, Hist.add_event call_event value_hist) in
    PulseOperations.invalidate_access path location CppDelete value_addr_hist Dereference astate


  let write_count ?access path location this ~value ~desc astate =
    let* astate, pointer = to_internal_count ?access path Read location this astate in
    let value_hist = (fst value, Hist.add_call path location desc (snd value)) in
    let+ astate = PulseOperations.write_deref path location ~ref:pointer ~obj:value_hist astate in
    (astate, (pointer, value_hist))


  let assign_constant path location ~ref ~constant ~desc astate =
    let value = (AbstractValue.mk_fresh (), Hist.add_call path location desc ValueHistory.epoch) in
    let=* astate = PulseOperations.write_deref path location ~ref ~obj:value astate in
    PulseArithmetic.and_eq_int (fst value) constant astate


  let fresh_value_from_constant path location ~constant ~desc astate =
    let address =
      (AbstractValue.mk_fresh (), Hist.add_call path location desc ValueHistory.epoch)
    in
    let** astate = PulseArithmetic.and_positive (fst address) astate in
    let++ astate = assign_constant path location ~ref:address ~constant ~desc astate in
    (astate, address)


  let assign_count path location this ~constant ~desc astate =
    let+* astate, value = fresh_value_from_constant path location ~constant ~desc astate in
    let+ astate, _ = write_count path location this ~value ~desc astate in
    astate


  let record_managed_pointer path location this value astate =
    let* astate, control = to_internal_count_deref path Read location this astate in
    PulseOperations.write_field path location ~ref:control managed_field ~obj:value astate


  (* weak pointers sharing the count see that the object has expired *)
  let expire_count path location this ~desc astate =
    let=* astate, pointer = to_internal_count_deref path Read location this astate in
    assign_constant path location ~ref:pointer ~constant:IntLit.zero ~desc astate


  let decrease_count path location this ~desc astate =
    let=* astate, (pointer, int_hist) = to_internal_count_deref path Read location this astate in
    let hist = Hist.add_call path location desc int_hist in
    let=* astate, (count_addr, _) =
      PulseOperations.eval_access path Read location (pointer, hist) Dereference astate
    in
    let bop_addr = AbstractValue.mk_fresh () in
    let+* astate, bop_addr =
      PulseArithmetic.eval_binop bop_addr (MinusA None) (AbstractValueOperand count_addr)
        (ConstOperand (Cint (IntLit.of_int 1)))
        astate
    in
    PulseOperations.write_deref path location ~ref:(pointer, int_hist) ~obj:(bop_addr, int_hist)
      astate


  let default_constructor this ~desc : model_no_non_disj =
   fun {path; location} astate ->
    let<**> astate = assign_value_nullptr path location this ~desc astate in
    let<++> astate = assign_count path location this ~constant:IntLit.zero ~desc astate in
    astate


  let is_shared_ptr _context s =
    String.equal s "shared_ptr" || String.equal s "__shared_ptr"
    || String.equal s "__shared_ptr_access"


  let find_element_type =
    let matchers : (unit, Typ.t, unit) ProcnameDispatcher.TypName.dispatcher =
      let open ProcnameDispatcher.TypName in
      make_dispatcher [-"std" &::+ is_shared_ptr < capt_typ &+...>--> Fn.id]
    in
    fun tenv typ -> find_element_type_common matchers tenv typ


  let destructor FuncArg.{arg_payload= this; typ} ~desc : model =
   fun ({analysis_data= {tenv}; path; location} as model_data) astate non_disj ->
    let ( let<*!> ) x f = bind_sat_result non_disj (Sat x) f in
    let<*!> astate, pointer = to_internal_count_deref path Read location this astate in
    let<*!> astate, count =
      PulseOperations.eval_access path Read location pointer Dereference astate
    in
    let<*!> astate, (value_addr, value_hist) =
      to_internal_value_deref path Read location this astate
    in
    let value_addr, value_hist =
      match Memory.find_edge_opt (fst pointer) managed_access astate with
      | Some (managed, hist) when not (AbstractValue.equal managed value_addr) ->
          (managed, hist)
      | _ ->
          (value_addr, value_hist)
    in
    let value = (value_addr, Hist.add_call path location desc value_hist) in
    (* ref_count greater than one: decrement ref_count *)
    let ref_count_gt_one =
      PulseArithmetic.prune_gt_one (fst count) astate
      >>== decrease_count path location this ~desc
      >>|| ExecutionDomain.continue
    in
    (* ref_count is zero: deallocate ref_count *)
    let ref_count_zero =
      PulseArithmetic.prune_eq_zero (fst count) astate
      >>|= delete_internal_count path location this ~desc
      >>|| ExecutionDomain.continue
    in
    (* ref_count is one: dispose of the backing_pointer and set the ref_count to zero *)
    let dispose astate non_disj =
      match find_element_type tenv typ with
      | Some elem_typ ->
          let elem_typ =
            match PulseArithmetic.get_dynamic_type value_addr astate with
            | Some {typ= {desc= Tstruct _} as typ} ->
                typ
            | _ ->
                elem_typ
          in
          let pointer_typ, invalidation = pointer_type_and_delete elem_typ in
          (* only the constructors taking a deleter record it in the control block *)
          let has_deleter =
            Option.is_some (Memory.find_edge_opt (fst pointer) deleter_access astate)
          in
          let<*!> astate, deleter = read_deleter path location pointer astate in
          if has_deleter || Option.is_some (PulseArithmetic.get_dynamic_type (fst deleter) astate)
          then
            (* unlike [unique_ptr], also on a null pointer *)
            apply_custom_deleter ~desc (`Value deleter) (value, pointer_typ) model_data astate
              non_disj
          else
            (* callers may know the deleter of a control block coming from them *)
            let astate =
              AbductiveDomain.add_need_dynamic_type_specialization (fst deleter) astate
            in
            Basic.free_or_delete `Delete invalidation (mk_fake_arg value pointer_typ) model_data
              astate non_disj
      | None ->
          (* the element type comes from the capture, which may not have it; leaving the object
             alive loses a use-after-free but costs no more than the call to an uncaptured
             destructor would *)
          L.internal_error "Cannot find template arguments@." ;
          (Basic.ok_continue astate, non_disj)
    in
    let ref_count_one, non_disj =
      bind_sat_result non_disj
        (PulseArithmetic.prune_eq_one (fst count) astate)
        (fun astate ->
          let astates, non_disj = dispose astate non_disj in
          ( List.concat_map astates ~f:(fun exec_state_result ->
                let<*> exec_state = exec_state_result in
                match exec_state with
                | ContinueProgram astate ->
                    let<++> astate = expire_count path location this ~desc astate in
                    astate
                | _ ->
                    [Ok exec_state] )
          , non_disj ) )
    in
    (SatUnsat.to_list ref_count_gt_one @ SatUnsat.to_list ref_count_zero @ ref_count_one, non_disj)


  let assign_raw_pointer this value ~desc : model_no_non_disj =
   fun {path; location} astate ->
    let<*> astate, _ = write_value path location this ~value ~desc astate in
    let initialize astate =
      let<++> astate = assign_count path location this ~constant:IntLit.one ~desc astate in
      astate
    in
    let nonnull =
      let<**> astate = PulseArithmetic.prune_positive (fst value) astate in
      initialize astate
    in
    let null =
      let<**> astate = PulseArithmetic.prune_eq_zero (fst value) astate in
      initialize astate
    in
    nonnull @ null


  let assign_pointer this FuncArg.{arg_payload= value; typ} ~desc : model_no_non_disj =
   fun model_data astate ->
    (* The frontend represents [nullptr_t] as an integer; raw pointers have [Tptr] type. *)
    if Typ.is_int typ then
      let<*> astate, _ = write_value model_data.path model_data.location this ~value ~desc astate in
      let<++> astate =
        assign_count model_data.path model_data.location this ~constant:IntLit.zero ~desc astate
      in
      astate
    else assign_raw_pointer this value ~desc model_data astate


  (* old versions of libc++ add a defaulted parameter of type [__nat] to some constructors *)
  let libcxx_nat = QualifiedCppName.Match.of_fuzzy_qual_names ["std::shared_ptr::__nat"]

  (** [shared_ptr(Y* p, D d, ...)]: the last owner calls [d(p)] instead of [delete p] *)
  let assign_pointer_with_deleter this (FuncArg.{arg_payload= value} as value_arg)
      FuncArg.{arg_payload= deleter; typ= deleter_typ} ~desc : model_no_non_disj =
   fun ({path; location} as model_data) astate ->
    let deleter_opt =
      if Typ.is_pointer_to_function deleter_typ then Some (astate, deleter)
      else
        (* class arguments are passed by reference *)
        let class_typ = match deleter_typ.desc with Tptr (typ, _) -> typ | _ -> deleter_typ in
        match class_typ.desc with
        | Tstruct (CppClass {name}) when QualifiedCppName.Match.match_qualifiers libcxx_nat name ->
            None
        | _ ->
            (* the copy of the deleter owned by the control block *)
            let obj = (AbstractValue.mk_fresh (), Hist.single_call path location desc) in
            let astate =
              match class_typ.desc with
              | Tstruct class_name ->
                  PulseArithmetic.and_dynamic_type_is_unsafe (fst obj) (Typ.mk_struct class_name)
                    location astate
              | _ ->
                  astate
            in
            Some (astate, obj)
    in
    match deleter_opt with
    | None ->
        assign_pointer this value_arg ~desc model_data astate
    | Some (astate, deleter) ->
        (* unlike [shared_ptr(p)], this owns [p] even if it is null *)
        let<*> astate, _ = write_value path location this ~value ~desc astate in
        let<**> astate = assign_count path location this ~constant:IntLit.one ~desc astate in
        let<*> astate, control_block = to_internal_count_deref path Read location this astate in
        let<+> astate = write_deleter path location control_block deleter astate in
        astate


  let tracked_control value astate =
    Memory.find_edge_opt (fst value) count_access astate
    |> Option.bind ~f:(fun (cell, _) -> Memory.find_edge_opt cell Dereference astate)
    |> Option.exists ~f:(fun (control, _) ->
        Option.is_some (Memory.find_edge_opt control managed_access astate)
        || Option.exists (Memory.find_edge_opt control Dereference astate) ~f:(fun (count, _) ->
            Option.is_some (PulseArithmetic.as_constant_q astate count) ) )


  let copy_untracked_constructor FuncArg.{arg_payload= this} other ~desc : model_no_non_disj =
   fun {path; location} astate ->
    (* copy value pointer*)
    let<*> astate, value = to_internal_value_deref path Read location other astate in
    let<*> astate, _ = write_value path location this ~value ~desc astate in
    (* if 'other' is managing an object *)
    let astate_not_nullptr =
      let** astate = PulseArithmetic.prune_positive (fst value) astate in
      let=* astate, (this_internal_count, _) = to_internal_count path Read location this astate in
      let=* astate, (pointer, int_hist) = to_internal_count_deref path Read location other astate in
      let=* astate, count =
        PulseOperations.eval_access path Read location (pointer, int_hist) Dereference astate
      in
      let** astate = PulseArithmetic.and_positive (fst count) astate in
      (* copy the pointer to ref count*)
      let=* astate =
        PulseOperations.write_deref path location ~ref:(this_internal_count, int_hist)
          ~obj:(pointer, int_hist) astate
      in
      let hist = Hist.add_call path location desc int_hist in
      (* compute the increased ref count *)
      let=* astate, (count_addr, _) =
        PulseOperations.eval_access path Read location (pointer, hist) Dereference astate
      in
      let incremented_count = AbstractValue.mk_fresh () in
      let+* astate, incremented_count =
        PulseArithmetic.eval_binop incremented_count (PlusA None) (AbstractValueOperand count_addr)
          (ConstOperand (Cint (IntLit.of_int 1)))
          astate
      in
      (* update the ref count *)
      PulseOperations.write_deref path location ~ref:(pointer, int_hist)
        ~obj:(incremented_count, int_hist) astate
      |> Basic.map_continue
    in
    (* if 'other' is not managing an object *)
    let astate_nullptr =
      PulseArithmetic.prune_eq_zero (fst value) astate
      >>== assign_count path location this ~constant:IntLit.zero ~desc
      >>|| ExecutionDomain.continue
    in
    SatUnsat.to_list astate_not_nullptr @ SatUnsat.to_list astate_nullptr


  let copy_tracked_constructor FuncArg.{arg_payload= this} other ~desc : model_no_non_disj =
   fun {path; location} astate ->
    let<*> astate, value = to_internal_value_deref path Read location other astate in
    let<*> astate, _ = write_value path location this ~value ~desc astate in
    let<*> astate, (pointer, hist) = to_internal_count_deref path Read location other astate in
    let<*> astate, (count, _) =
      PulseOperations.eval_access path Read location (pointer, hist) Dereference astate
    in
    let empty =
      PulseArithmetic.prune_eq_zero count astate
      >>== assign_count path location this ~constant:IntLit.zero ~desc
      >>|| ExecutionDomain.continue
    in
    let owning =
      let** astate = PulseArithmetic.prune_positive count astate in
      let=* astate, _ = write_count path location this ~value:(pointer, hist) ~desc astate in
      let=* astate, (count, _) =
        PulseOperations.eval_access path Read location (pointer, hist) Dereference astate
      in
      let+* astate, next =
        PulseArithmetic.eval_binop (AbstractValue.mk_fresh ()) (PlusA None)
          (AbstractValueOperand count) (ConstOperand (Cint IntLit.one)) astate
      in
      PulseOperations.write_deref path location ~ref:(pointer, hist) ~obj:(next, hist) astate
      |> Basic.map_continue
    in
    SatUnsat.to_list empty @ SatUnsat.to_list owning


  let copy_constructor this other ~desc : model_no_non_disj =
   fun model_data astate ->
    if tracked_control other astate then copy_tracked_constructor this other ~desc model_data astate
    else copy_untracked_constructor this other ~desc model_data astate


  (* Assigning an object to itself has no effect, so the assignment models explore a disjunct where
     the two objects are the same one. That abduction is worth making when the two addresses are
     alike: both opaque, or both computed, as two elements of one buffer are, where the caller may
     well supply the same index. It is not worth making when exactly one of them has been computed,
     e.g. an element reached by pointer arithmetic against an argument that is the address of a
     temporary: there the equality does not relate two unknown objects, it pins the temporary onto
     that computation, and the caller adopts a fact that cannot hold. Pulse does not refute it
     either, since it only rules out such aliasing when the memory-graph walk finds it, not when
     the callee's arithmetic forces it. *)
  let may_be_self_assignment astate this other =
    AbductiveDomain.is_known_equal astate this other
    || (not (AbductiveDomain.cannot_be_equal_to_local_address astate this other))
       && not
            (Bool.( <> )
               (PulseArithmetic.occurs_in_linear_equation_rhs astate this)
               (PulseArithmetic.occurs_in_linear_equation_rhs astate other) )


  let copy_assignment (FuncArg.{arg_payload= this} as arg) other ~desc : model =
   fun model_data astate non_disj ->
    let ( let<**> ) x f = bind_sat_result non_disj x f in
    let op1 = Formula.AbstractValueOperand (fst this) in
    let op2 = Formula.AbstractValueOperand (fst other) in
    let astate_equals =
      (* self-assignment *)
      if not (may_be_self_assignment astate (fst this) (fst other)) then []
      else
        PulseArithmetic.and_equal op1 op2 astate >>|| ExecutionDomain.continue |> SatUnsat.to_list
    in
    let<**> astate_not_equals = PulseArithmetic.and_not_equal op1 op2 astate in
    let astate_not_equals, non_disj = destructor arg ~desc model_data astate_not_equals non_disj in
    let astate_not_equals =
      List.concat_map astate_not_equals ~f:(fun exec_state_result ->
          let<*> exec_state = exec_state_result in
          match exec_state with
          | ContinueProgram astate_not_equals ->
              copy_constructor arg other ~desc model_data astate_not_equals
          | _ ->
              [Ok exec_state] )
    in
    (astate_equals @ astate_not_equals, non_disj)


  let move_constructor this other ~desc : model_no_non_disj =
   fun {path; location} astate ->
    let<*> astate, value = to_internal_value_deref path Read location other astate in
    let<*> astate, count = to_internal_count_deref path Read location other astate in
    let<*> astate, _ = write_value path location (fst this, snd value) ~value ~desc astate in
    let<*> astate, _ = write_count path location (fst this, snd count) ~value:count ~desc astate in
    let<**> astate = assign_value_nullptr path location other ~desc astate in
    let<++> astate = assign_count path location other ~constant:IntLit.zero ~desc astate in
    astate


  let move_assignment (FuncArg.{arg_payload= this} as arg) other ~desc : model =
   fun model_data astate non_disj ->
    let ( let<**> ) x f = bind_sat_result non_disj x f in
    let lhs = Formula.AbstractValueOperand (fst this) in
    let rhs = Formula.AbstractValueOperand (fst other) in
    let self =
      if not (may_be_self_assignment astate (fst this) (fst other)) then []
      else
        PulseArithmetic.and_equal lhs rhs astate >>|| ExecutionDomain.continue |> SatUnsat.to_list
    in
    let<**> astate = PulseArithmetic.and_not_equal lhs rhs astate in
    let outcomes, non_disj = destructor arg ~desc model_data astate non_disj in
    ( self
      @ List.concat_map outcomes ~f:(fun result ->
          let<*> state = result in
          match state with
          | ContinueProgram astate ->
              move_constructor this other ~desc model_data astate
          | _ ->
              [Ok state] )
    , non_disj )


  let reset (FuncArg.{arg_payload= this} as arg) value ~desc : model =
   fun ({path; location} as model_data) astate non_disj ->
    let astates, non_disj = destructor arg ~desc model_data astate non_disj in
    let astates =
      List.concat_map astates ~f:(fun exec_state_result ->
          let<*> exec_state = exec_state_result in
          match exec_state with
          | ContinueProgram astate ->
              let<*> astate, _ = write_value path location this ~value ~desc astate in
              let<++> astate = assign_count path location this ~constant:IntLit.one ~desc astate in
              astate
          | _ ->
              [Ok exec_state] )
    in
    (astates, non_disj)


  let is_rvalue callee_procname arg_index =
    let formals = IRAttributes.load_formal_types callee_procname in
    let other_typ = List.nth formals arg_index in
    match other_typ with Some {Typ.desc= Tptr (_, Pk_rvalue_reference)} -> true | _ -> false


  let copy_move_assignment arg other ~desc : model =
   fun ({callee_procname} as model_data) astate non_disj ->
    if is_rvalue callee_procname 1 then
      move_assignment arg other ~desc:(desc ^ " (move)") model_data astate non_disj
    else copy_assignment arg other ~desc:(desc ^ " (copy)") model_data astate non_disj


  let copy_or_move_constructor ~move (FuncArg.{arg_payload= this} as arg) other ~desc :
      model_no_non_disj =
   fun model_data ->
    if move then move_constructor this other ~desc:(desc ^ " (move)") model_data
    else copy_constructor arg other ~desc:(desc ^ " (copy)") model_data


  let copy_move_constructor arg other ~desc : model_no_non_disj =
   fun ({callee_procname} as model_data) ->
    copy_or_move_constructor ~move:(is_rvalue callee_procname 1) arg other ~desc model_data


  let aliasing_constructor (FuncArg.{arg_payload= this} as arg) owner
      FuncArg.{arg_payload= stored; typ= stored_typ} ~desc : model_no_non_disj =
   fun model_data astate ->
    let<*> astate, managed =
      to_internal_value_deref model_data.path Read model_data.location owner astate
    in
    let<*> astate, control =
      to_internal_count_deref model_data.path Read model_data.location owner astate
    in
    let<*> astate =
      if Option.is_some (Memory.find_edge_opt (fst control) managed_access astate) then Ok astate
      else record_managed_pointer model_data.path model_data.location owner managed astate
    in
    let outcomes = copy_move_constructor arg owner ~desc model_data astate in
    if not (Typ.is_pointer stored_typ || Typ.is_int stored_typ) then outcomes
    else
      List.concat_map outcomes ~f:(fun result ->
          let<*> state = result in
          match state with
          | ContinueProgram astate ->
              let<+> astate, _ =
                write_value model_data.path model_data.location this ~value:stored ~desc astate
              in
              astate
          | _ ->
              [Ok state] )


  let swap this other ~desc : model_no_non_disj =
   fun {path; location} astate ->
    let<*> astate, this_value = to_internal_value_deref path Read location this astate in
    let<*> astate, other_value = to_internal_value_deref path Read location other astate in
    let<*> astate, this_count = to_internal_count_deref path Read location this astate in
    let<*> astate, other_count = to_internal_count_deref path Read location other astate in
    let<*> astate, _ = write_value path location this ~value:other_value ~desc astate in
    let<*> astate, _ = write_value path location other ~value:this_value ~desc astate in
    let<*> astate, _ = write_count path location this ~value:other_count ~desc astate in
    let<+> astate, _ = write_count path location other ~value:this_count ~desc astate in
    astate


  let use_count ~access this ~desc : model_no_non_disj =
   fun {path; location; ret= ret_id, _} astate ->
    let<*> astate, pointer = to_internal_count_deref ~access path Read location this astate in
    let<+> astate, (value_addr, value_hist) =
      PulseOperations.eval_access path Read location pointer Dereference astate
    in
    PulseOperations.write_id ret_id (value_addr, Hist.add_call path location desc value_hist) astate


  let default_reset (FuncArg.{arg_payload= this} as arg) ~desc : model =
   fun ({path; location} as model_data) astate non_disj ->
    let astates, non_disj = destructor arg ~desc model_data astate non_disj in
    let astates =
      List.concat_map astates ~f:(fun exec_state_result ->
          let<*> exec_state = exec_state_result in
          match exec_state with
          | ContinueProgram astate ->
              let<**> astate = assign_value_nullptr path location this ~desc astate in
              let<++> astate = assign_count path location this ~constant:IntLit.zero ~desc astate in
              astate
          | _ ->
              [Ok exec_state] )
    in
    (astates, non_disj)


  (** The constructor [make_shared] forwards its arguments to, found the same way
      [Basic.call_constructor] finds it a moment later. Resolving it twice is deliberate: deciding
      which parameters to copy needs the constructor's own formals, and the alternative is to make
      every caller of [Basic.call_constructor] return them, which would reach [std::optional] too.
      The second resolution is a type-environment lookup over one class's constructors. *)
  let resolve_constructor tenv class_name actuals =
    let candidates = Tenv.find_cpp_constructor tenv class_name in
    List.find_map Typ.overloading_resolution ~f:(fun comparator ->
        List.find candidates ~f:(fun proc ->
            List.equal comparator (IRAttributes.load_formal_types proc) actuals ) )


  (** A constructor parameter taken BY VALUE is copy-constructed from the lvalue [make_shared]
      forwards, so a [std::move] of that parameter inside the constructor empties the copy, not the
      caller's object. Give each such parameter an object of its own. Only the constructor's own
      formals can say which parameters those are: [make_shared] takes forwarding references, so its
      formals say nothing about how the constructor receives the argument. Reference parameters,
      rvalue references included, keep binding the caller's object, so a caller that really does
      write [std::move] still loses it. If the constructor cannot be resolved, nothing is copied and
      the behaviour is what it was. *)
  let copy_by_value_parameters {analysis_data; callee_procname; path; location} class_name actuals
      args astate =
    match resolve_constructor analysis_data.tenv class_name actuals with
    | None ->
        Ok (astate, args)
    | Some constructor -> (
        (* The formal TYPE cannot tell a by-value class parameter from a reference one: the
           frontend gives a by-value [std::shared_ptr<T>] parameter the type [std::shared_ptr<T>&],
           exactly like an lvalue reference parameter. [reference_formals] is the frontend's own
           record of which formals really are references, so index membership decides it. *)
        let reference_formals =
          IRAttributes.load constructor
          |> Option.value_map ~default:[] ~f:(fun (a : ProcAttributes.t) -> a.reference_formals)
        in
        let formals = IRAttributes.load_formal_types constructor in
        let copy_one astate (FuncArg.{arg_payload} as arg) =
          let value = ValueOrigin.addr_hist arg_payload in
          let* astate, obj =
            PulseOperations.eval_access path Read location value Dereference astate
          in
          let* astate, obj_copy = PulseOperations.shallow_copy path location obj astate in
          let address =
            (AbstractValue.mk_fresh (), Hist.add_call path location "parameter copy" (snd value))
          in
          let+ astate =
            PulseOperations.write_deref path location ~ref:address ~obj:obj_copy astate
          in
          (astate, {arg with FuncArg.arg_payload= ValueOrigin.unknown address})
        in
        (* [ctor_index] indexes the constructor's formals, whose 0 is [this]; [forwarded_index]
           indexes [make_shared]'s own formals, which have no [this], so the two advance together
           from 1 and 0 respectively rather than being related by arithmetic at the point of use. *)
        let rec go astate acc ctor_index forwarded_index args formals =
          match (args, formals) with
          | [], _ | _, [] ->
              Ok (astate, List.rev_append acc args)
          | arg :: args, (formal : Typ.t) :: formals ->
              let is_class =
                match formal.Typ.desc with
                | Typ.Tstruct _ ->
                    true
                | Typ.Tptr ({desc= Tstruct _}, _) ->
                    true
                | _ ->
                    false
              in
              let is_by_value = not (List.mem reference_formals ctor_index ~equal:Int.equal) in
              (* A by-value parameter is constructed from the forwarded argument WITH ITS VALUE
                 CATEGORY: copy-constructed from an lvalue, move-constructed from an rvalue. Only
                 the lvalue case needs an object of its own; when the caller wrote [std::move] the
                 caller really does lose the value, and that report is a true positive. *)
              let forwarded_lvalue = not (is_rvalue callee_procname forwarded_index) in
              if is_class && is_by_value && forwarded_lvalue then
                let* astate, arg = copy_one astate arg in
                go astate (arg :: acc) (ctor_index + 1) (forwarded_index + 1) args formals
              else go astate (arg :: acc) (ctor_index + 1) (forwarded_index + 1) args formals
        in
        (* the first actual is the object being constructed, matching the constructor's [this] *)
        match (args, formals) with
        | this_arg :: args, _this_formal :: formals ->
            (* drop the constructor's [this] formal and the object being constructed together, so
               what remains is exactly the forwarded arguments against the parameters they bind *)
            let* astate, args = go astate [] 1 0 args formals in
            Ok (astate, this_arg :: args)
        | _ ->
            Ok (astate, args) )


  (** [make_shared] builds the object in place, so it needs the types of the arguments it forwards
      to the constructor, and it takes them from the formals recorded for the instantiation it is
      called on. A model is selected by the callee's name alone, so this one can be reached with no
      signature to read: a capture that did not run to the end leaves calls to procedures whose row
      was never written, and a declaration Infer never saw has no formals either. Such a call is no
      different from a call to a procedure that was not captured, so make it one. Failing instead
      costs every file of the capture its results, not just the one holding the call. *)
  let make_shared (args : (AbstractValue.t * ValueHistory.t) FuncArg.t list) ~desc : model =
   fun ({callee_procname; path; location} as model_data) astate non_disj ->
    let ( let<*> ) x f = bind_sat_result non_disj (Sat x) f in
    let ( let<**> ) x f = bind_sat_result non_disj x f in
    let formals = IRAttributes.load_formal_types callee_procname in
    let unknown_call () = lift_model (Basic.skipped_known_call args) model_data astate non_disj in
    match (List.last args, List.drop_last args, List.drop_last formals) with
    | Some this, Some args_without_this, Some actuals
      when Int.equal (List.length actuals) (List.length args_without_this) -> (
      match (Typ.strip_ptr this.typ).desc with
      | Typ.Tstruct (CppClass {template_spec_info= Template {args= TType typ :: _}}) -> (
          let this = this.arg_payload in
          let<**> astate = assign_count path location this ~constant:IntLit.one ~desc astate in
          match typ.desc with
          | Tstruct class_name ->
              (* assign the value pointer to the field of the shared_ptr *)
              let<**> astate, value_address =
                Basic.alloc_value_address ~desc typ model_data astate
              in
              let<*> astate, _ = write_value path location this ~value:value_address ~desc astate in
              let typ = Typ.mk (Tptr (typ, Typ.Pk_pointer)) in
              (* dereferences the actual arguments if they are primitive types. In fact, when
                 primitive types are passed in a function call, the frontend seems to dereference
                 them. We have to simulate this part when we call the constructor. *)
              let<*> astate, args_without_this =
                PulseResult.list_fold (List.rev args_without_this) ~init:(astate, [])
                  ~f:(fun (astate, rev_func_args) (FuncArg.{exp; typ; arg_payload= value} as arg) ->
                    let+ astate, new_payload =
                      PulseOperations.eval_access path Read location value Dereference astate
                    in
                    match typ.desc with
                    | Tptr ({Typ.desc= Tstruct _}, _) ->
                        (astate, arg :: rev_func_args)
                    | _ ->
                        (astate, {FuncArg.exp; arg_payload= new_payload; typ} :: rev_func_args) )
              in
              (* We need an expression corresponding to the value of the argument we pass to the
                 constructor. See e.g. the comment on [mk_fake_arg] as well. *)
              let fake_exp = Exp.Var (Ident.create_fresh Ident.kprimed) in
              let args =
                {FuncArg.typ; exp= fake_exp; arg_payload= value_address} :: args_without_this
              in
              let args = List.map args ~f:(FuncArg.map_payload ~f:ValueOrigin.unknown) in
              (* create the list of types of the actual arguments of the constructor. Note that
                 these types are the formal arguments of make_shared *)
              let actuals = typ :: actuals in
              let<*> astate, args =
                copy_by_value_parameters model_data class_name actuals args astate
              in
              Basic.call_constructor class_name actuals args fake_exp model_data astate non_disj
          | _ -> (
              L.d_printfln "std::make_shared called on non-class type, assuming primitive type" ;
              match args_without_this with
              | [] ->
                  (* assign the value pointer to the field of the shared_ptr *)
                  let<**> astate, value_address =
                    Basic.alloc_value_address ~desc typ model_data astate
                  in
                  let<*> astate, _ =
                    write_value path location this ~value:value_address ~desc astate
                  in
                  let<**> astate =
                    assign_constant path location ~ref:value_address ~constant:IntLit.zero ~desc
                      astate
                  in
                  (Basic.ok_continue astate, non_disj)
              | first_arg :: _ ->
                  let<**> astate, address =
                    Basic.deep_copy path location ~value:first_arg.arg_payload ~desc astate
                  in
                  let<*> astate, _ = write_value path location this ~value:address ~desc astate in
                  (Basic.ok_continue astate, non_disj) ) )
      | _ ->
          L.internal_error
            "Cannot find the template arguments of %a; treating it as an unknown call@\n"
            Procname.pp callee_procname ;
          unknown_call () )
    | _ ->
        L.internal_error
          "%a is called with %d argument(s) and the capture records %d formal type(s) for it, so \
           the types it forwards to the constructor are not known; treating it as an unknown call@\n"
          Procname.pp callee_procname (List.length args) (List.length formals) ;
        unknown_call ()


  let pointer_cast src tgt ~desc = copy_move_constructor tgt src ~desc
end

(* A [std::weak_ptr] points to the object and to the reference count of the [std::shared_ptr]s it
   was created from, but never changes the count. It has its own fields so that changes to the object
   or to the count are not seen as modifications of the [weak_ptr] by the checks for unnecessary
   copies and const-refable parameters (see [PulseNonDisjunctiveOperations]). *)
module WeakPtr = struct
  let pointer_field = Access.FieldAccess PulseOperations.ModeledField.weak_ptr_pointer

  let count_field = Access.FieldAccess PulseOperations.ModeledField.weak_ptr_count

  let is_weak_ptr _context s = String.equal s "weak_ptr" || String.equal s "__weak_ptr"

  let read path location this astate =
    let* astate, value =
      to_internal_value_deref ~access:pointer_field path Read location this astate
    in
    let+ astate, count =
      SharedPtr.to_internal_count_deref ~access:count_field path Read location this astate
    in
    (astate, value, count)


  let write path location this ~value ~count ~desc astate =
    let* astate, _ = write_value ~access:pointer_field path location this ~value ~desc astate in
    let+ astate, _ =
      SharedPtr.write_count ~access:count_field path location this ~value:count ~desc astate
    in
    astate


  let default_constructor this ~desc : model_no_non_disj =
   fun {path; location} astate ->
    let<**> astate = assign_value_nullptr ~access:pointer_field path location this ~desc astate in
    let<**> astate, count =
      SharedPtr.fresh_value_from_constant path location ~constant:IntLit.zero ~desc astate
    in
    let<+> astate, _ =
      SharedPtr.write_count ~access:count_field path location this ~value:count ~desc astate
    in
    astate


  (* Moving is modelled as copying: emptying the source would make moving a copy, e.g. when
     returning it, look like a modification of that copy. *)
  let copy this other ~desc : model_no_non_disj =
   fun {path; location} astate ->
    let<*> astate, value, count = read path location other astate in
    let<+> astate = write path location this ~value ~count ~desc astate in
    astate


  let from_tracked_shared this shared ~desc : model_no_non_disj =
   fun {path; location} astate ->
    let<*> astate, value = to_internal_value_deref path Read location shared astate in
    let<*> astate, count = SharedPtr.to_internal_count_deref path Read location shared astate in
    let<+> astate = write path location this ~value ~count ~desc astate in
    astate


  let from_untracked_shared this shared ~desc : model_no_non_disj =
   fun {path; location} astate ->
    let<*> astate, value = to_internal_value_deref path Read location shared astate in
    let<*> astate, count = SharedPtr.to_internal_count_deref path Read location shared astate in
    let astate_not_nullptr =
      let** astate = PulseArithmetic.prune_positive (fst value) astate in
      let=* astate, (count_value, _) =
        PulseOperations.eval_access path Read location count Dereference astate
      in
      (* a non-null [shared_ptr] owns its object *)
      let+* astate = PulseArithmetic.and_positive count_value astate in
      write path location this ~value ~count ~desc astate
    in
    let astate_nullptr =
      let** astate = PulseArithmetic.prune_eq_zero (fst value) astate in
      let+* astate, count =
        SharedPtr.fresh_value_from_constant path location ~constant:IntLit.zero ~desc astate
      in
      write path location this ~value ~count ~desc astate
    in
    SatUnsat.to_list (astate_not_nullptr >>|| ExecutionDomain.continue)
    @ SatUnsat.to_list (astate_nullptr >>|| ExecutionDomain.continue)


  let from_shared this shared ~desc : model_no_non_disj =
   fun model_data astate ->
    if SharedPtr.tracked_control shared astate then
      from_tracked_shared this shared ~desc model_data astate
    else from_untracked_shared this shared ~desc model_data astate


  let swap this other ~desc : model_no_non_disj =
   fun {path; location} astate ->
    let<*> astate, this_value, this_count = read path location this astate in
    let<*> astate, other_value, other_count = read path location other astate in
    let<*> astate = write path location this ~value:other_value ~count:other_count ~desc astate in
    let<+> astate = write path location other ~value:this_value ~count:this_count ~desc astate in
    astate


  (* split on whether the object observed by [this] has expired (an empty weak pointer has a count
     of zero) or is still owned, in which case [this] is not null *)
  let case_split path location this astate ~expired ~alive =
    let<*> astate, value, count = read path location this astate in
    let<*> astate, ((count_value, _) as count_value_hist) =
      PulseOperations.eval_access path Read location count Dereference astate
    in
    let expired_states =
      let<**> astate =
        PulseArithmetic.prune_binop ~negated:false Le (AbstractValueOperand count_value)
          (ConstOperand (Cint IntLit.zero)) astate
      in
      expired astate
    in
    let alive_states =
      let<**> astate = PulseArithmetic.prune_positive count_value astate in
      let<**> astate =
        if
          Option.is_some (Memory.find_edge_opt (fst count) SharedPtr.managed_access astate)
          || Option.is_some (PulseArithmetic.as_constant_q astate count_value)
        then Sat (Ok astate)
        else PulseArithmetic.and_positive (fst value) astate
      in
      alive ~value ~count:(count, count_value_hist) astate
    in
    expired_states @ alive_states


  let share_ownership path location ~result ~desc ~value ~count:(count, (count_value, count_hist))
      astate =
    let<*> astate, _ = write_value path location result ~value ~desc astate in
    let<*> astate, _ = SharedPtr.write_count path location result ~value:count ~desc astate in
    let<**> astate, incremented_count =
      PulseArithmetic.eval_binop (AbstractValue.mk_fresh ()) (PlusA None)
        (AbstractValueOperand count_value) (ConstOperand (Cint IntLit.one)) astate
    in
    let<+> astate =
      PulseOperations.write_deref path location ~ref:count ~obj:(incremented_count, count_hist)
        astate
    in
    astate


  let lock FuncArg.{arg_payload= this; typ} result ~desc : model_no_non_disj =
   fun ({path; location; callee_procname} as model_data) astate ->
    (* the result is usually a temporary, which the decompiler cannot name: without this, messages
       name whichever model field was last read with the same value, e.g. a count of zero *)
    let astate =
      Decompiler.add_call_source (fst result) (Call callee_procname) [(this, typ)] astate
    in
    case_split path location this astate
      ~expired:(SharedPtr.default_constructor result ~desc model_data)
      ~alive:(share_ownership path location ~result ~desc)


  let expired this ~desc : model_no_non_disj =
   fun {path; location; ret= ret_id, _} astate ->
    let return_int i astate =
      let astate, ret_value = PulseArithmetic.absval_of_int astate (IntLit.of_int i) in
      PulseOperations.write_id ret_id (ret_value, Hist.single_call path location desc) astate
      |> Basic.ok_continue
    in
    case_split path location this astate ~expired:(return_int 1) ~alive:(fun ~value:_ ~count:_ ->
        return_int 0 )


  (* [std::shared_ptr(const std::weak_ptr&)] throws [std::bad_weak_ptr] instead of returning a null
     pointer *)
  let to_shared this weak ~desc : model_no_non_disj =
   fun ({path; location} as model_data) astate ->
    case_split path location weak astate
      ~expired:(Basic.early_exit ~kind:UnknownExit model_data) (* throws bad_weak_ptr *)
      ~alive:(share_ownership path location ~result:this ~desc)
end

module EnableSharedFromThis = struct
  (* [shared_from_this()] returns a [shared_ptr] that owns the object, and since C++17 throws
     [std::bad_weak_ptr] rather than returning an empty one when no [shared_ptr] owns it. A path
     that returns therefore has an owner already, so the count is above one: giving the result a
     count of one instead would make destroying it free an object its other owners still hold. *)
  let shared_from_this this result ~desc : model_no_non_disj =
   fun {path; location} astate ->
    let<**> astate = PulseArithmetic.prune_positive (fst this) astate in
    let<*> astate, _ = write_value path location result ~value:this ~desc astate in
    let control =
      (AbstractValue.mk_fresh (), Hist.add_call path location desc ValueHistory.epoch)
    in
    let<**> astate = PulseArithmetic.and_positive (fst control) astate in
    let count = (AbstractValue.mk_fresh (), Hist.add_call path location desc ValueHistory.epoch) in
    let<*> astate = PulseOperations.write_deref path location ~ref:control ~obj:count astate in
    let<**> astate = PulseArithmetic.prune_gt_one (fst count) astate in
    let<+> astate, _ = SharedPtr.write_count path location result ~value:control ~desc astate in
    astate
end

module UniquePtr = struct
  (** what the deleter of a [unique_ptr] does with a non-null pointer *)
  type deleter_kind =
    | DefaultDelete of Invalidation.t  (** [std::default_delete]: [delete] or [delete[]] it *)
    | FunctionPointer  (** call the function pointer stored in the [deleter] field on it *)
    | Functor of Typ.Name.t  (** call the call operator of the deleter class on it *)
    | UnknownDeleter  (** e.g. a reference or a deleter with state: an unknown call *)

  let default_delete = QualifiedCppName.Match.of_fuzzy_qual_names ["std::default_delete"]

  (** the element type and the deleter type of a [unique_ptr] *)
  let get_element_and_deleter_types =
    let matchers : (unit, Typ.t * Typ.t, unit) ProcnameDispatcher.TypName.dispatcher =
      let open ProcnameDispatcher.TypName in
      make_dispatcher
        [ ( -"std" &:: "unique_ptr" < capt_typ &+ capt_typ
          &+...>--> fun elem_typ deleter_typ -> (elem_typ, deleter_typ) ) ]
    in
    fun tenv typ -> find_element_type_common matchers tenv typ


  (** the type of the pointer managed by a [unique_ptr], and the kind of its deleter *)
  let get_pointer_type_and_deleter_kind tenv typ =
    get_element_and_deleter_types tenv typ
    |> Option.map ~f:(fun (elem_typ, (deleter_typ : Typ.t)) ->
        let pointer_typ, delete = pointer_type_and_delete elem_typ in
        let kind =
          match deleter_typ.desc with
          | Tstruct (CppClass {name})
            when QualifiedCppName.Match.match_qualifiers default_delete name ->
              DefaultDelete delete
          | _ when Typ.is_pointer_to_function deleter_typ ->
              FunctionPointer
          | Tstruct class_name
            when Option.is_some (find_deleter_call_operator tenv class_name ~pointer_typ) ->
              Functor class_name
          | _ ->
              UnknownDeleter
        in
        (pointer_typ, kind) )


  let has_function_pointer_deleter tenv typ =
    match get_pointer_type_and_deleter_kind tenv typ with
    | Some (_, FunctionPointer) ->
        true
    | _ ->
        false


  let default_constructor this ~desc : model_no_non_disj =
   fun {path; location} astate ->
    let<++> astate = assign_value_nullptr path location this ~desc astate in
    astate


  let max_constructor_depth = 4

  (** for each constructor, the result of [is_confined_constructor] and the depth it was computed
      at: a result at one depth decides deeper (resp. shallower) lookups only when it is false
      (resp. true) *)
  let confined_constructors = Procname.Hash.create 16

  let is_unary_move_or_forward =
    let names = QualifiedCppName.Match.of_fuzzy_qual_names ["std::move"; "std::forward"] in
    fun callee actuals ->
      Int.equal (List.length actuals) 1
      && QualifiedCppName.Match.match_qualifiers names (Procname.get_qualifiers callee)


  (** Whether the constructor [procname] depends on nothing but constants and what its caller owns,
      and changes nothing but the object it constructs and its own locals. It loads only from that
      object, from its locals, from its formals' own cells and through the formals at
      [owned_formals] (the positions after [this] of references to objects its caller owns); it
      stores only into that object and its locals; it calls only the one-argument [std::move] and
      [std::forward] and constructors of parts of that object that are confined in turn. *)
  let rec is_confined_constructor ?(owned_formals = []) ~depth procname =
    let cached =
      if List.is_empty owned_formals then Procname.Hash.find_opt confined_constructors procname
      else None
    in
    match cached with
    | Some (confined, at_depth)
      when (confined && at_depth >= depth) || ((not confined) && at_depth <= depth) ->
        confined
    | _ ->
        let confined =
          depth <= max_constructor_depth
          &&
          match Procdesc.load procname with
          | None ->
              false
          | Some proc_desc -> (
            match Procdesc.get_formals proc_desc with
            | (this, _, _) :: other_formals when Mangled.is_this this ->
                let is_own_var pvar =
                  (not (Pvar.is_global pvar)) && not (Pvar.is_static_local pvar)
                in
                let owned_formal_names =
                  List.filter_mapi other_formals ~f:(fun i (name, _, _) ->
                      Option.some_if (List.mem owned_formals i ~equal:Int.equal) name )
                in
                let is_owned_reference pvar =
                  Pvar.is_this pvar
                  || List.exists owned_formal_names ~f:(fun name ->
                      Mangled.equal name (Pvar.get_name pvar) )
                in
                let rec is_owned owned_ids (exp : Exp.t) =
                  match exp with
                  | Var id ->
                      Ident.Set.mem id owned_ids
                  | Lvar pvar ->
                      is_own_var pvar
                  | Lfield ({exp}, _, _) | Lindex (exp, _) | Cast (_, exp) ->
                      is_owned owned_ids exp
                  | _ ->
                      false
                in
                (* the identifiers holding the address of an owned object: copies of [this] and of
                   the owned references, and what [std::move] and [std::forward] return for them;
                   nodes are not folded in order, so iterate to a fixpoint *)
                let add_owned_ids owned_ids =
                  Procdesc.fold_instrs proc_desc ~init:owned_ids
                    ~f:(fun owned_ids _node (instr : Sil.instr) ->
                      match instr with
                      | Load {id; e= Lvar pvar} when is_owned_reference pvar ->
                          Ident.Set.add id owned_ids
                      | Call ((ret, _), Const (Cfun callee), ([(arg, _)] as actuals), _, _)
                        when is_unary_move_or_forward callee actuals && is_owned owned_ids arg ->
                          Ident.Set.add ret owned_ids
                      | _ ->
                          owned_ids )
                in
                let rec fixpoint owned_ids =
                  let owned_ids' = add_owned_ids owned_ids in
                  if Int.equal (Ident.Set.cardinal owned_ids') (Ident.Set.cardinal owned_ids) then
                    owned_ids
                  else fixpoint owned_ids'
                in
                let owned_ids = fixpoint Ident.Set.empty in
                let is_owned = is_owned owned_ids in
                let is_owned_object (exp : Exp.t) =
                  match exp with
                  | Lvar pvar ->
                      (not (Pvar.is_this pvar)) && is_owned exp
                  | _ ->
                      is_owned exp
                in
                Procdesc.fold_instrs proc_desc ~init:true
                  ~f:(fun confined _node (instr : Sil.instr) ->
                    confined
                    &&
                    match instr with
                    | Load {e} ->
                        is_owned e
                    | Store {e1} ->
                        is_owned_object e1
                    | Prune _ | Metadata _ ->
                        true
                    | Call (_, Const (Cfun callee), actuals, _, _) -> (
                      match actuals with
                      | _ when is_unary_move_or_forward callee actuals ->
                          true
                      | (receiver, _) :: arguments when Procname.is_constructor callee ->
                          let owned_formals =
                            List.filter_mapi arguments ~f:(fun i (argument, _) ->
                                Option.some_if (is_owned argument) i )
                          in
                          is_owned_object receiver
                          && is_confined_constructor ~owned_formals ~depth:(depth + 1) callee
                      | _ ->
                          false )
                    | Call _ ->
                        false )
            | _ ->
                false )
        in
        if List.is_empty owned_formals then
          Procname.Hash.replace confined_constructors procname (confined, depth) ;
        confined


  (** the argument-free constructor of the deleter of a [unique_ptr] of type [typ], when the deleter
      class has fields and that constructor is defined and confined *)
  let get_confined_deleter_constructor tenv typ =
    let open IOption.Let_syntax in
    let* _, (deleter_typ : Typ.t) = get_element_and_deleter_types tenv typ in
    let* class_name =
      match deleter_typ.desc with
      | Tstruct (CppClass {name} as class_name)
        when (not (QualifiedCppName.Match.match_qualifiers default_delete name))
             && Tenv.mem_supers tenv class_name ~f:(fun _ struct_opt ->
                 Option.exists struct_opt ~f:(fun {Struct.fields} -> not (List.is_empty fields)) )
        ->
          Some class_name
      | _ ->
          None
    in
    let* {Struct.methods} = Tenv.lookup tenv class_name in
    let+ constructor =
      List.find_map methods ~f:(fun {Struct.name= method_name} ->
          if Procname.is_constructor method_name then
            let* {ProcAttributes.formals; is_defined} = IRAttributes.load method_name in
            Option.some_if
              ( is_defined
              && Int.equal (List.length formals) 1
              && is_confined_constructor ~depth:0 method_name )
              method_name
          else None )
    in
    (class_name, constructor)


  (** the [unique_ptr] pointer type an argument stands for *)
  let unique_ptr_typ (typ : Typ.t) =
    match typ.desc with Tptr _ -> Some typ | Tstruct _ -> Some (Typ.mk_ptr typ) | _ -> None


  (** the deleter class of a [unique_ptr] whose default constructor runs a confined constructor *)
  let confined_deleter_class tenv typ =
    Option.bind (unique_ptr_typ typ) ~f:(get_confined_deleter_constructor tenv) |> Option.map ~f:fst


  let is_transfer_member class_name method_name (attributes : ProcAttributes.t) =
    attributes.is_cpp_copy_ctor || attributes.is_cpp_move_ctor || attributes.is_cpp_copy_assignment
    || String.equal (Procname.get_method method_name) "operator="
       &&
       match attributes.formals with
       | [_; (_, {Typ.desc= Tptr ({desc= Tstruct name}, _)}, _)] ->
           Typ.Name.equal name class_name
       | _ ->
           false


  (** When copying or moving a deleter of class [class_name] only copies plain values, leaving the
      source as it was, the paths of fields to each of those values: its copy and move constructors
      and assignments are all implicit, it has no base class and its members are scalars or parts of
      such a class. *)
  let rec copied_value_paths ~depth tenv class_name =
    let open IOption.Let_syntax in
    let* {Struct.fields; supers; methods} =
      if depth > max_constructor_depth then None else Tenv.lookup tenv class_name
    in
    let implicit_transfers =
      List.for_all methods ~f:(fun {Struct.name= method_name} ->
          match IRAttributes.load method_name with
          | Some attributes ->
              (not (is_transfer_member class_name method_name attributes))
              || (attributes.is_cpp_implicit && not attributes.is_cpp_deleted)
          | None ->
              (not (Procname.is_constructor method_name))
              && not (String.equal (Procname.get_method method_name) "operator=") )
    in
    let* () = Option.some_if (List.is_empty supers && implicit_transfers) () in
    List.fold fields ~init:(Some []) ~f:(fun paths {Struct.name; typ} ->
        let* paths in
        match typ.desc with
        | (Tint _ | Tfloat _ | Tptr _) when not (Typ.is_reference typ) ->
            Some ([name] :: paths)
        | Tstruct member_class ->
            let+ member_paths = copied_value_paths ~depth:(depth + 1) tenv member_class in
            List.map member_paths ~f:(fun path -> name :: path) @ paths
        | _ ->
            None )


  let std_swap = QualifiedCppName.Match.of_fuzzy_qual_names ["std::swap"]

  let is_deleter_reference class_name (typ : Typ.t) =
    match typ.desc with
    | Tptr ({desc= Tstruct name}, _) ->
        Typ.Name.equal name class_name
    | _ ->
        false


  (** Whether [unique_ptr::swap], as the captured library defines it, swaps the deleters with
      [std::swap] rather than with a [swap] that argument-dependent lookup finds for the class. The
      deleters may be swapped in a [swap] of a part of the [unique_ptr], e.g. of its implementation
      class; every procedure involved must have been captured. *)
  let swaps_deleters_with_std_swap callee_procname class_name =
    let rec deleter_swaps ~depth procname =
      let open IOption.Let_syntax in
      let* () = Option.some_if (depth <= 2) () in
      let* proc_desc = Procdesc.load procname in
      Procdesc.fold_instrs proc_desc ~init:(Some []) ~f:(fun swaps _node (instr : Sil.instr) ->
          let* swaps in
          match instr with
          | Call (_, Const (Cfun callee), [(_, typ1); (_, typ2)], _, _)
            when is_deleter_reference class_name typ1 && is_deleter_reference class_name typ2 ->
              Some (callee :: swaps)
          | Call (_, Const (Cfun callee), _, _, _)
            when String.equal (Procname.get_method callee) "swap"
                 && not
                      (QualifiedCppName.Match.match_qualifiers std_swap
                         (Procname.get_qualifiers callee) ) ->
              let+ inner_swaps = deleter_swaps ~depth:(depth + 1) callee in
              inner_swaps @ swaps
          | _ ->
              Some swaps )
    in
    match deleter_swaps ~depth:0 callee_procname with
    | Some (_ :: _ as swaps) ->
        List.for_all swaps ~f:(fun callee ->
            QualifiedCppName.Match.match_qualifiers std_swap (Procname.get_qualifiers callee) )
    | _ ->
        false


  let deleter_of path location this astate =
    PulseOperations.eval_access path Read location this deleter_access astate


  let eval_value_path path location deleter fields astate =
    let* astate, cell =
      PulseResult.list_fold fields ~init:(astate, deleter) ~f:(fun (astate, addr) field ->
          PulseOperations.eval_access path Read location addr (FieldAccess field) astate )
    in
    let+ astate, value = PulseOperations.eval_access path Read location cell Dereference astate in
    (astate, (cell, value))


  (** the deleter of [arg] may have changed in a way not modelled: forget what its constructor set,
      here and, through the [constructed] field, in callers *)
  let invalidate_constructor_facts tenv path location FuncArg.{arg_payload= this; typ} astate =
    match confined_deleter_class tenv typ with
    | None ->
        Ok astate
    | Some _ ->
        let+ astate, deleter = deleter_of path location this astate in
        PulseDeleterFacts.forget tenv path location (fst deleter) astate
        |> PulseDeleterFacts.set_constructed path location deleter ~constructed:0


  (** [into]'s deleter is assigned [from]'s, or exchanged with it when [exchange], by implicit
      transfers of plain values when [selected_transfer_copies]: copy those values, which carry
      whether the constructor set them; otherwise forget what the constructor set in both *)
  let transfer_deleter tenv path location ~selected_transfer_copies ~exchange
      (FuncArg.{arg_payload= into; typ} as into_arg) (FuncArg.{arg_payload= from} as from_arg)
      astate =
    match confined_deleter_class tenv typ with
    | None ->
        Ok astate
    | Some class_name -> (
      match
        Option.bind (copied_value_paths ~depth:0 tenv class_name) ~f:(fun paths ->
            Option.some_if (selected_transfer_copies class_name) paths )
      with
      | Some paths ->
          let* astate, into_deleter = deleter_of path location into astate in
          let* astate, from_deleter = deleter_of path location from astate in
          PulseResult.list_fold paths ~init:astate ~f:(fun astate fields ->
              let* astate, (into_cell, into_value) =
                eval_value_path path location into_deleter fields astate
              in
              let* astate, (from_cell, from_value) =
                eval_value_path path location from_deleter fields astate
              in
              let* astate =
                PulseOperations.write_deref path location ~ref:into_cell ~obj:from_value astate
              in
              if exchange then
                PulseOperations.write_deref path location ~ref:from_cell ~obj:into_value astate
              else Ok astate )
      | None ->
          let* astate = invalidate_constructor_facts tenv path location into_arg astate in
          if exchange then invalidate_constructor_facts tenv path location from_arg astate
          else Ok astate )


  (** Whether the call operator of the deleter class, which the model does not run for a deleter
      with fields, leaves the deleter as it was: it stores nothing through [this] and passes nothing
      reached from it to a call. *)
  let call_operator_keeps_deleter tenv class_name ~pointer_typ =
    let open IOption.Let_syntax in
    (let* call_operator = find_call_operator tenv class_name ~pointer_typ in
     let* proc_desc = Procdesc.load call_operator in
     let+ () =
       match Procdesc.get_formals proc_desc with
       | (this, _, _) :: _ when Mangled.is_this this ->
           Some ()
       | _ ->
           None
     in
     let rec reaches ids (exp : Exp.t) =
       match exp with
       | Var id ->
           Ident.Set.mem id ids
       | Lvar pvar ->
           Pvar.is_this pvar
       | Lfield ({exp}, _, _) | Lindex (exp, _) | Cast (_, exp) | UnOp (_, exp, _) ->
           reaches ids exp
       | BinOp (_, exp1, exp2) ->
           reaches ids exp1 || reaches ids exp2
       | _ ->
           false
     in
     (* identifiers holding [this] or what is loaded through it; nodes are not folded in order *)
     let rec reached ids =
       let ids' =
         Procdesc.fold_instrs proc_desc ~init:ids ~f:(fun ids _node (instr : Sil.instr) ->
             match instr with Load {id; e} when reaches ids e -> Ident.Set.add id ids | _ -> ids )
       in
       if Int.equal (Ident.Set.cardinal ids') (Ident.Set.cardinal ids) then ids else reached ids'
     in
     let reaches = reaches (reached Ident.Set.empty) in
     Procdesc.fold_instrs proc_desc ~init:true ~f:(fun keeps _node (instr : Sil.instr) ->
         keeps
         &&
         match instr with
         | Store {e1} ->
             not (reaches e1)
         | Call (_, _, actuals, _, _) ->
             not (List.exists actuals ~f:(fun (actual, _) -> reaches actual))
         | _ ->
             true ) )
    |> Option.value ~default:false


  (** [arg]'s deleter is moved from: implicit transfers of plain values leave it as it was *)
  let moved_from tenv path location (FuncArg.{typ} as arg) astate =
    match confined_deleter_class tenv typ with
    | Some class_name when Option.is_some (copied_value_paths ~depth:0 tenv class_name) ->
        Ok astate
    | _ ->
        invalidate_constructor_facts tenv path location arg astate


  (** [unique_ptr()] value-initializes its deleter. Run the argument-free constructor of a deleter
      with fields when it is confined, so that what it sets is known: a deleter that also records
      the size of the array it frees says that a null pointer holds no element. Nothing else of the
      deleter is modelled. *)
  let default_constructor_and_deleter FuncArg.{arg_payload= this; typ} ~desc : model =
   fun ( {analysis_data= {tenv} as analysis_data; dispatch_call_eval_args; path; location; ret} as
         model_data ) astate non_disj ->
    let astates = default_constructor this ~desc model_data astate in
    match get_confined_deleter_constructor tenv typ with
    | None ->
        (astates, non_disj)
    | Some (class_name, constructor) ->
        let construct astate non_disj =
          bind_sat_result non_disj
            (Sat (PulseOperations.eval_access path Read location this deleter_access astate))
            (fun (astate, deleter) ->
              let constructed, non_disj =
                dispatch_call_eval_args analysis_data path ret (Const (Cfun constructor))
                  [mk_fake_arg deleter (Typ.mk_ptr (Typ.mk_struct class_name))]
                  location CallFlags.default astate non_disj (Some constructor)
              in
              ( List.map constructed ~f:(fun exec_state_result ->
                    PulseResult.map exec_state_result ~f:(function
                      | ExecutionDomain.ContinueProgram astate ->
                          ExecutionDomain.ContinueProgram
                            (PulseDeleterFacts.mark tenv path location deleter astate)
                      | exec_state ->
                          exec_state ) )
              , non_disj ) )
        in
        List.fold astates ~init:([], non_disj) ~f:(fun (results, non_disj) exec_state_result ->
            let constructed, non_disj =
              match (exec_state_result : ExecutionDomain.t AccessResult.t) with
              | Ok (ContinueProgram astate) ->
                  construct astate non_disj
              | Recoverable (ContinueProgram astate, errors) ->
                  let constructed, non_disj = construct astate non_disj in
                  (List.map constructed ~f:(PulseResult.append_errors errors), non_disj)
              | _ ->
                  ([exec_state_result], non_disj)
            in
            (results @ constructed, non_disj) )


  let assign_pointer this value ~desc : model_no_non_disj =
   fun {path; location} astate ->
    let<+> astate, _ = write_value path location this ~value ~desc astate in
    astate


  (** [unique_ptr(T*, D)]: the deleter is passed by reference *)
  let assign_pointer_and_deleter FuncArg.{arg_payload= this; typ} value deleter ~desc :
      model_no_non_disj =
   fun ({analysis_data= {tenv}; path; location} as model_data) astate ->
    let<*> astate =
      if has_function_pointer_deleter tenv typ then
        let* astate, function_pointer =
          PulseOperations.eval_access path Read location deleter Dereference astate
        in
        write_deleter path location this function_pointer astate
      else Ok astate
    in
    assign_pointer this value ~desc model_data astate


  (** the deleter is only called on non-null pointers *)
  let if_non_null pointer (model : model) : model =
   fun model_data astate non_disj ->
    let null_case =
      PulseArithmetic.prune_eq_zero pointer astate >>|| ExecutionDomain.continue |> SatUnsat.to_list
    in
    let non_null_case, non_disj =
      bind_sat_result non_disj (PulseArithmetic.prune_positive pointer astate) (fun astate ->
          model model_data astate non_disj )
    in
    (null_case @ non_null_case, non_disj)


  (** dispose of [value], the pointer [this] managed, like its deleter does *)
  let dispose_value (FuncArg.{arg_payload= this; typ} as arg) (value_addr, value_hist) ~desc : model
      =
   fun ({analysis_data= {tenv}; path; location} as model_data) astate non_disj ->
    let ( let<*> ) x f = bind_sat_result non_disj (Sat x) f in
    let value = (value_addr, Hist.add_call path location desc value_hist) in
    match get_pointer_type_and_deleter_kind tenv typ with
    | Some (pointer_typ, DefaultDelete invalidation) ->
        Basic.free_or_delete `Delete invalidation (mk_fake_arg value pointer_typ) model_data astate
          non_disj
    | Some (pointer_typ, FunctionPointer) ->
        let<*> astate, function_pointer = read_deleter path location this astate in
        if_non_null value_addr
          (apply_custom_deleter ~desc (`Value function_pointer) (value, pointer_typ))
          model_data astate non_disj
    | Some (pointer_typ, Functor class_name) ->
        let<*> astate, deleter = deleter_of path location this astate in
        let astate = PulseDeleterFacts.forget_if_flagged tenv path location (fst deleter) astate in
        if_non_null value_addr
          (apply_custom_deleter ~desc (`Object (class_name, deleter)) (value, pointer_typ))
          model_data astate non_disj
    | Some (pointer_typ, UnknownDeleter) ->
        if_non_null value_addr
          (fun model_data astate non_disj ->
            let<*> astate =
              match confined_deleter_class tenv typ with
              | Some class_name when not (call_operator_keeps_deleter tenv class_name ~pointer_typ)
                ->
                  invalidate_constructor_facts tenv path location arg astate
              | _ ->
                  Ok astate
            in
            apply_custom_deleter ~desc `Unknown (value, pointer_typ) model_data astate non_disj )
          model_data astate non_disj
    | None ->
        L.internal_error "Cannot find template arguments@." ;
        (Basic.ok_continue astate, non_disj)


  (** dispose of the pointer managed by [this] like its deleter does *)
  let dispose (FuncArg.{arg_payload= this} as arg) ~desc : model =
   fun ({path; location} as model_data) astate non_disj ->
    bind_sat_result non_disj
      (Sat (to_internal_value_deref path Read location this astate))
      (fun (astate, value) -> dispose_value arg value ~desc model_data astate non_disj)


  (** the object is gone: forget what the constructor set in its deleter *)
  let destructor arg ~desc : model =
   fun ({analysis_data= {tenv}; path; location} as model_data) astate non_disj ->
    let astates, non_disj = dispose arg ~desc model_data astate non_disj in
    ( List.concat_map astates ~f:(fun exec_state_result ->
          let<*> exec_state = exec_state_result in
          match exec_state with
          | ContinueProgram astate ->
              let<+> astate = invalidate_constructor_facts tenv path location arg astate in
              astate
          | _ ->
              [Ok exec_state] )
    , non_disj )


  let default_reset (FuncArg.{arg_payload= this} as arg) ~desc : model =
   fun ({path; location} as model_data) astate non_disj ->
    let astates, non_disj = dispose arg ~desc model_data astate non_disj in
    ( List.concat_map astates ~f:(fun exec_state_result ->
          let<*> exec_state = exec_state_result in
          match exec_state with
          | ContinueProgram astate ->
              let<++> astate = assign_value_nullptr path location this ~desc astate in
              astate
          | _ ->
              [Ok exec_state] )
    , non_disj )


  let reset (FuncArg.{arg_payload= this} as arg) value ~desc : model =
   fun ({path; location} as model_data) astate non_disj ->
    let astates, non_disj = dispose arg ~desc model_data astate non_disj in
    ( List.concat_map astates ~f:(fun exec_state_result ->
          let<*> exec_state = exec_state_result in
          match exec_state with
          | ContinueProgram astate ->
              let<+> astate, _ = write_value path location this ~value ~desc astate in
              astate
          | _ ->
              [Ok exec_state] )
    , non_disj )


  (** the deleter is left as it was *)
  let release this ~desc : model_no_non_disj =
   fun {path; location; ret= ret_id, _} astate ->
    let<*> astate, (old_value_addr, old_value_hist) =
      to_internal_value_deref path Read location this astate
    in
    let<++> astate = assign_value_nullptr path location this ~desc astate in
    PulseOperations.write_id ret_id
      (old_value_addr, Hist.add_call path location desc old_value_hist)
      astate


  let get_deleter this ~desc : model_no_non_disj =
   fun {analysis_data= {tenv}; path; location; ret= ret_id, _} astate ->
    let<+> astate, (deleter_addr, deleter_hist) = deleter_of path location this astate in
    let astate = PulseDeleterFacts.forget_if_flagged tenv path location deleter_addr astate in
    PulseOperations.write_id ret_id
      (deleter_addr, Hist.add_call path location desc deleter_hist)
      astate


  let move_deleter tenv path location ~this_typ this other astate =
    if has_function_pointer_deleter tenv this_typ then
      let* astate, deleter = read_deleter path location other astate in
      write_deleter path location this deleter astate
    else Ok astate


  (** the deleter of [this] is moved from the one of [other], of the same class *)
  let same_deleter_class tenv FuncArg.{typ= other_typ} class_name =
    Option.exists (confined_deleter_class tenv other_typ) ~f:(Typ.Name.equal class_name)


  let move_constructor (FuncArg.{arg_payload= this; typ} as arg)
      (FuncArg.{arg_payload= other} as other_arg) ~desc : model_no_non_disj =
   fun {analysis_data= {tenv}; path; location} astate ->
    let<*> astate, value = to_internal_value_deref path Read location other astate in
    let<*> astate = move_deleter tenv path location ~this_typ:typ this other astate in
    let<*> astate =
      transfer_deleter tenv path location ~exchange:false
        ~selected_transfer_copies:(same_deleter_class tenv other_arg)
        arg other_arg astate
    in
    let<*> astate = moved_from tenv path location other_arg astate in
    let<**> astate = assign_value_nullptr path location other ~desc astate in
    let<+> astate, _ = write_value path location this ~value ~desc astate in
    astate


  (** [operator=(unique_ptr&& other)] is [reset(other.release())] followed by moving the deleter *)
  let move_assignment (FuncArg.{arg_payload= this; typ} as arg)
      (FuncArg.{arg_payload= other} as other_arg) ~desc : model =
   fun ({analysis_data= {tenv}; path; location} as model_data) astate non_disj ->
    let ( let<**> ) x f = bind_sat_result non_disj x f in
    let<**> astate, value = Sat (to_internal_value_deref path Read location other astate) in
    let<**> astate = assign_value_nullptr path location other ~desc astate in
    let astates, non_disj = reset arg value ~desc model_data astate non_disj in
    ( List.concat_map astates ~f:(fun exec_state_result ->
          let<*> exec_state = exec_state_result in
          match exec_state with
          | ContinueProgram astate ->
              let<*> astate = move_deleter tenv path location ~this_typ:typ this other astate in
              let<*> astate =
                transfer_deleter tenv path location ~exchange:false
                  ~selected_transfer_copies:(same_deleter_class tenv other_arg)
                  arg other_arg astate
              in
              let<+> astate = moved_from tenv path location other_arg astate in
              astate
          | _ ->
              [Ok exec_state] )
    , non_disj )


  let swap (FuncArg.{arg_payload= this; typ} as arg) (FuncArg.{arg_payload= other} as other_arg)
      ~desc : model_no_non_disj =
   fun ({analysis_data= {tenv}; path; location; callee_procname} as model_data) astate ->
    let<*> astate =
      transfer_deleter tenv path location ~exchange:true
        ~selected_transfer_copies:(fun class_name ->
          same_deleter_class tenv other_arg class_name
          && swaps_deleters_with_std_swap callee_procname class_name )
        arg other_arg astate
    in
    let<*> astate =
      if has_function_pointer_deleter tenv typ then
        let* astate, this_deleter = read_deleter path location this astate in
        let* astate, other_deleter = read_deleter path location other astate in
        let* astate = write_deleter path location this other_deleter astate in
        write_deleter path location other this_deleter astate
      else Ok astate
    in
    swap this other ~desc model_data astate
end

(** takes the pointer and the deleter of [unique_ptr&& other] and leaves [other] empty *)
let take_unique_ptr tenv path location (FuncArg.{arg_payload= other; typ= other_typ} as other_arg)
    ~desc astate =
  let fresh_deleter () = (AbstractValue.mk_fresh (), Hist.single_call path location desc) in
  let=* astate = UniquePtr.moved_from tenv path location other_arg astate in
  let=* astate, deleter_opt =
    match UniquePtr.get_pointer_type_and_deleter_kind tenv other_typ with
    | Some (_, DefaultDelete _) | None ->
        Ok (astate, None)
    | Some (_, FunctionPointer) ->
        let+ astate, deleter = read_deleter path location other astate in
        (astate, Some deleter)
    | Some (_, Functor class_name) ->
        let deleter = fresh_deleter () in
        let astate =
          PulseArithmetic.and_dynamic_type_is_unsafe (fst deleter) (Typ.mk_struct class_name)
            location astate
        in
        Ok (astate, Some deleter)
    | Some (_, UnknownDeleter) ->
        Ok (astate, Some (fresh_deleter ()))
  in
  let=* astate, value = to_internal_value_deref path Read location other astate in
  let++ astate = assign_value_nullptr path location other ~desc astate in
  (astate, value, deleter_opt)


(** makes the shared_ptr [this] own [value] with [deleter_opt], or be empty if [value] is null *)
let install_in_shared_ptr path location this value deleter_opt ~desc astate =
  let<*> astate, _ = write_value path location this ~value ~desc astate in
  let empty =
    PulseArithmetic.prune_eq_zero (fst value) astate
    >>== SharedPtr.assign_count path location this ~constant:IntLit.zero ~desc
  in
  let owning =
    let** astate = PulseArithmetic.prune_positive (fst value) astate in
    let** astate = SharedPtr.assign_count path location this ~constant:IntLit.one ~desc astate in
    match deleter_opt with
    | None ->
        Sat (Ok astate)
    | Some deleter ->
        let=* astate, control_block =
          SharedPtr.to_internal_count_deref path Read location this astate
        in
        Sat (write_deleter path location control_block deleter astate)
  in
  SatUnsat.to_list (empty >>|| ExecutionDomain.continue)
  @ SatUnsat.to_list (owning >>|| ExecutionDomain.continue)


(** [shared_ptr(unique_ptr&& other)]: owns [other.release()] with the deleter of [other], or is
    empty if [other] is *)
let shared_ptr_from_unique_ptr this other ~desc : model_no_non_disj =
 fun {analysis_data= {tenv}; path; location} astate ->
  let<**> astate, value, deleter_opt = take_unique_ptr tenv path location other ~desc astate in
  install_in_shared_ptr path location this value deleter_opt ~desc astate


(** [operator=(unique_ptr&& other)]: empties [other] before releasing the old pointee, which may own
    [other] *)
let shared_ptr_assign_unique_ptr (FuncArg.{arg_payload= this} as arg) other ~desc : model =
 fun ({analysis_data= {tenv}; path; location} as model_data) astate non_disj ->
  let ( let<**> ) x f = bind_sat_result non_disj x f in
  let<**> astate, value, deleter_opt = take_unique_ptr tenv path location other ~desc astate in
  let astates, non_disj = SharedPtr.destructor arg ~desc model_data astate non_disj in
  ( List.concat_map astates ~f:(fun exec_state_result ->
        let<*> exec_state = exec_state_result in
        match exec_state with
        | ContinueProgram astate ->
            install_in_shared_ptr path location this value deleter_opt ~desc astate
        | _ ->
            [Ok exec_state] )
  , non_disj )


let unique_ptr_constructor tenv FuncArg.{arg_payload= this; typ} args ~desc =
  if Option.is_none (UniquePtr.get_pointer_type_and_deleter_kind tenv typ) then None
  else
    let this = ValueOrigin.addr_hist this in
    match args with
    | [] ->
        Some (UniquePtr.default_constructor this ~desc)
    | [FuncArg.{typ= {desc= Tptr (_, Pk_pointer) | Tint _}; arg_payload= value}] ->
        Some (UniquePtr.assign_pointer this (ValueOrigin.addr_hist value) ~desc)
    | _ ->
        None


(* [android::sp<T>] and [android::wp<T>] are not modelled at all: their [get], [operator->] and
   [operator bool] are ordinary code reading the real [m_ptr] member. Writing the modelled backing
   pointer for them, as the [std] pointers do, would put the null somewhere nothing ever reads and
   the model would silently do nothing, so write [m_ptr] itself and let their own bodies pick it
   up. If a future [sp] spells the member differently the write lands on a field that is never
   read, which is the same no-op as today rather than a wrong answer. *)
let android_pointer_access =
  let matchers : (unit, Typ.t, unit) ProcnameDispatcher.TypName.dispatcher =
    let open ProcnameDispatcher.TypName in
    make_dispatcher
      [ -"android" &:: "sp" < capt_typ &+...>--> Fn.id
      ; -"android" &:: "wp" < capt_typ &+...>--> Fn.id ]
  in
  fun tenv typ ->
    if Option.is_some (find_element_type_common matchers tenv typ) then
      match (Typ.strip_ptr typ).desc with
      | Tstruct name ->
          Some (Access.FieldAccess (Fieldname.make name "m_ptr"))
      | _ ->
          None
    else None


let nullable_return ?nullable_origin tenv FuncArg.{arg_payload= this; typ} ~desc =
  let is_unique = Option.is_some (UniquePtr.get_pointer_type_and_deleter_kind tenv typ) in
  let access = android_pointer_access tenv typ in
  let is_android = Option.is_some access in
  if is_unique || is_android || Option.is_some (SharedPtr.find_element_type tenv typ) then
    Some
      (fun {path; location} astate ->
        let assign_count constant astate =
          if is_unique || is_android then Sat (Ok astate)
          else SharedPtr.assign_count path location this ~constant ~desc astate
        in
        let null =
          let** astate =
            assign_value_nullptr ?access ?nullable_origin path location this ~desc astate
          in
          assign_count IntLit.zero astate
        in
        let non_null =
          let value = (AbstractValue.mk_fresh (), Hist.single_call path location desc) in
          let** astate = PulseArithmetic.and_positive (fst value) astate in
          let=* astate, _ = write_value ?access path location this ~value ~desc astate in
          assign_count IntLit.one astate
        in
        SatUnsat.to_list (null >>|| ExecutionDomain.continue)
        @ SatUnsat.to_list (non_null >>|| ExecutionDomain.continue) )
  else None


let matchers : matcher list =
  let open ProcnameDispatcher.Call in
  [ (* matchers for unique_ptr *)
    -"std" &:: "unique_ptr" &:: "unique_ptr" $ capt_arg
    $--> UniquePtr.default_constructor_and_deleter ~desc:"std::unique_ptr::unique_ptr()"
    |> observe_matcher ~rule:"std.unique_ptr.unique_ptr.1"
  ; -"std" &:: "unique_ptr" &:: "unique_ptr" $ capt_arg
    $+ capt_arg_of_typ (-"std" &:: "unique_ptr")
    $--> UniquePtr.move_constructor ~desc:"std::unique_ptr::unique_ptr(std::unique_ptr<T>)"
    |> with_non_disj
    |> observe_matcher ~rule:"std.unique_ptr.unique_ptr.2"
  ; -"std" &:: "unique_ptr" &:: "operator=" $ capt_arg
    $+ capt_arg_of_typ (-"std" &:: "unique_ptr")
    $--> UniquePtr.move_assignment ~desc:"std::unique_ptr::operator=(std::unique_ptr<T>)"
    |> observe_matcher ~rule:"std.unique_ptr.assign.1"
  ; -"std" &:: "unique_ptr" &:: "unique_ptr" $ capt_arg_payload $+ capt_arg_payload
    $--> UniquePtr.assign_pointer ~desc:"std::unique_ptr::unique_ptr(T*)"
    |> with_non_disj
    |> observe_matcher ~rule:"std.unique_ptr.unique_ptr.3"
  ; -"std" &:: "unique_ptr" &:: "unique_ptr" $ capt_arg $+ capt_arg_payload $+ capt_arg_payload
    $--> UniquePtr.assign_pointer_and_deleter ~desc:"std::unique_ptr::unique_ptr(T*, D)"
    |> with_non_disj
    |> observe_matcher ~rule:"std.unique_ptr.unique_ptr.4"
  ; -"std" &:: "unique_ptr" &:: "~unique_ptr" $ capt_arg
    $--> UniquePtr.destructor ~desc:"std::unique_ptr::~unique_ptr()"
    |> observe_matcher ~rule:"std.unique_ptr.destructor.1"
  ; -"std" &:: "unique_ptr" &:: "reset" $ capt_arg
    $--> UniquePtr.default_reset ~desc:"std::unique_ptr::reset()"
    |> observe_matcher ~rule:"std.unique_ptr.reset.1"
  ; -"std" &:: "unique_ptr" &:: "reset" $ capt_arg $+ capt_arg_payload
    $--> UniquePtr.reset ~desc:"std::unique_ptr::reset(T*)"
    |> observe_matcher ~rule:"std.unique_ptr.reset.2"
  ; -"std" &:: "unique_ptr" &:: "release" $ capt_arg_payload
    $--> UniquePtr.release ~desc:"std::unique_ptr::release()"
    |> with_non_disj
    |> observe_matcher ~rule:"std.unique_ptr.release.1"
  ; -"std" &:: "unique_ptr" &:: "get_deleter" $ capt_arg_payload
    $--> UniquePtr.get_deleter ~desc:"std::unique_ptr::get_deleter()"
    |> with_non_disj
  ; -"std" &:: "unique_ptr" &:: "operator[]" $ capt_arg_payload $+ capt_arg_payload
    $--> at ~desc:"std::unique_ptr::operator[]()"
    |> with_non_disj
  ; -"std" &:: "unique_ptr" &:: "get" $ capt_arg_payload
    $--> get ~desc:"std::unique_ptr::get()"
    |> with_non_disj
    |> observe_matcher ~rule:"std.unique_ptr.get.1"
  ; -"std" &:: "unique_ptr" &:: "operator*" $ capt_arg_payload
    $--> dereference ~desc:"std::unique_ptr::operator*()"
    |> with_non_disj
    |> observe_matcher ~rule:"std.unique_ptr.dereference.1"
  ; -"std" &:: "unique_ptr" &:: "operator->" <>$ capt_arg_payload
    $--> dereference ~desc:"std::unique_ptr::operator->()"
    |> with_non_disj
    |> observe_matcher ~rule:"std.unique_ptr.arrow.1"
  ; -"std" &:: "unique_ptr" &:: "swap" $ capt_arg $+ capt_arg
    $--> UniquePtr.swap ~desc:"std::unique_ptr::swap(std::unique_ptr<T>)"
    |> with_non_disj
    |> observe_matcher ~rule:"std.unique_ptr.swap.1"
  ; -"std" &:: "unique_ptr" &:: "operator_bool" <>$ capt_arg_payload
    $--> operator_bool ~desc:"std::unique_ptr::operator_bool()"
    |> with_non_disj
    (* matchers for shared_ptr *)
  ; -"std" &:: "__shared_ptr" &:: "__shared_ptr" $ capt_arg_payload
    $--> SharedPtr.default_constructor ~desc:"std::shared_ptr::shared_ptr()"
    |> with_non_disj
  ; -"std" &:: "shared_ptr" &:: "shared_ptr" $ capt_arg_payload
    $--> SharedPtr.default_constructor ~desc:"std::shared_ptr::shared_ptr()"
    |> with_non_disj
  ; -"std" &:: "__shared_ptr" &:: "__shared_ptr" $ capt_arg_payload
    $+ any_arg_of_typ (-"std" &:: "nullptr_t")
    $+...$--> SharedPtr.default_constructor ~desc:"std::shared_ptr::shared_ptr(nullptr)"
    |> with_non_disj
  ; -"std" &:: "shared_ptr" &:: "shared_ptr" $ capt_arg_payload
    $+ any_arg_of_typ (-"std" &:: "nullptr_t")
    $+...$--> SharedPtr.default_constructor ~desc:"std::shared_ptr::shared_ptr(nullptr)"
    |> with_non_disj
  ; -"std" &:: "__shared_ptr" &:: "__shared_ptr" $ capt_arg
    $+ capt_arg_payload_of_typ (-"std" &::+ SharedPtr.is_shared_ptr)
    $+ capt_arg
    $--> SharedPtr.aliasing_constructor ~desc:"std::shared_ptr::shared_ptr(owner, pointer)"
    |> with_non_disj
  ; -"std" &:: "shared_ptr" &:: "shared_ptr" $ capt_arg
    $+ capt_arg_payload_of_typ (-"std" &::+ SharedPtr.is_shared_ptr)
    $+ capt_arg
    $--> SharedPtr.aliasing_constructor ~desc:"std::shared_ptr::shared_ptr(owner, pointer)"
    |> with_non_disj
  ; -"std" &:: "__shared_ptr" &:: "__shared_ptr" $ capt_arg
    $+ capt_arg_payload_of_typ (-"std" &:: "__shared_ptr")
    $+...$--> SharedPtr.copy_move_constructor
                ~desc:"std::shared_ptr::shared_ptr(std::shared_ptr<T>)"
    |> with_non_disj
  ; -"std" &:: "shared_ptr" &:: "shared_ptr" $ capt_arg
    $+ capt_arg_payload_of_typ (-"std" &:: "shared_ptr")
    $+...$--> SharedPtr.copy_move_constructor
                ~desc:"std::shared_ptr::shared_ptr(std::shared_ptr<T>)"
    |> with_non_disj
  ; -"std" &:: "__shared_ptr" &:: "operator=" $ capt_arg
    $+ capt_arg_payload_of_typ (-"std" &:: "__shared_ptr")
    $--> SharedPtr.copy_move_assignment ~desc:"std::shared_ptr::operator=(std::shared_ptr<T>)"
  ; -"std" &:: "shared_ptr" &:: "operator=" $ capt_arg
    $+ capt_arg_payload_of_typ (-"std" &:: "shared_ptr")
    $--> SharedPtr.copy_move_assignment ~desc:"std::shared_ptr::operator=(std::shared_ptr<T>)"
  ; -"std" &::+ SharedPtr.is_shared_ptr &:: "operator=" $ capt_arg
    $+ capt_arg_of_typ (-"std" &:: "unique_ptr")
    $--> shared_ptr_assign_unique_ptr ~desc:"std::shared_ptr::operator=(std::unique_ptr<T>)"
  ; -"std" &:: "__shared_ptr" &:: "__shared_ptr" $ capt_arg_payload
    $+ capt_arg_payload_of_typ (-"std" &::+ WeakPtr.is_weak_ptr)
    $--> WeakPtr.to_shared ~desc:"std::shared_ptr::shared_ptr(std::weak_ptr<T>)"
    |> with_non_disj
  ; -"std" &:: "shared_ptr" &:: "shared_ptr" $ capt_arg_payload
    $+ capt_arg_payload_of_typ (-"std" &::+ WeakPtr.is_weak_ptr)
    $--> WeakPtr.to_shared ~desc:"std::shared_ptr::shared_ptr(std::weak_ptr<T>)"
    |> with_non_disj
  ; -"std" &:: "__shared_ptr" &:: "__shared_ptr" $ capt_arg_payload
    $+ capt_arg_of_typ (-"std" &:: "unique_ptr")
    $+...$--> shared_ptr_from_unique_ptr ~desc:"std::shared_ptr::shared_ptr(std::unique_ptr<T>)"
    |> with_non_disj
  ; -"std" &:: "shared_ptr" &:: "shared_ptr" $ capt_arg_payload
    $+ capt_arg_of_typ (-"std" &:: "unique_ptr")
    $+...$--> shared_ptr_from_unique_ptr ~desc:"std::shared_ptr::shared_ptr(std::unique_ptr<T>)"
    |> with_non_disj
  ; -"std" &:: "__shared_ptr" &:: "__shared_ptr" $ capt_arg_payload $+ capt_arg $+ capt_arg
    $+...$--> SharedPtr.assign_pointer_with_deleter ~desc:"std::shared_ptr::shared_ptr(T*, D)"
    |> with_non_disj
  ; -"std" &:: "shared_ptr" &:: "shared_ptr" $ capt_arg_payload $+ capt_arg $+ capt_arg
    $+...$--> SharedPtr.assign_pointer_with_deleter ~desc:"std::shared_ptr::shared_ptr(T*, D)"
    |> with_non_disj
  ; -"std" &:: "__shared_ptr" &:: "__shared_ptr" $ capt_arg_payload $+ capt_arg
    $+...$--> SharedPtr.assign_pointer ~desc:"std::shared_ptr::shared_ptr(T*)"
    |> with_non_disj
  ; -"std" &:: "shared_ptr" &:: "shared_ptr" $ capt_arg_payload $+ capt_arg
    $+...$--> SharedPtr.assign_pointer ~desc:"std::shared_ptr::shared_ptr(T*)"
    |> with_non_disj
  ; -"std" &:: "__shared_ptr" &:: "~__shared_ptr" $ capt_arg
    $--> SharedPtr.destructor ~desc:"std::shared_ptr::~shared_ptr()"
  ; -"std" &:: "shared_ptr" &:: "~shared_ptr" $ capt_arg
    $--> SharedPtr.destructor ~desc:"std::shared_ptr::~shared_ptr()"
  ; -"std" &::+ SharedPtr.is_shared_ptr &:: "use_count" $ capt_arg_payload
    $--> SharedPtr.use_count ~access:SharedPtr.count_access ~desc:"std::shared_ptr::use_count()"
    |> with_non_disj
  ; -"std" &::+ SharedPtr.is_shared_ptr &:: "reset" $ capt_arg $+ capt_arg_payload
    $--> SharedPtr.reset ~desc:"std::shared_ptr::reset(T*)"
  ; -"std" &::+ SharedPtr.is_shared_ptr &:: "reset" $ capt_arg
    $--> SharedPtr.default_reset ~desc:"std::shared_ptr::reset()"
  ; -"std" &::+ SharedPtr.is_shared_ptr &:: "operator[]" $ capt_arg_payload $+ capt_arg_payload
    $--> at ~desc:"std::shared_ptr::operator[]()"
    |> with_non_disj
  ; -"std" &::+ SharedPtr.is_shared_ptr &:: "get" $ capt_arg_payload
    $--> get ~desc:"std::shared_ptr::get()"
    |> with_non_disj
  ; -"std" &::+ SharedPtr.is_shared_ptr &:: "operator*" $ capt_arg_payload
    $--> dereference ~desc:"std::shared_ptr::operator*()"
    |> with_non_disj
  ; -"std" &::+ SharedPtr.is_shared_ptr &:: "operator->" <>$ capt_arg_payload
    $--> dereference ~desc:"std::shared_ptr::operator->()"
    |> with_non_disj
  ; -"std" &::+ SharedPtr.is_shared_ptr &:: "swap" $ capt_arg_payload $+ capt_arg_payload
    $--> SharedPtr.swap ~desc:"std::shared_ptr::swap(std::shared_ptr<T>)"
    |> with_non_disj
  ; -"std" &::+ SharedPtr.is_shared_ptr &:: "operator_bool" <>$ capt_arg_payload
    $--> operator_bool ~desc:"std::shared_ptr::operator_bool()"
    |> with_non_disj
  ; -"std" &:: "make_shared" &++> SharedPtr.make_shared ~desc:"std::make_shared()"
  ; -"std" &:: "static_pointer_cast" $ capt_arg_payload $+ capt_arg
    $--> SharedPtr.pointer_cast ~desc:"std::static_pointer_cast"
    |> with_non_disj
  ; -"std" &:: "dynamic_pointer_cast" $ capt_arg_payload $+ capt_arg
    $--> SharedPtr.pointer_cast ~desc:"std::static_pointer_cast"
    |> with_non_disj
  ; -"std" &:: "const_pointer_cast" $ capt_arg_payload $+ capt_arg
    $--> SharedPtr.pointer_cast ~desc:"std::static_pointer_cast"
    |> with_non_disj
  ; -"std" &:: "reinterpret_pointer_cast" $ capt_arg_payload $+ capt_arg
    $--> SharedPtr.pointer_cast ~desc:"std::static_pointer_cast"
    |> with_non_disj
  ; -"std" &:: "enable_shared_from_this" &:: "shared_from_this" $ capt_arg_payload
    $+ capt_arg_payload
    $--> EnableSharedFromThis.shared_from_this
           ~desc:"std::enable_shared_from_this::shared_from_this()"
    |> with_non_disj ]
  @
  (* matchers for weak_ptr and for its libstdc++ base class *)
  List.concat_map ["weak_ptr"; "__weak_ptr"] ~f:(fun weak_ptr ->
      let shared_ptr_arg = capt_arg_payload_of_typ (-"std" &::+ SharedPtr.is_shared_ptr) in
      let weak_ptr_arg = capt_arg_payload_of_typ (-"std" &::+ WeakPtr.is_weak_ptr) in
      [ -"std" &:: weak_ptr &:: weak_ptr $ capt_arg_payload
        $--> WeakPtr.default_constructor ~desc:"std::weak_ptr::weak_ptr()"
      ; -"std" &:: weak_ptr &:: weak_ptr $ capt_arg_payload $+ shared_ptr_arg
        $--> WeakPtr.from_shared ~desc:"std::weak_ptr::weak_ptr(std::shared_ptr<T>)"
      ; -"std" &:: weak_ptr &:: weak_ptr $ capt_arg_payload $+ weak_ptr_arg
        $--> WeakPtr.copy ~desc:"std::weak_ptr::weak_ptr(std::weak_ptr<T>)"
      ; -"std" &:: weak_ptr &:: "operator=" $ capt_arg_payload $+ shared_ptr_arg
        $--> WeakPtr.from_shared ~desc:"std::weak_ptr::operator=(std::shared_ptr<T>)"
      ; -"std" &:: weak_ptr &:: "operator=" $ capt_arg_payload $+ weak_ptr_arg
        $--> WeakPtr.copy ~desc:"std::weak_ptr::operator=(std::weak_ptr<T>)"
      ; -"std" &:: weak_ptr &:: "~" ^ weak_ptr &--> Basic.skip
      ; -"std" &:: weak_ptr &:: "reset" $ capt_arg_payload
        $--> WeakPtr.default_constructor ~desc:"std::weak_ptr::reset()"
      ; -"std" &:: weak_ptr &:: "swap" $ capt_arg_payload $+ capt_arg_payload
        $--> WeakPtr.swap ~desc:"std::weak_ptr::swap(std::weak_ptr<T>)"
      ; -"std" &:: weak_ptr &:: "use_count" $ capt_arg_payload
        $--> SharedPtr.use_count ~access:WeakPtr.count_field ~desc:"std::weak_ptr::use_count()"
      ; -"std" &:: weak_ptr &:: "expired" $ capt_arg_payload
        $--> WeakPtr.expired ~desc:"std::weak_ptr::expired()"
      ; -"std" &:: weak_ptr &:: "lock" $ capt_arg $+ capt_arg_payload
        $--> WeakPtr.lock ~desc:"std::weak_ptr::lock()" ]
      |> List.map ~f:with_non_disj )
  |> List.map ~f:(ProcnameDispatcher.Call.contramap_arg_payload ~f:ValueOrigin.addr_hist)


(* the type of [nullptr] is translated as [int] *)
let nullptr_comparison_matchers =
  let open ProcnameDispatcher.Call in
  let nullptr_arg () = any_arg_of_prim_typ (Typ.mk (Tint IInt)) in
  List.concat_map
    [ ((fun () -> -"std" &:: "unique_ptr"), "std::unique_ptr")
    ; ((fun () -> -"std" &::+ SharedPtr.is_shared_ptr), "std::shared_ptr") ]
    ~f:(fun (smart_ptr, smart_ptr_name) ->
      List.concat_map
        [("operator==", true); ("operator!=", false)]
        ~f:(fun (operator, equal) ->
          let desc = Printf.sprintf "std::%s(%s, nullptr_t)" operator smart_ptr_name in
          [ -"std" &:: operator
            $ capt_arg_payload_of_typ (smart_ptr ())
            $+ nullptr_arg () $--> compare_with_nullptr ~equal ~desc
          ; -"std" &:: operator $ nullptr_arg ()
            $+ capt_arg_payload_of_typ (smart_ptr ())
            $--> compare_with_nullptr ~equal ~desc ] ) )
  |> List.map ~f:with_non_disj
  |> List.map ~f:(ProcnameDispatcher.Call.contramap_arg_payload ~f:ValueOrigin.addr_hist)


let matchers = matchers @ nullptr_comparison_matchers

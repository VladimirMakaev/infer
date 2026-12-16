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
  let count = PulseOperations.ModeledField.shared_ptr_count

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


  (** Whether the owner being destroyed can be shown to be the last one by [count], the reference
      count of the control block [control], i.e. the count cannot be 2 or more. That holds for a
      count a model wrote when it created the control block, and for one the program checked, e.g.
      when [use_count() > 1] was false. A control block from the precondition, as for a parameter,
      keeps the last owner case as before. Otherwise the control block came out of memory written by
      an unknown call, e.g. it is the result of a function without a body that returns a
      [shared_ptr]. That function may keep owners of its own, which Pulse never sees. *)
  let may_be_last_owner control count astate =
    Memory.exists_edge ~pre_or_post:`Pre control astate ~f:(fun (access, _) ->
        match (access : Access.t) with
        | Dereference ->
            true
        | FieldAccess _ | ArrayAccess _ ->
            false )
    ||
    match PulseArithmetic.as_constant_q astate count with
    | Some count ->
        Q.(count < of_int 2)
    | None -> (
      match
        PulseArithmetic.prune_binop ~negated:false Ge (AbstractValueOperand count)
          (ConstOperand (Cint (IntLit.of_int 2)))
          astate
      with
      | Unsat _ ->
          true
      | Sat _ ->
          false )


  (** Whether the destroyed [shared_ptr] is a C++ temporary, e.g. the result of a getter returning a
      [shared_ptr] by value, which dies at the end of the full expression that created it. *)
  let is_cpp_temporary (this_exp : Exp.t) =
    match this_exp with Lvar pvar -> Pvar.is_cpp_temporary pvar | _ -> false


  (** Whether a [shared_ptr] other than [this] owns the control block [control] and is reachable
      from a program variable that is not a C++ temporary, e.g. the named owner a temporary was
      copied from, or a by-value argument made from it. Such an owner outlives the temporary. *)
  let has_named_co_owner ~this ~control astate =
    let get_repr = Formula.get_var_repr astate.AbductiveDomain.path_condition in
    let this = get_repr this in
    let control = get_repr control in
    let roots =
      AbductiveDomain.Stack.fold
        (fun var vo roots ->
          match (var : Var.t) with
          | ProgramVar pvar when Pvar.is_cpp_temporary pvar ->
              roots
          | _ ->
              ValueOrigin.value vo :: roots )
        astate []
    in
    let owns_control owner =
      (not (AbstractValue.equal (get_repr owner) this))
      &&
      match Memory.find_edge_opt owner count_access astate with
      | None ->
          false
      | Some (cell, _) -> (
        match Memory.find_edge_opt cell Dereference astate with
        | Some (owned, _) ->
            AbstractValue.equal (get_repr owned) control
        | None ->
            false )
    in
    List.exists roots ~f:owns_control
    || AbductiveDomain.reachable_addresses_from (Stdlib.List.to_seq roots) astate `Post
       |> AbstractValue.Set.exists owns_control


  (** Whether [obj] is what a pointer or reference parameter of the analysed procedure points to,
      e.g. [this] when the temporary is the result of [shared_from_this()]. The caller keeps such an
      object alive for the whole call, so a reference into it does not dangle when the temporary
      dies. *)
  let is_object_of_a_parameter proc_desc ~obj astate =
    let get_repr = Formula.get_var_repr astate.AbductiveDomain.path_condition in
    let obj = get_repr obj in
    Procdesc.get_pvar_formals proc_desc
    |> List.exists ~f:(fun (pvar, typ) ->
        Typ.is_pointer typ
        &&
        match AbductiveDomain.Stack.find_opt (Var.of_pvar pvar) astate with
        | None ->
            false
        | Some vo -> (
          match Memory.find_edge_opt (ValueOrigin.value vo) Dereference astate with
          | Some (value, _) ->
              AbstractValue.equal (get_repr value) obj
          | None ->
              false ) )


  let destructor FuncArg.{arg_payload= this; typ; exp= this_exp} ~desc : model =
   fun ({analysis_data= {proc_desc; tenv}; path; location} as model_data) astate non_disj ->
    let ( let<*!> ) x f = bind_sat_result non_disj (Sat x) f in
    let<*!> astate, pointer = to_internal_count_deref path Read location this astate in
    let<*!> astate, count =
      PulseOperations.eval_access path Read location pointer Dereference astate
    in
    let may_be_last_owner = may_be_last_owner (fst pointer) (fst count) astate in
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
    (* A temporary owner whose count came from an unknown call is not deleted here, because owners
       Pulse cannot see may keep the object alive. Nothing in the program keeps it alive, though: a
       copy taken from the object (e.g. [const auto x = get()->field;]) is the only way to use the
       value safely after the temporary is gone, so it is not reported as unnecessary. A temporary
       copy of a named owner (a by-value argument, [shared_ptr<T>(owner)]) is different: the named
       owner keeps the object alive after it, so its copies keep their reports. So is an object a
       parameter points to, e.g. [this] owned by the result of [shared_from_this()]: the caller
       keeps it alive. *)
    let non_disj =
      if
        (not may_be_last_owner) && is_cpp_temporary this_exp
        && (not (has_named_co_owner ~this:(fst this) ~control:(fst pointer) astate))
        && not (is_object_of_a_parameter proc_desc ~obj:value_addr astate)
      then
        PulseNonDisjunctiveOperations.mark_copies_of_shared_object ~address:value_addr astate
          non_disj
      else non_disj
    in
    let value = (value_addr, Hist.add_call path location desc value_hist) in
    (* ref_count greater than one, or positive if it cannot show the last owner: decrement it *)
    let ref_count_gt_one =
      (if may_be_last_owner then PulseArithmetic.prune_gt_one else PulseArithmetic.prune_positive)
        (fst count) astate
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
      if not may_be_last_owner then ([], non_disj)
      else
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


  let move_constructor this other ~desc : model_no_non_disj =
   fun {path; location} astate ->
    let<*> astate, value = to_internal_value_deref path Read location other astate in
    let<*> astate, count = to_internal_count_deref path Read location other astate in
    let<*> astate, _ = write_value path location (fst this, snd value) ~value ~desc astate in
    let<*> astate, _ = write_count path location (fst this, snd count) ~value:count ~desc astate in
    let<**> astate = assign_value_nullptr path location other ~desc astate in
    let<++> astate = assign_count path location other ~constant:IntLit.zero ~desc astate in
    astate


  (** The field or array access by which the heap reaches [address], and the address it is taken
      from. Looks at the edges of the heap until it finds one, so it only runs once cheaper tests
      have failed. A local variable is reached from the stack, never by such an access. *)
  let find_access_to astate address =
    if AbductiveDomain.is_address_of_local astate address then None
    else
      let get_repr = Formula.get_var_repr astate.AbductiveDomain.path_condition in
      let address = get_repr address in
      let exception Found of AbstractValue.t * Access.t in
      try
        UnsafeMemory.iter
          (fun source edges ->
            UnsafeMemory.Edges.iter edges ~f:(fun (access, (target, _)) ->
                match (access : Access.t) with
                | (ArrayAccess _ | FieldAccess _) when AbstractValue.equal (get_repr target) address
                  ->
                    raise_notrace (Found (get_repr source, access))
                | ArrayAccess _ | FieldAccess _ | Dereference ->
                    () ) )
          (astate.AbductiveDomain.post :> BaseDomain.t).heap ;
        None
      with Found (source, access) -> Some (source, access)


  (** [address] as an element of an array or a member of one, e.g. [b[i].p]: the array, the index,
      and the members from the element to [address] *)
  let find_array_element astate address =
    let rec walk address members ~depth =
      if depth <= 0 then None
      else
        match find_access_to astate address with
        | Some (array, ArrayAccess (_, index)) ->
            Some (array, index, members)
        | Some (obj, FieldAccess member) ->
            walk obj (member :: members) ~depth:(depth - 1)
        | Some (_, Dereference) | None ->
            None
    in
    walk address [] ~depth:4


  (* The addresses that the caller may make one object without Pulse seeing it when it applies the
     summary, so that a self-assignment is worth a case of its own, and what else is equal in that
     case. Alias specialization does not follow array indices, so these are the same member of two
     elements of one array, or of two arrays one of which is computed by pointer arithmetic, and
     two addresses computed by pointer arithmetic, as elements of one buffer are. [`Values] are two
     values that are equal then; [`Offsets] are two arrays and indices whose sums are, as in [b[i]]
     and [(b + 1)[j]]. Other addresses do not need it: when a caller passes one object twice, the
     callee is analysed again with the two aliased. *)
  let self_assignment_equalities astate this other =
    let is_computed = PulseArithmetic.occurs_in_linear_equation_rhs astate in
    if AbductiveDomain.cannot_be_equal_to_local_address astate this other then None
    else if is_computed this && is_computed other then Some []
    else
      let open IOption.Let_syntax in
      let* array, index, members = find_array_element astate this in
      let* array', index', members' = find_array_element astate other in
      (* not the elements themselves: once both have members in the heap, Pulse holds them apart *)
      if not (List.equal Fieldname.equal members members') then None
      else if AbductiveDomain.is_known_equal astate array array' then Some [`Values (index, index')]
      else if is_computed array || is_computed array' then
        Some [`Offsets ((array, index), (array', index'))]
      else None


  (** [this = other] the way the library implements it, [shared_ptr(other).swap( *this)]: [take]
      copies or moves [other] into a temporary, [this] and the temporary swap their contents, and
      the temporary is destroyed with the old ones. So the destructor of the old object already sees
      [this] holding the new one. When [this] and [other] are known to be one object nothing
      happens. A case that assumes the two addresses equal is only made where Pulse could not see
      that alias in a caller (see above): when they are members of two objects, as in the assignment
      operator the compiler writes for a class holding a [shared_ptr], callers would apply that
      equality to two different objects as one member. *)
  let assign_through_temporary (FuncArg.{arg_payload= this} as arg) other ~take ~desc : model =
   fun ({path; location} as model_data) astate non_disj ->
    let temporary = {arg with FuncArg.arg_payload= (AbstractValue.mk_fresh (), snd this)} in
    (* the contents keep the histories they have, e.g. the ones [take] gave the new ones *)
    let swap astate =
      let temporary = temporary.FuncArg.arg_payload in
      let* astate, new_value = to_internal_value_deref path Read location temporary astate in
      let* astate, new_control = to_internal_count_deref path Read location temporary astate in
      let* astate, old_value = to_internal_value_deref path Read location this astate in
      let* astate, old_control = to_internal_count_deref path Read location this astate in
      let write owner ~value ~control astate =
        let* astate, value_cell = to_internal_value path Read location owner astate in
        let* astate = PulseOperations.write_deref path location ~ref:value_cell ~obj:value astate in
        let* astate, count_cell = to_internal_count path Read location owner astate in
        PulseOperations.write_deref path location ~ref:count_cell ~obj:control astate
      in
      let* astate = write this ~value:new_value ~control:new_control astate in
      write temporary ~value:old_value ~control:old_control astate
    in
    let swap_then_release astate non_disj =
      bind_sat_result non_disj
        (Sat (swap astate))
        (fun astate -> destructor temporary ~desc model_data astate non_disj)
    in
    let assign astate non_disj =
      take temporary model_data astate
      |> List.fold ~init:([], non_disj) ~f:(fun (outcomes, non_disj) result ->
          let more, non_disj =
            match result with
            | Ok (ContinueProgram astate) ->
                swap_then_release astate non_disj
            | Recoverable (ContinueProgram astate, errors) ->
                let more, non_disj = swap_then_release astate non_disj in
                (List.map more ~f:(PulseResult.append_errors errors), non_disj)
            | _ ->
                ([result], non_disj)
          in
          (outcomes @ more, non_disj) )
    in
    if AbductiveDomain.is_known_equal astate (fst this) (fst other) then
      (* assigning an object to itself has no effect; going through a temporary would lose what
         Pulse does not track, e.g. a control block that owns a null pointer *)
      (Basic.ok_continue astate, non_disj)
    else
      match self_assignment_equalities astate (fst this) (fst other) with
      | None ->
          assign astate non_disj
      | Some equalities ->
          let operand value = Formula.AbstractValueOperand value in
          let sum (array, index) astate =
            PulseArithmetic.eval_binop (AbstractValue.mk_fresh ()) PlusPI (operand array)
              (operand index) astate
          in
          let with_pairs =
            List.fold equalities
              ~init:(Sat (Ok (astate, [(fst this, fst other)])))
              ~f:(fun result equality ->
                result
                >>== fun (astate, pairs) ->
                match equality with
                | `Values pair ->
                    Sat (Ok (astate, pair :: pairs))
                | `Offsets (offset, offset') ->
                    sum offset astate
                    >>== fun (astate, lhs) ->
                    sum offset' astate
                    >>== fun (astate, rhs) -> Sat (Ok (astate, (lhs, rhs) :: pairs)) )
          in
          bind_sat_result non_disj with_pairs (fun (astate, pairs) ->
              let and_all op astate =
                List.fold pairs ~init:(Sat (Ok astate)) ~f:(fun result (lhs, rhs) ->
                    result >>== op (operand lhs) (operand rhs) )
              in
              (* assigning an object to itself has no effect *)
              let self =
                and_all PulseArithmetic.and_equal astate
                >>|| ExecutionDomain.continue |> SatUnsat.to_list
              in
              let outcomes, non_disj =
                bind_sat_result non_disj (and_all PulseArithmetic.and_not_equal astate)
                  (fun astate -> assign astate non_disj )
              in
              (self @ outcomes, non_disj) )


  let copy_assignment arg other ~desc : model =
    assign_through_temporary arg other ~desc ~take:(fun temporary ->
        copy_constructor temporary other ~desc )


  let move_assignment arg other ~desc : model =
    assign_through_temporary arg other ~desc ~take:(fun FuncArg.{arg_payload= temporary} ->
        move_constructor temporary other ~desc )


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


  (** The constructor [make_shared] forwards its arguments to, given the types of the arguments and
      whether each one is known to be null. The frontend gives [std::nullptr_t] the type [int],
      which no pointer parameter binds, so a forwarded [nullptr] would find no constructor and the
      object would never be built. As a last resort, then, a pointer parameter takes an [int]
      argument known to be null: in a program that compiles, that argument is a [nullptr]. A
      constructor taking an [int] there still comes first. *)
  let resolve_constructor tenv class_name (actuals : (Typ.t * bool) list) =
    let candidates = Tenv.find_cpp_constructor tenv class_name in
    let binds_by_type comparator formal (actual, _) = comparator formal actual in
    let binds_null (formal : Typ.t) ((actual : Typ.t), is_null) =
      List.exists Typ.overloading_resolution ~f:(fun comparator -> comparator formal actual)
      || is_null
         && (match formal.desc with Tptr (_, Pk_pointer) -> true | _ -> false)
         &&
         match actual.desc with
         | Tint IInt | Tptr ({desc= Tint IInt}, (Pk_lvalue_reference | Pk_rvalue_reference)) ->
             true
         | _ ->
             false
    in
    let levels =
      List.map Typ.overloading_resolution ~f:binds_by_type
      @ if List.exists actuals ~f:snd then [binds_null] else []
    in
    List.find_map levels ~f:(fun binds ->
        List.find candidates ~f:(fun proc ->
            match List.for_all2 (IRAttributes.load_formal_types proc) actuals ~f:binds with
            | Ok binds_all ->
                binds_all
            | Unequal_lengths ->
                false ) )


  (** A constructor parameter taken BY VALUE is copy-constructed from the lvalue [make_shared]
      forwards, so a [std::move] of that parameter inside the constructor empties the copy, not the
      caller's object. Give each such parameter an object of its own. Only the constructor's own
      formals can say which parameters those are: [make_shared] takes forwarding references, so its
      formals say nothing about how the constructor receives the argument. Reference parameters,
      rvalue references included, keep binding the caller's object, so a caller that really does
      write [std::move] still loses it. If the constructor cannot be resolved, nothing is copied and
      the behaviour is what it was. *)
  let copy_by_value_parameters {callee_procname; path; location} constructor args astate =
    match constructor with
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
              let actuals =
                (typ, false)
                :: List.mapi actuals ~f:(fun index actual ->
                    ( actual
                    , Option.exists (List.nth args_without_this index)
                        ~f:(fun FuncArg.{arg_payload= value, _} ->
                          PulseArithmetic.is_known_zero astate value ) ) )
              in
              let constructor =
                resolve_constructor model_data.analysis_data.tenv class_name actuals
              in
              let<*> astate, args = copy_by_value_parameters model_data constructor args astate in
              Basic.call_resolved_constructor constructor args fake_exp model_data astate non_disj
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

  (** the type of the pointer managed by a [unique_ptr], and the kind of its deleter *)
  let get_pointer_type_and_deleter_kind =
    let matchers : (unit, Typ.t * Typ.t, unit) ProcnameDispatcher.TypName.dispatcher =
      let open ProcnameDispatcher.TypName in
      make_dispatcher
        [ ( -"std" &:: "unique_ptr" < capt_typ &+ capt_typ
          &+...>--> fun elem_typ deleter_typ -> (elem_typ, deleter_typ) ) ]
    in
    fun tenv typ ->
      find_element_type_common matchers tenv typ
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


  (** dispose of the pointer managed by [this] like its deleter does *)
  let destructor FuncArg.{arg_payload= this; typ} ~desc : model =
   fun ({analysis_data= {tenv}; path; location} as model_data) astate non_disj ->
    let ( let<*> ) x f = bind_sat_result non_disj (Sat x) f in
    let<*> astate, (value_addr, value_hist) =
      to_internal_value_deref path Read location this astate
    in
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
        let<*> astate, deleter =
          PulseOperations.eval_access path Read location this deleter_access astate
        in
        if_non_null value_addr
          (apply_custom_deleter ~desc (`Object (class_name, deleter)) (value, pointer_typ))
          model_data astate non_disj
    | Some (pointer_typ, UnknownDeleter) ->
        if_non_null value_addr
          (apply_custom_deleter ~desc `Unknown (value, pointer_typ))
          model_data astate non_disj
    | None ->
        L.internal_error "Cannot find template arguments@." ;
        (Basic.ok_continue astate, non_disj)


  let default_reset (FuncArg.{arg_payload= this} as arg) ~desc : model =
   fun ({path; location} as model_data) astate non_disj ->
    let astates, non_disj = destructor arg ~desc model_data astate non_disj in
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
    let astates, non_disj = destructor arg ~desc model_data astate non_disj in
    ( List.concat_map astates ~f:(fun exec_state_result ->
          let<*> exec_state = exec_state_result in
          match exec_state with
          | ContinueProgram astate ->
              let<+> astate, _ = write_value path location this ~value ~desc astate in
              astate
          | _ ->
              [Ok exec_state] )
    , non_disj )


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
   fun {path; location; ret= ret_id, _} astate ->
    let<+> astate, (deleter_addr, deleter_hist) =
      PulseOperations.eval_access path Read location this deleter_access astate
    in
    PulseOperations.write_id ret_id
      (deleter_addr, Hist.add_call path location desc deleter_hist)
      astate


  let move_deleter tenv path location ~this_typ this other astate =
    if has_function_pointer_deleter tenv this_typ then
      let* astate, deleter = read_deleter path location other astate in
      write_deleter path location this deleter astate
    else Ok astate


  let move_constructor FuncArg.{arg_payload= this; typ} other ~desc : model_no_non_disj =
   fun {analysis_data= {tenv}; path; location} astate ->
    let<*> astate, value = to_internal_value_deref path Read location other astate in
    let<*> astate = move_deleter tenv path location ~this_typ:typ this other astate in
    let<**> astate = assign_value_nullptr path location other ~desc astate in
    let<+> astate, _ = write_value path location this ~value ~desc astate in
    astate


  (** [operator=(unique_ptr&& other)] is [reset(other.release())] followed by moving the deleter *)
  let move_assignment (FuncArg.{arg_payload= this; typ} as arg) other ~desc : model =
   fun ({analysis_data= {tenv}; path; location} as model_data) astate non_disj ->
    let ( let<**> ) x f = bind_sat_result non_disj x f in
    let<**> astate, value = Sat (to_internal_value_deref path Read location other astate) in
    let<**> astate = assign_value_nullptr path location other ~desc astate in
    let astates, non_disj = reset arg value ~desc model_data astate non_disj in
    ( List.concat_map astates ~f:(fun exec_state_result ->
          let<*> exec_state = exec_state_result in
          match exec_state with
          | ContinueProgram astate ->
              let<+> astate = move_deleter tenv path location ~this_typ:typ this other astate in
              astate
          | _ ->
              [Ok exec_state] )
    , non_disj )


  let swap FuncArg.{arg_payload= this; typ} other ~desc : model_no_non_disj =
   fun ({analysis_data= {tenv}; path; location} as model_data) astate ->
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
let take_unique_ptr tenv path location FuncArg.{arg_payload= other; typ= other_typ} ~desc astate =
  let fresh_deleter () = (AbstractValue.mk_fresh (), Hist.single_call path location desc) in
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
    -"std" &:: "unique_ptr" &:: "unique_ptr" $ capt_arg_payload
    $--> UniquePtr.default_constructor ~desc:"std::unique_ptr::unique_ptr()"
    |> with_non_disj
    |> observe_matcher ~rule:"std.unique_ptr.unique_ptr.1"
  ; -"std" &:: "unique_ptr" &:: "unique_ptr" $ capt_arg
    $+ capt_arg_payload_of_typ (-"std" &:: "unique_ptr")
    $--> UniquePtr.move_constructor ~desc:"std::unique_ptr::unique_ptr(std::unique_ptr<T>)"
    |> with_non_disj
    |> observe_matcher ~rule:"std.unique_ptr.unique_ptr.2"
  ; -"std" &:: "unique_ptr" &:: "operator=" $ capt_arg
    $+ capt_arg_payload_of_typ (-"std" &:: "unique_ptr")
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
  ; -"std" &:: "unique_ptr" &:: "swap" $ capt_arg $+ capt_arg_payload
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

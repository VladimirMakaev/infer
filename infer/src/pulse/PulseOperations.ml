(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

open! IStd
module F = Format
module L = Logging
module IRAttributes = Attributes
open PulseBasicInterface
open PulseDomainInterface
open PulseOperationResult.Import

type t = AbductiveDomain.t

(* All the null values of a path share one address, whose [Invalid] attribute comes from the first
   null constant or comparison to null on the path, possibly about another pointer: the history of
   the pointer tells which applies. Comparisons made in callees do not count, as for the
   [ComparedToNullInThisProcedure] attribute. *)
let null_invalidation_of_history history (invalidation : Invalidation.t) =
  match invalidation with
  | ConstantDereference i when not (IntLit.iszero i) ->
      invalidation
  | ConstantDereference _ | ComparedToNullInThisProcedure _ ->
      let has_null_constant = ref false in
      let compared_to_null = ref None in
      let depth = ref 0 in
      ValueHistory.rev_iter history ~f:(function
        | ReturnFromCall _ ->
            incr depth
        | EnterCall _ ->
            decr depth
        | Event (Invalidated (ConstantDereference i, _, _)) when IntLit.iszero i ->
            has_null_constant := true
        | Event (Invalidated ((ComparedToNullInThisProcedure _ as invalidation), _, _))
          when Int.equal !depth 0 && Option.is_none !compared_to_null ->
            compared_to_null := Some invalidation
        | Event _ ->
            () ) ;
      if !has_null_constant then Invalidation.ConstantDereference IntLit.zero
      else Option.value !compared_to_null ~default:invalidation
  | _ ->
      invalidation


(* An access through a volatile-qualified lvalue is the language's own statement that the memory
   is not ordinary program memory -- a memory-mapped register overlay rather than something the
   program allocated. Dereferencing a fixed address is exactly how such a device is addressed, so
   a constant address is not evidence of a bug there. Pulse already honours volatile this way for
   globals, where it refuses to propagate a constant initialiser.

   Only a NON-ZERO constant is excused. [ConstantDereference IntLit.zero] is a null dereference,
   which is a bug through a volatile pointer just as much as through any other, so it keeps
   reporting. The test is applied to the invalidation AFTER [null_invalidation_of_history], so a
   constant that is really a null arriving through this value cannot slip through either. *)
let is_volatile_excused_constant history volatile_access (invalidation : Invalidation.t) =
  volatile_access
  &&
  match null_invalidation_of_history history invalidation with
  | ConstantDereference i ->
      not (IntLit.iszero i)
  | _ ->
      false


let check_addr_access path ?must_be_valid_reason ?origin ?(volatile_access = false) access_mode
    location (address, history) astate =
  let access_trace = Trace.Immediate {location; history} in
  let decompile astate =
    match origin with
    | Some value_origin ->
        Decompiler.find_from_origin value_origin astate
    | None ->
        Decompiler.find address astate
  in
  let* astate =
    let check_valid_result =
      match
        AddressAttributes.check_valid path ?must_be_valid_reason access_trace address astate
      with
      | Error (invalidation, _)
        when is_volatile_excused_constant history volatile_access invalidation ->
          (* volatile access to a constant address: an MMIO register, not a bug. [Result.Ok], not
             [Ok]: in this file the latter resolves to [PulseResult.Ok]. *)
          Result.Ok astate
      | result ->
          result
    in
    check_valid_result
    |> Result.map_error ~f:(fun (invalidation, invalidation_trace) ->
        let invalidation = null_invalidation_of_history history invalidation in
        let astate =
          match (invalidation : Invalidation.t) with
          | (ComparedToNullInThisProcedure _ | ConstantDereference _)
            when AbductiveDomain.is_read_from_pre_cell astate (address, history) ->
              (* these only say that the address is null or another constant: for a pointer read
                 from the pre-condition, this is an assumption on the caller's value, so record that
                 it must be valid as [check_valid] does on successful accesses. All the null values
                 of a path share one canonical address, hence the check on the pointer's history. *)
              AddressAttributes.abduce_one address
                (MustBeValid (path.PathContext.timestamp, access_trace, must_be_valid_reason))
                astate
          | ComparedToNullInThisProcedure _
          | ConstantDereference _
          | CFree
          | CppDelete
          | CppDeleteArray
          | EndIterator
          | FClose _
          | GoneOutOfScope _
          | HandedOverToStream _
          | OptionalEmpty
          | OutOfBounds _
          | StdVector _
          | StdString _
          | CppMap _
          | StdContainer _
          | CppDestructedInPlace ->
              astate
        in
        ReportableError
          { diagnostic=
              Diagnostic.AccessToInvalidAddress
                { calling_context= []
                ; invalid_address= decompile astate
                ; invalidation
                ; invalidation_trace
                ; access_trace
                ; may_depend_on_an_unknown_value= astate.AbductiveDomain.unknown_values
                ; must_be_valid_reason }
          ; astate } )
    |> AccessResult.of_result path
  in
  match access_mode with
  | Read ->
      AddressAttributes.check_initialized path access_trace address astate
      |> Result.map_error ~f:(fun typ ->
          ReportableError
            { diagnostic=
                Diagnostic.ReadUninitialized {typ; calling_context= []; trace= access_trace}
            ; astate } )
      |> AccessResult.of_result_f path ~f:(fun _ ->
          (* do not report further uninitialized reads errors on this value *)
          AddressAttributes.initialize address astate )
  | Write ->
      Ok (AddressAttributes.initialize address astate)
  | NoAccess ->
      Ok astate


let check_non_null path location callee position (address, history) astate =
  let access_trace = Trace.Immediate {location; history} in
  AddressAttributes.check_non_null path access_trace callee position address astate
  |> Result.map_error ~f:(fun (invalidation, invalidation_trace) ->
      let invalidation = null_invalidation_of_history history invalidation in
      ReportableError
        { diagnostic=
            Diagnostic.AccessToInvalidAddress
              { calling_context= []
              ; invalid_address= Decompiler.find address astate
              ; invalidation
              ; invalidation_trace
              ; access_trace
              ; may_depend_on_an_unknown_value= astate.AbductiveDomain.unknown_values
              ; must_be_valid_reason= Some (NullArgumentWhereNonNullExpected (callee, Some position))
              }
        ; astate } )
  |> AccessResult.of_result path


module Closures = struct
  let is_captured_by_ref_access (access : Access.t) =
    match access with
    | FieldAccess fieldname ->
        Fieldname.is_capture_field_in_closure_by_ref fieldname
    | _ ->
        false


  let mk_capture_edges captured =
    let add_edge edges (capture_mode, typ, addr, trace, captured_as) =
      (* it's ok to use [UnsafeMemory] here because we are building edges *)
      let var_name = Pvar.get_name captured_as in
      let captured_data =
        {Fieldname.capture_mode; is_function_pointer= Typ.is_pointer_to_function typ}
      in
      let is_weak = Typ.is_weak_pointer typ in
      let field_name = Fieldname.mk_capture_field_in_closure var_name captured_data ~is_weak in
      UnsafeMemory.Edges.add (FieldAccess field_name) (addr, trace) edges
    in
    List.fold captured ~init:BaseMemory.Edges.empty ~f:add_edge


  let check_captured_addresses path action lambda_addr (astate : t) =
    match AddressAttributes.get_closure_proc_name lambda_addr astate with
    | None ->
        Ok astate
    | Some _ ->
        Memory.fold_edges lambda_addr astate ~init:(Ok astate)
          ~f:(fun astate_result (access, addr_trace) ->
            if is_captured_by_ref_access access then
              astate_result >>= check_addr_access path Read action addr_trace
            else astate_result )


  let record ({PathContext.timestamp} as path) location pname captured astate =
    let captured_addresses =
      List.filter_map captured
        ~f:(fun (captured_as, (address_captured, trace_captured), typ, mode) ->
          let new_trace =
            ValueHistory.sequence (Capture {captured_as; mode; location; timestamp}) trace_captured
          in
          Some (mode, typ, address_captured, new_trace, captured_as) )
    in
    let ((closure_addr, _) as closure_addr_hist) =
      (AbstractValue.mk_fresh (), ValueHistory.singleton (Assignment (location, timestamp)))
    in
    let fake_capture_edges = mk_capture_edges captured_addresses in
    let++ astate =
      AbductiveDomain.set_post_cell path closure_addr_hist
        (fake_capture_edges, Attributes.singleton (Closure pname))
        location astate
      |> PulseArithmetic.and_positive closure_addr
    in
    (astate, closure_addr_hist)
end

let pulse_model_type = Typ.CStruct (QualifiedCppName.of_list ["__infer_pulse_model"])

module ModeledField = struct
  let string_length = Fieldname.make pulse_model_type "__infer_model_string_length"

  let internal_string = Fieldname.make pulse_model_type "__infer_model_backing_string"

  let string_contents_unknown =
    Fieldname.make pulse_model_type "__infer_model_string_contents_unknown"


  let vector_search_index = Fieldname.make pulse_model_type "__infer_vector_search_index"

  let internal_ref_count = Fieldname.make pulse_model_type "__infer_model_reference_count"

  let shared_ptr_count = Fieldname.make pulse_model_type "__infer_backing_count"

  let delegated_release = Fieldname.make pulse_model_type "__infer_model_delegated_release"

  (* Validity marker of a Swift [Optional<T>]: invalidated for [.none], positive for [.some]. *)
  let swift_optional_marker = Fieldname.make pulse_model_type "__infer_swift_optional_marker"

  (* Payload of a Swift [Optional<T>]. *)
  let swift_optional_value = Fieldname.make pulse_model_type "__infer_swift_optional_value"

  (* Synthetic Pulse class type for the strong field a setter-style retain-cycle
     model attaches to a receiver (e.g. DispatchSource holding its event/cancel
     handler block). Treated as a Swift class so [PulseRetainCycleChecker.is_ref_counted_or_block]
     accepts it as a cycle node. *)
  let swift_attached_handler_class =
    Typ.SwiftClass (SwiftClassName.of_string "__infer_attached_handler")


  (* Strong field on receiver pointing at a `setEventHandler`-style block. *)
  let swift_event_handler =
    Fieldname.make ~is_weak:false swift_attached_handler_class "__infer_event_handler"


  (* Strong field on receiver pointing at a `setCancelHandler`-style block. *)
  let swift_cancel_handler =
    Fieldname.make ~is_weak:false swift_attached_handler_class "__infer_cancel_handler"


  (* Strong field on receiver pointing at a generic attached block (e.g.
     `-[NSOperationQueue addOperationWithBlock:]` — methods that take a block
     and don't return a token; the receiver itself retains the block). *)
  let objc_attached_block =
    Fieldname.make ~is_weak:false swift_attached_handler_class "__infer_attached_block"


  let weak_ptr_pointer = Fieldname.make pulse_model_type "__infer_weak_backing_pointer"

  let weak_ptr_count = Fieldname.make pulse_model_type "__infer_weak_backing_count"
end

let invalidate_string_contents_proofs astate =
  let heap = (astate.AbductiveDomain.post :> BaseDomain.t).heap in
  let cells =
    UnsafeMemory.fold
      (fun _ edges cells ->
        match
          UnsafeMemory.Edges.find_opt (FieldAccess ModeledField.string_contents_unknown) edges
        with
        | None ->
            cells
        | Some cell ->
            cell :: cells )
      heap []
  in
  let astate, unknown = PulseArithmetic.absval_of_int astate IntLit.one in
  List.fold cells ~init:astate ~f:(fun astate (cell, hist) ->
      let edges =
        Memory.fold_edges cell astate ~init:UnsafeMemory.Edges.empty
          ~f:(fun edges (access, value) -> UnsafeMemory.Edges.add access value edges )
        |> UnsafeMemory.Edges.add Dereference (unknown, hist)
      in
      AbductiveDomain.set_post_edges cell edges astate )


let fold_reachable_from ~f args astate =
  let reachable_values =
    AbductiveDomain.reachable_addresses_from (Stdlib.List.to_seq args) astate `Post
  in
  AbstractValue.Set.fold f reachable_values astate


let conservatively_initialize_args arg_values astate =
  fold_reachable_from ~f:AddressAttributes.initialize arg_values astate


let remove_allocation_attr_transitively arg_values astate =
  L.d_printfln ~color:Orange "remove_allocation_attr_transitively from [%a]"
    (Pp.seq ~sep:"; " AbstractValue.pp)
    arg_values ;
  fold_reachable_from ~f:AddressAttributes.remove_allocation_attr arg_values astate


let forget_file_descriptors_passed_by_value args astate =
  List.fold args ~init:astate ~f:(fun astate (value, typ) ->
      match AddressAttributes.get_allocation_attr value astate with
      | Some (FileDescriptor _, _) when not (Typ.is_pointer typ) ->
          AddressAttributes.remove_allocation_attr value astate
      | _ ->
          astate )


let eval_access_to_value_origin path ?must_be_valid_reason ?volatile_access mode location addr_hist
    access astate =
  let+ astate =
    check_addr_access path ?must_be_valid_reason ?volatile_access mode location addr_hist astate
  in
  let astate, dest = Memory.eval_edge addr_hist access astate in
  (astate, ValueOrigin.InMemory {src= addr_hist; access; dest})


let eval_access path ?must_be_valid_reason mode location addr_hist access astate =
  let+ astate, value_origin =
    eval_access_to_value_origin path ?must_be_valid_reason mode location addr_hist access astate
  in
  (astate, ValueOrigin.addr_hist value_origin)


let eval_deref_access path ?must_be_valid_reason mode location addr_hist access astate =
  let ptr_mode = match mode with NoAccess -> NoAccess | Read | Write -> Read in
  let* astate, addr_hist = eval_access path ptr_mode location addr_hist access astate in
  eval_access path ?must_be_valid_reason mode location addr_hist Dereference astate


let eval_var_to_value_origin {PathContext.timestamp} location pvar astate =
  let var = Var.of_pvar pvar in
  let astate, vo =
    Stack.eval (ValueHistory.singleton (VariableAccessed (pvar, location, timestamp))) var astate
  in
  let addr_hist = ValueOrigin.addr_hist vo in
  let origin = ValueOrigin.OnStack {var; addr_hist} in
  (astate, origin)


let eval_var path location pvar astate =
  let astate, value_origin = eval_var_to_value_origin path location pvar astate in
  (astate, ValueOrigin.addr_hist value_origin)


let eval_ident id astate =
  let astate, vo = Stack.eval ValueHistory.epoch (Var.of_id id) astate in
  (astate, ValueOrigin.addr_hist vo)


let va_args_global n =
  Pvar.mk_global (Mangled.from_string (F.sprintf "__infer_va_args_global_%d" n))


let write_access path ?must_be_valid_reason ?volatile_access location addr_trace_ref access
    addr_trace_obj astate =
  check_addr_access path ?must_be_valid_reason ?volatile_access Write location addr_trace_ref astate
  >>| Memory.add_edge path addr_trace_ref access addr_trace_obj location


let write_deref path ?must_be_valid_reason ?volatile_access location ~ref:addr_trace_ref
    ~obj:addr_trace_obj astate =
  write_access path ?must_be_valid_reason ?volatile_access location addr_trace_ref Dereference
    addr_trace_obj astate


let struct_name_at_address proc_desc address astate =
  let repr = Formula.get_var_repr astate.AbductiveDomain.path_condition in
  let candidates =
    Procdesc.get_pvar_formals proc_desc
    @ List.map (Procdesc.get_locals proc_desc) ~f:(fun (local : ProcAttributes.var_data) ->
        (Pvar.mk local.name (Procdesc.get_proc_name proc_desc), local.typ) )
  in
  List.fold candidates ~init:`None ~f:(fun found (pvar, typ) ->
      let object_at_address =
        Option.bind
          (Stack.find_opt (Var.of_pvar pvar) astate)
          ~f:(fun origin ->
            let cell = ValueOrigin.value origin in
            match typ.Typ.desc with
            | Tstruct name ->
                Some (cell, name)
            | Tptr ({desc= Tstruct name}, _) ->
                Memory.find_edge_opt cell Dereference astate
                |> Option.map ~f:(fun (value, _) -> (value, name))
            | _ ->
                None )
      in
      match object_at_address with
      | Some (object_address, name) when AbstractValue.equal (repr object_address) (repr address)
        -> (
        match found with
        | `None ->
            `One name
        | `One previous when Typ.Name.equal previous name ->
            found
        | `One _ | `Several ->
            `Several )
      | _ ->
          found )
  |> function `One name -> Some name | `None | `Several -> None


let indexed_return_certificate proc_desc (var : Var.t) =
  match var with
  | LogicalVar id ->
      Procdesc.find_map_instrs proc_desc ~f:(function
        | Sil.Call ((ret_id, _), Exp.Const (Const.Cfun callee), _, _, _) when Ident.equal id ret_id
          ->
            IRAttributes.load callee
            |> Option.bind ~f:(fun (attrs : ProcAttributes.t) ->
                attrs.ProcAttributes.cpp_scalar_indexed_return )
        | _ ->
            None )
  | ProgramVar _ ->
      None


let write_deref_with_origin ~tenv ~proc_desc ~element_typ path ?volatile_access location ~ref ~obj
    (astate : t) =
  let+ (astate : t) =
    write_deref path ?volatile_access location ~ref:(ValueOrigin.addr_hist ref) ~obj astate
  in
  let array_origin =
    match (ref : ValueOrigin.t) with
    | InMemory {src= addr, _; access= ArrayAccess (_, index)} ->
        Some (addr, index, true)
    | OnStack {var} -> (
      match Stack.find_opt var astate with
      | Some (InMemory {src= addr, _; access= ArrayAccess (proof_typ, index); dest})
        when Typ.equal proof_typ element_typ
             && Option.exists (indexed_return_certificate proc_desc var)
                  ~f:(fun (record_name, captured_typ) ->
                    Typ.equal captured_typ proof_typ
                    && Option.exists
                         (struct_name_at_address proc_desc addr astate)
                         ~f:(Typ.Name.equal record_name) )
             && AbstractValue.equal
                  (Formula.get_var_repr astate.AbductiveDomain.path_condition (fst dest))
                  (Formula.get_var_repr astate.AbductiveDomain.path_condition
                     (ValueOrigin.value ref) ) ->
          Some (addr, index, false)
      | _ ->
          None )
    | InMemory _ | Unknown _ ->
        None
  in
  match array_origin with
  | Some (addr, index, initialize_backing) ->
      (* A subscript store can initialize a scalar passed by address, e.g. [p[0] = 42]. Keep the
         existing coarse backing-location effect at the actual store, not address computation.
         [Lindex] uses [void] in its access key; the SIL store supplies its scalar type. *)
      AbductiveDomain.initialize_array_after_store ~initialize_backing ~tenv ~element_typ
        ~get_struct_name:(fun () -> struct_name_at_address proc_desc addr astate)
        addr index astate
  | None ->
      astate


let degrade_mode addr astate mode =
  match mode with
  | Read when AbductiveDomain.AddressAttributes.has_unknown_effect addr astate ->
      NoAccess
  | _ ->
      mode


let rec constant_of_field_base (exp : Exp.t) =
  match exp with
  | Const (Cint i) ->
      Some i
  | Cast (_, exp) | Lfield ({exp}, _, _) ->
      constant_of_field_base exp
  | _ ->
      None


let constant_address (path : PathContext.t) location i (astate, v) =
  let invalidation = Invalidation.ConstantDereference i in
  let astate =
    AddressAttributes.invalidate
      (v, ValueHistory.singleton (Assignment (location, path.timestamp)))
      invalidation location astate
  in
  let hist = ValueHistory.singleton (Invalidated (invalidation, location, path.timestamp)) in
  (astate, ValueOrigin.Unknown (v, hist))


(** the range of [typ] when it is an integer type whose conversions are modelled *)
let integral_cast_range (typ : Typ.t) =
  match typ.desc with
  | Tint IBool ->
      None
  | Tint ikind when Language.curr_language_is Clang ->
      PulseContext.integer_widths ()
      |> Option.map ~f:(fun widths -> IntegerWidths.range_of_ikind widths ikind)
  | _ ->
      None


(** casts of values not known to be constants are the identity *)
let eval_integral_cast typ value_origin astate =
  match integral_cast_range typ with
  | None ->
      (astate, value_origin)
  | Some (lower, upper) -> (
      let v, hist = ValueOrigin.addr_hist value_origin in
      match PulseArithmetic.as_constant_q astate v with
      | Some q when Z.equal (Q.den q) Z.one ->
          let z = Q.num q in
          if Z.(leq lower z && leq z upper) then (astate, value_origin)
          else
            let z' = Z.(erem (z - lower) (upper - lower + one) + lower) in
            let astate, v' = PulseArithmetic.absval_of_int astate (IntLit.of_big_int z') in
            (astate, ValueOrigin.Unknown (v', hist))
      | _ ->
          (astate, value_origin) )


let rec eval (path : PathContext.t) ?volatile_access mode location exp astate :
    (t * (AbstractValue.t * ValueHistory.t)) PulseOperationResult.t =
  let++ astate, value_origin =
    eval_to_value_origin path ?volatile_access mode location exp astate
  in
  (astate, ValueOrigin.addr_hist value_origin)


and record_closure astate (path : PathContext.t) loc procname
    (captured_vars : (Exp.t * CapturedVar.t) list) =
  let assign_event = ValueHistory.Assignment (loc, path.timestamp) in
  let closure_addr, closure_hist =
    (AbstractValue.mk_fresh (), ValueHistory.singleton assign_event)
  in
  let astate =
    match (Procname.get_class_type_name procname, procname) with
    | Some typ_name, _ when Procname.is_cpp_lambda procname ->
        let typ = Typ.mk (Typ.Tstruct typ_name) in
        PulseArithmetic.and_dynamic_type_is_unsafe closure_addr typ loc astate
    | _, Procname.Block bsig ->
        let typ = Typ.mk (Typ.Tstruct (Typ.ObjcBlock bsig)) in
        let astate = PulseArithmetic.and_dynamic_type_is_unsafe closure_addr typ loc astate in
        AbductiveDomain.add_block_source closure_addr bsig.name astate
    | _, Procname.C csig ->
        let typ = Typ.mk (Typ.Tstruct (Typ.CFunction csig)) in
        PulseArithmetic.and_dynamic_type_is_unsafe closure_addr typ loc astate
    | _, Procname.Swift swift_procname ->
        let typ =
          Typ.mk (Typ.Tstruct (Typ.SwiftClosure (SwiftProcname.get_function_name swift_procname)))
        in
        PulseArithmetic.and_dynamic_type_is_unsafe closure_addr typ loc astate
    | _ ->
        astate
  in
  let** astate = PulseArithmetic.and_positive closure_addr astate in
  let store_captured_var result (exp, {CapturedVar.pvar= var; typ; capture_mode}) =
    let captured_data =
      {Fieldname.capture_mode; is_function_pointer= Typ.is_pointer_to_function typ}
    in
    let is_weak = Typ.is_weak_pointer typ in
    let field_name =
      Fieldname.mk_capture_field_in_closure (Pvar.get_name var) captured_data ~is_weak
    in
    let** astate = result in
    let** astate, rhs_value_origin = eval_to_value_origin path NoAccess loc exp astate in
    let rhs_addr, rhs_history = ValueOrigin.addr_hist rhs_value_origin in
    let astate = conservatively_initialize_args [rhs_addr] astate in
    L.d_printfln "Storing %a.%a = %a" AbstractValue.pp closure_addr Fieldname.pp field_name
      AbstractValue.pp rhs_addr ;
    let=+ astate, lhs_addr_hist =
      eval_access path Read loc (closure_addr, closure_hist) (FieldAccess field_name) astate
    in
    let* astate = write_deref path loc ~ref:lhs_addr_hist ~obj:(rhs_addr, rhs_history) astate in
    (* This is to update the decompiler entry for lhs_addr *)
    let astate, _ = Memory.eval_edge lhs_addr_hist Dereference astate in
    Ok astate
  in
  let++ astate = List.fold captured_vars ~init:(Sat (Ok astate)) ~f:store_captured_var in
  (astate, ValueOrigin.Unknown (closure_addr, closure_hist))


(* [volatile_access] marks the lvalue being addressed as volatile-qualified; it follows the
   addressing chain (field bases, subscript bases, casts) down to every access check that reaching
   that lvalue performs, since all of them are part of reaching a device register. *)
and eval_to_value_origin (path : PathContext.t) ?volatile_access mode location exp astate :
    (t * ValueOrigin.t) PulseOperationResult.t =
  match (exp : Exp.t) with
  | Var id ->
      let var = Var.of_id id in
      (* error in case of missing history? *)
      let astate, var_origin = Stack.eval ValueHistory.epoch var astate in
      let origin = ValueOrigin.OnStack {var; addr_hist= ValueOrigin.addr_hist var_origin} in
      Sat (Ok (astate, origin))
  | Lvar pvar ->
      Sat (Ok (eval_var_to_value_origin path location pvar astate))
  | Lfield ({exp= exp'}, field, _) -> (
    match constant_of_field_base exp' with
    | Some i ->
        (* taking the address of a field through a constant pointer, e.g. a null one in
           [offsetof]-like macros, does not access memory and gives another constant *)
        Sat (Ok (constant_address path location i (astate, AbstractValue.mk_fresh ())))
    | None ->
        let+* astate, ((addr, _) as addr_hist) =
          eval path ?volatile_access Read location exp' astate
        in
        (* Field-address evaluation must not read the backing object. Preserve the existing write
           effects for construction and Python's captured-field value convention. *)
        let mode =
          match mode with
          | Read when not (Language.curr_language_is Python) ->
              NoAccess
          | Read | Write | NoAccess ->
              degrade_mode addr astate mode
        in
        eval_access_to_value_origin path ?volatile_access mode location addr_hist
          (FieldAccess field) astate )
  | Lindex (exp', exp_index) ->
      let** astate, addr_hist_index = eval path Read location exp_index astate in
      let+* astate, addr_hist = eval path ?volatile_access Read location exp' astate in
      (* An array subscript computes an address, not a read or write of the contents. *)
      eval_access_to_value_origin path ?volatile_access NoAccess location addr_hist
        (ArrayAccess (StdTyp.void, fst addr_hist_index))
        astate
  | Closure {name; captured_vars} ->
      if Procname.is_cpp_lambda name || Procname.is_objc_block name || Procname.is_swift name then
        let++ astate, v_hist = record_closure astate path location name captured_vars in
        (astate, v_hist)
      else
        let** astate, rev_captured =
          List.fold captured_vars
            ~init:(Sat (Ok (astate, [])))
            ~f:(fun result (capt_exp, {CapturedVar.pvar= captured_as; typ; capture_mode}) ->
              let** astate, rev_captured = result in
              let++ astate, addr_trace = eval path Read location capt_exp astate in
              (astate, (captured_as, addr_trace, typ, capture_mode) :: rev_captured) )
        in
        let++ astate, (v, hist) =
          Closures.record path location name (List.rev rev_captured) astate
        in
        let astate =
          conservatively_initialize_args
            (List.rev_map rev_captured ~f:(fun (_, (addr, _), _, _) -> addr))
            astate
        in
        (astate, ValueOrigin.Unknown (v, hist))
  | Const (Cfun proc_name) ->
      (* function pointers are represented as closures with no captured variables *)
      let++ astate, v_hist = record_closure astate path location proc_name [] in
      (astate, v_hist)
  | Cast (typ, exp') ->
      let++ astate, value_origin =
        eval_to_value_origin path ?volatile_access mode location exp' astate
      in
      eval_integral_cast typ value_origin astate
  | Const (Cint i) ->
      Sat (Ok (constant_address path location i (PulseArithmetic.absval_of_int astate i)))
  | Const (Cstr s) ->
      let astate, v = PulseArithmetic.absval_of_string astate s in
      Sat
        (Ok
           ( astate
           , ValueOrigin.Unknown (v, ValueHistory.singleton (Assignment (location, path.timestamp)))
           ) )
  | Const ((Cfloat _ | Cclass _) as c) ->
      let v = AbstractValue.mk_fresh () in
      let++ astate = PulseArithmetic.and_eq_const v c astate in
      ( astate
      , ValueOrigin.Unknown (v, ValueHistory.singleton (Assignment (location, path.timestamp))) )
  | UnOp (unop, exp, _typ) ->
      let** astate, (addr, hist) = eval path Read location exp astate in
      let unop_addr = AbstractValue.mk_fresh () in
      let++ astate, unop_addr = PulseArithmetic.eval_unop unop_addr unop addr astate in
      (astate, ValueOrigin.Unknown (unop_addr, hist))
  | BinOp (bop, e_lhs, e_rhs) ->
      let** astate, (addr_lhs, hist_lhs) = eval path Read location e_lhs astate in
      let** astate, (addr_rhs, hist_rhs) = eval path Read location e_rhs astate in
      let binop_addr = AbstractValue.mk_fresh () in
      let++ astate, binop_addr =
        PulseArithmetic.eval_binop binop_addr bop (AbstractValueOperand addr_lhs)
          (AbstractValueOperand addr_rhs) astate
      in
      (* pointer arithmetic: remember which address this one was computed from, so that a later
         question about whether it names an object of its own can be answered *)
      let astate =
        match (bop : Binop.t) with
        | PlusPI | MinusPI ->
            AddressAttributes.add_one binop_addr (DerivedFrom addr_lhs) astate
        | _ ->
            astate
      in
      (astate, ValueOrigin.Unknown (binop_addr, ValueHistory.binary_op bop hist_lhs hist_rhs))
  | Exn exp ->
      eval_to_value_origin path Read location exp astate
  | Sizeof {nbytes= Some n} ->
      eval_to_value_origin path mode location (Exp.Const (Cint (IntLit.of_int n))) astate
  | Sizeof {nbytes= None} ->
      Sat
        (Ok
           ( astate
           , ValueOrigin.Unknown (AbstractValue.mk_fresh (), (* TODO history *) ValueHistory.epoch)
           ) )


let eval_to_operand path location exp astate =
  match (exp : Exp.t) with
  | Const c | Cast (_, Const c) ->
      Sat (Ok (astate, `Constant c))
  | exp ->
      let++ astate, value_origin = eval_to_value_origin path Read location exp astate in
      (astate, `ValueOrigin value_origin)


let pp_operand fmt = function
  | `Constant c ->
      Const.pp Pp.text fmt c
  | `ValueOrigin vo ->
      ValueOrigin.pp fmt vo


let is_pvar vo astate ~f =
  match Decompiler.find (ValueOrigin.value vo) astate with
  | SourceExpr ((PVar pvar, [Dereference]), _) ->
      f pvar
  | _ ->
      false


let is_this vo astate = is_pvar vo astate ~f:Pvar.is_this

let is_non_this_param pdesc vo astate =
  is_pvar vo astate ~f:(fun pvar ->
      (not (Pvar.is_this pvar))
      && List.exists (Procdesc.get_pvar_formals pdesc) ~f:(fun (formal, _) ->
          Pvar.equal formal pvar ) )


let is_constructor pdesc = Procname.is_constructor (Procdesc.get_proc_name pdesc)

let is_this_equal_to_param_in_constructor pdesc ~negated bop lhs_op rhs_op astate =
  match ((negated, (bop : Binop.t)), lhs_op, rhs_op) with
  | (false, Eq | true, Ne), `ValueOrigin lhs, `ValueOrigin rhs ->
      ( (is_this lhs astate && is_non_this_param pdesc rhs astate)
      || (is_non_this_param pdesc lhs astate && is_this rhs astate) )
      && is_constructor pdesc
  | _, _, _ ->
      false


(** The cases of [condition], each a conjunction of conditions. Comparing an operand [x] converted
    to an unsigned type of [n] bits at least as wide as [int] is unsigned (narrower operands are
    promoted to [int]), so the comparison is split on the sign of [x]. A negative [x] converts to
    [x + 2^n], at least [2^(n-1)]; unless it is a constant, the other operand is assumed to be below
    [2^(n-1)], which decides the comparison for a negative [x]. The cast of the other operand stays
    the identity. *)
let unsigned_comparison_cases condition : Exp.t list list =
  let rec strip_negations negated (exp : Exp.t) =
    match exp with UnOp (LNot, exp', _) -> strip_negations (not negated) exp' | _ -> (negated, exp)
  in
  let unsigned_cast (exp : Exp.t) =
    match exp with
    | Cast (({desc= Tint ikind} as typ), x) when Typ.ikind_is_unsigned ikind ->
        let open IOption.Let_syntax in
        let* _, upper = integral_cast_range typ in
        let* widths = PulseContext.integer_widths () in
        let _, uint_upper = IntegerWidths.range_of_ikind widths IUInt in
        Option.some_if Z.(geq upper uint_upper) (x, Z.(upper + one))
    | _ ->
        None
  in
  match strip_negations false condition with
  | negated, BinOp (((Lt | Le | Gt | Ge) as bop), lhs, rhs) -> (
      let is_lower = match bop with Lt | Le -> true | _ -> false in
      let lhs_below = Bool.(is_lower <> negated) in
      let cases x two_to_the_n ~below ~other ~negative_comparison =
        let is_negative = Exp.BinOp (Lt, x, Exp.zero) in
        let negative_case =
          match (other : Exp.t) with
          | Const (Cint c) when Z.(gt (IntLit.to_big_int c) (two_to_the_n / of_int 2)) ->
              let x_converted =
                Exp.BinOp (PlusA None, x, Exp.int (IntLit.of_big_int two_to_the_n))
              in
              let comparison = negative_comparison x_converted in
              [[is_negative; (if negated then Exp.UnOp (LNot, comparison, None) else comparison)]]
          | _ ->
              if below then [] else [[is_negative]]
        in
        negative_case @ [[Exp.BinOp (Ge, x, Exp.zero); condition]]
      in
      match (unsigned_cast lhs, unsigned_cast rhs) with
      | Some (x, two_to_the_n), _ ->
          cases x two_to_the_n ~below:lhs_below ~other:rhs ~negative_comparison:(fun x' ->
              Exp.BinOp (bop, x', rhs) )
      | None, Some (x, two_to_the_n) ->
          cases x two_to_the_n ~below:(not lhs_below) ~other:lhs ~negative_comparison:(fun x' ->
              Exp.BinOp (bop, lhs, x') )
      | None, None ->
          [[condition]] )
  | _ ->
      [[condition]]


let prune pdesc path location ~condition astate =
  let rec prune_aux ~negated exp astate =
    match (exp : Exp.t) with
    | BinOp (bop, exp_lhs, exp_rhs) ->
        (* TODO: eval to value origin and place an Invalidation event in the corresponding value history *)
        let** astate, lhs_op = eval_to_operand path location exp_lhs astate in
        let** astate, rhs_op = eval_to_operand path location exp_rhs astate in
        if is_this_equal_to_param_in_constructor pdesc ~negated bop lhs_op rhs_op astate then
          let reason () =
            F.asprintf
              "%a=%a and %a=%a are \"this\" and a parameter and %a is a constructor, so cannot be \
               equal"
              Exp.pp exp_lhs pp_operand lhs_op Exp.pp exp_rhs pp_operand rhs_op Procname.pp
              (Procdesc.get_proc_name pdesc)
          in
          Unsat {reason; source= __POS__}
        else
          let is_bop_equal =
            match (bop, negated) with Eq, false | Ne, true -> true | _ -> false
          in
          L.d_printfln "is_bop_equal: %b" is_bop_equal ;
          let astate =
            match (lhs_op, rhs_op) with
            | `ValueOrigin p, `Constant (Const.Cint null)
            | `Constant (Const.Cint null), `ValueOrigin p
              when is_bop_equal && IntLit.isnull null ->
                L.d_printfln "comparison to null detected, recording attribute on %a"
                  AbstractValue.pp (ValueOrigin.value p) ;
                let compared_to_null = Invalidation.ComparedToNullInThisProcedure location in
                AbductiveDomain.add_event_to_value_origin path location
                  (Invalidated (compared_to_null, location, path.PathContext.timestamp))
                  p astate
                |> AbductiveDomain.AddressAttributes.invalidate (ValueOrigin.addr_hist p)
                     compared_to_null location
            | _ ->
                L.d_printfln "not a comparison to null: %a %a %a (negated: %b, is_bop_equal: %b)"
                  Exp.pp exp_lhs Binop.pp bop Exp.pp exp_rhs negated is_bop_equal ;
                astate
          in
          let to_op : _ -> PulseArithmetic.operand = function
            | `Constant c ->
                ConstOperand c
            | `ValueOrigin vo ->
                AbstractValueOperand (ValueOrigin.value vo)
          in
          let to_hist = function
            | `Constant _ ->
                ValueHistory.epoch
            | `ValueOrigin vo ->
                ValueOrigin.hist vo
          in
          let++ astate =
            PulseArithmetic.prune_binop ~negated bop ~ifkind:true (to_op lhs_op) (to_op rhs_op)
              astate
          in
          let hist =
            match (to_hist lhs_op, to_hist rhs_op) with
            | ValueHistory.Epoch, hist | hist, ValueHistory.Epoch ->
                (* if one history is empty then just propagate the other one (which could also be
                   empty) *)
                hist
            | lhs_hist, rhs_hist ->
                ValueHistory.binary_op bop lhs_hist rhs_hist
          in
          (astate, hist)
    | UnOp (LNot, exp', _) ->
        prune_aux ~negated:(not negated) exp' astate
    | exp ->
        prune_aux ~negated (Exp.BinOp (Ne, exp, Exp.zero)) astate
  in
  let prune_all conditions =
    List.fold conditions
      ~init:(Sat (Ok (astate, ValueHistory.epoch)))
      ~f:(fun result condition ->
        let** astate, _ = result in
        prune_aux ~negated:false condition astate )
  in
  List.map (unsigned_comparison_cases condition) ~f:prune_all


let degrade_mode_exp path ?volatile_access location exp astate mode =
  (* this walk re-evaluates the prefixes of [exp], so it repeats their access checks and must be
     told about the volatile lvalue too, or a nested field access reports from here *)
  let rec has_unknown_effect exp =
    match (exp : Exp.t) with
    | Lfield ({exp}, _, _) | Lindex (exp, _) ->
        let** astate, (addr, _) = eval path ?volatile_access NoAccess location exp astate in
        if AddressAttributes.has_unknown_effect addr astate then Sat (Ok true)
        else has_unknown_effect exp
    | _ ->
        let** astate, (addr, _) = eval path ?volatile_access NoAccess location exp astate in
        Sat (Ok (AddressAttributes.has_unknown_effect addr astate))
  in
  match mode with
  | Read ->
      let++ has_unknown_effect = has_unknown_effect exp in
      if has_unknown_effect then NoAccess else Read
  | _ ->
      Sat (Ok mode)


let eval_deref_to_value_origin path ?must_be_valid_reason ?volatile_access location exp astate =
  let** astate, addr_hist = eval path ?volatile_access Read location exp astate in
  let+* mode = degrade_mode_exp path ?volatile_access location exp astate Read in
  (* An opaque call may affect this element without affecting its parent allocation. *)
  let mode = degrade_mode (fst addr_hist) astate mode in
  let+ astate =
    check_addr_access path ?must_be_valid_reason ?volatile_access mode location addr_hist astate
  in
  let astate, dest_addr_hist = Memory.eval_edge addr_hist Dereference astate in
  (astate, ValueOrigin.InMemory {src= addr_hist; access= Dereference; dest= dest_addr_hist})


let eval_deref path ?must_be_valid_reason location exp astate =
  let++ astate, value_origin =
    eval_deref_to_value_origin path ?must_be_valid_reason location exp astate
  in
  (astate, ValueOrigin.addr_hist value_origin)


let eval_proc_name path location call_exp astate =
  match (call_exp : Exp.t) with
  | Const (Cfun proc_name) | Closure {name= proc_name} ->
      Sat (Ok (astate, Some proc_name))
  | _ ->
      let++ astate, (f, _) = eval path Read location call_exp astate in
      (astate, AddressAttributes.get_closure_proc_name f astate)


let realloc_pvar tenv ({PathContext.timestamp} as path) ~set_uninitialized pvar typ location astate
    =
  let addr = AbstractValue.mk_fresh () in
  let hist = ValueHistory.singleton (VariableDeclared (pvar, location, timestamp)) in
  let vo = ValueOrigin.Unknown (addr, hist) in
  let astate = Stack.add (Var.of_pvar pvar) vo astate in
  if set_uninitialized then
    AddressAttributes.set_uninitialized tenv path
      (`LocalDecl (pvar, Some (addr, hist)))
      typ location astate
  else astate


let write_load_id id vo astate = Stack.add (Var.of_id id) vo astate

let write_id id addr_hist astate = Stack.add (Var.of_id id) (ValueOrigin.unknown addr_hist) astate

(* The certificate supplies the erased element type; the applied summary supplies the existing
   address/index relation. Several distinct indices naming the return address give no proof. *)
let write_id_indexed_return ~proc_desc ~record_name ~element_typ ~base id dest (astate : t) =
  let repr = Formula.get_var_repr astate.AbductiveDomain.path_condition in
  let base_addr = repr (fst base) in
  let origin =
    if
      Option.exists
        (struct_name_at_address proc_desc base_addr astate)
        ~f:(Typ.Name.equal record_name)
    then
      Memory.fold_edges base_addr astate ~init:`None ~f:(fun found (access, (cell, _)) ->
          match access with
          | ArrayAccess (_, index) when AbstractValue.equal (repr cell) (repr (fst dest)) -> (
            match found with
            | `None ->
                `One index
            | `One previous when AbstractValue.equal (repr previous) (repr index) ->
                found
            | `One _ | `Several ->
                `Several )
          | _ ->
              found )
      |> function
      | `One index ->
          ValueOrigin.InMemory {src= base; access= ArrayAccess (element_typ, index); dest}
      | `None | `Several ->
          ValueOrigin.unknown dest
    else ValueOrigin.unknown dest
  in
  Stack.add (Var.of_id id) origin astate


let read_id id astate = Stack.find_opt (Var.of_id id) astate |> Option.map ~f:ValueOrigin.addr_hist

let add_static_type_objc_swift_class tenv typ address location astate =
  match typ with
  | {Typ.desc= Typ.Tptr ({Typ.desc= Tstruct ((ObjcClass _ | SwiftClass _) as class_typ)}, _)} ->
      AddressAttributes.add_static_type tenv class_typ address location astate
  | _ ->
      astate


let havoc_id id hist astate =
  (* Topl needs to track the return value of a method; even if nondet now, it may be pruned later. *)
  if Topl.is_active () || Stack.mem `Post (Var.of_id id) astate then
    write_id id (AbstractValue.mk_fresh (), hist) astate
  else astate


let write_field path location ~ref:addr_trace_ref field ~obj:addr_trace_obj astate =
  write_access path location addr_trace_ref (FieldAccess field) addr_trace_obj astate


let write_deref_field path location ~ref:addr_trace_ref field ~obj:addr_trace_obj astate =
  let* astate, addr_hist =
    eval_access path Read location addr_trace_ref (FieldAccess field) astate
  in
  write_deref path location ~ref:addr_hist ~obj:addr_trace_obj astate


let write_arr_index path location ~ref:addr_trace_ref ~index ~obj:addr_trace_obj astate =
  write_access path location addr_trace_ref (ArrayAccess (StdTyp.void, index)) addr_trace_obj astate


let havoc_deref_field path location addr_trace field trace_obj astate =
  write_deref_field path location ~ref:addr_trace field
    ~obj:(AbstractValue.mk_fresh (), trace_obj)
    astate


exception Union_contents_unknown

(** {2 Implicit copies of unions} *)

(** the most addresses, edges and stack entries that the copies of one call look at, each counted as
    it is enumerated, so that the work does not grow with the rest of the state *)
let max_union_addresses = 256

let max_union_ancestors = 8

let max_date = Option.merge ~f:Int.max

let date_of_call_history hist =
  match ValueHistory.timestamp_of_latest_call hist with
  | Some timestamp ->
      (timestamp :> int)
  | None ->
      raise_notrace Union_contents_unknown


(** An address of a union object or of an object that contains one, with what [union_copies] needs
    to know about it. *)
type union_part =
  { written_at: int option  (** the [WrittenTo] date *)
  ; replaced_at: int option
        (** the date of an unknown effect or of a copy over the address, which give fresh values to
            the cells below it; raises [Union_contents_unknown] if one has no date *)
  ; contents: (AbstractValue.t * ValueHistory.t) option
        (** the [Dereference] edge, ie the object read or written as a scalar *)
  ; parts: (Access.t * union_part) list  (** the field and array edges *) }

(** the state that the copies of one call read, and how many more addresses, edges and stack entries
    they may look at *)
type union_reader = {read_state: t; mutable unread: int}

let charge reader =
  reader.unread <- reader.unread - 1 ;
  if reader.unread < 0 then raise_notrace Union_contents_unknown


(** An address that an equation relates to another one, eg after pointer arithmetic or a bitwise
    operation, may be written through the other, which the heap does not show, as a [memcpy] to an
    offset of an enclosing object does: its contents are unknown. *)
let read_union_address reader addr =
  let astate = reader.read_state in
  charge reader ;
  if Formula.is_in_equation astate.AbductiveDomain.path_condition addr then
    raise_notrace Union_contents_unknown ;
  let written_at =
    AddressAttributes.get_written_to addr astate
    |> Option.map ~f:(fun ((timestamp : Timestamp.t), _) -> (timestamp :> int))
  in
  let replaced_at =
    AddressAttributes.find_opt `Post addr astate
    |> Option.bind ~f:(fun attrs ->
        max_date
          ( Attributes.get_unknown_effect attrs
          |> Option.map ~f:(fun (_, hist) -> date_of_call_history hist) )
          (Attributes.get_contents_overwritten attrs |> Option.map ~f:date_of_call_history) )
  in
  let contents, rev_parts =
    Memory.fold_edges addr astate ~init:(None, []) ~f:(fun (contents, parts) (access, value) ->
        charge reader ;
        match (access : Access.t) with
        | Dereference ->
            (Some value, parts)
        | FieldAccess _ | ArrayAccess _ ->
            (contents, (access, fst value) :: parts) )
  in
  (written_at, replaced_at, contents, List.rev rev_parts)


let rec read_union_part reader addr =
  let written_at, replaced_at, contents, parts = read_union_address reader addr in
  { written_at
  ; replaced_at
  ; contents
  ; parts= List.map parts ~f:(fun (access, sub) -> (access, read_union_part reader sub)) }


(** the latest write anywhere in [part] *)
let rec latest_write {written_at; replaced_at; parts} =
  List.fold parts ~init:(max_date written_at replaced_at) ~f:(fun latest (_, part) ->
      max_date latest (latest_write part) )


let latest_write_of_parts parts =
  List.fold parts ~init:None ~f:(fun latest (_, part) -> max_date latest (latest_write part))


(** the fields of [name] and of its base classes *)
let rec declared_fields tenv depth name =
  if depth > max_union_ancestors then []
  else
    match Tenv.lookup tenv name with
    | None ->
        []
    | Some {fields; supers} ->
        fields @ List.concat_map supers ~f:(declared_fields tenv (depth + 1))


(** whether [value] is known to be the value that a cell of type [typ] holds. Capture may leave a
    value as it was before a conversion, into the cell or earlier, eg [2] for a [bool], [256] for an
    enum over [unsigned char] (all enums are [int] here) or [16777217] for a [float]. [0] and [1]
    are the only numbers that every conversion keeps (to [bool], to an integer of any width or
    signedness, to floating point and back), so the constants copied are those; a pointer cell also
    copies a symbolic value, an address. *)
let is_value_of_type astate (typ : Typ.t) value =
  match (typ.desc, PulseArithmetic.as_constant_q astate value) with
  | (Tint _ | Tptr _), Some q ->
      Q.equal q Q.zero || Q.equal q Q.one
  | Tptr _, None ->
      true
  | (Tint _ | Tfloat _ | Tvoid | Tfun _ | Tstruct _ | Tarray _ | TVar _), _ ->
      false


(** The cells of [part], an object of type [typ], that hold the value of their bytes: those written
    after every write to bytes they share, ie [strictly_after] and [not_before], with their dates.
    Within a union the members share bytes, so each cell must be written after every write anywhere
    in the other members, and in parts that the type does not have, eg another union type over the
    same storage. A write through the address of an enclosing object, as when it is cast to a
    pointer, covers the cells at its start, ie possibly all of them. An unknown effect or a copy
    over an enclosing object gave fresh values to the cells written before it, so a cell written at
    its date holds what the call left there. Only values known to be of the type of their cell are
    copied. *)
let rec live_union_cells tenv astate ~rev_accesses ~strictly_after ~not_before ~bit_field part
    (typ : Typ.t) cells =
  let not_before = max_date not_before part.replaced_at in
  match typ.desc with
  | Tint _ | Tfloat _ | Tptr _ -> (
      let strictly_after = max_date strictly_after (latest_write_of_parts part.parts) in
      match (part.written_at, part.contents) with
      | Some written_at, Some ((v, _) as value)
        when (not bit_field) && is_value_of_type astate typ v
             && Option.for_all strictly_after ~f:(fun after -> written_at > after)
             && Option.for_all not_before ~f:(fun before -> written_at >= before) ->
          (List.rev rev_accesses, written_at, value) :: cells
      | _ ->
          cells )
  | Tstruct name ->
      let strictly_after =
        if Option.is_some part.contents then max_date strictly_after part.written_at
        else strictly_after
      in
      (* the fields of a base class are at the address of the object too *)
      let fields = declared_fields tenv 0 name in
      let field_of (access : Access.t) =
        match access with
        | FieldAccess fieldname ->
            List.find fields ~f:(fun ({name} : Struct.field) -> Fieldname.equal name fieldname)
        | ArrayAccess _ | Dereference ->
            None
      in
      let members, others =
        List.partition_map part.parts ~f:(fun ((access, sub) as part) ->
            match field_of access with
            | Some field ->
                First (access, field, sub)
            | None ->
                Second part )
      in
      let strictly_after = max_date strictly_after (latest_write_of_parts others) in
      let is_union = Typ.Name.is_union name in
      List.fold members ~init:cells ~f:(fun cells (access, (field : Struct.field), sub) ->
          let strictly_after =
            if is_union then
              List.fold members ~init:strictly_after ~f:(fun after (access', _, sub') ->
                  if Access.equal access access' then after else max_date after (latest_write sub') )
            else strictly_after
          in
          live_union_cells tenv astate ~rev_accesses:(access :: rev_accesses) ~strictly_after
            ~not_before ~bit_field:(Struct.is_bit_field field) sub field.typ cells )
  | Tarray _ | Tvoid | Tfun _ | TVar _ ->
      cells


(** The objects that contain the object at [addr], innermost first, each with the access to the
    object it contains, read off [exp], the argument of the call that evaluated to [addr], and
    checked against the heap, so that finding them does not depend on the rest of the state. The
    outermost one is one that nothing here contains: a variable, or the target of a pointer that is
    an object allocated here, the object of a variable no longer in use, or an object of the callers
    (the pointer held it in the pre). Raises [Union_contents_unknown] when this is not established,
    eg for an object reached through a local pointer that may point into another object. *)
let union_ancestors reader (exp : Exp.t) addr =
  let astate = reader.read_state in
  let repr v = Formula.get_var_repr astate.AbductiveDomain.path_condition v in
  let is_outermost_target ~ptr target =
    Option.is_some (AddressAttributes.get_allocation_attr target astate)
    || Option.is_some (AddressAttributes.get_address_of_stack_variable target astate)
    || Memory.exists_edge ~pre_or_post:`Pre ptr astate ~f:(fun (access, (pre_target, _)) ->
        charge reader ;
        Access.equal access Dereference && AbstractValue.equal (repr pre_target) target )
  in
  let rec object_of (exp : Exp.t) =
    charge reader ;
    match exp with
    | Lvar pvar -> (
      match Stack.find_opt (Var.of_pvar pvar) astate with
      | Some vo ->
          (ValueOrigin.value vo, [])
      | None ->
          raise_notrace Union_contents_unknown )
    | Var id -> (
      match Stack.find_opt (Var.of_id id) astate with
      | Some (InMemory {src= ptr, _; access= Dereference; dest= target, _})
        when is_outermost_target ~ptr (repr target) ->
          (target, [])
      | _ ->
          raise_notrace Union_contents_unknown )
    | Lfield ({exp}, field, _) -> (
        let obj, ancestors = object_of exp in
        let access = Access.FieldAccess field in
        match Memory.find_edge_opt obj access astate with
        | Some (sub, _) ->
            (sub, (obj, access) :: ancestors)
        | None ->
            raise_notrace Union_contents_unknown )
    | Cast (_, exp) ->
        object_of exp
    | Lindex _ | UnOp _ | BinOp _ | Exn _ | Closure _ | Const _ | Sizeof _ ->
        raise_notrace Union_contents_unknown
  in
  let obj, ancestors = object_of exp in
  if AbstractValue.equal (repr obj) (repr addr) then ancestors
  else raise_notrace Union_contents_unknown


(** the class [name] and its base classes, each once, and at most [max_union_ancestors] of them *)
let struct_and_bases tenv reader name =
  let rec add classes name =
    charge reader ;
    if List.mem classes name ~equal:Typ.Name.equal then classes
    else if List.length classes >= max_union_ancestors then raise_notrace Union_contents_unknown
    else
      match Tenv.lookup tenv name with
      | None ->
          name :: classes
      | Some {supers} ->
          List.fold supers ~init:(name :: classes) ~f:add
  in
  add [] name


(** The dates of the writes to the bytes of the object at [addr] made through the objects that
    contain it, [ancestors], as for the parts of a union in [live_union_cells]: the other members of
    an enclosing union, the parts of an enclosing object that its type does not have, a write
    through the address of an enclosing object, and the unknown effects and copies over one. The
    other parts are read too, for the equations that [read_union_address] looks for. *)
let enclosing_writes tenv reader ~ancestors addr =
  let get_var_repr = Formula.get_var_repr reader.read_state.AbductiveDomain.path_condition in
  List.fold ancestors
    ~init:((None, None), get_var_repr addr)
    ~f:(fun ((strictly_after, not_before), child) (parent, (access : Access.t)) ->
      let written_at, replaced_at, contents, parts = read_union_address reader parent in
      let not_before = max_date not_before replaced_at in
      let strictly_after =
        if Option.is_some contents then max_date strictly_after written_at else strictly_after
      in
      let is_declared =
        match access with
        | FieldAccess field when not (Typ.Name.is_union (Fieldname.get_class_name field)) -> (
            let classes = struct_and_bases tenv reader (Fieldname.get_class_name field) in
            fun (access' : Access.t) ->
              match access' with
              | FieldAccess field' ->
                  List.mem classes (Fieldname.get_class_name field') ~equal:Typ.Name.equal
              | ArrayAccess _ | Dereference ->
                  false )
        | FieldAccess _ | ArrayAccess _ | Dereference ->
            fun _ -> false
      in
      let strictly_after =
        List.fold parts ~init:strictly_after ~f:(fun after (access', sibling) ->
            if AbstractValue.equal (get_var_repr sibling) child then after
            else
              let sibling = read_union_part reader sibling in
              if is_declared access' then after else max_date after (latest_write sibling) )
      in
      ((strictly_after, not_before), get_var_repr parent) )
  |> fst


(** the values of the callers, ie those reached from the parameters in the pre; [None] when there
    are more than [max_union_addresses] roots, values and edges, each counted as it is enumerated *)
let callers_values astate =
  let reader = {read_state= astate; unread= max_union_addresses} in
  let rec visit seen = function
    | [] ->
        seen
    | value :: todo ->
        if AbstractValue.Set.mem value seen then visit seen todo
        else (
          charge reader ;
          let todo =
            Memory.fold_edges ~pre_or_post:`Pre value astate ~init:todo
              ~f:(fun todo (_, (target, _)) ->
                charge reader ;
                target :: todo )
          in
          visit (AbstractValue.Set.add value seen) todo )
  in
  match
    Stack.fold ~pre_or_post:`Pre
      (fun _ vo roots ->
        charge reader ;
        ValueOrigin.value vo :: roots )
      astate []
    |> visit AbstractValue.Set.empty
  with
  | seen ->
      Some seen
  | exception Union_contents_unknown ->
      None


(** the cells that a copy of the union at [src], contained in [ancestors], copies *)
let union_cells tenv reader callers_values union_name ~src ~ancestors =
  let astate = reader.read_state in
  match
    live_union_cells tenv astate ~rev_accesses:[] ~strictly_after:None ~not_before:None
      ~bit_field:false (read_union_part reader src) (Typ.mk_struct union_name) []
  with
  | [] ->
      []
  | cells ->
      let strictly_after, not_before = enclosing_writes tenv reader ~ancestors src in
      (* never what may own memory, which the source keeps: an allocation, or a value of the
         callers, which may be one at a caller *)
      let may_own_memory value =
        Option.is_none (PulseArithmetic.as_constant_q astate value)
        && ( Option.is_some (AddressAttributes.get_allocation_attr value astate)
           || Option.value_map (Lazy.force callers_values) ~default:true
                ~f:(AbstractValue.Set.mem value) )
      in
      List.filter_map cells ~f:(fun (accesses, written_at, (value, hist)) ->
          Option.some_if
            ( Option.for_all strictly_after ~f:(fun after -> written_at > after)
            && Option.for_all not_before ~f:(fun before -> written_at >= before)
            && not (may_own_memory value) )
            (accesses, (value, hist)) )


let union_copies tenv astate ~src ~src_exp unions =
  let reader = {read_state= astate; unread= max_union_addresses} in
  let callers_values = lazy (callers_values astate) in
  match union_ancestors reader src_exp src with
  | exception Union_contents_unknown ->
      []
  | src_ancestors ->
      List.concat_map unions ~f:(fun (fields, union_name) ->
          let accesses = List.map fields ~f:(fun field -> Access.FieldAccess field) in
          let cells_of_path () =
            let union, ancestors =
              List.fold accesses ~init:(src, src_ancestors) ~f:(fun (addr, ancestors) access ->
                  match Memory.find_edge_opt addr access astate with
                  | Some (sub, _) ->
                      (sub, (addr, access) :: ancestors)
                  | None ->
                      raise_notrace Union_contents_unknown )
            in
            union_cells tenv reader callers_values union_name ~src:union ~ancestors
          in
          match cells_of_path () with
          | exception Union_contents_unknown ->
              []
          | cells ->
              List.map cells ~f:(fun (cell_accesses, value) -> (accesses @ cell_accesses, value)) )


let write_union_copies path location ~dst copies astate =
  (* after the call, which may have had an unknown effect on the destination *)
  let path = PathContext.post_exec_instr path in
  List.fold copies ~init:astate ~f:(fun astate (accesses, value) ->
      let astate, cell =
        List.fold accesses ~init:(astate, dst) ~f:(fun (astate, addr) access ->
            Memory.eval_edge addr access astate )
      in
      Memory.add_edge path cell Dereference value location astate )


let hack_propagates_type_on_load tenv path loc rhs_exp addr astate =
  ( if Language.curr_language_is Hack then
      (* The Hack frontend do not propagate types from declarations to usage,
         so we redo part of the work ourself *)
      let open IOption.Let_syntax in
      match rhs_exp with
      | Exp.Lfield ({exp= recv}, field_name, _) ->
          let* _, (base_addr, _) =
            eval path NoAccess loc recv astate |> PulseOperationResult.sat_ok
          in
          let* typ_name = AbductiveDomain.AddressAttributes.get_static_type base_addr astate in
          let* {Struct.typ= field_typ} = Tenv.resolve_field_info tenv typ_name field_name in
          let+ field_typ_name =
            if Typ.is_pointer field_typ then Typ.name (Typ.strip_ptr field_typ) else None
          in
          AbductiveDomain.AddressAttributes.add_static_type tenv field_typ_name addr loc astate
      | _ ->
          None
    else None )
  |> Option.value ~default:astate


let always_reachable address astate = AddressAttributes.always_reachable address astate

let allocate allocator location addr astate =
  AddressAttributes.allocate allocator addr location astate


let is_allocated addr astate = AddressAttributes.get_allocation_attr addr astate |> Option.is_some

let get_unawaited_awaitable addr astate = AddressAttributes.get_unawaited_awaitable addr astate

let java_resource_release ~recursive address astate =
  let if_valid_access_then_eval addr access astate =
    Option.map (Memory.find_edge_opt addr access astate) ~f:fst
  in
  let if_valid_field_then_load obj field astate =
    let open IOption.Let_syntax in
    let* field_addr = if_valid_access_then_eval obj (FieldAccess field) astate in
    if_valid_access_then_eval field_addr Dereference astate
  in
  let rec loop seen obj astate =
    if AbstractValue.Set.mem obj seen || AddressAttributes.is_java_resource_released obj astate then
      astate
    else
      let astate = AddressAttributes.java_resource_release obj astate in
      match if_valid_field_then_load obj ModeledField.delegated_release astate with
      | Some delegation ->
          (* beware: if the field is not valid, a regular call to Java.load_field will generate a
             fresh abstract value and we will loop forever, even if we use the [seen] set *)
          if recursive then loop (AbstractValue.Set.add obj seen) delegation astate else astate
      | None ->
          astate
  in
  loop AbstractValue.Set.empty address astate


let csharp_resource_release ~recursive address astate =
  let if_valid_access_then_eval addr access astate =
    Option.map (Memory.find_edge_opt addr access astate) ~f:fst
  in
  let if_valid_field_then_load obj field astate =
    let open IOption.Let_syntax in
    let* field_addr = if_valid_access_then_eval obj (FieldAccess field) astate in
    if_valid_access_then_eval field_addr Dereference astate
  in
  let rec loop seen obj astate =
    if AbstractValue.Set.mem obj seen || AddressAttributes.is_csharp_resource_released obj astate
    then astate
    else
      let astate = AddressAttributes.csharp_resource_release obj astate in
      match if_valid_field_then_load obj ModeledField.delegated_release astate with
      | Some delegation ->
          (* beware: if the field is not valid, a regular call to CSharp.load_field will generate a
             fresh abstract value and we will loop forever, even if we use the [seen] set *)
          if recursive then loop (AbstractValue.Set.add obj seen) delegation astate else astate
      | None ->
          astate
  in
  loop AbstractValue.Set.empty address astate


let add_dict_contain_const_keys address astate =
  AddressAttributes.add_dict_contain_const_keys address astate


let abduce_must_be_awaited address astate =
  AddressAttributes.abduce_one address MustBeAwaited astate


let remove_dict_contain_const_keys address astate =
  AddressAttributes.remove_dict_contain_const_keys address astate


let add_dict_read_const_key timestamp trace address key astate =
  let has_key =
    Memory.exists_edge address astate ~f:(fun (access, _) ->
        match access with
        | FieldAccess fld ->
            Fieldname.equal key fld
        | ArrayAccess _ | Dereference ->
            false )
  in
  if has_key then Ok astate
  else if AddressAttributes.is_dict_contain_const_keys address astate then
    let diagnostic =
      Diagnostic.ReadUninitialized
        {typ= DictMissingKey {dict= Decompiler.find address astate; key}; calling_context= []; trace}
    in
    Recoverable (astate, [ReportableError {astate; diagnostic}])
  else Ok (AddressAttributes.add_dict_read_const_key timestamp trace address key astate)


let remove_allocation_attr address astate = AddressAttributes.remove_allocation_attr address astate

type invalidation_access =
  | MemoryAccess of
      {pointer: AbstractValue.t * ValueHistory.t; access: Access.t; hist_obj_default: ValueHistory.t}
  | StackAddress of Var.t * ValueHistory.t
  | UntraceableAccess

let record_invalidation ({PathContext.timestamp} as path) access_path location cause astate =
  match access_path with
  | StackAddress (x, hist0) ->
      let astate, vo = Stack.eval hist0 x astate in
      let hist' =
        ValueHistory.sequence (Invalidated (cause, location, timestamp)) (ValueOrigin.hist vo)
      in
      let vo' = ValueOrigin.with_hist hist' vo in
      Stack.add x vo' astate
  | MemoryAccess {pointer; access; hist_obj_default} ->
      let addr_obj, hist_obj =
        match Memory.find_edge_opt (fst pointer) access astate with
        | Some addr_hist ->
            addr_hist
        | None ->
            (AbstractValue.mk_fresh (), hist_obj_default)
      in
      let hist' = ValueHistory.sequence (Invalidated (cause, location, timestamp)) hist_obj in
      Memory.add_edge path pointer access (addr_obj, hist') location astate
  | UntraceableAccess ->
      astate


let invalidate path access_path location cause addr_trace astate =
  AddressAttributes.invalidate addr_trace cause location astate
  |> record_invalidation path access_path location cause


let check_and_invalidate path access_path location cause addr_trace astate =
  check_addr_access path NoAccess location addr_trace astate
  >>| invalidate path access_path location cause addr_trace


let invalidate_access path location cause ref_addr_hist access astate =
  let astate, (addr_obj, hist_obj) = Memory.eval_edge ref_addr_hist access astate in
  invalidate path
    (MemoryAccess {pointer= ref_addr_hist; access; hist_obj_default= hist_obj})
    location cause
    (addr_obj, snd ref_addr_hist)
    astate


let invalidate_deref_access path location cause ref_addr_hist access astate =
  let astate, addr_hist = Memory.eval_edge ref_addr_hist access astate in
  let astate, (addr_obj, hist_obj) = Memory.eval_edge addr_hist Dereference astate in
  invalidate path
    (MemoryAccess {pointer= ref_addr_hist; access; hist_obj_default= hist_obj})
    location cause
    (addr_obj, snd ref_addr_hist)
    astate


let invalidate_array_elements path location cause addr_trace astate =
  let+ astate = check_addr_access path NoAccess location addr_trace astate in
  Memory.fold_edges (fst addr_trace) astate ~init:astate ~f:(fun astate (access, dest_addr_trace) ->
      match (access : Access.t) with
      | ArrayAccess _ as access ->
          AddressAttributes.invalidate dest_addr_trace cause location astate
          |> record_invalidation path
               (MemoryAccess {pointer= addr_trace; access; hist_obj_default= snd dest_addr_trace})
               location cause
      | _ ->
          astate )


let ask_dynamic_type_specialization astate (addr, _) =
  if PulseArithmetic.get_dynamic_type addr astate |> Option.is_none then
    AbductiveDomain.add_need_dynamic_type_specialization addr astate
  else astate


let shallow_copy ?(ask_specialization = false) path location addr_hist astate =
  let+ astate = check_addr_access path Read location addr_hist astate in
  let cell_opt = AbductiveDomain.find_post_cell_opt (fst addr_hist) astate in
  let copy = (AbstractValue.mk_fresh (), snd addr_hist) in
  let astate =
    if ask_specialization then ask_dynamic_type_specialization astate addr_hist else astate
  in
  ( Option.value_map cell_opt ~default:astate ~f:(fun cell ->
        let astate = AbductiveDomain.set_post_cell path copy cell location astate in
        PulseArithmetic.copy_type_constraints (fst addr_hist) (fst copy) astate )
  , copy )


let rec deep_copy ?depth_max ({PathContext.timestamp} as path) location addr_hist_src astate =
  match depth_max with
  | Some 0 ->
      shallow_copy path location addr_hist_src astate
  | _ ->
      let depth_max = Option.map ~f:(fun n -> n - 1) depth_max in
      let* astate = check_addr_access path Read location addr_hist_src astate in
      let copy =
        (AbstractValue.mk_fresh (), ValueHistory.singleton (Assignment (location, timestamp)))
      in
      let+ astate =
        Memory.fold_edges (fst addr_hist_src) astate ~init:(Ok astate)
          ~f:(fun astate_result (access, addr_hist_dest) ->
            let* astate = astate_result in
            let+ astate, addr_hist_dest_copy =
              deep_copy ?depth_max path location addr_hist_dest astate
            in
            Memory.add_edge path copy access addr_hist_dest_copy location astate )
      in
      let astate = PulseArithmetic.copy_type_constraints (fst addr_hist_src) (fst copy) astate in
      let astate =
        AddressAttributes.find_opt `Post (fst addr_hist_src) astate
        |> Option.value_map ~default:astate ~f:(fun src_attrs ->
            AddressAttributes.add_all (fst copy) src_attrs astate )
      in
      (astate, copy)


let check_address_escape escape_location proc_desc path address history astate =
  let is_assigned_to_global address astate =
    let points_to_address pointer address astate =
      Memory.find_edge_opt pointer Dereference astate
      |> Option.exists ~f:(fun (pointee, _) -> AbstractValue.equal pointee address)
    in
    Stack.exists
      (fun var vo -> Var.is_global var && points_to_address (ValueOrigin.value vo) address astate)
      astate
  in
  let check_address_of_cpp_temporary () =
    AddressAttributes.find_opt `Post address astate
    |> Option.value_map ~default:(Result.Ok ()) ~f:(fun attrs ->
        IContainer.iter_result ~fold:Attributes.fold attrs ~f:(fun attr ->
            match attr with
            | Attribute.AddressOfCppTemporary (variable, _)
              when (not (is_assigned_to_global address astate))
                   && not (AbductiveDomain.is_derived_from_another_address astate address) ->
                (* The returned address corresponds to a C++ temporary. It will have gone out of
                      scope by now except if it was bound to a global, or unless it was computed
                      from another address, in which case it names a place inside that other
                      object and the temporary got here by being equated with it rather than by
                      being returned. A round trip that adds an offset and removes it again
                      arrives back at the temporary's own address, so it is not computed in this
                      sense and still reports. *)
                Error
                  (ReportableError
                     { diagnostic=
                         Diagnostic.StackVariableAddressEscape
                           {variable; location= escape_location; history}
                     ; astate } )
            | _ ->
                Ok () ) )
  in
  let check_address_of_stack_variable () =
    IContainer.iter_result
      ~fold:(IContainer.fold_of_pervasives_map_fold (Stack.fold ~pre_or_post:`Post))
      astate
      ~f:(fun (variable, var_address_vo) ->
        if
          AbstractValue.equal (ValueOrigin.value var_address_vo) address
          && ( Var.is_cpp_temporary variable
             || Option.exists (Var.get_pvar variable) ~f:(fun pvar ->
                    Procdesc.is_non_structured_binding_local_or_formal proc_desc pvar )
                && not (Procdesc.is_captured_var proc_desc variable) )
        then (
          L.d_printfln_escaped "Stack variable address &%a detected at address %a" Var.pp variable
            AbstractValue.pp address ;
          Error
            (ReportableError
               { diagnostic=
                   Diagnostic.StackVariableAddressEscape
                     {variable; location= escape_location; history}
               ; astate } ) )
        else Ok () )
  in
  let+ () =
    let open Result.Monad_infix in
    check_address_of_cpp_temporary () >>= check_address_of_stack_variable
    |> AccessResult.of_result_f path ~f:(fun _ -> ())
  in
  astate


let mark_address_of_cpp_temporary history variable address astate =
  AddressAttributes.add_one address (AddressOfCppTemporary (variable, history)) astate


let mark_address_of_stack_variable history variable location address astate =
  match AddressAttributes.get_address_of_stack_variable address astate with
  | None ->
      Sat
        (AddressAttributes.add_one address
           (AddressOfStackVariable (variable, location, history))
           astate )
  | Some (variable', location', _) ->
      let reason () =
        F.asprintf
          "UNSAT: variables %a and %a have the same address on the stack.@\n  %a: %a@\n  %a: %a"
          Var.pp variable Var.pp variable' Var.pp variable Location.pp location Var.pp variable'
          Location.pp location'
      in
      Unsat {reason; source= __POS__}


let get_dynamic_type_unreachable_values vars astate =
  (* For each unreachable address we find a root variable for it; if there is
     more than one, it doesn't matter which *)
  let find_var_opt astate addr =
    Stack.fold
      (fun var vo_var_addr var_opt ->
        if AbstractValue.equal addr (ValueOrigin.value vo_var_addr) then Some var else var_opt )
      astate None
  in
  let astate' = Stack.remove_vars vars astate in
  let unreachable_addrs = AbductiveDomain.get_unreachable_attributes astate' in
  let res =
    List.fold unreachable_addrs ~init:[] ~f:(fun res addr ->
        (let open IOption.Let_syntax in
         let* {Formula.typ} = PulseArithmetic.get_dynamic_type addr astate in
         let+ var = find_var_opt astate addr in
         (var, addr, typ) :: res )
        |> Option.value ~default:res )
  in
  List.map ~f:(fun (var, _, typ) -> (var, typ)) res


let remove_vars vars location astate =
  let open SatUnsat.Import in
  let astate = AbductiveDomain.mark_potential_leaks location ~dead_roots:vars astate in
  (* remember addresses that will marked invalid later *)
  let+ astate =
    SatUnsat.list_fold vars ~init:astate ~f:(fun astate var ->
        match Stack.find_opt var astate with
        | Some vo ->
            let address, history = ValueOrigin.addr_hist vo in
            let* astate =
              if Var.appears_in_source_code var && AbductiveDomain.is_local var astate then
                mark_address_of_stack_variable history var location address astate
              else Sat astate
            in
            if Var.is_cpp_temporary var then
              Sat (mark_address_of_cpp_temporary history var address astate)
            else Sat astate
        | _ ->
            Sat astate )
  in
  Stack.remove_vars vars astate


let get_var_captured_actuals path location ~is_lambda_or_block ~captured_formals ~actual_closure
    astate =
  let+ _, astate, captured_actuals =
    PulseResult.list_fold captured_formals ~init:(0, astate, [])
      ~f:(fun (id, astate, captured) {CapturedVar.pvar; typ; capture_mode} ->
        let var_name = Pvar.get_name pvar in
        let captured_data =
          {Fieldname.capture_mode; is_function_pointer= Typ.is_pointer_to_function typ}
        in
        let is_weak = Typ.is_weak_pointer typ in
        let field_name = Fieldname.mk_capture_field_in_closure var_name captured_data ~is_weak in
        let+ astate, captured_actual =
          if is_lambda_or_block then
            eval_deref_access path Read location actual_closure (FieldAccess field_name) astate
          else eval_access path Read location actual_closure (FieldAccess field_name) astate
        in
        (id + 1, astate, (captured_actual, typ) :: captured) )
  in
  (* captured_actuals is currently in reverse order compared with the given
     captured_formals because it is built during the above fold (equivalent to a
     fold_left). We reverse it back to have a direct correspondece between the
     two lists' elements *)
  (astate, List.rev captured_actuals)


let get_closure_captured_actuals path location ~captured_actuals astate =
  let++ astate, captured_actuals =
    PulseOperationResult.list_fold captured_actuals ~init:(astate, [])
      ~f:(fun (astate, captured_actuals) (exp, {CapturedVar.typ}) ->
        let++ astate, captured_actual = eval path Read location exp astate in
        (astate, (captured_actual, typ) :: captured_actuals) )
  in
  (* captured_actuals is currently in reverse order compared with its original
     order. We reverse it back to have it in the same order as the given
     captured_actuals and therefore not break the element-wise correspondence
     between the captured_actuals and captured_formals in the caller *)
  (astate, List.rev captured_actuals)


type call_kind = ClosureCall of (Exp.t * CapturedVar.t) list | VarCall of Ident.t | ResolvedCall

let get_captured_actuals procname path location call_kind ~captured_formals ~actuals astate =
  let is_lambda_or_block = Procname.is_cpp_lambda procname || Procname.is_objc_block procname in
  if Procname.is_objc_block procname || Procname.is_erlang procname then
    match call_kind with
    | ClosureCall captured_actuals ->
        get_closure_captured_actuals path location ~captured_actuals astate
    | VarCall id ->
        let+* astate, actual_closure = eval path Read location (Exp.Var id) astate in
        get_var_captured_actuals path location ~is_lambda_or_block ~captured_formals ~actual_closure
          astate
    | ResolvedCall -> (
      match actuals with
      | (actual_closure, _) :: _ ->
          Sat
            (get_var_captured_actuals path location ~is_lambda_or_block ~captured_formals
               ~actual_closure astate )
      | [] ->
          Sat (Ok (astate, [])) )
  else
    match actuals with
    | (actual_closure, _) :: _ when not (List.is_empty captured_formals) ->
        Sat
          ((* Assumption: the first parameter will be a closure *)
           let* astate, actual_closure =
             eval_access path Read location actual_closure Dereference astate
           in
           get_var_captured_actuals path location ~is_lambda_or_block ~captured_formals
             ~actual_closure astate )
    | _ ->
        Sat (Ok (astate, []))


let check_used_as_branch_cond (addr, hist) ~pname_using_config ~branch_location ~location trace
    astate =
  let report_config_usage config =
    let diagnostic =
      Diagnostic.ConfigUsage {pname= pname_using_config; config; branch_location; location; trace}
    in
    Recoverable (astate, [ReportableError {astate; diagnostic}])
  in
  match AddressAttributes.get_config_usage addr astate with
  | None ->
      Ok
        (AddressAttributes.abduce_one addr
           (UsedAsBranchCond (pname_using_config, branch_location, trace))
           astate )
  | Some (ConfigName config) ->
      if FbPulseConfigName.has_config_read hist then report_config_usage config else Ok astate
  | Some (StringParam {v; config_type}) -> (
    match PulseArithmetic.as_constant_string astate v with
    | None ->
        Ok astate
    | Some s ->
        report_config_usage (FbPulseConfigName.of_string ~config_type s) )


let cleanup_attribute_store proc_desc path loc (astate : AbductiveDomain.t) ~lhs_exp ~rhs_exp :
    'a AccessResult.t sat_unsat_t =
  match lhs_exp with
  | Exp.Lvar var ->
      let proc_attributes = Procdesc.get_attributes proc_desc in
      let has_cleanup_attribute var =
        List.exists
          ~f:(fun var_data ->
            Mangled.equal var_data.ProcAttributes.name (Pvar.get_name var)
            && var_data.ProcAttributes.has_cleanup_attribute )
          proc_attributes.ProcAttributes.locals
      in
      if has_cleanup_attribute var then
        let** astate, (rhs_addr, _) = eval path NoAccess loc rhs_exp astate in
        let astate = AbductiveDomain.AddressAttributes.always_reachable rhs_addr astate in
        Sat (Ok astate)
      else Sat (Ok astate)
  | _ ->
      Sat (Ok astate)

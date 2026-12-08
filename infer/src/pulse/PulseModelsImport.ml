(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

open! IStd
module IRAttributes = Attributes
module L = Logging
open PulseBasicInterface
open PulseDomainInterface
open PulseOperationResult.Import

type model_data =
  { analysis_data: PulseSummary.t InterproceduralAnalysis.t
  ; dispatch_call_eval_args:
         PulseSummary.t InterproceduralAnalysis.t
      -> PathContext.t
      -> Ident.t * Typ.t
      -> Exp.t
      -> ValueOrigin.t FuncArg.t list
      -> Location.t
      -> CallFlags.t
      -> AbductiveDomain.t
      -> NonDisjDomain.t
      -> Procname.t option
      -> ExecutionDomain.t AccessResult.t list * NonDisjDomain.t
  ; path: PathContext.t
  ; callee_procname: Procname.t
  ; location: Location.t
  ; ret: Ident.t * Typ.t
  ; call_flags: CallFlags.t }

type model_no_non_disj = model_data -> AbductiveDomain.t -> ExecutionDomain.t AccessResult.t list

type model =
     model_data
  -> AbductiveDomain.t
  -> NonDisjDomain.t
  -> ExecutionDomain.t AccessResult.t list * NonDisjDomain.t

type matcher = (Tenv.t * Procname.t, model, ValueOrigin.t) ProcnameDispatcher.Call.matcher

let lift_model model data astate non_disj = (model data astate, non_disj)

let observe_model ~rule (model : model) : model =
  if Config.pulse_test_observability then ( fun data astate non_disj ->
    PulseTestObservability.dispatch_rule
      ~caller:(Procdesc.get_proc_name data.analysis_data.proc_desc)
      ~callee:data.callee_procname ~loc:data.location ~rule ;
    model data astate non_disj )
  else model


let observe_matcher ~rule matcher =
  if Config.pulse_test_observability then
    ProcnameDispatcher.Call.map_matcher ~f:(observe_model ~rule) matcher
  else matcher


let with_non_disj model = ProcnameDispatcher.Call.map_matcher ~f:lift_model model

module Hist = struct
  let mk_desc ?more desc =
    Option.value_map ~default:desc more ~f:(fun extra_info ->
        Printf.sprintf "%s %s" desc extra_info )


  let alloc_event {PathContext.timestamp} location ?more model_desc =
    let desc = mk_desc ?more model_desc in
    ValueHistory.Allocation {f= Model desc; location; timestamp}


  let call_event {PathContext.timestamp} ?(in_call = ValueHistory.epoch) location ?more model_desc =
    let desc = mk_desc ?more model_desc in
    ValueHistory.Call {f= Model desc; location; in_call; timestamp}


  let add_event event hist = ValueHistory.sequence event hist

  let single_event event = add_event event ValueHistory.epoch

  let add_call path ?(in_call = ValueHistory.epoch) location model_desc ?more hist =
    add_event (call_event path ~in_call location ?more model_desc) hist


  let single_call path ?(in_call = ValueHistory.epoch) location ?more model_desc =
    add_call path ~in_call location model_desc ?more ValueHistory.epoch


  let single_alloc path location ?more model_desc =
    alloc_event path location ?more model_desc |> single_event


  let binop bop hist1 hist2 = ValueHistory.binary_op bop hist1 hist2
end

module Basic = struct
  let continue astate = ContinueProgram astate

  let ok_continue post = [Ok (ContinueProgram post)]

  let map_continue astate_result =
    let open PulseResult.Let_syntax in
    let+ astate = astate_result in
    ContinueProgram astate


  let shallow_copy_value ?(ask_specialization = false) path location event ret_id dest_pointer_hist
      src_value_hist astate =
    let<*> astate, obj_copy =
      PulseOperations.shallow_copy ~ask_specialization path location src_value_hist astate
    in
    let<+> astate =
      PulseOperations.write_deref path location ~ref:dest_pointer_hist
        ~obj:(fst obj_copy, Hist.add_event event (snd obj_copy))
        astate
    in
    PulseOperations.havoc_id ret_id (Hist.single_event event) astate


  let shallow_copy ?(ask_specialization = false) path location event ret_id dest_pointer_hist
      src_pointer_hist astate =
    let<*> astate, obj =
      PulseOperations.eval_access path Read location src_pointer_hist Dereference astate
    in
    shallow_copy_value ~ask_specialization path location event ret_id dest_pointer_hist obj astate


  let shallow_copy_model model_desc dest_pointer_hist src_pointer_hist : model_no_non_disj =
   fun {path; location; ret= ret_id, _} astate ->
    let event = Hist.call_event path location model_desc in
    shallow_copy path location event ret_id dest_pointer_hist src_pointer_hist astate


  let deep_copy path location ~value ~desc astate =
    let address = (AbstractValue.mk_fresh (), Hist.add_call path location desc (snd value)) in
    let=* astate, value_deref =
      PulseOperations.eval_access path Read location value Dereference astate
    in
    let=* astate = PulseOperations.write_deref path location ~ref:address ~obj:value_deref astate in
    let++ astate = PulseArithmetic.and_positive (fst address) astate in
    (astate, address)


  let alloc_value_address (typ : Typ.t) ~desc {analysis_data; path; location} astate =
    (* alloc an address for some object *)
    let value, hist = (AbstractValue.mk_fresh (), ValueHistory.epoch) in
    let astate, (value, hist) =
      PulseTaintOperations.taint_allocation analysis_data.tenv path location ~typ_desc:typ.desc
        ~alloc_desc:desc ~allocator:(Some CppNew) (value, hist) astate
    in
    let astate =
      if Typ.is_objc_class typ then
        PulseArithmetic.and_dynamic_type_is_unsafe value typ ~source_file:location.file location
          astate
      else PulseArithmetic.and_dynamic_type_is_unsafe value typ location astate
    in
    let++ astate = PulseArithmetic.and_positive value astate in
    (astate, (value, hist))


  (* [kind] is declared by each model where it is registered rather than inferred from the
     callee's name here: [abort] and [exit] both arrive through this one function, and the
     difference between a crash and an orderly exit is a property of the model, not of a
     string. A new model that stops a path has to answer the question to compile. *)
  let early_exit ~(kind : ExecutionDomain.exit_kind) : model_no_non_disj =
   fun {analysis_data= {proc_desc}; location; callee_procname} astate ->
    let open SatUnsat.Import in
    let exit =
      { ExecutionDomain.location
      ; kind
      ; fatal_callee= (match kind with Fatal -> Some callee_procname | _ -> None)
      ; (* the state is about to be summarised, which discards the attribute this reads *)
        failure_origins= PulseFailureOrigins.pinned_null astate }
    in
    match
      AbductiveDomain.Summary.of_post (Procdesc.get_attributes proc_desc) location astate
      >>| AccessResult.ignore_leaks >>| AccessResult.of_abductive_summary_result
      >>| AccessResult.with_summary
    with
    | Unsat unsat_info ->
        SatUnsat.log_unsat unsat_info ;
        []
    | Sat (Ok astate) ->
        [Ok (Stopped (ExitProgram {astate; exit}))]
    | Sat (Recoverable (astate, errors)) ->
        [Recoverable (Stopped (ExitProgram {astate; exit}), errors)]
    | Sat (FatalError _ as err) ->
        [err]


  let cpp_constructor_throw : model_no_non_disj =
   fun ({analysis_data= {proc_desc}} as model_data) astate ->
    let attrs = Procdesc.get_attributes proc_desc in
    if
      (attrs.is_cpp_copy_ctor || attrs.is_cpp_move_ctor)
      && Option.equal Bool.equal attrs.cpp_constructor_is_nothrow (Some false)
    then [Ok (ExceptionRaised astate)]
    else
      (* a C++ constructor that throws: the path ends, but by an exception rather than a
            crash, so it is not a fatal exit *)
      early_exit ~kind:UnknownExit model_data astate


  let unreachable : model_no_non_disj = fun _ _astate -> []

  let return_int ~desc : Int64.t -> model_no_non_disj =
   fun i64 {path; location; ret= ret_id, _} astate ->
    let i = IntLit.of_int64 i64 in
    let astate, ret_addr = PulseArithmetic.absval_of_int astate i in
    PulseOperations.write_id ret_id (ret_addr, Hist.single_call path location desc) astate
    |> ok_continue


  let return_positive ~desc : model_no_non_disj =
   fun {path; location; ret= ret_id, _} astate ->
    let ret_addr = AbstractValue.mk_fresh () in
    let ret_value = (ret_addr, Hist.single_call path location desc) in
    let<++> astate = PulseArithmetic.and_positive ret_addr astate in
    PulseOperations.write_id ret_id ret_value astate


  let return_unknown_size ~desc : model_no_non_disj =
   fun {path; location; ret= ret_id, _} astate ->
    let ret_addr = AbstractValue.mk_fresh () in
    let<++> astate = PulseArithmetic.and_nonnegative ret_addr astate in
    PulseOperations.write_id ret_id (ret_addr, Hist.single_call path location desc) astate


  (** Pretend the function call is a call to an "unknown" function, i.e. a function for which we
      don't have the implementation. This triggers a bunch of heuristics, e.g. to havoc arguments we
      suspect are passed by reference. *)
  let unknown_call_without_formals ?(force_pure = false) ?(unresolved_callee = false) skip_reason
      actuals : model_no_non_disj =
   fun {path; callee_procname; analysis_data= {tenv}; location; ret} astate ->
    if unresolved_callee then PulseCallOperations.log_fnptr_model location callee_procname ;
    let formals_opt =
      IRAttributes.load callee_procname |> Option.map ~f:ProcAttributes.get_pvar_formals
    in
    let reason =
      if force_pure then CallEvent.SkippedKnownCall (callee_procname, CallEvent.NoSummary)
      else CallEvent.Model skip_reason
    in
    let<++> astate =
      PulseCallOperations.unknown_call tenv path location reason ~force_pure (Some callee_procname)
        ~ret ~actuals ~formals_opt astate
    in
    astate


  let unknown_call ?(force_pure = false) ?(unresolved_callee = false) skip_reason args :
      model_no_non_disj =
    let actuals = List.map args ~f:(fun {FuncArg.arg_payload= actual; typ} -> (actual, typ)) in
    unknown_call_without_formals ~force_pure ~unresolved_callee skip_reason actuals


  let skipped_known_call args : model_no_non_disj =
   fun {path; callee_procname; analysis_data= {tenv}; location; ret} astate ->
    let actuals = List.map args ~f:(fun {FuncArg.arg_payload= actual; typ} -> (actual, typ)) in
    let formals_opt =
      IRAttributes.load callee_procname |> Option.map ~f:ProcAttributes.get_pvar_formals
    in
    let<++> astate =
      PulseCallOperations.unknown_call tenv path location
        (SkippedKnownCall (callee_procname, CallEvent.NoSummary))
        (Some callee_procname) ~ret ~actuals ~formals_opt astate
    in
    astate


  let id_first_arg_from_list ~desc args : model_no_non_disj =
   fun {path; callee_procname; location; ret= ret_id, _} astate ->
    match args with
    | _ :: arg :: _
      when Procname.is_objc_instance_method callee_procname || Procname.is_java callee_procname ->
        let arg_value, arg_history = arg.FuncArg.arg_payload in
        let ret_value = (arg_value, Hist.add_call path location desc arg_history) in
        PulseOperations.write_id ret_id ret_value astate |> ok_continue
    | arg :: _ when Procname.is_c callee_procname || Procname.is_objc_class_method callee_procname
      ->
        let arg_value, arg_history = arg.FuncArg.arg_payload in
        let ret_value = (arg_value, Hist.add_call path location desc arg_history) in
        PulseOperations.write_id ret_id ret_value astate |> ok_continue
    | _ ->
        ok_continue astate


  let return_this ~desc args : model_no_non_disj =
   fun {path; callee_procname; location; ret= ret_id, _} astate ->
    match args with
    | arg :: _
      when Procname.is_objc_instance_method callee_procname || Procname.is_java callee_procname ->
        let arg_value, arg_history = arg.FuncArg.arg_payload in
        let ret_value = (arg_value, Hist.add_call path location desc arg_history) in
        PulseOperations.write_id ret_id ret_value astate |> ok_continue
    | _ ->
        ok_continue astate


  let nondet ~desc : model_no_non_disj =
   fun {path; location; ret= ret_id, _} astate ->
    PulseOperations.havoc_id ret_id (Hist.single_call path location desc) astate |> ok_continue


  let skip : model_no_non_disj = fun _ astate -> ok_continue astate

  let id_first_arg ~desc (arg_value, arg_history) : model_no_non_disj =
   fun {path; location; ret= ret_id, _} astate ->
    let ret_value = (arg_value, Hist.add_call path location desc arg_history) in
    PulseOperations.write_id ret_id ret_value astate |> ok_continue


  let call_destructor ({FuncArg.arg_payload= _; exp; typ} as deleted_arg) : model =
   fun ({analysis_data; dispatch_call_eval_args; path; location; ret} : model_data) astate
       non_disj ->
    (* TODO: lookup dynamic type; currently not set in C++, should update model of [new] *)
    match typ.Typ.desc with
    | Typ.Tptr ({desc= Tstruct class_name}, _) -> (
      match Tenv.find_cpp_destructor analysis_data.tenv class_name with
      | None ->
          Logging.d_printfln "No destructor found for class %a@\n" Typ.Name.pp class_name ;
          (ok_continue astate, non_disj)
      | Some destructor ->
          (* this destructor call is synthesised here, not written by the programmer: a [delete]
             expression translates to the builtin alone. Flag it as injected so that the checks
             keyed on a destructor the programmer wrote -- the in-place invalidation in
             [Pulse.get_explicitly_destructed_object] -- do not fire for it. The storage does not
             survive this one anyway: [free_or_delete] invalidates it with [CppDelete] next, and
             that is the more informative cause to report. *)
          let callflags : CallFlags.t = {CallFlags.default with cf_injected_destructor= true} in
          dispatch_call_eval_args analysis_data path ret exp [deleted_arg] location callflags astate
            non_disj (Some destructor) )
    | _ ->
        Logging.d_printfln "Object being deleted is not a pointer to a class, got '%a' instead@\n"
          (Typ.pp_desc (Pp.html Black))
          typ.Typ.desc ;
        (ok_continue astate, non_disj)


  let match_args_of_single_proc comparator actuals (proc : Procname.t) : bool =
    (* Check if the formal arguments of the function 'proc' bind the actual arguments *)
    let formals = IRAttributes.load_formal_types proc in
    List.equal comparator formals actuals


  let match_args_of_procedures comparators actuals procedures =
    (* Check if there is any procedure in procedures where the formal arguments bind the actual arguments.
       It tries multiple-levels of comparators (e.g., strict, loose),
            and return the function found firstly that matches with a stricter comparator.*)
    List.find_map comparators ~f:(fun c ->
        List.find procedures ~f:(match_args_of_single_proc c actuals) )


  let call_constructor class_name actuals args exp
      {analysis_data; dispatch_call_eval_args; path; location; ret} astate non_disj =
    let candidates = Tenv.find_cpp_constructor analysis_data.tenv class_name in
    match match_args_of_procedures Typ.overloading_resolution actuals candidates with
    | Some constructor ->
        L.d_printfln_escaped "Constructor found: %a" Procname.pp_unique_id constructor ;
        dispatch_call_eval_args analysis_data path ret exp args location CallFlags.default astate
          non_disj (Some constructor)
    | None ->
        (* A constructor can be not found if it is not in captured data, e.g. standard library. *)
        L.d_printfln "Constructor not found" ;
        (astate |> ok_continue, non_disj)


  (** A new object's lifetime begins in the storage at [address], so that storage is REUSED: any
      [CppDelete] recorded for the object that occupied it before is stale, and must not make the
      new object's own initialisation read as a use-after-delete.

      Reached along field and array edges only, NEVER through a [Dereference]: what the OLD object
      pointed AT is not part of this storage and stays invalid, which is what keeps this from
      becoming a blanket un-invalidation. This is the rule [PulseModelsOptional.renew_storage] has
      already been applying to [std::optional]; placement new is the general case of it.

      The walk only reaches what is in THIS procedure's heap, and that is not where the problem is
      when the placement new sits in a callee of its own, as it does in every library that wraps the
      idiom. There the destroyed object's subobjects belong to the caller, and the callee would
      abduce them into its precondition as values it needs to be valid, which is exactly what they
      are not. So the storage is also MARKED: see [CppLifetimeBegun] and its use in
      [PulseAbductiveDomain]'s [eval_edge]. The mark carries [constructed], the class of the new
      object when known. *)
  let begin_cpp_lifetime_in_storage ?constructed address astate =
    let seeds = Seq.return address in
    let storage =
      AbductiveDomain.reachable_addresses_from
        ~edge_filter:(function FieldAccess _ | ArrayAccess _ -> true | Dereference -> false)
        seeds astate `Post
    in
    AbstractValue.Set.fold
      (fun address astate -> AddressAttributes.begin_cpp_lifetime address astate)
      storage astate
    |> AddressAttributes.add_one address (Attribute.CppLifetimeBegun constructed)


  type deallocation =
    | GlobalDeallocation
    | SelectedDeallocation of
        {deallocator: Procname.t; destroying: bool; size: int option; alignment: int option}

  (* Around the deallocation function of its class that a delete expression runs, which receives
     the storage of the object the expression has just destroyed. Before it runs, an object the
     program destroyed in place ([p->~T()]) before deleting it has ended its lifetime as the delete
     expression ends it, while a release that already happened ([CppDelete]) stays and is
     reported. The allocation stays until the body acts on it: when the body releases the storage
     itself -- a deallocation function may [free] what its own [operator new] took from [malloc],
     while the analysis models every new-expression as a C++ allocation -- the pairing is the
     deallocation function's, not a mismatch, and the allocation is given back; otherwise it
     remains, and so does the leak of a body that releases nothing. *)
  let destructed_in_place addr astate =
    AddressAttributes.find_opt `Post addr astate
    |> Option.bind ~f:Attributes.get_invalid
    |> Option.exists ~f:(fun (invalidation, _) ->
        Invalidation.equal invalidation CppDestructedInPlace )


  let end_destruction_in_place addr astate =
    if destructed_in_place addr astate then AddressAttributes.begin_cpp_lifetime addr astate
    else astate


  let give_back_allocation_released_by_body addr results =
    let give_back astate =
      match
        ( AddressAttributes.find_opt `Post addr astate |> Option.bind ~f:Attributes.get_invalid
        , AddressAttributes.get_allocation_attr addr astate )
      with
      | Some (Invalidation.(CFree | CppDelete | CppDeleteArray), _), Some _ ->
          AddressAttributes.remove_allocation_attr addr astate
      | _ ->
          astate
    in
    List.map results
      ~f:
        (PulseResult.map ~f:(function
          | ExecutionDomain.ContinueProgram astate ->
              ExecutionDomain.ContinueProgram (give_back astate)
          | exec_state ->
              exec_state ))


  (* The deallocation function receives the object, then the tag of a destroying [operator
     delete], then what a usual form asks for: a [std::size_t] is the size of the object and a
     [std::align_val_t] (an enumeration, so an [int] here) its alignment, as clang passes them;
     anything else is fresh. [free_or_delete] does not call a non-destroying one whose size or
     alignment is unknown. *)
  let call_deallocator ~deallocator ~destroying ~size ~alignment deleted_arg
      ({analysis_data; dispatch_call_eval_args; path; location; ret} : model_data) astate non_disj =
    let fresh astate = (astate, AbstractValue.mk_fresh ()) in
    let constant astate = function
      | None ->
          fresh astate
      | Some n -> (
          let value = AbstractValue.mk_fresh () in
          match PulseArithmetic.and_eq_int value (IntLit.of_int n) astate with
          | Sat (Ok astate) ->
              (astate, value)
          | _ ->
              fresh astate )
    in
    let extra_formals =
      match IRAttributes.load_formal_types deallocator with _ :: rest -> rest | [] -> []
    in
    let astate, extra_args =
      List.foldi extra_formals ~init:(astate, []) ~f:(fun i (astate, args) (typ : Typ.t) ->
          let astate, value =
            match typ.desc with
            | _ when destroying && Int.equal i 0 ->
                fresh astate
            | Tint ikind when Typ.ikind_is_unsigned ikind ->
                constant astate size
            | Tint _ ->
                constant astate alignment
            | _ ->
                fresh astate
          in
          ( astate
          , { FuncArg.arg_payload= ValueOrigin.unknown (value, ValueHistory.epoch)
            ; typ
            ; exp= Exp.Var (Ident.create_fresh Ident.kprimed) }
            :: args ) )
    in
    L.d_printfln "Calling the deallocation function %a" Procname.pp deallocator ;
    let storage = fst (ValueOrigin.addr_hist deleted_arg.FuncArg.arg_payload) in
    let results, non_disj =
      dispatch_call_eval_args analysis_data path ret (Exp.Const (Const.Cfun deallocator))
        (deleted_arg :: List.rev extra_args)
        location CallFlags.default
        (end_destruction_in_place storage astate)
        non_disj (Some deallocator)
    in
    (give_back_allocation_released_by_body storage results, non_disj)


  (* A deallocation function receives the storage of the object as a [void*], and may read it as
     the object or as its first member, which is at the same address -- the two are
     pointer-interconvertible -- in a standard-layout class. The heap keeps a member behind an edge
     of its own: give the object the edges of its first member, and of that one's first member and
     so on, towards the same values, so that what the deallocation function reads in the storage is
     what the object holds. Only clang's proof that the class has a standard layout allows it (its
     members then have one too), and never through a union, whose first member need not be the one
     in use. A standard-layout class declares its members in one class of its hierarchy and its base
     subobjects share its address, so the first field of the tenv, which lists the fields of the
     bases first, is that member also when the class has bases. *)
  let expose_first_members tenv path location ((addr, _) as object_) class_name astate =
    let rec expose member_addr class_name astate =
      match Tenv.lookup tenv class_name with
      | Some {Struct.fields= {name= first; typ= {desc= Tstruct member_class}} :: _}
        when not (Typ.Name.is_union class_name || Typ.Name.is_union member_class) -> (
        match AbductiveDomain.Memory.find_edge_opt member_addr (FieldAccess first) astate with
        | None ->
            astate
        | Some (first_addr, _) ->
            let astate =
              AbductiveDomain.Memory.fold_edges first_addr astate ~init:astate
                ~f:(fun astate ((access : Access.t), value) ->
                  match access with
                  | FieldAccess _
                    when Option.is_none (AbductiveDomain.Memory.find_edge_opt addr access astate) ->
                      AbductiveDomain.Memory.add_edge path object_ access value location astate
                  | _ ->
                      astate )
            in
            expose first_addr member_class astate )
      | _ ->
          astate
    in
    let standard_layout =
      Tenv.lookup tenv class_name
      |> Option.bind ~f:Struct.get_deallocation
      |> Option.exists ~f:(fun {Struct.standard_layout} -> standard_layout)
    in
    if standard_layout then expose addr class_name astate else astate


  (* a destroying [operator delete] takes a pointer to the class first, a usual one a [void*] *)
  let is_destroying_deallocator = function
    | Procname.ObjC_Cpp {parameters= Some _ :: _ :: _} ->
        true
    | _ ->
        false


  let recorded_size_and_alignment tenv ~array class_name =
    match Tenv.lookup tenv class_name |> Option.bind ~f:Struct.get_deallocation with
    | Some {size; alignment} ->
        (Option.some_if ((not array) && size > 0) size, Option.some_if (alignment > 0) alignment)
    | None ->
        (None, None)


  let class_deallocation tenv ~array class_name =
    let selected =
      Tenv.lookup tenv class_name
      |> Option.bind ~f:Struct.get_deallocation
      |> Option.bind ~f:(fun {Struct.operator_delete; array_operator_delete} ->
          if array then array_operator_delete else operator_delete )
    in
    let find unique_id =
      Tenv.find_map_supers tenv class_name ~f:(fun _ struct_opt ->
          Option.bind struct_opt ~f:(fun {Struct.methods} ->
              List.find_map methods ~f:(fun method_ ->
                  let pname = Struct.name_of_tenv_method method_ in
                  Option.some_if (String.equal (Procname.to_unique_id pname) unique_id) pname ) ) )
    in
    match Option.bind selected ~f:find with
    | Some deallocator ->
        let size, alignment = recorded_size_and_alignment tenv ~array class_name in
        SelectedDeallocation
          {deallocator; destroying= is_destroying_deallocator deallocator; size; alignment}
    | None ->
        GlobalDeallocation


  (* With a virtual destructor, the deallocation function that runs is the one selected in the
     dynamic type of the object, and a sized one receives the size of that type. Where the analysis
     does not know the dynamic type, it knows neither: the storage is released as by the global
     function, rather than by [static] with the static size, which can take paths the program never
     takes. *)
  let virtual_deallocation tenv ~array ~static_class ~static addr astate =
    match PulseArithmetic.get_dynamic_type addr astate with
    | Some {typ= {desc= Tstruct dynamic_class}} ->
        if Typ.Name.equal dynamic_class static_class then static ()
        else class_deallocation tenv ~array dynamic_class
    | _ ->
        GlobalDeallocation


  (* whether calling [deallocator] needs a size or an alignment that the capture does not give,
     such as the size of an array, which includes the cookie clang allocates in front of the
     elements: the call clang makes cannot be reproduced, and a made-up value could take paths the
     program never takes *)
  let lacks_layout ~deallocator ~destroying ~size ~alignment =
    let extra_formals =
      match IRAttributes.load_formal_types deallocator with _ :: rest -> rest | [] -> []
    in
    List.existsi extra_formals ~f:(fun i (typ : Typ.t) ->
        match typ.desc with
        | _ when destroying && Int.equal i 0 ->
            false
        | Tint ikind when Typ.ikind_is_unsigned ikind ->
            Option.is_none size
        | Tint _ ->
            Option.is_none alignment
        | _ ->
            false )


  let lifetime_begun addr astate =
    AddressAttributes.find_opt `Post addr astate
    |> Option.exists ~f:Attributes.is_cpp_lifetime_begun


  (* Whether an unknown effect on [targets], values the caller reaches, which applies to everything
     they reach, may rewrite or release something the caller still knows.
     Besides the storage's own cells, which are released right after, they reach values: one matters
     when it belongs to the precondition, from which a caller may reach more, when it carries an
     allocation, which the effect would release, or when the caller reaches it some other way than
     through the storage. What only the storage reaches, such as the contents of its scalar members,
     is gone with it. *)
  let unknown_effect_reaches_caller storage_cells ~storage targets astate =
    let canon v = (AbductiveDomain.CanonValue.canon' astate v :> AbstractValue.t) in
    let storage = canon storage in
    let storage_cells = AbstractValue.Set.map canon storage_cells in
    let pre_values =
      lazy
        (let roots =
           AbductiveDomain.Stack.fold ~pre_or_post:`Pre
             (fun _ vo roots -> Seq.cons (ValueOrigin.value vo) roots)
             astate Seq.empty
         in
         AbductiveDomain.reachable_addresses_from roots astate `Pre )
    in
    let reached_without_storage =
      lazy
        (let rec visit seen = function
           | [] ->
               seen
           | addr :: rest when AbstractValue.equal addr storage || AbstractValue.Set.mem addr seen
             ->
               visit seen rest
           | addr :: rest ->
               AbductiveDomain.Memory.fold_edges addr astate ~init:rest
                 ~f:(fun rest (_, (dest, _)) -> canon dest :: rest )
               |> visit (AbstractValue.Set.add addr seen)
         in
         AbductiveDomain.Stack.fold
           (fun _ vo roots -> canon (ValueOrigin.value vo) :: roots)
           astate []
         |> visit AbstractValue.Set.empty )
    in
    AbductiveDomain.reachable_addresses_from (AbstractValue.Set.to_seq targets) astate `Post
    |> AbstractValue.Set.exists (fun addr ->
        AbstractValue.Set.mem addr (Lazy.force pre_values)
        || (not (AbstractValue.Set.mem addr storage_cells))
           && ( Option.is_some (AddressAttributes.get_allocation_attr addr astate)
              || AbstractValue.Set.mem addr (Lazy.force reached_without_storage) ) )


  (* the values the caller reaches: from its variables, globals included, and from the storage *)
  let reached_by_caller ~storage astate =
    let roots =
      AbductiveDomain.Stack.fold
        (fun _ vo roots -> Seq.cons (ValueOrigin.value vo) roots)
        astate (Seq.return storage)
    in
    AbductiveDomain.reachable_addresses_from roots astate `Post


  (* Calls the deallocation function and returns the values the caller reaches that the call left
     an unknown effect on: the function has no summary (no body, a failed or skipped analysis), or
     its body hands the storage, a value the object holds, or a global, to code that has none. They
     come in two groups: those the caller reached before the call, and whether there are others, such
     as a global the call is the first to touch. An unknown effect recorded on a value the caller
     reaches is set aside during the call, so that a new one is seen, and is put back afterwards. *)
  let call_deallocator_with_effect ~deallocator ~destroying ~size ~alignment deleted_arg model_data
      astate non_disj =
    let storage = fst (ValueOrigin.addr_hist deleted_arg.FuncArg.arg_payload) in
    let reached = reached_by_caller ~storage astate in
    let earlier_effects =
      AbstractValue.Set.fold
        (fun addr earlier ->
          match
            AddressAttributes.find_opt `Post addr astate
            |> Option.bind ~f:Attributes.get_unknown_effect
          with
          | Some call_hist ->
              (addr, call_hist) :: earlier
          | None ->
              earlier )
        reached []
    in
    let results, non_disj =
      call_deallocator ~deallocator ~destroying ~size ~alignment deleted_arg model_data
        (List.fold earlier_effects ~init:astate ~f:(fun astate (addr, _) ->
             AddressAttributes.remove_unknown_effect addr astate ) )
        non_disj
    in
    let effect_targets = ref AbstractValue.Set.empty in
    let effect_elsewhere = ref false in
    let after_call astate =
      AbstractValue.Set.iter
        (fun addr ->
          if AddressAttributes.has_unknown_effect addr astate then
            if AbstractValue.Set.mem addr reached then
              effect_targets := AbstractValue.Set.add addr !effect_targets
            else effect_elsewhere := true )
        (reached_by_caller ~storage astate) ;
      List.fold earlier_effects ~init:astate ~f:(fun astate (addr, (call, hist)) ->
          AddressAttributes.remove_unknown_effect addr astate
          |> AddressAttributes.add_one addr (Attribute.UnknownEffect (call, hist)) )
    in
    let results =
      List.map results
        ~f:
          (PulseResult.map ~f:(function
            | ExecutionDomain.ContinueProgram astate ->
                ExecutionDomain.ContinueProgram (after_call astate)
            | ExecutionDomain.ExceptionRaised astate ->
                ExecutionDomain.ExceptionRaised (after_call astate)
            | exec_state ->
                exec_state ))
    in
    (results, non_disj, !effect_targets, !effect_elsewhere)


  let free_or_delete ?(deallocation = GlobalDeallocation) operation invalidation
      ({FuncArg.arg_payload= deleted_access_path} as deleted_arg) : model =
   fun ({path; location} as model_data) astate non_disj ->
    let deallocation =
      match deallocation with
      | SelectedDeallocation {deallocator; destroying= false; size; alignment}
        when lacks_layout ~deallocator ~destroying:false ~size ~alignment ->
          (* the previous behaviour: the storage is released as by the global function *)
          GlobalDeallocation
      | deallocation ->
          deallocation
    in
    let ((deleted_addr, deleted_hist) as deleted_access) =
      ValueOrigin.addr_hist deleted_access_path
    in
    (* the storage and subobjects of the object as they are before the destructor and the
       deallocation function run: those are what the program releases, whatever these calls do to
       the values they hold *)
    let addrs_to_invalidate =
      AbductiveDomain.reachable_addresses_from
        ~edge_filter:(function FieldAccess _ | ArrayAccess _ -> true | Dereference -> false)
        (Seq.return deleted_addr) astate `Post
    in
    let invalidate_all addrs astate =
      AbstractValue.Set.fold
        (fun addr astate ->
          PulseOperations.invalidate path UntraceableAccess location invalidation
            (addr, deleted_hist) astate )
        addrs astate
    in
    (* the class of the deleted object: its dynamic type when known, otherwise the static one *)
    let deleted_class =
      match PulseArithmetic.get_dynamic_type deleted_addr astate with
      | Some {typ= {desc= Tstruct class_name}} ->
          Some class_name
      | _ -> (
        match deleted_arg.FuncArg.typ.Typ.desc with
        | Tptr ({desc= Tstruct class_name}, _) ->
            Some class_name
        | _ ->
            None )
    in
    (* The deallocation function began the lifetime of a new object of the same class as the old
       one in the storage: by the C++ object-lifetime rules the new object transparently replaces the old one, so
       the old object's subobjects, and every pointer to them, are the new object's. *)
    let transparently_replaced post =
      match
        AddressAttributes.find_opt `Post deleted_addr post
        |> Option.bind ~f:Attributes.get_cpp_lifetime_begun
      with
      | Some (Some constructed) ->
          Option.exists deleted_class ~f:(Typ.Name.equal constructed)
      | _ ->
          false
    in
    (* The deallocation function began the lifetime of a new object of another class, or of one it
       does not know, in the storage, which its fresh pointer, the storage itself, designates, and
       the lifetimes of whatever subobjects that object has. The old object's subobjects end with
       the old object: a pointer to one of them taken before stays released, and a member edge of
       the storage that led to one leads to a fresh subobject of the new object instead, reached
       through the fresh pointer. *)
    let retire_old_subobjects post =
      let canon v = (AbductiveDomain.CanonValue.canon' post v :> AbstractValue.t) in
      let storage = canon deleted_addr in
      let subobjects =
        AbstractValue.Set.filter
          (fun addr -> not (AbstractValue.equal addr storage))
          (AbstractValue.Set.map canon addrs_to_invalidate)
      in
      let renewed =
        AbductiveDomain.Memory.fold_edges storage post ~init:post
          ~f:(fun renewed ((access : Access.t), (dest, _)) ->
            match access with
            | (FieldAccess _ | ArrayAccess _) when AbstractValue.Set.mem (canon dest) subobjects ->
                AbductiveDomain.Memory.add_edge path (storage, deleted_hist) access
                  (AbstractValue.mk_fresh (), deleted_hist)
                  location renewed
            | _ ->
                renewed )
      in
      invalidate_all subobjects renewed
    in
    (* whether a call to the selected deallocation function left an unknown effect on the storage,
       or on a value it reaches, that may change what the caller knows *)
    let unknown_effect_on_caller = ref false in
    let release deallocation astate non_disj =
      let astates, non_disj =
        match (operation, deallocation) with
        | `Free, _ | `Delete, SelectedDeallocation {destroying= true} ->
            (* a destroying [operator delete] runs instead of the destructor *)
            (ok_continue astate, non_disj)
        | `Delete, _ ->
            call_destructor deleted_arg model_data astate non_disj
      in
      let astates, non_disj =
        match deallocation with
        | GlobalDeallocation ->
            (astates, non_disj)
        | SelectedDeallocation {deallocator; destroying; size; alignment} ->
            let call_deallocator astate non_disj =
              (* the delete expression has ended the lifetime of the object, or the destroying
                 deallocation function is about to: a lifetime begun in the storage from now on is
                 a new object's *)
              let astate = AddressAttributes.remove_cpp_lifetime_begun deleted_addr astate in
              let astate =
                match deleted_arg.FuncArg.typ.Typ.desc with
                | Tptr ({desc= Tstruct class_name}, _) when not destroying ->
                    expose_first_members model_data.analysis_data.tenv path location deleted_access
                      class_name astate
                | _ ->
                    astate
              in
              let results, non_disj, effect_targets, effect_elsewhere =
                call_deallocator_with_effect ~deallocator ~destroying ~size ~alignment deleted_arg
                  model_data astate non_disj
              in
              if
                effect_elsewhere
                || (not (AbstractValue.Set.is_empty effect_targets))
                   && unknown_effect_reaches_caller addrs_to_invalidate ~storage:deleted_addr
                        effect_targets astate
              then unknown_effect_on_caller := true ;
              let results =
                List.map results
                  ~f:
                    (PulseResult.map ~f:(function
                      | ExecutionDomain.ContinueProgram post
                        when lifetime_begun deleted_addr post && not (transparently_replaced post)
                        ->
                          ExecutionDomain.ContinueProgram (retire_old_subobjects post)
                      | exec_state ->
                          exec_state ))
              in
              (results, non_disj)
            in
            List.fold astates ~init:([], non_disj) ~f:(fun (prior, non_disj) exec_state_result ->
                match exec_state_result with
                | Ok (ContinueProgram astate) ->
                    let more, non_disj = call_deallocator astate non_disj in
                    (prior @ more, non_disj)
                | Recoverable (ContinueProgram astate, errors) ->
                    let more, non_disj = call_deallocator astate non_disj in
                    (prior @ List.map more ~f:(PulseResult.append_errors errors), non_disj)
                | _ ->
                    (prior @ [exec_state_result], non_disj) )
      in
      let new_lifetime astate =
        match deallocation with
        | SelectedDeallocation _ ->
            lifetime_begun deleted_addr astate
        | GlobalDeallocation ->
            false
      in
      ( List.concat_map astates ~f:(fun exec_state_result ->
            let<*> exec_state = exec_state_result in
            match exec_state with
            | ContinueProgram astate when new_lifetime astate ->
                (* the deallocation function began the lifetime of a new object in the storage,
                   e.g. to hand it out again: the storage is that object's now, and so are the old
                   subobjects when it transparently replaced the old object, or the fresh ones
                   [retire_old_subobjects] gave it otherwise *)
                [Ok exec_state]
            | ContinueProgram astate ->
                invalidate_all addrs_to_invalidate astate |> ok_continue
            | ExceptionRaised _ | Stopped _ ->
                [Ok exec_state] )
      , non_disj )
    in
    (* NOTE: freeing 0 is a no-op so we introduce a case split *)
    let astates_alloc, non_disj =
      let ( let<**> ) x f = bind_sat_result non_disj x f in
      let<**> astate = PulseArithmetic.prune_positive deleted_addr astate in
      let<**> astate =
        Sat (PulseOperations.check_addr_access path NoAccess location deleted_access astate)
      in
      let selected, non_disj = release deallocation astate non_disj in
      if !unknown_effect_on_caller then
        (* The deallocation function may do no more than the global one, or anything with what the
           object reaches. Both are kept, as two outcomes: the previous behaviour, which leaves
           what the object points to as the caller knows it, and the call. *)
        let global, non_disj = release GlobalDeallocation astate non_disj in
        (global @ selected, non_disj)
      else (selected, non_disj)
    in
    let astate_zero =
      PulseArithmetic.prune_eq_zero deleted_addr astate
      >>|| ExecutionDomain.continue |> SatUnsat.to_list
    in
    (astate_zero @ astates_alloc, non_disj)


  let release_storage invalidation ({FuncArg.arg_payload} : ValueOrigin.t FuncArg.t) : model =
   fun {path; location} astate non_disj ->
    let ((addr, hist) as access) = ValueOrigin.addr_hist arg_payload in
    let storage =
      AbductiveDomain.reachable_addresses_from
        ~edge_filter:(function FieldAccess _ | ArrayAccess _ -> true | Dereference -> false)
        (Seq.return addr) astate `Post
    in
    let released, non_disj =
      let ( let<**> ) x f = bind_sat_result non_disj x f in
      let<**> astate = PulseArithmetic.prune_positive addr astate in
      let<**> astate =
        if destructed_in_place addr astate then
          (* releasing the storage of an object destroyed in place is how its lifetime ends: the
             release replaces the invalidation of the destruction, which would otherwise hide that
             the allocation was given back *)
          Sat (Ok (AddressAttributes.begin_cpp_lifetime addr astate))
        else Sat (PulseOperations.check_addr_access path NoAccess location access astate)
      in
      ( AbstractValue.Set.fold
          (fun addr astate ->
            PulseOperations.invalidate path UntraceableAccess location invalidation (addr, hist)
              astate )
          storage astate
        |> ok_continue
      , non_disj )
    in
    let null =
      PulseArithmetic.prune_eq_zero addr astate >>|| ExecutionDomain.continue |> SatUnsat.to_list
    in
    (null @ released, non_disj)


  let get_malloced_object_type (exp : Exp.t) =
    match exp with
    | BinOp (Mult _, Sizeof {typ}, _) | BinOp (Mult _, _, Sizeof {typ}) | Sizeof {typ} ->
        Some typ
    | _ ->
        None


  let set_uninitialized tenv path size_exp_opt location ret_value astate =
    (let open IOption.Let_syntax in
     let+ obj_typ = size_exp_opt >>= get_malloced_object_type in
     AddressAttributes.set_uninitialized tenv path (`Malloc ret_value) obj_typ location astate )
    |> Option.value ~default:astate


  let alloc_not_null_common ~initialize ?desc ~allocator size_exp_opt
      {analysis_data= {tenv}; location; path; callee_procname; ret= ret_id, ret_typ} astate =
    let desc = Option.value desc ~default:(Procname.to_string callee_procname) in
    let ret_addr, ret_alloc_hist =
      (AbstractValue.mk_fresh (), Hist.single_alloc path location desc)
    in
    let astate, (ret_addr, ret_alloc_hist) =
      let typ = if Typ.is_pointer ret_typ then Typ.strip_ptr ret_typ else ret_typ in
      PulseTaintOperations.taint_allocation tenv path location ~typ_desc:typ.desc ~alloc_desc:desc
        ~allocator (ret_addr, ret_alloc_hist) astate
    in
    let astate =
      match size_exp_opt with
      | Some (Exp.Sizeof {typ}) ->
          if Typ.is_objc_class typ then
            PulseArithmetic.and_dynamic_type_is_unsafe ret_addr typ ~source_file:location.file
              location astate
          else PulseArithmetic.and_dynamic_type_is_unsafe ret_addr typ location astate
      | _ ->
          (* The type expr is sometimes a Var expr in Java but this is not expected.
              This seems to be introduced by inline mechanism of Java synthetic methods during preanalysis *)
          astate
    in
    let astate = PulseOperations.write_id ret_id (ret_addr, ret_alloc_hist) astate in
    let astate =
      match allocator with
      | None ->
          astate
      | Some allocator ->
          PulseOperations.allocate allocator location ret_addr astate
    in
    let astate =
      match allocator with
      | Some (Attribute.CMalloc | Attribute.CRealloc) ->
          AddressAttributes.add_one ret_addr Attribute.AddressOfAllocatedBlock astate
      | _ ->
          astate
    in
    let astate =
      if initialize then astate
      else set_uninitialized tenv path size_exp_opt location (ret_addr, ret_alloc_hist) astate
    in
    PulseArithmetic.and_positive ret_addr astate


  let alloc_not_null ?desc allocator size =
    alloc_not_null_common ?desc ~allocator:(Some allocator) size


  (** record in its history and dynamic type that the value was allocated but consider that it
      cannot generate leaks (eg it is handled by the language's garbage collector, or we don't want
      to report leaks for some reason) *)
  let alloc_no_leak_not_null ?desc size = alloc_not_null_common ?desc ~allocator:None size

  (* NOTE: starts from the [exp] representing the argument as there's some logic in
      {PulseOperations.prune} that works better if we know the SIL expression. This just means we're
      discarding some abstract values that were potentially created to evaluate [exp] when the model
      was called. *)
  let assert_ {FuncArg.exp= condition} : model_no_non_disj =
   fun {analysis_data= {proc_desc}; path; location} astate ->
    PulseOperations.prune proc_desc path location ~condition astate
    |> List.concat_map ~f:(fun prune_result ->
        let<++> astate, _ = prune_result in
        astate )


  let matchers : matcher list =
    let open ProcnameDispatcher.Call in
    let match_regexp_opt r_opt (_tenv, proc_name) _ =
      Option.exists r_opt ~f:(fun r ->
          let s = Procname.to_string proc_name in
          Str.string_match r s 0 )
    in
    let match_list config (_tenv, proc_name) _ =
      List.mem ~equal:String.equal config (Procname.to_string proc_name)
    in
    let match_taint_source flag (tenv, proc_name) _ =
      if flag then PulseTaintOperations.procedure_matches_source tenv proc_name else false
    in
    [ -"random" <>$$--> nondet ~desc:"random"
    ; -"assert" <>$ capt_arg $--> assert_
    ; +BuiltinDecl.(match_builtin objc_cpp_throw) <>--> cpp_constructor_throw
    ; +BuiltinDecl.(match_builtin __cast) <>$ capt_arg_payload $+...$--> id_first_arg ~desc:"cast"
    ; +BuiltinDecl.(match_builtin abort) <>--> early_exit ~kind:Fatal
    ; +BuiltinDecl.(match_builtin exit) <>--> early_exit ~kind:NormalExit
    ; +BuiltinDecl.(match_builtin __get_array_length) <>--> return_unknown_size ~desc:""
    ; +match_regexp_opt Config.pulse_model_return_nonnull
      &::.*--> return_positive ~desc:"modelled as returning not null due to configuration option"
    ; +match_regexp_opt Config.pulse_model_return_this
      &::.*++> return_this
                 ~desc:"modelled as returning `this` or `self` due to configuration option"
    ; +match_list Config.pulse_model_unreachable <>--> unreachable
    ; +match_regexp_opt Config.pulse_model_return_first_arg
      &::.*++> id_first_arg_from_list
                 ~desc:"modelled as returning the first argument due to configuration option"
    ; +match_regexp_opt Config.pulse_model_skip_pattern
      &::.*++> unknown_call "modelled as skip due to configuration option"
    ; +match_regexp_opt Config.pulse_model_unknown_pure
      &::.*++> unknown_call ~force_pure:true "modelled unknown pure due to configuration option"
    ; +match_taint_source Config.pulse_taint_skip_sources
      &::.*++> unknown_call "modelled as skip due to configuration option" ]
    |> List.map ~f:(fun matcher ->
        matcher
        |> ProcnameDispatcher.Call.contramap_arg_payload ~f:ValueOrigin.addr_hist
        |> with_non_disj )
end

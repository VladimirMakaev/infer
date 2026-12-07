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


  let call_destructor ?class_name ({FuncArg.arg_payload= _; exp; typ} as deleted_arg) : model =
   fun ({analysis_data; dispatch_call_eval_args; path; location; ret} : model_data) astate
       non_disj ->
    let class_name =
      match (class_name, typ.Typ.desc) with
      | Some _, _ ->
          class_name
      | None, Typ.Tptr ({desc= Tstruct class_name}, _) ->
          Some class_name
      | None, _ ->
          None
    in
    match class_name with
    | Some class_name -> (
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
    | None ->
        Logging.d_printfln "Object being deleted is not a pointer to a class, got '%a' instead@\n"
          (Typ.pp_desc (Pp.html Black))
          typ.Typ.desc ;
        (ok_continue astate, non_disj)


  let destructor_is_virtual tenv class_name =
    Tenv.find_cpp_destructor tenv class_name
    |> Option.bind ~f:IRAttributes.load
    |> Option.exists ~f:(fun attributes -> attributes.ProcAttributes.is_cpp_virtual)


  (** The class whose destructor and deallocation function deleting [deleted_addr] of static type
      [typ] runs: the dynamic type when it is known and the destructor of the static type is
      virtual, so that the final overrider of the destructor and the deallocation function of the
      same class run together, else the static type. *)
  let class_of_deleted_object tenv deleted_addr (typ : Typ.t) astate =
    match typ.desc with
    | Tptr ({desc= Tstruct static_class}, _) -> (
      match PulseArithmetic.get_dynamic_type deleted_addr astate with
      | Some {typ= {desc= Tstruct dynamic_class}}
        when (not (Typ.Name.equal dynamic_class static_class))
             && destructor_is_virtual tenv static_class ->
          Some dynamic_class
      | _ ->
          Some static_class )
    | _ ->
        None


  type class_deallocation = Global | Selected of Procname.t | Unsupported

  (** The deallocation function that deleting an object of class [class_name] runs, when the
      selection is unambiguous without knowing the alignment of the class: the nearest class that
      declares [operator delete] (with [~array]: [operator delete[]]), breadth-first as a class
      hides the functions of its bases, declares exactly one usual one and it takes only the
      pointer. A class may also declare forms with a size, an alignment or a destroying tag, which
      clang selects depending on the class: those selections are [Unsupported]. Placement forms,
      with a class parameter after the pointer, are never selected by a delete expression. *)
  let find_class_deallocation tenv ~array class_name =
    (* clang procnames spell the operator with an underscore *)
    let name = if array then "operator_delete[]" else "operator_delete" in
    let is_placement pname =
      match Procname.get_parameters pname with
      | _ :: rest ->
          List.exists rest ~f:(function
            | Procname.Parameter.ClangParameter (Some _) ->
                true
            | _ ->
                false )
      | [] ->
          false
    in
    let declared class_name =
      Tenv.lookup tenv class_name
      |> Option.value_map ~default:[] ~f:(fun (struct_ : Struct.t) ->
          List.filter_map struct_.methods ~f:(fun method_ ->
              let pname = Struct.name_of_tenv_method method_ in
              Option.some_if
                (String.equal (Procname.get_method pname) name && not (is_placement pname))
                pname ) )
    in
    let rec nearest visited = function
      | [] ->
          []
      | class_name :: rest when List.mem visited class_name ~equal:Typ.Name.equal ->
          nearest visited rest
      | class_name :: rest -> (
        match declared class_name with
        | [] ->
            let supers =
              Tenv.lookup tenv class_name
              |> Option.value_map ~default:[] ~f:(fun (struct_ : Struct.t) -> struct_.supers)
            in
            nearest (class_name :: visited) (rest @ supers)
        | found ->
            found )
    in
    match nearest [] [class_name] with
    | [] ->
        Global
    | [deallocation] -> (
      match Procname.get_parameters deallocation with
      | [Procname.Parameter.ClangParameter None] ->
          Selected deallocation
      | _ ->
          Unsupported )
    | _ :: _ :: _ ->
        Unsupported


  (** The clang plugin exports the mangled name of a function as the decimal FNV-1a hash of it (see
      [fnv64Hash] in facebook-clang-plugins), and procnames carry that. *)
  let clang_mangled_name s =
    String.fold s ~init:0xcbf29ce484222325L ~f:(fun hash c ->
        Stdlib.Int64.mul
          (Stdlib.Int64.logxor hash (Stdlib.Int64.of_int (Char.to_int c)))
          0x100000001b3L )
    |> Printf.sprintf "%Lu"


  (** A replacement of the global deallocation function that the program defines, the form with the
      size first, as a delete expression on a complete type selects it (Itanium mangling) *)
  let find_global_replacement ~array =
    let name =
      QualifiedCppName.of_qual_string (if array then "operator_delete[]" else "operator_delete")
    in
    let mangled_names = if array then ["_ZdaPvm"; "_ZdaPv"] else ["_ZdlPvm"; "_ZdlPv"] in
    List.find_map mangled_names ~f:(fun mangled ->
        let mangled = clang_mangled_name mangled in
        let pname = Procname.C Procname.C.(c name ~mangled Typ.NoTemplate) in
        Option.some_if
          (Option.exists (IRAttributes.load pname) ~f:(fun attributes ->
               attributes.ProcAttributes.is_defined ) )
          pname )


  (** After the destructor, what the deallocation function selected for deleting [deleted_arg] does:
      run it when it is known, approximate a selection that is not modelled by an unknown effect on
      the object (as a call to an unknown function would), and do nothing for the global function
      unless the program replaces it. [~global] for [::delete]. *)
  let call_class_deallocation ~array ~global ~class_name ({FuncArg.arg_payload} as deleted_arg) :
      model =
   fun ({analysis_data; dispatch_call_eval_args; path; location; ret} : model_data) astate
       non_disj ->
    let deleted_addr, deleted_hist = ValueOrigin.addr_hist arg_payload in
    let call deallocation =
      L.d_printfln "Deallocation function %a" Procname.pp deallocation ;
      let size_arg () =
        { FuncArg.arg_payload= ValueOrigin.unknown (AbstractValue.mk_fresh (), ValueHistory.epoch)
        ; typ= Typ.mk (Tint IULong)
        ; exp= Exp.Var (Ident.create_fresh Ident.kprimed) }
      in
      let args =
        if Int.equal (List.length (Procname.get_parameters deallocation)) 2 then
          [deleted_arg; size_arg ()]
        else [deleted_arg]
      in
      dispatch_call_eval_args analysis_data path ret (Exp.Const (Cfun deallocation)) args location
        CallFlags.default astate non_disj (Some deallocation)
    in
    let selection =
      if global then Global
      else
        Option.value_map class_name ~default:Global
          ~f:(find_class_deallocation analysis_data.tenv ~array)
    in
    match selection with
    | Selected deallocation ->
        call deallocation
    | Unsupported ->
        L.d_printfln "Deallocation function not modelled, unknown effect on the object" ;
        ( ok_continue (AbductiveDomain.apply_unknown_effect deleted_hist deleted_addr astate)
        , non_disj )
    | Global -> (
      match find_global_replacement ~array with
      | Some replacement ->
          call replacement
      | None ->
          (ok_continue astate, non_disj) )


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
      [PulseAbductiveDomain]'s [eval_edge]. *)
  let begin_cpp_lifetime_in_storage address astate =
    let seeds = Seq.return address in
    let storage =
      AbductiveDomain.reachable_addresses_from
        ~edge_filter:(function FieldAccess _ | ArrayAccess _ -> true | Dereference -> false)
        seeds astate `Post
    in
    AbstractValue.Set.fold
      (fun address astate -> AddressAttributes.begin_cpp_lifetime address astate)
      storage astate
    |> AddressAttributes.add_one address Attribute.CppLifetimeBegun


  let free_or_delete ?class_deallocation ?(storage_only = false) operation invalidation
      ({FuncArg.arg_payload= deleted_access_path} as deleted_arg) : model =
   fun ({path; location} as model_data) astate non_disj ->
    let ((deleted_addr, deleted_hist) as deleted_access) =
      ValueOrigin.addr_hist deleted_access_path
    in
    (* NOTE: freeing 0 is a no-op so we introduce a case split *)
    let astates_alloc, non_disj =
      let addrs_to_invalidate =
        AbductiveDomain.reachable_addresses_from
          ~edge_filter:(function FieldAccess _ | ArrayAccess _ -> true | Dereference -> false)
          (Seq.return deleted_addr) astate `Post
      in
      let ( let<**> ) x f = bind_sat_result non_disj x f in
      let<**> astate = PulseArithmetic.prune_positive deleted_addr astate in
      let<**> astate =
        Sat
          (PulseOperations.check_addr_access path
             ?must_be_valid_reason:(Option.some_if storage_only Invalidation.CppStorageOnly)
             NoAccess location deleted_access astate )
      in
      let astates, non_disj =
        match operation with
        | `Free ->
            (ok_continue astate, non_disj)
        | `Delete -> (
          match class_deallocation with
          | None ->
              call_destructor deleted_arg model_data astate non_disj
          | Some (form, global) ->
              let array = match form with `Array -> true | `Scalar -> false in
              let class_name =
                class_of_deleted_object model_data.analysis_data.tenv deleted_addr
                  deleted_arg.FuncArg.typ astate
              in
              let outcomes, non_disj =
                call_destructor ?class_name deleted_arg model_data astate non_disj
              in
              List.fold outcomes ~init:([], non_disj) ~f:(fun (prior, non_disj) outcome ->
                  let more, non_disj =
                    match outcome with
                    | Ok (ContinueProgram astate) ->
                        call_class_deallocation ~array ~global ~class_name deleted_arg model_data
                          astate non_disj
                    | Recoverable (ContinueProgram astate, errors) ->
                        let more, non_disj =
                          call_class_deallocation ~array ~global ~class_name deleted_arg model_data
                            astate non_disj
                        in
                        ( List.map more ~f:(fun state -> PulseResult.append_errors errors state)
                        , non_disj )
                    | _ ->
                        ([outcome], non_disj)
                  in
                  (prior @ more, non_disj) ) )
      in
      ( List.concat_map astates ~f:(fun exec_state_result ->
            let<*> exec_state = exec_state_result in
            match exec_state with
            | ContinueProgram astate ->
                AbstractValue.Set.fold
                  (fun addr astate ->
                    PulseOperations.invalidate path UntraceableAccess location invalidation
                      (addr, deleted_hist) astate )
                  addrs_to_invalidate astate
                |> ok_continue
            | ExceptionRaised _ | Stopped _ ->
                [Ok exec_state] )
      , non_disj )
    in
    let astate_zero =
      PulseArithmetic.prune_eq_zero deleted_addr astate
      >>|| ExecutionDomain.continue |> SatUnsat.to_list
    in
    (astate_zero @ astates_alloc, non_disj)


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

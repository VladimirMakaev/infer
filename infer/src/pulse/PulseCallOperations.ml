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

(* Per-process dedup set for the [Config.pulse_log_unknown_callees] log path
   below. Bounds volume so the flag can be left on by default without
   flooding the stats stream: at most one entry per unique callee per
   [infer] process.

   NOT thread-safe: [Procname.HashSet] uses a non-locking [Hashtbl]. Today
   Pulse runs sequentially within a process, so concurrent [add]/[mem] on
   this set is not exercised. If Pulse ever moves to in-process parallelism,
   wrap this in a [Mutex] (or switch to a thread-safe set) — without it the
   only failure mode is occasional duplicate log events, not a crash. *)
let logged_unknown_callees = Procname.HashSet.create 256

let call_observation_log_message ~reason ~callee_id ~callee_name ~summary_fields =
  let observation =
    `Assoc (("reason", `String reason) :: ("callee_id", `String callee_id) :: summary_fields)
    |> Yojson.Safe.to_string
  in
  F.asprintf "Unmodeled Function[Pulse] : %s\tcall_observation=%s" callee_name observation


let unknown_call_log_message ?(summary_fields = []) call =
  let summary_fields =
    match call with
    | CallEvent.SkippedKnownCall (proc, _) ->
        (* Keep the summary's spelling as well as the legacy template-free log prefix. *)
        ("callee_name", `String (Procname.to_string proc)) :: summary_fields
    | _ ->
        summary_fields
  in
  let reason, callee_id, callee_name =
    match call with
    | CallEvent.SkippedKnownCall (proc, cause) ->
        let reason =
          match cause with
          | NoSummary ->
              "NoSummary"
          | ArityMismatch ->
              "ArityMismatch"
          | SummaryNotApplicable ->
              "SummaryNotApplicable"
          | ForceContinue ->
              "ForceContinue"
        in
        (reason, Procname.to_unique_id proc, F.asprintf "%a" Procname.pp_without_templates proc)
    | CallEvent.SkippedUnknownCall exp ->
        ("Unknown", F.asprintf "expression:%a" Exp.pp exp, "<unresolved>")
    | _ ->
        ("Unknown", F.asprintf "%a" CallEvent.pp call, "<unknown>")
  in
  call_observation_log_message ~reason ~callee_id ~callee_name ~summary_fields


let fnptr_model_log_message model_proc =
  (* This identifies the placeholder model, not a resolved indirect-call target. *)
  call_observation_log_message ~reason:"FnPtrModel"
    ~callee_id:("model:" ^ Procname.to_unique_id model_proc)
    ~callee_name:(F.asprintf "%a" Procname.pp_without_templates model_proc)
    ~summary_fields:[]


let log_call_observation call_loc message =
  if Config.pulse_log_unknown_calls then
    StatsLogging.log_message_with_location ~label:"unmodeled_function_operation_pulse"
      ~loc:(F.asprintf "%a" Location.pp_file_pos call_loc)
      ~message:(Lazy.force message) ;
  Option.iter Config.pulse_log_unknown_calls_sampled ~f:(fun sample_rate ->
      StatsLogging.log_message_with_location_sampled
        ~label:(lazy "unmodeled_function_operation_pulse")
        ~loc:(lazy (F.asprintf "%a" Location.pp_file_pos call_loc))
        ~message ~sample_rate )


let log_fnptr_model call_loc model_proc =
  log_call_observation call_loc (lazy (fnptr_model_log_message model_proc))


let callable_destructor_classes =
  QualifiedCppName.Match.of_fuzzy_qual_names
    ["std::function"; "std::_Function_base"; "folly::Function"]


let is_ptr_to_const formal_typ_opt = Option.exists formal_typ_opt ~f:Typ.is_ptr_to_const

let add_returned_from_unknown callee_pname_opt ret_val actuals astate =
  if
    (Config.pulse_experimental_track_all_unknown_calls || not (List.is_empty actuals))
    && Option.value_map callee_pname_opt ~default:true ~f:(fun pname ->
        not (Procname.is_constructor pname) )
  then
    AbductiveDomain.AddressAttributes.add_one ret_val
      (ReturnedFromUnknown (List.map actuals ~f:(fun ((v, _), _) -> v)))
      astate
  else astate


let is_clang_variadic proc_name_opt =
  Option.bind ~f:IRAttributes.load proc_name_opt
  |> Option.exists ~f:(fun {ProcAttributes.is_clang_variadic} -> is_clang_variadic)


(** Split a variadic call's [actuals] into the ones matched against [formals] and the ones passed in
    [...].

    A procedure returning a value that does not fit in a register is given a return parameter, and
    that parameter is appended to [formals] while its address is appended to [actuals] -- so the
    arguments of [...] sit in between. Taking a prefix would hand the first of them to the return
    parameter, and an argument that happens to be the integer zero then reads as a null pointer;
    dropping a prefix would likewise count the return parameter's address as one of the [...]
    arguments and shift every one of them by a position.

    Both [trim_actuals_if_var_arg] and [bind_variadic_actuals] derive their answer from here, so
    they cannot disagree about where the [...] arguments are. *)
let split_variadic_actuals proc_name_opt ~formals ~actuals =
  let n_formals = List.length formals in
  let has_added_return_param =
    Option.exists (Option.bind ~f:IRAttributes.load proc_name_opt)
      ~f:(fun {ProcAttributes.has_added_return_param} -> has_added_return_param )
  in
  match List.last actuals with
  | Some return_param_actual when has_added_return_param && n_formals > 0 ->
      let without_return_param = List.drop_last actuals |> Option.value ~default:[] in
      ( List.take without_return_param (n_formals - 1) @ [return_param_actual]
      , List.drop without_return_param (n_formals - 1) )
  | _ ->
      (List.take actuals n_formals, List.drop actuals n_formals)


(** if the procedure has a variadic number of arguments, its known [formals] will be less than the
    [actuals] we get; the remaining arguments (the ones in [...]) are dropped here and passed
    separately by [bind_variadic_actuals] when a summary is applied *)
let trim_actuals_if_var_arg proc_name_opt ~formals ~actuals =
  if is_clang_variadic proc_name_opt then
    fst (split_variadic_actuals proc_name_opt ~formals ~actuals)
  else actuals


(** Bind the [n]th variadic actual of a call to a C variadic function to the global
    [PulseOperations.va_args_global n] read by the callee's [va_arg] (see [PulseModelsC]), so that
    applying the callee's summary connects its [va_arg] results to the actuals. The globals are
    bound in the post only and the returned previous bindings are restored by
    [unbind_variadic_actuals] after the call. Struct arguments are not supported. *)
let bind_variadic_actuals path location proc_name_opt ~formals ~actuals astate =
  if is_clang_variadic proc_name_opt then
    snd (split_variadic_actuals proc_name_opt ~formals ~actuals)
    |> List.foldi ~init:(astate, []) ~f:(fun n (astate, previous) (actual, typ) ->
        if Typ.is_struct typ then (astate, previous)
        else
          let var = Var.of_pvar (PulseOperations.va_args_global n) in
          let previous = (var, Stack.find_opt var astate) :: previous in
          let addr_hist = (AbstractValue.mk_fresh (), ValueHistory.epoch) in
          let astate =
            Stack.add var (ValueOrigin.OnStack {var; addr_hist}) astate
            |> Memory.add_edge path addr_hist Dereference actual location
          in
          (astate, previous) )
  else (astate, [])


let unbind_variadic_actuals previous astate =
  List.fold previous ~init:astate ~f:(fun astate (var, value_origin_opt) ->
      match value_origin_opt with
      | Some value_origin ->
          Stack.add var value_origin astate
      | None ->
          Stack.remove_vars [var] astate )


(** In order to apply summary specialisation, we call blocks or function pointers with the closure
    as the first argument, but when we want to call the actual code of the block or function, we
    need to remove the closure argument again. The extra actuals of variadic functions are dropped
    too. *)
let actuals_without_closure call_flags ~actuals =
  if call_flags.CallFlags.cf_is_objc_block then match actuals with _ :: rest -> rest | [] -> []
  else actuals


(** The actuals matched against a callee's formals: closure argument removed, then the extra actuals
    of a variadic function dropped. [apply_callee] cannot use this directly -- upstream #2078 binds
    those extra actuals to globals, so it needs the closure-stripped list BEFORE trimming -- but
    callers that only need the final list, such as [is_arity_mismatch_with_c_definition], do. *)
let actuals_for_formals call_flags callee_pname ~formals ~actuals =
  trim_actuals_if_var_arg (Some callee_pname) ~formals
    ~actuals:(actuals_without_closure call_flags ~actuals)


(** C functions are identified by their name only, so a call can resolve to a definition whose
    formals do not match the actuals, e.g. a definition from another program analyzed together with
    the caller, or one called through an unprototyped declaration or a function pointer cast. None
    of the pre/posts of such a definition can be applied. *)
let is_arity_mismatch_with_c_definition call_flags callee_pname ~actuals =
  Procname.is_c callee_pname
  && Option.exists (IRAttributes.load callee_pname) ~f:(fun {ProcAttributes.formals} ->
      let actuals = actuals_for_formals call_flags callee_pname ~formals ~actuals in
      not (Int.equal (List.length formals) (List.length actuals)) )


let is_const_version pname_method (other_method : Struct.tenv_method) =
  String.equal pname_method (Procname.get_method other_method.name)
  && Option.exists (IRAttributes.load other_method.name) ~f:(fun attr ->
      attr.ProcAttributes.is_cpp_const_member_fun )


let is_const_version_available tenv pname =
  Procname.get_class_type_name pname
  |> Option.exists ~f:(fun name ->
      Tenv.lookup tenv name
      |> Option.exists ~f:(fun Struct.{methods} ->
          let pname_method = Procname.get_method pname in
          List.exists ~f:(is_const_version pname_method) methods ) )


(** Classes whose BY-VALUE parameter is an ownership transfer by the type system alone: the callee's
    parameter object owns what it holds and is destroyed with the callee's frame, so whatever the
    callee does -- including nothing at all -- the caller is no longer the owner. This is a
    statement about the parameter's type, not about the callee's behaviour, which is why it holds
    for a callee with no body. [std::shared_ptr] belongs to the same family but its Pulse model
    already releases the caller, so listing it here would change nothing. *)
let transfers_ownership_by_value = QualifiedCppName.Match.of_fuzzy_qual_names ["std::unique_ptr"]

(** Is the formal at [index] an owning class taken BY VALUE?

    The formal TYPE alone cannot say: the frontend gives a by-value [std::unique_ptr<T>] parameter
    the type [std::unique_ptr<T>&], exactly like an lvalue reference parameter. [reference_formals]
    is the frontend's own record of which formals really are references, so index membership settles
    it -- the same discriminator [PulseModelsSmartPointers] already uses for by-value constructor
    parameters. Requiring [Pk_lvalue_reference] on top of that keeps out the two shapes that are
    pointers to a [unique_ptr] rather than one taken by value: a [unique_ptr<T>*] parameter, and the
    [this] of a [unique_ptr] method, both [Pk_pointer]. An rvalue reference is [Pk_rvalue_reference]
    and is excluded by the same test: the caller keeps the object and destroys it. Without the
    callee's attributes we cannot tell, and say no. *)
let is_by_value_owning_formal callee_attrs index formal_typ_opt =
  Option.exists formal_typ_opt ~f:(fun (typ : Typ.t) ->
      match typ.desc with
      | Tptr ({desc= Tstruct (CppClass {name})}, Pk_lvalue_reference) ->
          QualifiedCppName.Match.match_qualifiers transfers_ownership_by_value name
      | _ ->
          false )
  && Option.exists callee_attrs ~f:(fun (attrs : ProcAttributes.t) ->
      not (List.mem attrs.ProcAttributes.reference_formals index ~equal:Int.equal) )


let matches_iter =
  QualifiedCppName.Match.of_fuzzy_qual_names
    [ "std::__detail::_Node_iterator"
    ; "std::__wrap_iter"
    ; "std::_Rb_tree_iterator"
    ; "std::back_insert_iterator"
    ; "std::front_insert_iterator"
    ; "std::insert_iterator"
    ; "__gnu_cxx::__normal_iterator" ]


module GlobalForStats = struct
  type t = {node_is_not_stuck: bool; one_call_is_stuck: bool}

  let empty = {node_is_not_stuck= false; one_call_is_stuck= false}

  let global = AnalysisGlobalState.make_dls ~init:(fun () -> empty)

  let init_before_call () =
    Utils.with_dls global ~f:(fun global -> {global with node_is_not_stuck= false})


  let is_node_not_stuck () = (DLS.get global).node_is_not_stuck

  let node_is_not_stuck () =
    Utils.with_dls global ~f:(fun global -> {global with node_is_not_stuck= true})


  let is_one_call_stuck () = (DLS.get global).one_call_is_stuck

  let one_call_is_stuck () =
    Utils.with_dls global ~f:(fun global -> {global with one_call_is_stuck= true})
end

let print_arity_mismatch_message ?(extra_call_prefix = "") callee_pname_opt ~formals ~actuals =
  let formals_n = List.length formals in
  let actuals_n = List.length actuals in
  let pp_args pp_val fmt args =
    Pp.seq ~sep:"," (Pp.pair ~fst:pp_val ~snd:(Typ.pp_full Pp.text)) fmt args
  in
  let message =
    F.asprintf
      "Arities mismatch in%s call to %a, something bogus is going on.@\n\
      \  %d formals: %a@\n\
      \  %d actuals: %a@\n"
      extra_call_prefix (Pp.option Procname.pp_verbose) callee_pname_opt formals_n
      (pp_args (Pvar.pp Pp.text))
      formals actuals_n
      (pp_args (fun fmt (v, _hist) -> AbstractValue.pp fmt v))
      actuals
  in
  L.debug Analysis Medium "%s" message ;
  L.d_printfln "%s" message ;
  ()


let unknown_call tenv ({PathContext.timestamp} as path) call_loc (reason : CallEvent.t)
    ?(force_pure = false) callee_pname_opt ~ret ~actuals ~formals_opt astate0 =
  let hist =
    let actuals_hists = List.map actuals ~f:(fun ((_, hist), _) -> hist) in
    ValueHistory.unknown_call reason actuals_hists call_loc timestamp
  in
  let ret_val = AbstractValue.mk_fresh () in
  (* record the [ReturnedFromUnknown] attribute from ret_v -> actuals for checking for modifications to copies *)
  let astate = add_returned_from_unknown callee_pname_opt ret_val actuals astate0 in
  let astate = PulseOperations.write_id (fst ret) (ret_val, hist) astate in
  let astate = Decompiler.add_call_source ret_val reason actuals astate in
  let astate = AbductiveDomain.declare_unknown_values astate in
  let astate =
    (* a closure that unknown code may have kept may be called by this unknown call, unless it only
       creates or destroys an object *)
    let held, astate =
      if
        Option.exists callee_pname_opt ~f:(fun pname ->
            Procname.is_constructor pname || Procname.is_destructor pname )
      then ([], astate)
      else AbductiveDomain.take_held_closures astate
    in
    List.fold held ~init:astate ~f:(fun astate {PulseClosureInvocation.closure} ->
        AbductiveDomain.add_pending_closure_invocation
          { PulseClosureInvocation.kind=
              Later {closure; aliases= List.map actuals ~f:(fun ((v, _), _) -> v)}
          ; call= reason
          ; location= call_loc
          ; hist
          ; depth= 0
          ; modified= [] }
          astate )
  in
  (* set to [false] if we think the procedure called does not behave "purely", i.e. return the same
     value for the same inputs *)
  let is_pure = ref true in
  let callee_attrs = lazy (Option.bind callee_pname_opt ~f:IRAttributes.load) in
  let should_havoc ~index actual_typ formal_typ_opt =
    match actual_typ.Typ.desc with
    | _ when not Config.pulse_havoc_arguments ->
        `DoNotHavoc
    | _ when Language.curr_language_is Erlang ->
        `DoNotHavoc
    | Tstruct (CppClass {name})
    | Tptr ({desc= Tstruct (CppClass {name})}, _)
    (* Sometimes the iterator is given to the next function as a reference. *)
      when QualifiedCppName.Match.match_qualifiers matches_iter name ->
        `ShouldHavoc
    | Tptr _ when Language.curr_language_is CIL ->
        `DoNotHavoc
    | Tptr _ when not (is_ptr_to_const formal_typ_opt) ->
        AbductiveDomain.should_havoc_if_unknown ()
    (* Everything below was [`DoNotHavoc] and stays un-havoc'd; the only thing that changes is who
       is left owning what the argument reaches. *)
    | (Tstruct (CppClass _) | Tptr ({desc= Tstruct (CppClass _)}, _))
      when is_by_value_owning_formal (Lazy.force callee_attrs) index formal_typ_opt ->
        `ShouldTransferOwnership
    | _ ->
        `DoNotHavoc
  in
  let pre_values =
    lazy
      (let roots =
         AbductiveDomain.Stack.fold ~pre_or_post:`Pre
           (fun _ vo roots -> Seq.cons (ValueOrigin.value vo) roots)
           astate0 Seq.empty
       in
       AbductiveDomain.reachable_addresses_from roots astate0 `Pre )
  in
  let is_clang = Language.curr_language_is Clang in
  let is_pre v = AbstractValue.Set.mem v (Lazy.force pre_values) in
  (* the C++ lambda closures that the argument reaches, created or copied by this procedure: the
     unknown callee can only call them, copy them or destroy them, so their captures are left out of
     the effect of the call here. Once the instruction is executed, one execution gets the effect of
     calling them and another one, where they are not called yet, the effect left out here (see
     [evaluate_pending_closure_invocations]). A closure of the callers is reached again by them. *)
  let closures_of actual =
    if is_clang && Config.pulse_havoc_arguments then
      PulseOperations.Closures.reachable_closures tenv astate0 ~is_pre actual
    else []
  in
  let shallow_copies = lazy (AbductiveDomain.shallow_closure_copies astate0) in
  let is_pre_edge src access dest =
    AbductiveDomain.Memory.exists_edge ~pre_or_post:`Pre src astate0
      ~f:(fun (access', (dest', _)) ->
        Access.equal access access' && AbstractValue.equal dest dest' )
  in
  (* callers apply the unknown effect of [actual] before the callee's writes, so they do not reach
     what the callee linked to [actual]: tag the values of the pre at the end of edges missing from
     the pre; callers reach the rest from [actual] and these values *)
  let tags_of_edges ~reachable_in_pre srcs =
    AbstractValue.Set.fold
      (fun src tags ->
        AbductiveDomain.Memory.fold_edges src astate0 ~init:tags ~f:(fun tags (access, (dest, _)) ->
            if
              AbstractValue.Set.mem dest reachable_in_pre
              || (not (is_pre dest))
              || is_pre_edge src access dest
            then tags
            else dest :: tags ) )
      srcs []
  in
  (* what the call does to the memory that [actual] reaches only through the closure at [target],
     when the closure is not called: the effect it has on the rest of [actual] *)
  let usual_effect ~mode ~reachable_from_arg ~reachable_in_pre ~written_to target =
    match mode with
    | `NoEffect ->
        PulseClosureInvocation.no_usual_effect
    | (`Havoc | `TransferOwnership) as mode ->
        let region =
          AbstractValue.Set.diff
            (AbductiveDomain.reachable_addresses_from ~stop_at:(Lazy.force shallow_copies)
               (Seq.return target) astate0 `Post )
            reachable_from_arg
        in
        let edges =
          AbstractValue.Set.fold
            (fun addr edges ->
              AbductiveDomain.Memory.fold_edges addr astate0 ~init:edges
                ~f:(fun edges (access, (dest, _)) -> (addr, access, dest) :: edges ) )
            region []
        in
        let tags =
          match mode with
          | `Havoc ->
              tags_of_edges ~reachable_in_pre:(Lazy.force reachable_in_pre) region
          | `TransferOwnership ->
              []
        in
        let written_to = match mode with `Havoc -> written_to | `TransferOwnership -> None in
        { PulseClosureInvocation.mode
        ; region= AbstractValue.Set.elements region
        ; edges
        ; tags
        ; written_to }
  in
  let is_callable_type (typ : Typ.t) =
    PulseOperations.Closures.is_function_type typ
    ||
    match typ.desc with
    | Tstruct name | Tptr ({desc= Tstruct name}, _) ->
        PulseOperations.Closures.is_lambda_class tenv name
    | _ ->
        false
  in
  (* destroying a [std::function] or a lambda's closure destroys the captures; it never calls the
     closure *)
  let destroys_closure ~index actual =
    let open IOption.Let_syntax in
    let* () = Option.some_if (Int.equal index 0 && is_clang) () in
    let* pname = callee_pname_opt in
    let* class_name = Procname.get_class_type_name pname in
    let* () =
      Option.some_if
        ( Procname.is_destructor pname
        && ( PulseOperations.Closures.is_function_class class_name
           || PulseOperations.Closures.is_lambda_class tenv class_name ) )
        ()
    in
    let* target, _ = AbductiveDomain.Memory.find_edge_opt actual Dereference astate0 in
    let* () =
      (* given to unknown code before without computing what calling it does: as before *)
      Option.some_if
        ( AddressAttributes.find_opt `Post target astate0
        |> Option.bind ~f:Attributes.get_unknown_effect
        |> Option.is_none )
        ()
    in
    let* closure = PulseOperations.Closures.closure_of tenv astate0 target in
    (* unknown code that got the closure may hold a copy of it: the destructor keeps its usual
       effect *)
    let+ () =
      Option.some_if (not (AbductiveDomain.is_closure_given_to_unknown_code astate0 closure)) ()
    in
    target
  in
  let havoc_actual_if_ptr ~index ((actual, _), actual_typ) formal_opt astate =
    let closures = lazy (closures_of actual) in
    let stop_at = lazy (AbstractValue.Set.of_list (Lazy.force closures)) in
    let reachable_from_arg =
      lazy
        (AbductiveDomain.reachable_addresses_from ~stop_at:(Lazy.force stop_at) (Seq.return actual)
           astate0 `Post )
    in
    let fold_on_reachable_from_arg astate f =
      AbstractValue.Set.fold f (Lazy.force reachable_from_arg) astate
    in
    let reachable_in_pre =
      lazy (AbductiveDomain.reachable_addresses_from (Seq.return actual) astate0 `Pre)
    in
    (* We should not havoc when the corresponding formal is a pointer to const *)
    let how = should_havoc ~index actual_typ (Option.map ~f:snd formal_opt) in
    let adds_written_to =
      lazy
        ( (not
             (Option.exists callee_pname_opt ~f:(fun p ->
                  Procname.is_constructor p
                  || Option.exists (IRAttributes.load p) ~f:(fun attrs ->
                      attrs.ProcAttributes.is_cpp_copy_assignment )
                  || Procname.is_destructor p ) ) )
        && not
             ( Option.exists formal_opt ~f:(fun (formal, _) -> Pvar.is_this formal)
             && Option.exists callee_pname_opt ~f:(is_const_version_available tenv) ) )
    in
    let invoke_later mode astate =
      let written_to = if Lazy.force adds_written_to then Some timestamp else None in
      let aliases =
        List.filter_map actuals ~f:(fun ((v, _), _) ->
            Option.some_if (not (AbstractValue.equal v actual)) v )
      in
      List.fold (Lazy.force closures) ~init:astate ~f:(fun astate target ->
          let usual =
            usual_effect ~mode ~reachable_from_arg:(Lazy.force reachable_from_arg) ~reachable_in_pre
              ~written_to target
          in
          AbductiveDomain.add_pending_closure_invocation
            { PulseClosureInvocation.kind= Invoke {target; usual; aliases= Some aliases}
            ; call= reason
            ; location= call_loc
            ; hist
            ; depth= 0
            ; modified= [] }
            astate )
    in
    match how with
    | `ShouldHavoc when Option.is_some (destroys_closure ~index actual) ->
        is_pure := false ;
        let target = Option.value_exn (destroys_closure ~index actual) in
        Stats.incr_pulse_closure_destructions () ;
        let astate = PulseOperations.Closures.destroy_captures tenv hist target astate in
        AbductiveDomain.Memory.add_edge path (actual, hist) Dereference
          (AbstractValue.mk_fresh (), hist)
          call_loc astate
    | `ShouldTransferOwnership ->
        (* The callee is left owning everything the argument reaches, so this procedure no longer
           has to release it. Nothing else changes: the values are not havoc'd and no [WrittenTo]
           is recorded, because taking ownership of a pointer is not writing through it -- that
           distinction is the whole reason this is not [`ShouldHavoc]. *)
        fold_on_reachable_from_arg astate AddressAttributes.remove_allocation_attr
        |> AddressAttributes.add_all actual
             (Attributes.singleton (OwnershipTransferred (reason, hist)))
        |> if is_callable_type actual_typ then invoke_later `TransferOwnership else Fn.id
    | `ShouldHavoc ->
        is_pure := false ;
        (* this will deallocate anything reachable from the [actual] and havoc the values pointed to
           by [actual] *)
        let astate =
          List.fold
            (tags_of_edges ~reachable_in_pre:(Lazy.force reachable_in_pre)
               (Lazy.force reachable_from_arg) )
            ~init:astate
            ~f:(fun astate dest ->
              AddressAttributes.add_all dest
                (Attributes.singleton (UnknownEffect (reason, hist)))
                astate )
        in
        let astate =
          AbductiveDomain.apply_unknown_effect ~stop_at:(Lazy.force stop_at) hist actual astate
          (* record the [UnknownEffect] attribute so callers of the current procedure can apply the
             above effects too in calling contexts where more is reachable from [actual] than here *)
          |> AddressAttributes.add_all actual (Attributes.singleton (UnknownEffect (reason, hist)))
          |> invoke_later `Havoc
        in
        if not (Lazy.force adds_written_to) then astate
        else
          (* record the [WrittenTo] attribute for all reachable values
             starting from actual argument so that we don't assume
             that they are not modified in the unnecessary copy analysis. *)
          let call_trace = Trace.Immediate {location= call_loc; history= hist} in
          let written_attrs = Attributes.singleton (WrittenTo (timestamp, call_trace)) in
          fold_on_reachable_from_arg astate (fun reachable_actual acc ->
              if Formula.is_known_non_pointer astate.AbductiveDomain.path_condition reachable_actual
              then
                (* not add [WrittenTo] for the non-pointer value, because primitive constant value
                   is immutable, i.e. cannot be modified. *)
                acc
              else AddressAttributes.add_all reachable_actual written_attrs acc )
    | `DoNotHavoc when is_callable_type actual_typ ->
        (* a callable given by reference to const can still be called *)
        invoke_later `NoEffect astate
    | `DoNotHavoc ->
        astate
    | `ShouldOnlyHavocResources ->
        let astate =
          AddressAttributes.add_all actual
            (Attributes.singleton (UnknownEffect (reason, hist)))
            astate
        in
        let some_resource_found, astate =
          fold_on_reachable_from_arg (false, astate)
            (fun reachable_actual (some_resource_found, astate) ->
              let some_resource_found =
                some_resource_found
                || AddressAttributes.get_allocation_attr reachable_actual astate
                   |> Option.exists ~f:(fun (attr, _) ->
                       Attribute.is_hack_resource attr || Attribute.is_python_resource attr )
              in
              (some_resource_found, AddressAttributes.remove_allocation_attr reachable_actual astate) )
        in
        if some_resource_found then Stats.incr_pulse_unknown_calls_on_hack_resource () ;
        astate
  in
  let add_skipped_proc astate =
    let** astate, f =
      match reason with
      | Call _ | Model _ | ModelName _ ->
          Sat (Ok (astate, None))
      | SkippedKnownCall (proc_name, _) ->
          Sat (Ok (astate, Some (PulseFormula.Procname proc_name)))
      | SkippedUnknownCall e ->
          let++ astate, (v, _) = PulseOperations.eval path Read call_loc e astate in
          (astate, Some (PulseFormula.Unknown v))
    in
    let++ astate =
      match f with
      | Some f when !is_pure || force_pure ->
          let ret_val =
            match (Option.bind formals_opt ~f:List.last, List.last actuals) with
            | Some (pvar, _), Some ((return_param_val, _), _)
              when Mangled.is_return_param (Pvar.get_name pvar) ->
                return_param_val
            | _ ->
                ret_val
          in
          PulseArithmetic.and_equal (AbstractValueOperand ret_val)
            (FunctionApplicationOperand
               {f; actuals= List.map ~f:(fun ((actual_val, _hist), _typ) -> actual_val) actuals} )
            astate
      | _ ->
          Sat (Ok astate)
    in
    match reason with
    | SkippedKnownCall (proc_name, _) ->
        AbductiveDomain.add_skipped_call proc_name
          (Trace.Immediate {location= call_loc; history= ValueHistory.epoch})
          astate
    | _ ->
        astate
  in
  let havoc_actuals_without_typ_info astate =
    List.foldi actuals ~init:astate ~f:(fun index astate actual_typ ->
        havoc_actual_if_ptr ~index actual_typ None astate )
  in
  let forget_file_descriptors_owned_by_result astate =
    (* an object returned by the callee may own the descriptors passed to it, as with
       [BIO_new_socket(fd, BIO_CLOSE)], unlike raw memory such as the result of [mmap] *)
    match (snd ret).Typ.desc with
    | Tptr ({desc= Tstruct _}, Pk_pointer) ->
        PulseOperations.forget_file_descriptors_passed_by_value
          (List.map actuals ~f:(fun ((value, _), typ) -> (value, typ)))
          astate
    | _ ->
        astate
  in
  let forget_file_descriptors_owned_by_constructor astate =
    let has_user_declared_destructor =
      Option.bind callee_pname_opt ~f:(fun pname ->
          if Procname.is_constructor pname then Procname.get_class_type_name pname else None )
      |> Option.bind ~f:(Tenv.find_cpp_destructor tenv)
      |> Option.bind ~f:IRAttributes.load
      |> Option.exists ~f:(fun attrs -> not attrs.ProcAttributes.is_cpp_implicit)
    in
    if Config.pulse_havoc_arguments && has_user_declared_destructor then
      (* An unknown constructor may adopt an fd when its class declares a destructor. Restrict
         this assumption to file descriptors: an integer can also carry a cast memory address.
         Known constructor bodies and ordinary unknown consumers keep their usual effects. *)
      List.foldi actuals ~init:astate ~f:(fun index astate ((value, _), actual_typ) ->
          (* Models can dereference a forwarding reference while retaining its original type.
             The constructor's formal then identifies the by-value integral argument. *)
          let typ =
            Option.bind (Lazy.force callee_attrs) ~f:(fun attrs ->
                List.nth attrs.ProcAttributes.formals index )
            |> Option.value_map ~default:actual_typ ~f:(fun (_, typ, _) -> typ)
          in
          if Typ.is_int typ then
            PulseOperations.forget_file_descriptors_passed_by_value [(value, typ)] astate
            |> AddressAttributes.add_one value (FileDescriptorOwnershipTransferred (reason, hist))
          else astate )
    else astate
  in
  let forget_file_descriptors_owned_by_callee astate =
    let owns_fd (_, formal_typ, annot) =
      (not (Typ.is_pointer formal_typ))
      && Annotations.ia_has_annotation_with annot (fun {Annot.class_name} ->
          String.equal class_name Annotations.takes_fd_ownership )
    in
    (* Consult explicit contracts only when the callee body cannot be analyzed. The return value
       and all ordinary unknown-call effects are still modeled above. *)
    Option.bind callee_pname_opt ~f:IRAttributes.load
    |> Option.value_map ~default:astate ~f:(fun attrs ->
        if not (List.exists attrs.ProcAttributes.formals ~f:owns_fd) then astate
        else
          List.filter_mapi actuals ~f:(fun index ((value, _), typ) ->
              Option.bind (List.nth attrs.ProcAttributes.formals index) ~f:(fun formal ->
                  Option.some_if (owns_fd formal) (value, typ) ) )
          |> fun args -> PulseOperations.forget_file_descriptors_passed_by_value args astate )
  in
  L.d_printfln ~color:Orange "skipping unknown procedure %a" (Pp.option Procname.pp)
    callee_pname_opt ;
  let++ astate =
    ( match (actuals, formals_opt) with
      | actual_typ :: _, _ when Option.exists callee_pname_opt ~f:Procname.is_constructor ->
          (* when the callee is an unknown constructor, havoc the first arg (the constructed object)
         only *)
          let formal_opt = Option.bind formals_opt ~f:List.hd in
          havoc_actual_if_ptr ~index:0 actual_typ formal_opt astate
      | _, None ->
          havoc_actuals_without_typ_info astate
      | _, Some formals -> (
          let actuals = trim_actuals_if_var_arg callee_pname_opt ~actuals ~formals in
          match
            List.fold2 actuals formals ~init:(0, astate)
              ~f:(fun (index, astate) actual_typ formal ->
                (index + 1, havoc_actual_if_ptr ~index actual_typ (Some formal) astate) )
          with
          | Unequal_lengths ->
              print_arity_mismatch_message callee_pname_opt ~formals ~actuals ;
              havoc_actuals_without_typ_info astate
          | Ok (_, result) ->
              result ) )
    |> forget_file_descriptors_owned_by_result |> forget_file_descriptors_owned_by_constructor
    |> forget_file_descriptors_owned_by_callee |> add_skipped_proc
  in
  ( match reason with
  | SkippedUnknownCall _ ->
      log_call_observation call_loc (lazy (unknown_call_log_message reason))
  | _ ->
      () ) ;
  astate


type implicit_copy = {class_name: Typ.Name.t; is_trivial: bool}

let is_copy_or_move_assignment pname = String.equal (Procname.get_method pname) "operator="

(** the class of the implicit copy or move constructor or assignment [callee_pname], which copies
    the fields of the object one by one, uninitialized fields included *)
let get_implicit_copy tenv callee_pname (attrs : ProcAttributes.t) =
  if
    attrs.is_cpp_implicit
    && ( attrs.is_cpp_copy_ctor || attrs.is_cpp_move_ctor || attrs.is_cpp_copy_assignment
       || is_copy_or_move_assignment callee_pname )
  then
    Procname.get_class_type_name callee_pname
    |> Option.map ~f:(fun class_name ->
        {class_name; is_trivial= Tenv.is_trivially_copyable tenv (Typ.mk_struct class_name)} )
  else None


(** whether the copy and move constructors (or assignments if [is_assignment]) of class [name] are
    implicit *)
let is_copied_implicitly tenv ~is_assignment name =
  Tenv.is_trivially_copyable tenv (Typ.mk_struct name)
  ||
  let is_user_written_copy_or_move pname =
    (if is_assignment then is_copy_or_move_assignment pname else Procname.is_constructor pname)
    &&
    match IRAttributes.load pname with
    | None ->
        not (List.is_empty (Procname.get_parameters pname))
    | Some attrs ->
        (not attrs.is_cpp_implicit)
        && (is_assignment || attrs.is_cpp_copy_ctor || attrs.is_cpp_move_ctor)
  in
  Option.exists (Tenv.lookup tenv name) ~f:(fun {Struct.methods} ->
      not
        (List.exists methods ~f:(fun method_ ->
             is_user_written_copy_or_move (Struct.name_of_tenv_method method_) ) ) )


(** the fields of [dst] whose counterparts in [src] are uninitialized become uninitialized, for the
    fields copied by an implicit copy of class [class_name] and by the implicit copies of its fields
    and base classes *)
let copy_uninitialized_fields tenv ~is_assignment class_name ~src ~dst astate =
  let rec visit class_name ~src ~dst astate =
    let astate =
      if is_assignment then AddressAttributes.forget_last_lookup_presence dst astate else astate
    in
    match Tenv.lookup tenv class_name with
    | None ->
        astate
    | Some {fields; supers} ->
        let astate =
          List.fold supers ~init:astate ~f:(fun astate super ->
              if is_copied_implicitly tenv ~is_assignment super then visit super ~src ~dst astate
              else astate )
        in
        List.fold fields ~init:astate ~f:(fun astate {Struct.name= fieldname; typ} ->
            let access = Access.FieldAccess fieldname in
            match
              ( AbductiveDomain.Memory.find_edge_opt src access astate
              , AbductiveDomain.Memory.find_edge_opt dst access astate )
            with
            | Some (src_field, _), Some (dst_field, _)
              when Typ.Name.equal (Fieldname.get_class_name fieldname) class_name -> (
              match typ.Typ.desc with
              | Tstruct field_class ->
                  if is_copied_implicitly tenv ~is_assignment field_class then
                    visit field_class ~src:src_field ~dst:dst_field astate
                  else astate
              | _ ->
                  AddressAttributes.find_opt `Post src_field astate
                  |> Option.bind ~f:Attributes.get_uninitialized
                  |> Option.value_map ~default:astate ~f:(fun typ ->
                      AddressAttributes.uninitialize dst_field typ astate ) )
            | _ ->
                astate )
  in
  visit class_name ~src ~dst astate


let apply_callee ({InterproceduralAnalysis.tenv; proc_desc} as analysis_data)
    ({PathContext.timestamp} as path) callee_proc_name call_loc call_flags callee_exec_state
    ~(ret : Ident.t * Typ.t) ~captured_formals ~captured_actuals ~formals ~actuals
    ~(tb_arg_exps : Exp.t list) ~implicit_copy astate =
  let open ExecutionDomain in
  let caller_astate = astate in
  (* Keep the argument paths in the state before summary application, which can rename equal
     values while materializing other arguments. Only diagnostics need these expressions. *)
  let source_actuals =
    lazy
      (let actuals = actuals_without_closure call_flags ~actuals in
       let exps = actuals_without_closure call_flags ~actuals:tb_arg_exps in
       match List.zip actuals exps with
       | Unequal_lengths ->
           []
       | Ok actual_exps -> (
         match List.zip formals (List.take actual_exps (List.length formals)) with
         | Unequal_lengths ->
             []
         | Ok pairs ->
             List.map pairs ~f:(fun ((formal, _), ((addr_hist, _), exp)) ->
                 (formal, Decompiler.find_call_argument exp addr_hist caller_astate) ) ) )
  in
  let copy_to_caller_return_variable astate return_val_opt =
    (* Copies the return value of the callee into the return register of the caller.
        We use this function when the callee throws an exception.
        If the write_deref fails, or if the callee return value does not exist,
        we simply return the original abstract state unchanged. *)
    match return_val_opt with
    | Some return_val_hist ->
        let caller_return_var : Pvar.t = Procdesc.get_ret_var proc_desc in
        let (astate, caller_return_val_hist) : AbductiveDomain.t * (AbstractValue.t * ValueHistory.t)
            =
          PulseOperations.eval_var path call_loc caller_return_var astate
        in
        let+ (astate : AbductiveDomain.t) =
          L.d_printfln "called copy to caller return ref=%a, obj=%a" AbstractValue.pp
            (fst caller_return_val_hist) AbstractValue.pp (fst return_val_hist) ;
          PulseOperations.write_deref path call_loc ~ref:caller_return_val_hist ~obj:return_val_hist
            astate
        in
        ExceptionRaised astate
    | None ->
        Ok (ExceptionRaised astate)
  in
  let map_call_result callee_summary ~f =
    let callee_summary =
      (* the reads of the fields of the source object are copies, not uses, of their values *)
      match (implicit_copy, formals) with
      | Some {is_trivial= true}, _ ->
          AbductiveDomain.Summary.remove_all_must_be_initialized callee_summary
      | Some {class_name}, _ :: (src_formal, _) :: _ ->
          (* the copies of fields of class type and of base classes are calls that check their own
             reads *)
          AbductiveDomain.Summary.remove_must_be_initialized_of_fields src_formal
            ~f:(fun fieldname -> Typ.Name.equal (Fieldname.get_class_name fieldname) class_name)
            callee_summary
      | _ ->
          callee_summary
    in
    (* Clean up the summary before application to improve taint traces. When the calee is a taint
         sink itself with kinds K, we remove all MustNotBeTainted attributes matching K. The reason is
         if the callee itself calls other functions that are taint sinks with kind in K, the trace
         will keep going from callee to callee as long as the tainted value flows through the call
         chain. This leads to very long and confusing traces.

       TODO(arr): ideally, we'd scrub the summary of the callee once when we create a summary in
       AbductiveDomain rather than on every application. Unfortunately, as is this creates a
       dependency cycle between modules and should be dealt with separately. *)
    let callee_summary =
      if Config.pulse_taint_short_traces then
        let kinds =
          PulseTaintItemMatcher.procedure_matching_kinds tenv callee_proc_name None
            TaintConfig.sink_procedure_matchers
        in
        AbductiveDomain.Summary.remove_all_must_not_be_tainted ~kinds callee_summary
      else callee_summary
    in
    let actuals = actuals_without_closure call_flags ~actuals in
    let astate, variadic_globals =
      bind_variadic_actuals path call_loc (Some callee_proc_name) ~formals ~actuals astate
    in
    let sat_unsat, contradiction =
      PulseInterproc.apply_summary analysis_data path ~callee_proc_name call_loc ~callee_summary
        ~source_actuals ~captured_formals ~captured_actuals ~formals
        ~actuals:(trim_actuals_if_var_arg (Some callee_proc_name) ~actuals ~formals)
        astate
    in
    let sat_unsat =
      let** post, return_val_opt, subst, hist_map = sat_unsat in
      let post = unbind_variadic_actuals variadic_globals post in
      let post =
        match (implicit_copy, actuals) with
        | Some {class_name}, ((dst, _), _) :: ((src, _), _) :: _ ->
            copy_uninitialized_fields tenv
              ~is_assignment:(is_copy_or_move_assignment callee_proc_name)
              class_name ~src ~dst post
        | _ ->
            post
      in
      let post =
        match return_val_opt with
        | Some return_val_hist -> (
            let indexed_return =
              match (snd ret).Typ.desc with
              | Tptr _ ->
                  let open IOption.Let_syntax in
                  let* (attrs : ProcAttributes.t) = IRAttributes.load callee_proc_name in
                  let* record_name, element_typ = attrs.ProcAttributes.cpp_scalar_indexed_return in
                  let+ base, _ = List.hd actuals in
                  (record_name, element_typ, base)
              | _ ->
                  None
            in
            match indexed_return with
            | Some (record_name, element_typ, base) ->
                PulseOperations.write_id_indexed_return ~proc_desc ~record_name ~element_typ ~base
                  (fst ret) return_val_hist post
            | None ->
                PulseOperations.write_id (fst ret) return_val_hist post )
        | None ->
            PulseOperations.havoc_id (fst ret)
              (ValueHistory.singleton
                 (Call
                    { f= Call callee_proc_name
                    ; location= call_loc
                    ; in_call= ValueHistory.epoch
                    ; timestamp } ) )
              post
      in
      f return_val_opt (subst, hist_map) post
    in
    (sat_unsat, contradiction)
  in
  match callee_exec_state with
  | ContinueProgram astate ->
      let callee_summary = astate in
      map_call_result astate ~f:(fun _return_val_opt (subst, _hist_map) astate ->
          let astate =
            if Config.is_checker_enabled TreeBorrows then
              PulseTreeBorrowsOperations.graft_call ~callee_summary ~callee_pname:callee_proc_name
                ~tb_arg_exps ~subst_map:subst ~ret_id:(fst ret) ~loc:call_loc ~caller:caller_astate
                astate
            else astate
          in
          Sat (Ok (ContinueProgram astate)) )
  | ExceptionRaised astate ->
      (* If the callee throws, then store the return value of the callee (the exception object)
         in the return variable of the caller (using [copy_to_caller_return_variable])
         ready to be accessed by the exception handler. *)
      map_call_result astate ~f:(fun return_val_opt _subst astate ->
          Sat (copy_to_caller_return_variable astate return_val_opt) )
  | Stopped exec ->
      let astate = ExecutionDomain.summary_of_stopped_execution exec in
      map_call_result astate ~f:(fun _return_val_opt (subst, hist_map) astate_post_call ->
          let** astate_summary =
            let open SatUnsat.Import in
            AbductiveDomain.Summary.of_post
              (Procdesc.get_attributes proc_desc)
              call_loc astate_post_call
            >>| AccessResult.ignore_leaks >>| AccessResult.of_abductive_summary_result
            >>| AccessResult.with_summary
          in
          match callee_exec_state with
          | ContinueProgram _ | ExceptionRaised _ ->
              assert false
          (* bypass the current errors to avoid compounding issues *)
          | Stopped (AbortProgram {diagnostic; trace_to_issue}) ->
              let trace_to_issue =
                Trace.add_call (Call callee_proc_name) call_loc hist_map
                  ~default_caller_history:ValueHistory.epoch trace_to_issue
              in
              Sat (Ok (Stopped (AbortProgram {astate= astate_summary; diagnostic; trace_to_issue})))
          | Stopped (ConditionalManifestIssue {report}) ->
              let diagnostic =
                match report.ExecutionDomain.diagnostic with
                | Diagnostic.AccessToInvalidAddress access ->
                    LatentIssue.AccessToInvalidAddress access
                    |> LatentIssue.add_call (Call callee_proc_name, call_loc) (subst, hist_map)
                         astate_post_call
                    |> LatentIssue.to_diagnostic
                | diagnostic ->
                    diagnostic
              in
              let trace_to_issue =
                Trace.add_call (Call callee_proc_name) call_loc hist_map
                  ~default_caller_history:ValueHistory.epoch report.trace_to_issue
              in
              Sat
                (Ok
                   (Stopped
                      (ConditionalManifestIssue
                         {astate= astate_summary; report= {report with diagnostic; trace_to_issue}}
                      ) ) )
          | Stopped (ExitProgram {exit}) ->
              (* keep the CALLEE's exit: the caller did not exit, its callee did, and the
                 location and kind of that exit are what a report about this path has to name.
                 The origins are the exception: they name values, and the callee's values are not
                 the caller's, so they are recomputed from the caller's own state. This is what
                 attributes a crash inside a check helper to the call that failed here. *)
              let exit =
                { exit with
                  ExecutionDomain.failure_origins= PulseFailureOrigins.pinned_null astate_post_call
                }
              in
              Sat (Ok (Stopped (ExitProgram {astate= astate_summary; exit})))
          | Stopped (LatentAbortProgram {latent_issue}) -> (
              let open SatUnsat.Import in
              let latent_issue =
                LatentIssue.add_call (Call callee_proc_name, call_loc) (subst, hist_map)
                  astate_post_call latent_issue
              in
              let diagnostic = LatentIssue.to_diagnostic latent_issue in
              match LatentIssue.should_report astate_summary diagnostic with
              | `DelayReport latent_issue ->
                  L.d_printfln ~color:Orange "issue is still latent, recording a LatentAbortProgram" ;
                  Sat (Ok (Stopped (LatentAbortProgram {astate= astate_summary; latent_issue})))
              | `ReportNow ->
                  L.d_printfln ~color:Red "issue is now manifest, emitting an error" ;
                  Sat
                    (AccessResult.of_error_f path
                       (WithSummary
                          (ReportableError {diagnostic; astate= astate_post_call}, astate_summary)
                       )
                       ~f:(fun _ ->
                         L.die InternalError
                           "LatentAbortProgram cannot be applied to non-fatal errors" ) ) )
          | Stopped (LatentSpecializedTypeIssue {specialized_type; trace}) ->
              let trace =
                Trace.ViaCall
                  { f= Call callee_proc_name
                  ; location= call_loc
                  ; history= ValueHistory.epoch
                  ; in_call= trace }
              in
              (* The decision to report or further propagate the issue is done
                 at summary creation time based on the current specialization *)
              Sat
                (Ok
                   (Stopped
                      (LatentSpecializedTypeIssue {astate= astate_summary; specialized_type; trace})
                   ) )
          | Stopped
              (LatentInvalidAccess
                 { address= address_callee
                 ; must_be_valid= callee_access_trace, must_be_valid_reason
                 ; calling_context } ) -> (
            match
              let open IOption.Let_syntax in
              let* addr = DecompilerExpr.abstract_value_of_expr address_callee in
              AbstractValue.Map.find_opt addr subst
            with
            | None ->
                (* the address became unreachable so the bug can never be reached; drop it *)
                let reason () =
                  F.asprintf
                    "%a seems no longer reachable, dropping the latent invalid access altogether"
                    DecompilerExpr.pp address_callee
                in
                Unsat {reason; source= __POS__}
            | Some (invalid_address, default_caller_history) -> (
                let access_trace =
                  Trace.add_call (Call callee_proc_name) call_loc hist_map ~default_caller_history
                    callee_access_trace
                in
                let calling_context =
                  (CallEvent.Call callee_proc_name, call_loc) :: calling_context
                in
                match
                  AbductiveDomain.find_post_cell_opt invalid_address astate_post_call
                  |> Option.bind ~f:(fun (_, attrs) -> Attributes.get_invalid attrs)
                with
                | None ->
                    (* still no proof that the address is invalid *)
                    let address_caller = Decompiler.find invalid_address astate_post_call in
                    L.d_printfln ~color:Orange
                      "%a in the callee is %a in the caller which is not known to be invalid, \
                       keeping the latent invalid access"
                      DecompilerExpr.pp address_callee DecompilerExpr.pp address_caller ;
                    Sat
                      (Ok
                         (Stopped
                            (LatentInvalidAccess
                               { astate= astate_summary
                               ; address= address_caller
                               ; must_be_valid= (access_trace, must_be_valid_reason)
                               ; calling_context } ) ) )
                | Some (invalidation, invalidation_trace) ->
                    let address_caller = Decompiler.find invalid_address astate_post_call in
                    L.d_printfln ~color:Red
                      "%a in the callee is %a in the caller which invalid, reporting the latent \
                       invalid access as manifest"
                      DecompilerExpr.pp address_callee DecompilerExpr.pp address_caller ;
                    Sat
                      (FatalError
                         ( WithSummary
                             ( ReportableError
                                 { diagnostic=
                                     AccessToInvalidAddress
                                       { calling_context
                                       ; invalid_address= address_caller
                                       ; invalidation
                                       ; invalidation_trace
                                       ; access_trace
                                       ; may_depend_on_an_unknown_value=
                                           AbductiveDomain.Summary.contains_unknown_values astate
                                       ; must_be_valid_reason }
                                 ; astate= astate_post_call }
                             , astate_summary )
                         , [] ) ) ) ) )


let tree_borrows_contradiction ~(formals : (Pvar.t * Typ.t) list) ~(tb_arg_exps : Exp.t list)
    ~call_loc ~exec_states_callee (astate_caller : AbductiveDomain.t) :
    PulseInterproc.contradiction option =
  if Config.is_checker_enabled TreeBorrows && not (List.is_empty tb_arg_exps) then
    match
      PulseTreeBorrowsOperations.compute_specialization ~formals ~loc:call_loc tb_arg_exps
        astate_caller
    with
    | None ->
        None
    | Some requested_spec ->
        let callee_entry_pre =
          List.find_map exec_states_callee ~f:(function ContinueProgram s -> Some s | _ -> None)
          |> Option.value_map ~default:Specialization.Pulse.TreeBorrows.bottom ~f:(fun s ->
              PulseTreeBorrows.entry_pre (AbductiveDomain.Summary.get_tree_borrows s) )
        in
        if
          PulseTreeBorrows.spec_fits ~caller_pre:requested_spec.Specialization.Pulse.tree_borrows
            ~callee_pre:callee_entry_pre
        then None
        else Some (PulseInterproc.tree_borrows_needed requested_spec)
  else None


let call_aux disjunct_limit ({InterproceduralAnalysis.tenv} as analysis_data) path call_loc
    callee_pname ret actuals call_kind call_flags (callee_proc_attrs : ProcAttributes.t)
    exec_states_callee non_disj_callee (astate_caller : AbductiveDomain.t) non_disj_caller
    ~(tb_arg_exps : Exp.t list) =
  let formals =
    List.map callee_proc_attrs.formals ~f:(fun (mangled, typ, _) ->
        (Pvar.mk mangled callee_pname, typ) )
  in
  let captured_formals = callee_proc_attrs.captured in
  let ( let<**> ) = bind_sat_result (non_disj_caller, None) in
  let<**> astate, captured_actuals =
    PulseOperations.get_captured_actuals callee_pname path call_loc call_kind ~captured_formals
      ~actuals astate_caller
  in
  let captured_formals =
    List.map captured_formals ~f:(fun {CapturedVar.pvar; typ} -> (pvar, typ))
  in
  let should_keep_at_most_one_disjunct =
    Option.exists Config.pulse_cut_to_one_path_procedures_pattern ~f:(fun regex ->
        Str.string_match regex (Procname.to_string callee_pname) 0 )
  in
  if should_keep_at_most_one_disjunct then
    L.d_printfln "Will keep at most one disjunct because %a is in block list" Procname.pp
      callee_pname ;
  (* we propagate transitive accesses from callee to caller using *)
  let skip_transitive_accesses = PulseTransitiveAccessChecker.should_skip_call tenv callee_pname in
  let implicit_copy = get_implicit_copy tenv callee_pname callee_proc_attrs in
  let non_disj =
    NonDisjDomain.apply_summary ~callee_pname ~call_loc ~skip_transitive_accesses non_disj_caller
      non_disj_callee
  in
  (* call {!AbductiveDomain.PrePost.apply} on each pre/post pair in the summary, and to the
     over-approximate pre/post if we are currently executing the over-approximate part of the
     current state *)
  let exec_states_callee =
    if path.PathContext.is_non_disj then
      match NonDisjDomain.Summary.get_pre_post non_disj_callee with
      | Bottom ->
          exec_states_callee
      | NonBottom astate_over_approx ->
          exec_states_callee @ [ContinueProgram astate_over_approx]
    else exec_states_callee
  in
  let exec_states_callee =
    (* a speculative execution of the callee only takes the room the others leave *)
    let is_speculative (exec_state : ExecutionDomain.summary) =
      match exec_state with
      | ContinueProgram summary | ExceptionRaised summary ->
          AbductiveDomain.is_speculative (summary :> AbductiveDomain.t)
      | Stopped stopped ->
          AbductiveDomain.is_speculative
            (ExecutionDomain.summary_of_stopped_execution stopped :> AbductiveDomain.t)
    in
    if List.exists exec_states_callee ~f:is_speculative then
      let speculative, others = List.partition_tf exec_states_callee ~f:is_speculative in
      others @ speculative
    else exec_states_callee
  in
  let posts, contradiction =
    List.fold ~init:([], None) exec_states_callee
      ~f:(fun (posts, contradiction) callee_exec_state ->
        if
          (not path.PathContext.is_non_disj)
          && ( Option.exists disjunct_limit ~f:(fun limit -> List.length posts >= limit)
             || (should_keep_at_most_one_disjunct && not (List.is_empty posts)) )
        then (
          L.d_printfln "disjunct limit reached, stop applying callee pre/posts" ;
          (posts, contradiction) )
        else (
          (* apply one pre/post spec, check for timeouts in-between each pre/post spec from the callee
              *)
          Timer.check_timeout () ;
          match
            apply_callee analysis_data path callee_pname call_loc call_flags callee_exec_state
              ~captured_formals ~captured_actuals ~formals ~actuals ~tb_arg_exps ~implicit_copy ~ret
              astate
          with
          | Unsat unsat_info, new_contradiction ->
              SatUnsat.log_unsat unsat_info ;
              (* couldn't apply pre/post pair *)
              (posts, PulseInterproc.merge_contradictions contradiction new_contradiction)
          | Sat post, new_contradiction ->
              (post :: posts, PulseInterproc.merge_contradictions contradiction new_contradiction) ) )
  in
  (* We always apply the non-disj part of the summary from the current state, even if it we are
     inside a disjunct and not the non-disj part of the current state. We then put the result
     directly into the non-disjunctive part of the state, which will be joined with the results from
     other disjuncts and whatever over-approximate state was already there. *)
  let non_disj =
    match NonDisjDomain.Summary.get_pre_post non_disj_callee with
    | NonBottom callee_astate_over_approx
      when not path.PathContext.is_non_disj (* already executed above in this case *) ->
        let (non_disj_caller : _ AbstractDomain.Types.bottom_lifted) =
          match
            apply_callee analysis_data path callee_pname call_loc call_flags
              (ContinueProgram callee_astate_over_approx) ~captured_formals ~captured_actuals
              ~formals ~actuals ~tb_arg_exps ~implicit_copy ~ret astate
          with
          | Sat (Ok (ContinueProgram post)), _new_contradiction ->
              NonBottom (post, path)
          | Sat (Recoverable (ContinueProgram post, _)), _new_contradiction ->
              (* TODO: report errors *)
              NonBottom (post, path)
          | Sat (FatalError _), _ ->
              (* TODO: report errors, recover after errors *)
              Bottom
          | _, _new_contradiction ->
              Bottom
        in
        NonDisjDomain.join_to_astate non_disj_caller non_disj
    | _ ->
        non_disj
  in
  let contradiction =
    match contradiction with
    | None when Config.is_checker_enabled TreeBorrows ->
        tree_borrows_contradiction ~formals ~tb_arg_exps ~call_loc ~exec_states_callee astate_caller
    | _ ->
        contradiction
  in
  (posts, (non_disj, contradiction))


(** the posts of an unknown call to a declared-only C function or C++ method according to the
    nullability of its returned pointer; the null case is invalidated like the null values of models
    so that dereferencing it is reported *)
let apply_return_nullability_annotation path call_loc callee_pname ~ret astate =
  let unknown_post = [Ok (ContinueProgram astate)] in
  if
    Config.pulse_nullability_annotations && Language.curr_language_is Clang
    && (Procname.is_c callee_pname || Procname.is_cpp_method callee_pname)
  then
    match (IRAttributes.load callee_pname, PulseOperations.read_id (fst ret) astate) with
    | Some {ProcAttributes.is_defined= false; ret_type; ret_annots}, Some (ret_val, _)
      when Typ.is_pointer ret_type ->
        if Annotations.ia_is_nullable ret_annots then
          let hist =
            ValueHistory.singleton
              (Call
                 { f=
                     Model
                       (F.asprintf "%a (null case of _Nullable return)" Procname.pp callee_pname)
                 ; location= call_loc
                 ; in_call= ValueHistory.epoch
                 ; timestamp= path.PathContext.timestamp } )
          in
          let null =
            let astate = PulseOperations.write_id (fst ret) (ret_val, hist) astate in
            let<++> astate = PulseArithmetic.and_eq_int ret_val IntLit.zero astate in
            PulseOperations.invalidate path
              (StackAddress (Var.of_id (fst ret), hist))
              call_loc (ConstantDereference IntLit.zero) (ret_val, hist) astate
          in
          unknown_post @ null
        else if Annotations.ia_is_nonnull ret_annots then
          let<++> astate = PulseArithmetic.and_positive ret_val astate in
          astate
        else unknown_post
    | _ ->
        unknown_post
  else unknown_post


(** The clang frontend records the parameters of C functions and C++ methods that must not be null
    as [Nonnull] or [NonnullParameter] annotations. When the callee has no implementation these
    annotations are all we know about its requirements. *)
let check_nonnull_args_of_unknown_callee path call_loc callee_pname ~actuals astate =
  if
    Config.pulse_nullability_annotations && Language.curr_language_is Clang
    && Procname.is_clang callee_pname
    && not (Procname.is_objc_method callee_pname)
  then
    match IRAttributes.load callee_pname with
    | Some {ProcAttributes.formals; is_clang_variadic; is_defined= false} -> (
        let actuals =
          if is_clang_variadic then List.take actuals (List.length formals) else actuals
        in
        match List.zip formals actuals with
        | Ok formals_actuals ->
            PulseResult.list_foldi formals_actuals ~init:astate
              ~f:(fun index astate ((_, _, annot), (addr_hist, _)) ->
                if
                  Annotations.ia_is_nonnull annot
                  || Annotations.ia_ends_with annot Annotations.nonnull_parameter
                then
                  PulseOperations.check_non_null path call_loc (CallEvent.Call callee_pname)
                    (index + 1) addr_hist astate
                else Ok astate )
        | Unequal_lengths ->
            Ok astate )
    | _ ->
        Ok astate
  else Ok astate


let call_aux_unknown ?(summary_fields = []) ~cause limit
    ({InterproceduralAnalysis.tenv} as analysis_data) path call_loc callee_pname ~ret ~actuals
    ~formals_opt call_kind call_flags (astate : AbductiveDomain.t) non_disj_caller =
  PulseReport.note_unknown_actuals tenv actuals astate ;
  let arg_values = List.map actuals ~f:(fun ((value, _), _) -> value) in
  let ( let<**> ) = bind_sat_result (non_disj_caller, None) in
  let<**> astate_unknown =
    let=* astate =
      check_nonnull_args_of_unknown_callee path call_loc callee_pname ~actuals astate
    in
    PulseOperations.conservatively_initialize_args arg_values astate
    |> unknown_call tenv path call_loc
         (SkippedKnownCall (callee_pname, cause))
         (Some callee_pname) ~ret ~actuals ~formals_opt
  in
  if Config.pulse_log_unknown_calls then
    StatsLogging.log_message_with_location ~label:"unmodeled_function_operation_pulse"
      ~loc:(F.asprintf "%a" Location.pp_file_pos call_loc)
      ~message:(unknown_call_log_message ~summary_fields (SkippedKnownCall (callee_pname, cause))) ;
  if
    Config.pulse_log_unknown_callees
    && not (Procname.HashSet.mem logged_unknown_callees callee_pname)
  then (
    Procname.HashSet.add callee_pname logged_unknown_callees ;
    StatsLogging.log_message_with_location ~label:"unmodeled_callee_pulse"
      ~loc:(F.asprintf "%a" Location.pp_file_pos call_loc)
      ~message:
        (Format.asprintf "Unmodeled Callee[Pulse]: %a" Procname.pp_without_templates callee_pname) ) ;
  Option.iter Config.pulse_log_unknown_calls_sampled ~f:(fun sample_rate ->
      StatsLogging.log_message_with_location_sampled
        ~label:(lazy "unmodeled_function_operation_pulse")
        ~loc:(lazy (F.asprintf "%a" Location.pp_file_pos call_loc))
        ~message:
          (lazy (unknown_call_log_message ~summary_fields (SkippedKnownCall (callee_pname, cause))))
        ~sample_rate ) ;
  if Procname.is_objc_instance_method callee_pname then
    (* a special case for objc nil messaging *)
    let unknown_objc_nil_messaging astate_unknown proc_name proc_attrs =
      let result_unknown, non_disj =
        ( (let<++> astate_unknown =
             L.d_printfln "Appending positive self to state" ;
             PulseSummary.append_objc_actual_self_positive proc_name proc_attrs (List.hd actuals)
               astate_unknown
           in
           astate_unknown )
        , non_disj_caller )
      in
      L.d_printfln "@\nMaking and applying Objective-C nil messaging summary@\n" ;
      let result_unknown_nil, (non_disj_nil, contradiction) =
        PulseSummary.mk_objc_nil_messaging_summary tenv proc_attrs
        |> Option.value_map
             ~default:([], (NonDisjDomain.bottom, None))
             ~f:(fun nil_summary ->
               call_aux limit analysis_data path call_loc callee_pname ret actuals call_kind
                 call_flags proc_attrs [nil_summary] NonDisjDomain.Summary.bottom astate
                 non_disj_caller ~tb_arg_exps:[] )
      in
      ( result_unknown @ result_unknown_nil
      , (NonDisjDomain.join non_disj non_disj_nil, contradiction) )
    in
    IRAttributes.load callee_pname
    |> Option.value_map
         ~default:([Ok (ContinueProgram astate_unknown)], (non_disj_caller, None))
         ~f:(unknown_objc_nil_messaging astate_unknown callee_pname)
  else
    ( apply_return_nullability_annotation path call_loc callee_pname ~ret astate_unknown
    , (non_disj_caller, None) )


let add_need_dynamic_type_specialization needs execution_states =
  let update_astate astate =
    AbstractValue.Set.fold
      (fun addr astate -> AbductiveDomain.add_need_dynamic_type_specialization addr astate)
      needs astate
  in
  let update_summary summary =
    AbstractValue.Set.fold
      (fun addr summary -> AbductiveDomain.Summary.add_need_dynamic_type_specialization addr summary)
      needs summary
  in
  List.map execution_states
    ~f:
      (PulseResult.map ~f:(function
        | ExecutionDomain.ExceptionRaised astate ->
            ExceptionRaised (update_astate astate)
        | ContinueProgram astate ->
            ContinueProgram (update_astate astate)
        | Stopped exec ->
            Stopped
              ( match exec with
              | ExitProgram {astate= summary; exit} ->
                  ExitProgram {astate= update_summary summary; exit}
              | AbortProgram {astate= summary; diagnostic; trace_to_issue} ->
                  AbortProgram {astate= update_summary summary; diagnostic; trace_to_issue}
              | LatentAbortProgram latent_abort_program ->
                  let astate = update_summary latent_abort_program.astate in
                  LatentAbortProgram {latent_abort_program with astate}
              | LatentInvalidAccess latent_invalid_access ->
                  let astate = update_summary latent_invalid_access.astate in
                  LatentInvalidAccess {latent_invalid_access with astate}
              | LatentSpecializedTypeIssue latent_specialized_type_issue ->
                  let astate = update_summary latent_specialized_type_issue.astate in
                  LatentSpecializedTypeIssue {latent_specialized_type_issue with astate}
              | ConditionalManifestIssue conditional ->
                  ConditionalManifestIssue
                    {conditional with astate= update_summary conditional.astate} ) ))


let maybe_dynamic_type_specialization_is_needed already_specialized contradiction astate =
  let make_dynamic_type_specialization =
    (* we try to find a dynamic type name for each pvar in the [pvars] set in order to devirtualize all
       calls in the callee (and its own callees). If we do not find a dynamic type, we record the
       address in a set [need_specialization_from_caller] in order to propagate the need to the caller
       state *)
    let open IOption.Let_syntax in
    if Option.is_none contradiction then L.d_printfln "no dynamic type specialization needed" ;
    let* contradiction in
    let+ needed_heap_paths = PulseInterproc.is_dynamic_type_needed_contradiction contradiction in
    Specialization.HeapPath.Map.fold
      (fun heap_path addr (dyntypes_map, need_specialization_from_caller) ->
        let ( let** ) opt f =
          Option.value_map opt ~f
            ~default:(dyntypes_map, AbstractValue.Set.add addr need_specialization_from_caller)
        in
        let** dynamic_type_data = PulseArithmetic.get_dynamic_type addr astate in
        let** dynamic_type_name = Typ.name dynamic_type_data.Formula.typ in
        let dyntypes_map =
          if Specialization.HeapPath.Map.mem heap_path already_specialized then dyntypes_map
          else Specialization.HeapPath.Map.add heap_path dynamic_type_name dyntypes_map
        in
        (dyntypes_map, need_specialization_from_caller) )
      needed_heap_paths
      (Specialization.HeapPath.Map.empty, AbstractValue.Set.empty)
  in
  match make_dynamic_type_specialization with
  | Some (dyntypes_map, need_specialization_from_caller)
    when (not (AbstractValue.Set.is_empty need_specialization_from_caller))
         || not (Specialization.HeapPath.Map.is_empty dyntypes_map) ->
      let dyntypes_map =
        Specialization.HeapPath.Map.fold
          (fun heap_path type_name dyntypes_map ->
            Specialization.HeapPath.Map.add heap_path type_name dyntypes_map )
          already_specialized dyntypes_map
      in
      `NeedSpecialization (dyntypes_map, need_specialization_from_caller)
  | _ ->
      `UseCurrentSummary


let on_recursive_call ({InterproceduralAnalysis.proc_desc} as analysis_data) call_loc
    (call_flags : CallFlags.t) callee_pname ~actuals ~formals_opt astate =
  let actuals_addr_hist = List.map actuals ~f:fst in
  if Procname.equal callee_pname (Procdesc.get_proc_name proc_desc) then (
    ( match formals_opt with
    | Some formals when List.length formals <> List.length actuals ->
        print_arity_mismatch_message ~extra_call_prefix:" recursive" (Some callee_pname) ~formals
          ~actuals
    | _ when Procname.is_hack_xinit callee_pname ->
        L.d_printfln "Suppressing recursive call report for non-user-visible function %a"
          Procname.pp callee_pname
    | _ when call_flags.cf_is_objc_getter_setter ->
        (* objc custom getters and setters generate recursive calls to themselves in the clang AST
           that end up here too; discard any possible cycle coming from them *)
        L.d_printfln "Suppressing recursive call to ObjC getter/setter %a" Procname.pp callee_pname
    | _ ->
        let is_call_with_same_values =
          AbductiveDomain.are_same_values_as_pre_formals proc_desc actuals_addr_hist astate
        in
        if Config.trace_mutual_recursion_cycle_checker then
          L.progress
            "@\nwe found a complete cycle from %a to itself@\nis_call_with_same_values returned %b"
            Procname.pp callee_pname is_call_with_same_values ;
        PulseReport.report analysis_data ~is_suppressed:false ~latent:false
          (MutualRecursionCycle
             { cycle= PulseMutualRecursion.mk call_loc callee_pname actuals_addr_hist
             ; location= call_loc
             ; is_call_with_same_values } ) ) ;
    astate )
  else AbductiveDomain.add_recursive_call call_loc callee_pname actuals_addr_hist astate


let check_uninit_method ({InterproceduralAnalysis.tenv} as analysis_data) call_loc callee_pname
    actuals astate =
  let is_this v =
    (* We ignore the method call of `static::foo`, since it can be safe depending on call context.
       When `static::` is resolved, the first actual is `$this` in general. *)
    match Decompiler.find v astate with
    | SourceExpr ((PVar pvar, [Dereference]), _) ->
        Pvar.is_this pvar
    | _ ->
        false
  in
  let is_type_constant typ =
    (* TODO: For now, the checker handles type constant only, which means it cannot do
       inter-procedural reasoning where type variable is used.  We will work on this soon. *)
    (not (Typ.Name.Hack.is_HH_classname typ))
    && Tenv.mem_supers tenv typ ~f:(fun typ _ -> Typ.Name.Hack.is_HH_classname typ)
  in
  let has_method typ =
    match Tenv.lookup tenv typ with
    | None | Some {Struct.dummy= true} ->
        (* When unknown, we do not report the issue with assuming there is a method initialized. *)
        true
    | Some {Struct.methods} ->
        let callee_name = Procname.get_method callee_pname in
        List.exists methods ~f:(fun (tenv_method : Struct.tenv_method) ->
            let method_name = tenv_method.name in
            String.equal callee_name (Procname.get_method method_name) )
  in
  let skip_special_pname pname =
    not (Procname.is_hack_construct pname || Procname.is_hack_xinit pname)
  in
  if skip_special_pname callee_pname then
    match actuals with
    | ((first_actual, history), _) :: _ when not (is_this first_actual) ->
        Option.iter (Procname.get_class_type_name callee_pname) ~f:(fun typ ->
            if is_type_constant typ && not (has_method typ) then
              PulseReport.report analysis_data ~is_suppressed:false ~latent:false
                (UninitMethod {callee= callee_pname; history; location= call_loc}) )
    | _ ->
        ()


(** The destructor of a trivially copyable class is trivial: it does nothing. When it has no body,
    treating its call as unknown would havoc everything reachable from the object. A destructor
    defaulted on its first declaration is such a destructor, and unlike an implicit one its call is
    kept at the end of the object's scope. *)
let is_trivial_destructor tenv callee_pname =
  Procname.is_destructor callee_pname
  && Option.exists (Procname.get_class_type_name callee_pname) ~f:(fun name ->
      Tenv.is_trivially_copyable tenv (Typ.mk_struct name) )


let call_as_unknown ?disjunct_limit analysis_data path call_loc callee_pname ~ret ~actuals
    ~formals_opt call_kind call_flags astate non_disj_caller =
  let res, (non_disj, contradiction) =
    call_aux_unknown ~cause:NoSummary disjunct_limit analysis_data path call_loc callee_pname ~ret
      ~actuals ~formals_opt call_kind call_flags astate non_disj_caller
  in
  (res, non_disj, contradiction, `UnknownCall)


let call ?disjunct_limit ?(on_summary_used = fun _ -> ())
    ({InterproceduralAnalysis.analyze_dependency} as analysis_data) path call_loc ?unresolved_reason
    ?(tb_arg_exps : Exp.t list = []) callee_pname ~ret ~actuals ~formals_opt call_kind call_flags
    (astate : AbductiveDomain.t) non_disj_caller =
  (* An opaque effect may have changed a string even when the callee did not materialize its
     fields. Withhold old content facts before importing a summary's equality preconditions. *)
  let astate =
    if astate.unknown_values then PulseOperations.invalidate_string_contents_proofs astate
    else astate
  in
  let has_continue_program results =
    let f one_result =
      match one_result with
      | Ok (ContinueProgram _astate) | Recoverable (ContinueProgram _astate, _) ->
          true
      | _ ->
          false
    in
    List.exists results ~f
  in
  let record_direct_call ?(specialization = Specialization.Pulse.bottom) non_disj =
    NonDisjDomain.add_specialized_direct_callee callee_pname specialization call_loc non_disj
  in
  let selected_summary_fields =
    if Config.pulse_log_unknown_calls || Option.is_some Config.pulse_log_unknown_calls_sampled then
      Some (ref (lazy []))
    else None
  in
  let call_as_unknown ?(summary_fields = []) cause =
    let results, (non_disj, contradiction) =
      call_aux_unknown ~summary_fields ~cause disjunct_limit analysis_data path call_loc
        callee_pname ~ret ~actuals ~formals_opt call_kind call_flags astate non_disj_caller
    in
    if Option.is_some contradiction then (
      L.debug Analysis Verbose
        "@[<v>@[Failed to honor --pulse-force-continue, because attempting to treat the procedure \
         as unknown caused a contradiction: %a@]@;\
         @]"
        Procname.pp callee_pname ;
      ([], non_disj) )
    else (results, non_disj)
  in
  let trusted_callable_destructor =
    Procname.is_destructor callee_pname
    && Option.exists (Procname.get_class_type_name callee_pname) ~f:(fun name ->
        QualifiedCppName.Match.match_qualifiers callable_destructor_classes
          (Typ.Name.qual_name name) )
    && PulseReport.has_trivial_callable_actual analysis_data.tenv actuals astate
  in
  let call_specialized specialization
      {PulseSummary.pre_post_list= exec_states; non_disj= non_disj_callee} astate =
    Option.iter selected_summary_fields ~f:(fun fields ->
        fields :=
          lazy
            (let normal, exceptional, stopped =
               List.fold exec_states ~init:(0, 0, 0)
                 ~f:(fun (normal, exceptional, stopped) -> function
                 | ContinueProgram _ ->
                     (normal + 1, exceptional, stopped)
                 | ExceptionRaised _ ->
                     (normal, exceptional + 1, stopped)
                 | Stopped _ ->
                     (normal, exceptional, stopped + 1) )
             in
             let specialization = F.asprintf "%a" Specialization.Pulse.pp specialization in
             [ ("summary_key", `String (Procname.to_unique_id callee_pname ^ "\n" ^ specialization))
             ; ("summary_specialization", `String specialization)
             ; ("empty_summary", `Bool (List.is_empty exec_states))
             ; ( "dropped_summary"
               , `Bool (NonDisjDomain.Summary.has_dropped_disjuncts non_disj_callee) )
             ; ("normal_posts", `Int normal)
             ; ("exception_posts", `Int exceptional)
             ; ("stopped_posts", `Int stopped) ] ) ) ;
    if not (Specialization.Pulse.is_bottom specialization) then
      List.iter exec_states ~f:(function
        | Stopped (ConditionalManifestIssue {report}) ->
            PulseReport.register_conditional report
        | _ ->
            () ) ;
    if
      (not trusted_callable_destructor)
      && List.exists exec_states ~f:(fun exec ->
          not
            (SkippedCalls.is_empty
               (AbductiveDomain.Summary.get_skipped_calls
                  ( match exec with
                  | ContinueProgram summary | ExceptionRaised summary ->
                      summary
                  | Stopped stopped ->
                      ExecutionDomain.summary_of_stopped_execution stopped ) ) ) )
    then PulseReport.note_unknown_actuals analysis_data.tenv actuals astate ;
    match IRAttributes.load callee_pname with
    | None ->
        L.d_printfln_escaped ~color:Orange
          "[pulse] callee %a has a Pulse summary but no IR attributes; treating as unknown call"
          Procname.pp callee_pname ;
        let results, non_disj = call_as_unknown SummaryNotApplicable in
        (results, non_disj, None)
    | Some attrs ->
        let results, (non_disj, contradiction) =
          call_aux disjunct_limit analysis_data path call_loc callee_pname ret actuals call_kind
            call_flags attrs exec_states non_disj_callee astate non_disj_caller ~tb_arg_exps
        in
        let non_disj = record_direct_call ~specialization non_disj in
        (results, non_disj, contradiction)
  in
  let rec iter_call ~max_iteration ~nth_iteration ~is_pulse_specialization_limit_reached
      ?(specialization = Specialization.Pulse.bottom) already_given summary astate =
    L.d_printfln ~color:Orange "iter_call %d" nth_iteration ;
    let res, non_disj, contradiction = call_specialized specialization summary astate in
    let needs_aliasing_specialization =
      match (res, contradiction) with
      | [], Some (Aliasing _) ->
          `AliasSpecializationImpossible
      | [], Some (AliasingWithAllAliases aliases) ->
          `AliasSpeciationWith aliases
      | _, _ ->
          `NoAliasSpecializationRequired
    in
    let request_specialization specialization =
      let open IResult.Let_syntax in
      let+ (specialized_summary : PulseSummary.t) =
        analyze_dependency ~specialization:(Pulse specialization) callee_pname
      in
      let is_limit_reached =
        Specialization.Pulse.is_pulse_specialization_limit_reached specialized_summary.specialized
      in
      match Specialization.Pulse.Map.find_opt specialization specialized_summary.specialized with
      | None ->
          if not (PulseSummary.is_failed specialization specialized_summary) then
            L.internal_error "ondemand engine did not return the expected specialized summary@\n" ;
          (* we use the non-specialized summary instead *)
          (specialized_summary.main, is_limit_reached)
      | Some pre_posts ->
          (pre_posts, is_limit_reached)
    in
    let case_if_specialization_is_impossible res =
      if not trusted_callable_destructor then PulseReport.mark_incomplete () ;
      if not trusted_callable_destructor then
        List.iter summary.PulseSummary.pre_post_list ~f:(function
          | Stopped (ConditionalManifestIssue {report}) ->
              PulseReport.report_conditional_origin analysis_data report
          | _ ->
              () ) ;
      ( res
      , summary
      , non_disj
      , contradiction
      , match needs_aliasing_specialization with
        | `AliasSpecializationImpossible | `AliasSpeciationWith _ ->
            `UnknownCall
        | `NoAliasSpecializationRequired ->
            `KnownCall )
    in
    if is_pulse_specialization_limit_reached then case_if_specialization_is_impossible res
    else
      let more_specialization, ask_caller_of_caller_first, needs_from_caller =
        match needs_aliasing_specialization with
        | `AliasSpecializationImpossible ->
            L.d_printfln "Alias specialization of %a failed" Procname.pp callee_pname ;
            (`SpecializationImpossible, false, AbstractValue.Set.empty)
        | `AliasSpeciationWith alias_specialization ->
            (* the aliases we have already specialized the callee for still hold in the caller, so
               keep them: otherwise a callee that needs several aliases at once keeps trading one
               for another until it is queried again with a specialization it has already been
               given *)
            let aliases =
              Option.value_map specialization.Specialization.Pulse.aliases
                ~default:alias_specialization ~f:(fun already_specialized ->
                  Specialization.Pulse.Aliases.merge already_specialized alias_specialization )
            in
            let specialization = {specialization with Specialization.Pulse.aliases= Some aliases} in
            L.d_printfln "requesting alias specialization %a" Specialization.Pulse.pp specialization ;
            (`MoreSpecialization specialization, false, AbstractValue.Set.empty)
        | `NoAliasSpecializationRequired when Config.is_checker_enabled TreeBorrows -> (
          match
            Option.bind contradiction ~f:PulseInterproc.is_tree_borrows_needed_contradiction
          with
          | Some requested_spec ->
              let specialization =
                { specialization with
                  Specialization.Pulse.tree_borrows=
                    requested_spec.Specialization.Pulse.tree_borrows }
              in
              L.d_printfln "requesting Tree Borrows specialization %a" Specialization.Pulse.pp
                specialization ;
              (`MoreSpecialization specialization, false, AbstractValue.Set.empty)
          | None ->
              let already_specialized = specialization.Specialization.Pulse.dynamic_types in
              L.with_indent ~collapsible:true "checking dynamic type specialization" ~f:(fun () ->
                  match
                    maybe_dynamic_type_specialization_is_needed already_specialized contradiction
                      astate
                  with
                  | `NeedSpecialization (dyntypes_map, needs_from_caller) ->
                      let specialization_is_fully_satisfied =
                        AbstractValue.Set.is_empty needs_from_caller
                      in
                      if not specialization_is_fully_satisfied then
                        L.d_printfln
                          "[specialization] not enough dyntypes information in the caller context. \
                           Missing = %a"
                          AbstractValue.Set.pp needs_from_caller ;
                      let specialization =
                        {specialization with Specialization.Pulse.dynamic_types= dyntypes_map}
                      in
                      ( `MoreSpecialization specialization
                      , (not specialization_is_fully_satisfied)
                        && not Config.pulse_specialization_partial
                      , needs_from_caller )
                  | `UseCurrentSummary ->
                      L.d_printfln "abort, using current summary" ;
                      (`NoMoreSpecialization, false, AbstractValue.Set.empty) ) )
        | `NoAliasSpecializationRequired ->
            let already_specialized = specialization.Specialization.Pulse.dynamic_types in
            L.with_indent ~collapsible:true "checking dynamic type specialization" ~f:(fun () ->
                match
                  maybe_dynamic_type_specialization_is_needed already_specialized contradiction
                    astate
                with
                | `NeedSpecialization (dyntypes_map, needs_from_caller) ->
                    let specialization_is_fully_satisfied =
                      AbstractValue.Set.is_empty needs_from_caller
                    in
                    if not specialization_is_fully_satisfied then
                      L.d_printfln
                        "[specialization] not enough dyntypes information in the caller context. \
                         Missing = %a"
                        AbstractValue.Set.pp needs_from_caller ;
                    let specialization =
                      {specialization with Specialization.Pulse.dynamic_types= dyntypes_map}
                    in
                    ( `MoreSpecialization specialization
                    , (not specialization_is_fully_satisfied)
                      && not Config.pulse_specialization_partial
                    , needs_from_caller )
                | `UseCurrentSummary ->
                    L.d_printfln "abort, using current summary" ;
                    (`NoMoreSpecialization, false, AbstractValue.Set.empty) )
      in
      match more_specialization with
      | `SpecializationImpossible ->
          (* the caller aliases two of the callee's addresses and the alias cannot be expressed as
             a specialization, so the summary cannot be applied at all; say so rather than
             reporting a known call with no disjuncts, which would silently drop the state *)
          case_if_specialization_is_impossible res
      | `NoMoreSpecialization ->
          (res, summary, non_disj, contradiction, `KnownCall)
      | `MoreSpecialization specialization
        when Specialization.Pulse.is_bottom specialization
             && AbstractValue.Set.is_empty needs_from_caller ->
          (res, summary, non_disj, contradiction, `KnownCall)
      | `MoreSpecialization specialization ->
          let has_already_be_given = Specialization.Pulse.Set.mem specialization already_given in
          if has_already_be_given then
            L.d_printfln "[specialization] we have already query the callee with specialization %a"
              Specialization.Pulse.pp specialization ;
          if nth_iteration >= max_iteration then
            L.d_printfln "[specialization] we have reached the maximum number of iteration" ;
          if nth_iteration >= max_iteration && Config.pulse_specialization_abort_if_impossible then
            case_if_specialization_is_impossible []
          else if
            nth_iteration >= max_iteration || has_already_be_given || ask_caller_of_caller_first
            || Specialization.Pulse.is_bottom specialization
          then
            case_if_specialization_is_impossible
              (add_need_dynamic_type_specialization needs_from_caller res)
          else (
            L.d_printfln "requesting specialized analysis using %sspecialization %a"
              (if not (AbstractValue.Set.is_empty needs_from_caller) then "partial " else "")
              Specialization.Pulse.pp specialization ;
            match request_specialization specialization with
            | Error MutualRecursionCycle ->
                let res =
                  List.map res ~f:(function result ->
                      (let+ exec_state = result in
                       match exec_state with
                       | ContinueProgram astate ->
                           ContinueProgram
                             (on_recursive_call analysis_data call_loc call_flags callee_pname
                                ~actuals ~formals_opt astate )
                       | exec_state ->
                           exec_state ) )
                in
                case_if_specialization_is_impossible res
            | Error (AnalysisFailed | InBlockList | UnknownProcedure) ->
                case_if_specialization_is_impossible res
            | Ok (summary, is_pulse_specialization_limit_reached) ->
                let already_given = Specialization.Pulse.Set.add specialization already_given in
                iter_call ~max_iteration ~nth_iteration:(nth_iteration + 1)
                  ~is_pulse_specialization_limit_reached ~specialization already_given summary
                  astate )
  in
  let non_disj_caller = record_direct_call non_disj_caller in
  match analyze_dependency callee_pname with
  | Ok _ when is_arity_mismatch_with_c_definition call_flags callee_pname ~actuals ->
      L.d_printfln_escaped ~color:Orange
        "The formals of %a cannot be matched with the %d actuals, treating the call as unknown"
        Procname.pp callee_pname (List.length actuals) ;
      Stats.incr_pulse_unknown_calls_arity_mismatch () ;
      let res, (non_disj, contradiction) =
        call_aux_unknown ~cause:ArityMismatch disjunct_limit analysis_data path call_loc
          callee_pname ~ret ~actuals ~formals_opt:None call_kind call_flags astate non_disj_caller
      in
      (res, non_disj, contradiction, `UnknownCall)
  | Ok summary ->
      let is_pulse_specialization_limit_reached =
        Specialization.Pulse.is_pulse_specialization_limit_reached summary.PulseSummary.specialized
      in
      let max_iteration = Config.pulse_specialization_iteration_limit in
      let already_given = Specialization.Pulse.Set.empty in
      let res, summary_used, non_disj, contradiction, resolution_status =
        iter_call ~max_iteration ~nth_iteration:0 ~is_pulse_specialization_limit_reached
          already_given summary.PulseSummary.main astate
      in
      on_summary_used summary_used ;
      let has_continue_program =
        has_continue_program res || not (NonDisjDomain.astate_is_bottom non_disj)
      in
      if has_continue_program then GlobalForStats.node_is_not_stuck () ;
      let res, non_disj =
        if
          (not has_continue_program)
          && match resolution_status with `UnknownCall -> true | `KnownCall -> false
        then (
          (* The callee has a summary, but it could not be applied: the caller aliases two of the
             callee's addresses and the summary could not be applied -- no alias specialization
             was possible, or one was but could not be pursued -- so every disjunct was discarded. Keeping none of them would leave the whole of the rest of the caller
             unanalysed and lose any defect in it, which is worse than the imprecision of not
             knowing what the call did, so fall back to the unknown-call model. This is not
             guarded by [pulse_force_continue]: that option is about a callee with no normal
             post, whereas here the summary is fine and it is the application that failed. *)
          L.d_printfln_escaped ~color:Orange
            "Could not apply the summary of %a, treating the call as unknown" Procname.pp
            callee_pname ;
          let unknown_results, non_disj = call_as_unknown SummaryNotApplicable in
          (unknown_results @ res, non_disj) )
        else if
          Config.pulse_force_continue
          && ( PulseNonDisjunctiveDomain.Summary.has_dropped_disjuncts summary_used.non_disj
             || List.is_empty summary_used.pre_post_list )
          && not has_continue_program
        then (
          (* When a function call does not have a post of type ContinueProgram, we may want to treat
             the call as unknown to make the analysis continue. This may introduce false positives but
             could uncover additional true positives too. *)
          L.d_printfln_escaped ~color:Orange
            "No disjuncts of type ContinueProgram, treating the call to %a as unknown" Procname.pp
            callee_pname ;
          let unknown_results, non_disj =
            let summary_fields =
              Option.value_map selected_summary_fields ~default:[] ~f:(fun fields ->
                  Lazy.force !fields )
            in
            call_as_unknown ~summary_fields ForceContinue
          in
          (unknown_results @ res, non_disj) )
        else (res, non_disj)
      in
      (res, non_disj, contradiction, resolution_status)
  | Error UnknownProcedure
    when is_trivial_destructor analysis_data.InterproceduralAnalysis.tenv callee_pname ->
      L.d_printfln_escaped "%a is the trivial destructor of a trivially copyable class: no effect"
        Procname.pp callee_pname ;
      ([Ok (ContinueProgram astate)], non_disj_caller, None, `KnownCall)
  | Error no_summary ->
      (* no spec found for some reason (unknown function, ...) *)
      L.d_printfln_escaped "No spec found for %a: %a@\n" Procname.pp callee_pname
        AnalysisResult.pp_no_summary no_summary ;
      let astate =
        match no_summary with
        | MutualRecursionCycle ->
            on_recursive_call analysis_data call_loc call_flags callee_pname ~actuals ~formals_opt
              astate
        | AnalysisFailed | InBlockList | UnknownProcedure ->
            astate
      in
      ( match (unresolved_reason : Tenv.unresolved_reason option) with
      | Some
          ( ClassNameNotFound
          | CurryInfoNotFound
          | MaybeMissingDueToMissedCapture
          | MaybeMissingDueToIncompleteModel ) ->
          ()
      | None ->
          check_uninit_method analysis_data call_loc callee_pname actuals astate ) ;
      let res, (non_disj, contradiction) =
        call_aux_unknown ~cause:NoSummary disjunct_limit analysis_data path call_loc callee_pname
          ~ret ~actuals ~formals_opt call_kind call_flags astate non_disj_caller
      in
      (res, non_disj, contradiction, `UnknownCall)


(** {2 Closures given to code without a summary}

    Such code can only call a C++ lambda's closure, copy it or destroy it. Calling it any number of
    times, with any arguments, does what its call operator does: so the call operator's summary is
    applied to a scratch copy of the closure, and the facts kept are those that every number of
    calls keeps. A value written by some call is forgotten, unless the call provably writes back the
    value it had. An allocation is released only if some call frees it or hands it over, and an
    address that a call gives away (returns, or stores where the unknown code can read it) gets the
    effect of an unknown call. Repeated calls are covered by computing the effect again from the
    state where the effect of the previous calls is applied, until nothing more changes. *)

let max_closure_rounds = 3

let max_closure_invocation_depth = 2

type closure_effect =
  { written: (AbstractValue.t * Access.t) list  (** the edges a call can change *)
  ; released: AbstractValue.Set.t  (** the allocations a call can free or hand over *)
  ; escaped: AbstractValue.Set.t  (** the addresses a call can give to the unknown code *)
  ; written_privately: Fieldname.t list list
        (** the capture cells, by path, that a call can change *) }

let empty_closure_effect =
  { written= []
  ; released= AbstractValue.Set.empty
  ; escaped= AbstractValue.Set.empty
  ; written_privately= [] }


let mem_edge edges (addr, access) =
  List.exists edges ~f:(fun (addr', access') ->
      AbstractValue.equal addr addr' && Access.equal access access' )


let union_edges edges1 edges2 =
  List.fold edges2 ~init:edges1 ~f:(fun edges edge ->
      if mem_edge edges edge then edges else edge :: edges )


let mem_path paths path = List.mem paths path ~equal:(List.equal Fieldname.equal)

let union_paths paths1 paths2 =
  List.fold paths2 ~init:paths1 ~f:(fun paths path ->
      if mem_path paths path then paths else path :: paths )


let is_included_effect ~sub ~super =
  List.for_all sub.written ~f:(mem_edge super.written)
  && AbstractValue.Set.subset sub.released super.released
  && AbstractValue.Set.subset sub.escaped super.escaped
  && List.for_all sub.written_privately ~f:(mem_path super.written_privately)


let union_effect e1 e2 =
  { written= union_edges e1.written e2.written
  ; released= AbstractValue.Set.union e1.released e2.released
  ; escaped= AbstractValue.Set.union e1.escaped e2.escaped
  ; written_privately= union_paths e1.written_privately e2.written_privately }


let same_value astate v0 v1 =
  AbstractValue.equal v0 v1
  || AbductiveDomain.is_known_equal astate v0 v1
  ||
  match (PulseArithmetic.as_constant_q astate v0, PulseArithmetic.as_constant_q astate v1) with
  | Some q0, Some q1 ->
      Q.equal q0 q1
  | _ ->
      false


let stack_values ?(pre_or_post = `Post) astate =
  AbductiveDomain.Stack.fold ~pre_or_post
    (fun _ vo values -> Seq.cons (ValueOrigin.value vo) values)
    astate Seq.empty


(** a scratch closure holding the values of [closure], with fresh values in the cells of
    [fresh_paths]; returns its address and its capture cells by path, with the values put there *)
let rec build_scratch_closure path location hist ~fresh_paths ~prefix astate
    {PulseClosureInvocation.typ; captures} =
  let closure = AbstractValue.mk_fresh () in
  let astate = PulseArithmetic.and_dynamic_type_is_unsafe closure typ location astate in
  let astate, cells =
    List.fold captures ~init:(astate, []) ~f:(fun (astate, cells) (field, capture) ->
        let path_to_cell = prefix @ [field] in
        let cell = AbstractValue.mk_fresh () in
        let astate, value, inner_cells =
          match (capture : PulseClosureInvocation.capture) with
          | _ when mem_path fresh_paths path_to_cell ->
              (astate, AbstractValue.mk_fresh (), [])
          | Value value ->
              (astate, value, [])
          | Opaque ->
              (astate, AbstractValue.mk_fresh (), [])
          | Function inner ->
              (* the call operator reads a [std::function] captured by value through a reference:
                 the capture designates an object that holds the callable *)
              let astate, inner_closure, inner_cells =
                build_scratch_closure path location hist ~fresh_paths ~prefix:path_to_cell astate
                  inner
              in
              let holder = AbstractValue.mk_fresh () in
              let astate =
                AbductiveDomain.Memory.add_edge path (holder, hist) Dereference
                  (inner_closure, hist) location astate
              in
              (astate, holder, inner_cells)
        in
        let astate =
          AbductiveDomain.Memory.add_edge path (closure, hist) (FieldAccess field) (cell, hist)
            location astate
          |> AbductiveDomain.Memory.add_edge path (cell, hist) Dereference (value, hist) location
          |> AddressAttributes.initialize cell
        in
        (astate, ((path_to_cell, cell), value) :: (inner_cells @ cells)) )
  in
  (astate, closure, cells)


let call_operator_of_closure_typ tenv (typ : Typ.t) =
  match typ.desc with
  | Tstruct name ->
      Option.bind (Tenv.lookup tenv name) ~f:(fun {Struct.methods} ->
          List.find_map methods ~f:(fun ({name} : Struct.tenv_method) ->
              Option.some_if (Procname.is_cpp_lambda name) name ) )
  | _ ->
      None


(** what one call of the closure, from [astate], can do to the memory [visible] from the caller.
    [aliases] are the roots of the memory that a parameter of the call operator may designate:
    [None] when they are not known. *)
let closure_call_effect (analysis_data : PulseSummary.t InterproceduralAnalysis.t) path location
    hist ~call_operator ~visible ~visible_memory ~globals ~aliases ~closure ~fresh_paths
    ~evaluate_pending ~depth astate =
  let open IResult.Let_syntax in
  let* attrs = IRAttributes.load call_operator |> Result.of_option ~error:Stats.NoSummary in
  let astate_scratch, scratch, cells =
    build_scratch_closure path location hist ~fresh_paths ~prefix:[]
      (AbductiveDomain.clear_closure_invocations astate)
      closure
  in
  (* the closure is called as [std::function::operator()] calls it: with an object holding it *)
  let holder = AbstractValue.mk_fresh () in
  let astate_scratch =
    AbductiveDomain.Memory.add_edge path (holder, hist) Dereference (scratch, hist) location
      astate_scratch
  in
  let args =
    List.drop attrs.ProcAttributes.formals 1
    |> List.map ~f:(fun (_, typ, _) -> ((AbstractValue.mk_fresh (), hist), typ))
  in
  let ret = (Ident.create_fresh Ident.kprimed, attrs.ProcAttributes.ret_type) in
  let actuals = ((holder, hist), Typ.mk_ptr closure.PulseClosureInvocation.typ) :: args in
  let summary_used = ref None in
  let results, _, _, resolution =
    call
      ~on_summary_used:(fun summary -> summary_used := Some summary)
      analysis_data path location call_operator ~ret ~actuals ~formals_opt:None
      PulseOperations.ResolvedCall CallFlags.default astate_scratch NonDisjDomain.bottom
  in
  let* () =
    match resolution with `UnknownCall -> Error Stats.NoSummary | `KnownCall -> Result.Ok ()
  in
  let* () =
    (* the summary applied, maybe a specialized one, must hold every disjunct *)
    match !summary_used with
    | Some {PulseSummary.non_disj} when NonDisjDomain.Summary.has_dropped_disjuncts non_disj ->
        Error Stats.IncompleteSummary
    | _ ->
        Result.Ok ()
  in
  let posts =
    List.filter_map results ~f:(function
      | Ok (ExecutionDomain.ContinueProgram post | ExceptionRaised post)
      | Recoverable ((ContinueProgram post | ExceptionRaised post), _) ->
          Some post
      | _ ->
          (* a call that does not return leaves nothing for the unknown code to continue with *)
          None )
    |> List.concat_map ~f:(fun post -> evaluate_pending ~depth:(depth + 1) post)
  in
  (* a receiver that the call operator calls but whose dynamic type is not known here: what it
     reaches gets the effect of an unknown call *)
  let unresolved post =
    AbstractValue.Set.diff post.AbductiveDomain.need_dynamic_type_specialization
      astate_scratch.AbductiveDomain.need_dynamic_type_specialization
  in
  if List.exists posts ~f:(fun post -> not (AbstractValue.Set.is_empty (unresolved post))) then
    Stats.incr_pulse_closure_unresolved_effects () ;
  let arg_values = List.map args ~f:(fun ((arg, _), _) -> arg) in
  let writes_through_parameters post =
    AbductiveDomain.reachable_addresses_from (Stdlib.List.to_seq arg_values) post `Post
    |> AbstractValue.Set.exists (fun addr ->
        AbductiveDomain.Memory.exists_edge addr post ~f:(fun (access, (value, _)) ->
            let old =
              AbductiveDomain.Memory.fold_edges ~pre_or_post:`Pre addr post ~init:None
                ~f:(fun found (access', (old, _)) ->
                  if Access.equal access access' then Some old else found )
            in
            match old with Some old -> not (same_value post old value) | None -> true ) )
  in
  let* alias_edges =
    (* the unknown code may give the call operator a pointer to memory the caller sees, from what
       it got itself: what a write through a parameter may change *)
    if not (List.exists posts ~f:writes_through_parameters) then Result.Ok []
    else
      match aliases with
      | None ->
          Error Stats.ParameterWrite
      | Some aliases ->
          let reached =
            AbductiveDomain.reachable_addresses_from (Stdlib.List.to_seq aliases) astate `Post
          in
          Result.Ok
            (AbstractValue.Set.fold
               (fun addr edges ->
                 if AbstractValue.Set.mem addr visible_memory then
                   AbductiveDomain.Memory.fold_edges addr astate ~init:edges
                     ~f:(fun edges (access, _) -> (addr, access) :: edges )
                 else edges )
               reached [] )
  in
  let effect_of_post post =
    let untouched addr =
      (* a summary application rebuilds only the cells it changes *)
      match
        ( AbductiveDomain.find_post_cell_opt addr astate
        , AbductiveDomain.find_post_cell_opt addr post )
      with
      | Some (edges, _), Some (edges', _) ->
          phys_equal edges edges'
      | None, None ->
          true
      | _ ->
          false
    in
    let written =
      AbstractValue.Set.fold
        (fun addr written ->
          if untouched addr then written
          else
            AbductiveDomain.Memory.fold_edges addr post ~init:written
              ~f:(fun written (access, (value, _)) ->
                let old =
                  match AbductiveDomain.Memory.find_edge_opt addr access astate with
                  | Some (old, _) ->
                      Some old
                  | None ->
                      (* read for the first time by the call: the value it had is in the pre *)
                      AbductiveDomain.Memory.fold_edges ~pre_or_post:`Pre addr post ~init:None
                        ~f:(fun found (access', (old, _)) ->
                          if Access.equal access access' then Some old else found )
                in
                match old with
                | Some old when same_value post old value ->
                    written
                | _ ->
                    (addr, access) :: written ) )
        visible []
    in
    let released =
      let is_invalid addr astate =
        AddressAttributes.find_opt `Post addr astate
        |> Option.bind ~f:Attributes.get_invalid
        |> Option.is_some
      in
      AbstractValue.Set.filter
        (fun addr ->
          Option.is_some (AddressAttributes.get_allocation_attr addr astate)
          && ( Option.is_none (AddressAttributes.get_allocation_attr addr post)
             || (is_invalid addr post && not (is_invalid addr astate)) ) )
        visible
    in
    let escaped =
      let outputs =
        Option.to_list (PulseOperations.read_id (fst ret) post)
        |> List.map ~f:fst |> List.append arg_values
      in
      let given =
        AbductiveDomain.reachable_addresses_from (Stdlib.List.to_seq outputs) post `Post
      in
      let stored_in_globals =
        List.filter_map written ~f:(fun (addr, access) ->
            if AbstractValue.Set.mem addr globals then
              AbductiveDomain.Memory.find_edge_opt addr access post |> Option.map ~f:fst
            else None )
        |> AbstractValue.Set.of_list
      in
      AbstractValue.Set.union given stored_in_globals
      |> AbstractValue.Set.union (unresolved post)
      |> AbstractValue.Set.inter visible_memory
    in
    let written_privately =
      List.filter_map cells ~f:(fun ((path_to_cell, cell), value) ->
          match AbductiveDomain.Memory.find_edge_opt cell Dereference post with
          | Some (value', _) when not (same_value post value value') ->
              Some path_to_cell
          | _ ->
              None )
    in
    {written; released; escaped; written_privately}
  in
  L.d_printfln "closure call: %d result(s), %d post(s) returning" (List.length results)
    (List.length posts) ;
  let eff =
    List.fold posts ~init:empty_closure_effect ~f:(fun eff post ->
        union_effect eff (effect_of_post post) )
  in
  Result.Ok {eff with written= union_edges eff.written alias_edges}


let pp_closure_effect f {written; released; escaped; written_privately} =
  let pp_edge f (addr, access) = F.fprintf f "%a.%a" AbstractValue.pp addr Access.pp access in
  F.fprintf f "@[written=[%a];@ released=%a;@ escaped=%a;@ private=%d@]" (Pp.seq ~sep:"," pp_edge)
    written AbstractValue.Set.pp released AbstractValue.Set.pp escaped
    (List.length written_privately)


let is_empty_effect eff = is_included_effect ~sub:eff ~super:empty_closure_effect

(** [astate] with [eff] applied, except to the edges in [skip] or failing [applies_to_edge]. Without
    [ownership], an allocation stays to be released and an escaped address only loses its values:
    the closure may not have been called. *)
let apply_closure_effect ?(ownership = true) path location hist call ~skip ~applies_to_edge eff
    astate =
  let astate =
    List.fold eff.written ~init:astate ~f:(fun astate ((addr, access) as edge) ->
        if mem_edge skip edge || not (applies_to_edge astate edge) then astate
        else
          AbductiveDomain.Memory.add_edge path (addr, hist) access
            (AbstractValue.mk_fresh (), hist)
            location astate
          |> AddressAttributes.add_one addr
               (WrittenTo (path.PathContext.timestamp, Trace.Immediate {location; history= hist})) )
  in
  if ownership then
    let astate =
      AbstractValue.Set.fold AddressAttributes.remove_allocation_attr eff.released astate
    in
    AbstractValue.Set.fold
      (fun addr astate ->
        AbductiveDomain.apply_unknown_effect hist addr astate
        |> AddressAttributes.add_one addr (UnknownEffect (call, hist)) )
      eff.escaped astate
  else
    AbstractValue.Set.fold
      (fun addr astate ->
        AbductiveDomain.Memory.fold_edges addr astate ~init:astate ~f:(fun astate (access, _) ->
            if mem_edge skip (addr, access) then astate
            else
              AbductiveDomain.Memory.add_edge path (addr, hist) access
                (AbstractValue.mk_fresh (), hist)
                location astate ) )
      eff.escaped astate


(** what the unknown call does to the memory reached through the closure when the closure is not
    called, as worked out when the call was made *)
let apply_usual_effect ({kind; call; location; hist; modified} : PulseClosureInvocation.pending)
    astate =
  match kind with
  | Invoke {usual= {mode= `NoEffect}} | Translated _ | Later _ ->
      astate
  | Invoke {usual= {mode= `TransferOwnership; region}} ->
      List.fold region ~init:astate ~f:(fun astate addr ->
          AddressAttributes.remove_allocation_attr addr astate )
  | Invoke {usual= {mode= `Havoc; region; edges; tags; written_to}} -> (
      let astate =
        AbductiveDomain.apply_unknown_effect_on_region hist ~region ~edges
          ~skip:(fun addr access -> mem_edge modified (addr, access))
          astate
      in
      let astate =
        List.fold tags ~init:astate ~f:(fun astate dest ->
            AddressAttributes.add_all dest
              (Attributes.singleton (UnknownEffect (call, hist)))
              astate )
      in
      match written_to with
      | None ->
          astate
      | Some timestamp ->
          let written_attrs =
            Attributes.singleton (WrittenTo (timestamp, Trace.Immediate {location; history= hist}))
          in
          List.fold region ~init:astate ~f:(fun astate addr ->
              if Formula.is_known_non_pointer astate.AbductiveDomain.path_condition addr then astate
              else AddressAttributes.add_all addr written_attrs astate ) )


(** the attempts started and not concluded yet, so that an exception that cuts them short counts
    them as abandoned *)
let closure_attempts_in_flight = AnalysisGlobalState.make_dls ~init:(fun () -> ref 0)

let conclude_attempt () =
  let in_flight = DLS.get closure_attempts_in_flight in
  in_flight := max 0 (!in_flight - 1)


let count_computed () =
  Stats.incr_pulse_closure_invocations_computed () ;
  conclude_attempt ()


let count_fallbacks failed =
  List.iter failed ~f:(fun ((pending : PulseClosureInvocation.pending), reason) ->
      L.d_printfln "closure invocation by %a not computed" CallEvent.pp pending.call ;
      Stats.incr_pulse_closure_fallback reason ;
      conclude_attempt () )


type prepared =
  { pending: PulseClosureInvocation.pending
  ; closure: PulseClosureInvocation.closure
  ; call_operator: Procname.t
  ; target: AbstractValue.t option
  ; aliases: AbstractValue.t list option
  ; original_cells: (Fieldname.t list * AbstractValue.t) list
  ; visible: AbstractValue.Set.t  (** what the caller can see and the closure reaches *)
  ; visible_memory: AbstractValue.Set.t  (** the addresses of [visible] that hold something *) }

let prepare tenv ~depth astate ({kind} as pending : PulseClosureInvocation.pending) =
  let open IResult.Let_syntax in
  Stats.incr_pulse_closure_invocations () ;
  incr (DLS.get closure_attempts_in_flight) ;
  let target, aliases =
    match kind with
    | Invoke {target; aliases} ->
        (Some target, aliases)
    | Translated _ ->
        (None, None)
    | Later {aliases} ->
        (None, Some aliases)
  in
  let* () = if depth > max_closure_invocation_depth then Error Stats.DepthCap else Result.Ok () in
  let* closure =
    match kind with
    | Invoke {target} ->
        PulseOperations.Closures.closure_of tenv astate target
        |> Result.of_option ~error:Stats.UnknownType
    | Translated {closure} | Later {closure} ->
        if PulseClosureInvocation.has_opaque closure then Error Stats.OpaqueCapture
        else Result.Ok closure
  in
  let+ call_operator =
    call_operator_of_closure_typ tenv closure.PulseClosureInvocation.typ
    |> Result.of_option ~error:Stats.UnknownType
  in
  let visible =
    let closure_roots =
      Option.to_list target @ PulseClosureInvocation.values_of_closure closure |> Stdlib.List.to_seq
    in
    AbductiveDomain.reachable_addresses_from
      (Seq.append (stack_values astate) closure_roots)
      astate `Post
  in
  let visible_memory =
    AbstractValue.Set.filter
      (fun addr ->
        AbductiveDomain.Memory.exists_edge addr astate ~f:(fun _ -> true)
        || Option.is_some (AddressAttributes.get_allocation_attr addr astate) )
      visible
  in
  let original_cells =
    Option.value_map target ~default:[] ~f:(PulseOperations.Closures.capture_cells tenv astate)
  in
  {pending; closure; call_operator; target; aliases; original_cells; visible; visible_memory}


let prepare_all tenv ~depth astate pendings =
  List.partition_map pendings ~f:(fun pending ->
      match prepare tenv ~depth astate pending with
      | Result.Ok prepared ->
          First prepared
      | Error reason ->
          Second (pending, reason) )


(** the record of an invoked closure for the callers, when it reaches their memory: an edge of the
    precondition that this procedure has not read yet is left to them, who know more about it *)
let closure_reaches ~pre_values closure =
  List.exists (PulseClosureInvocation.values_of_closure closure) ~f:(fun v ->
      AbstractValue.Set.mem v (Lazy.force pre_values) )


let record_for_callers kind ~pre_values astate {pending= {call; location; hist}; closure} =
  if closure_reaches ~pre_values closure then (
    Stats.incr_pulse_closure_records_made () ;
    AbductiveDomain.add_closure_record
      {PulseClosureInvocation.kind; closure; call; location; hist}
      astate )
  else astate


(** the closures of a group all fall back when one of them does: the others' effects would be
    computed from a state that the fallback changes *)
let group_fallback failed prepared =
  let failed_pendings = List.map failed ~f:fst in
  failed
  @ List.filter_map prepared ~f:(fun {pending} ->
      if List.mem failed_pendings pending ~equal:phys_equal then None
      else Some (pending, Stats.Sibling) )


let rec evaluate_closure_invocations ({InterproceduralAnalysis.tenv} as analysis_data) path ~depth
    astate : AbductiveDomain.t list =
  let pendings, astate = AbductiveDomain.take_pending_closure_invocations astate in
  if List.is_empty pendings then [astate]
  else
    let later, others =
      List.partition_tf pendings ~f:(fun ({kind} : PulseClosureInvocation.pending) ->
          match kind with Later _ -> true | Invoke _ | Translated _ -> false )
    in
    let translated, invoked =
      List.partition_tf others ~f:(fun ({kind} : PulseClosureInvocation.pending) ->
          match kind with Translated _ -> true | Invoke _ | Later _ -> false )
    in
    let astate =
      List.fold later ~init:astate ~f:(fun astate pending ->
          evaluate_later analysis_data path ~depth pending astate )
    in
    match evaluate_translated analysis_data path ~depth translated astate with
    | None ->
        []
    | Some astate when List.is_empty invoked ->
        [astate]
    | Some astate ->
        evaluate_invoked analysis_data path ~depth tenv invoked astate


(** a closure that unknown code may have kept, when a later unknown call is made: some of its values
    may be written, nothing is released *)
and evaluate_later analysis_data path ~depth pending astate =
  match prepare_all analysis_data.InterproceduralAnalysis.tenv ~depth astate [pending] with
  | [prepared], [] -> (
    match solve analysis_data path ~depth astate [prepared] with
    | Result.Ok [({pending= {call; location; hist}}, eff)] ->
        Stats.incr_pulse_closure_held_applied () ;
        apply_closure_effect ~ownership:false path location hist call ~skip:[]
          ~applies_to_edge:(fun _ _ -> true)
          eff astate
    | Result.Ok _ | Error _ ->
        astate )
  | prepared, failed ->
      count_fallbacks (group_fallback failed prepared) ;
      astate


(** the closures a callee gave to unknown code, in the execution of the callee where the code called
    them: that execution is speculative, the callee's other execution has the usual effect, so it is
    dropped when one of them cannot be computed *)
and evaluate_translated analysis_data path ~depth pendings astate =
  if List.is_empty pendings then Some astate
  else
    match prepare_all analysis_data.InterproceduralAnalysis.tenv ~depth astate pendings with
    | prepared, [] -> (
      match solve analysis_data path ~depth astate prepared with
      | Result.Ok computed ->
          Some (apply_computed path ~kind:PulseClosureInvocation.Invoked astate computed)
      | Error _ ->
          None )
    | prepared, failed ->
        count_fallbacks (group_fallback failed prepared) ;
        None


(** closures given to unknown code: one execution where the code called them, and one where it did
    not call them yet, which has the usual effect of the call and keeps them for a later unknown
    call. The first one is speculative, and only exists when all of them can be computed. *)
and evaluate_invoked analysis_data path ~depth tenv pendings astate =
  let prepared, failed = prepare_all tenv ~depth astate pendings in
  let computed =
    if List.is_empty failed then
      match solve analysis_data path ~depth astate prepared with
      | Result.Ok computed ->
          computed
      | Error _ ->
          []
    else (
      count_fallbacks (group_fallback failed prepared) ;
      [] )
  in
  let not_called_yet =
    List.fold pendings ~init:astate ~f:(fun astate pending -> apply_usual_effect pending astate)
  in
  let not_called_yet =
    List.fold prepared ~init:not_called_yet
      ~f:(fun astate {pending= {call; location; hist}; closure} ->
        AbductiveDomain.add_closure_record
          {PulseClosureInvocation.kind= Given; closure; call; location; hist}
          astate )
  in
  let not_called_yet =
    let pre_values =
      lazy
        (AbductiveDomain.reachable_addresses_from
           (stack_values ~pre_or_post:`Pre astate)
           astate `Pre )
    in
    List.fold computed ~init:not_called_yet
      ~f:(fun astate ({pending= {call; location; hist}; closure}, eff) ->
        (* callers may see more of what the closure does than this procedure does *)
        if is_empty_effect eff && not (closure_reaches ~pre_values closure) then astate
        else (
          Stats.incr_pulse_closure_held_made () ;
          AbductiveDomain.add_closure_record
            {PulseClosureInvocation.kind= Held; closure; call; location; hist}
            astate ) )
  in
  let only_one =
    List.is_empty computed
    || List.for_all computed ~f:(fun (_, eff) -> is_empty_effect eff)
       && List.for_all pendings ~f:(fun ({kind} : PulseClosureInvocation.pending) ->
           match kind with
           | Invoke {usual= {mode= `NoEffect}} ->
               true
           | Invoke _ | Translated _ | Later _ ->
               false )
  in
  if only_one then [not_called_yet]
  else (
    Stats.incr_pulse_closure_invocation_splits () ;
    let called =
      apply_computed path ~kind:PulseClosureInvocation.Invoked astate computed
      |> AbductiveDomain.set_speculative
    in
    [called; not_called_yet] )


(** the effects of calling the closures [prepared], each any number of times and in any order, from
    [astate]: each round computes every call from the state where all the effects found so far are
    applied, until nothing more changes. When one of them cannot be computed, the whole group falls
    back. *)
and solve analysis_data path ~depth astate prepared =
  let globals =
    AbductiveDomain.Stack.fold
      (fun var vo globals ->
        if Var.is_global var then AbstractValue.Set.add (ValueOrigin.value vo) globals else globals )
      astate AbstractValue.Set.empty
  in
  let evaluate_pending ~depth post = evaluate_closure_invocations analysis_data path ~depth post in
  let call_effect astate_round ({pending= {call; location; hist}; closure} as p) eff =
    let open IResult.Let_syntax in
    let+ eff' =
      closure_call_effect analysis_data path location hist ~call_operator:p.call_operator
        ~visible:p.visible ~visible_memory:p.visible_memory ~globals ~aliases:p.aliases ~closure
        ~fresh_paths:eff.written_privately ~evaluate_pending ~depth astate_round
    in
    L.d_printfln "closure %a by %a: %a" PulseClosureInvocation.pp_closure closure CallEvent.pp call
      pp_closure_effect eff' ;
    (* the cells of a closure the unknown code holds are its own: written by a call, they are
       written in that closure *)
    List.fold eff'.written_privately ~init:eff' ~f:(fun eff' path_to_cell ->
        match
          List.find p.original_cells ~f:(fun (path', _) ->
              List.equal Fieldname.equal path_to_cell path' )
        with
        | Some (_, cell) ->
            {eff' with written= union_edges eff'.written [(cell, Access.Dereference)]}
        | None ->
            eff' )
  in
  let rec rounds n effs =
    if n > max_closure_rounds then Error None
    else (
      Stats.incr_pulse_closure_invocation_rounds () ;
      let astate_round =
        List.fold effs ~init:astate
          ~f:(fun astate ({pending= {call; location; hist; modified}}, eff) ->
            apply_closure_effect path location hist call ~skip:modified
              ~applies_to_edge:(fun _ _ -> true)
              eff astate )
      in
      let step =
        List.map effs ~f:(fun (p, eff) ->
            call_effect astate_round p eff
            |> Result.map ~f:(fun eff' -> (p, eff'))
            |> Result.map_error ~f:(fun reason -> Some (p, reason)) )
        |> Result.all
      in
      match step with
      | Error _ as error ->
          error
      | Result.Ok effs' ->
          if
            List.for_all2_exn effs effs' ~f:(fun (_, eff) (_, eff') ->
                is_included_effect ~sub:eff' ~super:eff )
          then Result.Ok effs
          else
            rounds (n + 1)
              (List.map2_exn effs effs' ~f:(fun (p, eff) (_, eff') -> (p, union_effect eff eff'))) )
  in
  if List.is_empty prepared then Result.Ok []
  else
    match
      PulseReport.silently ~f:(fun () ->
          rounds 1 (List.map prepared ~f:(fun p -> (p, empty_closure_effect))) )
    with
    | Result.Ok effs ->
        List.iter effs ~f:(fun _ -> count_computed ()) ;
        Result.Ok effs
    | Error (Some (p, reason)) ->
        let failed = group_fallback [(p.pending, reason)] prepared in
        count_fallbacks failed ;
        Error failed
    | Error None ->
        let failed = List.map prepared ~f:(fun p -> (p.pending, Stats.RoundCap)) in
        count_fallbacks failed ;
        Error failed


(** [astate] with the computed effects applied, as in an execution where the closures were called;
    an edge of the precondition that this procedure has not read yet is left to the callers *)
and apply_computed path ~kind astate computed =
  let pre_values =
    lazy
      (AbductiveDomain.reachable_addresses_from (stack_values ~pre_or_post:`Pre astate) astate `Pre)
  in
  let materialized astate (addr, access) =
    Option.is_some (AbductiveDomain.Memory.find_edge_opt addr access astate)
    || not (AbstractValue.Set.mem addr (Lazy.force pre_values))
  in
  List.fold computed ~init:astate
    ~f:(fun astate (({pending= {call; location; hist; modified}} as p), eff) ->
      apply_closure_effect path location hist call ~skip:modified ~applies_to_edge:materialized eff
        astate
      |> fun astate -> record_for_callers kind ~pre_values astate p )


let evaluate_pending_closure_invocations analysis_data path astate =
  let in_flight = DLS.get closure_attempts_in_flight in
  in_flight := 0 ;
  match evaluate_closure_invocations analysis_data path ~depth:0 astate with
  | posts ->
      posts
  | exception exn ->
      IExn.reraise_after exn ~f:(fun () ->
          for _ = 1 to !in_flight do
            Stats.incr_pulse_closure_abandoned ()
          done ;
          in_flight := 0 )

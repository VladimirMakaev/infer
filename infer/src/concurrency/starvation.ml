(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

open! IStd
module F = Format
module L = Logging
module MF = MarkupFormatter
module Domain = StarvationDomain

let pname_pp = MF.wrap_monospaced Procname.pp

(* [escaped_formals]: the formals whose value or address the procedure stores in memory or passes
   to calls other than methods of their own class *)
type analysis_data =
  { interproc: StarvationDomain.summary InterproceduralAnalysis.t
  ; formals: FormalMap.t
  ; escaped_formals: Var.Set.t Lazy.t
  ; restoring_guard_formals: Var.Set.t Lazy.t }

let get_escaped_formals proc_desc =
  let formals = Procdesc.get_pvar_formals proc_desc in
  let formal_typ pvar = List.Assoc.find formals ~equal:Pvar.equal pvar in
  let loaded =
    Procdesc.fold_instrs proc_desc ~init:Ident.Map.empty ~f:(fun loaded _ (instr : Sil.instr) ->
        match instr with
        | Load {id; e= Lvar pvar} ->
            formal_typ pvar
            |> Option.value_map ~default:loaded ~f:(fun typ -> Ident.Map.add id (pvar, typ) loaded)
        | _ ->
            loaded )
  in
  let formals_in exp =
    Sequence.append
      (Exp.free_vars exp |> Sequence.filter_map ~f:(fun id -> Ident.Map.find_opt id loaded))
      ( Exp.program_vars exp
      |> Sequence.filter_map ~f:(fun pvar ->
          formal_typ pvar |> Option.map ~f:(fun typ -> (pvar, typ)) ) )
  in
  let is_method_of callee (_, typ) =
    (* The first actual of a direct call is not a receiver in general: a free function or a static
       method has none, so the formal found there can have any type, and a by-value one is not a
       pointer. Only a pointer to the callee's class can be the receiver of a method of it, so
       decide on the pointee instead of assuming there is one. *)
    match (typ : Typ.t) with
    | {desc= Tptr (pointee, _)} ->
        Option.equal Typ.Name.equal (Procname.get_class_type_name callee) (Typ.name pointee)
    | _ ->
        false
  in
  let add_formals ?(keep = fun _ -> false) escaped exp =
    formals_in exp
    |> Sequence.fold ~init:escaped ~f:(fun escaped ((pvar, _) as formal) ->
        if keep formal then escaped else Var.Set.add (Var.of_pvar pvar) escaped )
  in
  (* a constructor storing a formal into a field of its own object is not letting it escape: the
     object has taken custody of the guard, and its destructor is where it is handed back *)
  let is_constructor = Procname.is_constructor (Procdesc.get_proc_name proc_desc) in
  let keeps_in_own_field (e1 : Exp.t) =
    is_constructor && match e1 with Lfield _ -> true | _ -> false
  in
  Procdesc.fold_instrs proc_desc ~init:Var.Set.empty ~f:(fun escaped _ (instr : Sil.instr) ->
      match instr with
      | Store {e1; e2} ->
          if keeps_in_own_field e1 then escaped else add_formals escaped e2
      | Call (_, Const (Cfun callee), receiver :: args, _, _) ->
          let escaped = add_formals ~keep:(is_method_of callee) escaped (fst receiver) in
          List.fold args ~init:escaped ~f:(fun escaped (arg, _) -> add_formals escaped arg)
      | Call (_, _, args, _, _) ->
          List.fold args ~init:escaped ~f:(fun escaped (arg, _) -> add_formals escaped arg)
      | _ ->
          escaped )


(* [restoring_guard_formals]: the guard formals this procedure always leaves as it found them,
   i.e. every [unlock] of them is followed by a [lock] on every path to an exit. Such a guard may
   escape without hiding anything: the procedure hands the lock back before returning, so applying
   its release to the caller only says the lock is down for the span of the call. A procedure that
   releases and walks away, leaving the relock to someone else, is not one of these. *)
let get_restoring_guard_formals proc_desc =
  let formals = Procdesc.get_pvar_formals proc_desc in
  let formal_of_exp =
    let loaded =
      Procdesc.fold_instrs proc_desc ~init:Ident.Map.empty ~f:(fun loaded _ (instr : Sil.instr) ->
          match instr with
          | Load {id; e= Lvar pvar} when List.Assoc.mem formals ~equal:Pvar.equal pvar ->
              Ident.Map.add id pvar loaded
          | _ ->
              loaded )
    in
    fun (exp : Exp.t) ->
      match exp with
      | Var id ->
          Ident.Map.find_opt id loaded
      | Lvar pvar when List.Assoc.mem formals ~equal:Pvar.equal pvar ->
          Some pvar
      | _ ->
          None
  in
  (* the last lock or unlock a node performs on [pvar], if any *)
  let node_effect pvar node =
    Procdesc.Node.get_instrs node
    |> Instrs.fold ~init:None ~f:(fun last (instr : Sil.instr) ->
        match instr with
        | Call (_, Const (Cfun callee), (receiver, _) :: _, _, _)
          when Option.exists (formal_of_exp receiver) ~f:(Pvar.equal pvar) -> (
          match Procname.get_method callee with
          | "lock" ->
              Some `Lock
          | "unlock" ->
              Some `Unlock
          | _ ->
              last )
        | _ ->
            last )
  in
  let nodes = Procdesc.get_nodes proc_desc in
  (* [relocked.(n)]: every path from [n] to an exit locks [pvar] before leaving. Least fixpoint
     from [false], so a loop that never relocks cannot pass by assuming itself. *)
  let relocked_from pvar =
    let rec iterate relocked =
      let relocked', changed =
        List.fold nodes ~init:(relocked, false) ~f:(fun (relocked, changed) node ->
            let value =
              match node_effect pvar node with
              | Some `Lock ->
                  true
              | _ -> (
                match Procdesc.Node.get_succs node with
                | [] ->
                    false
                | succs ->
                    List.for_all succs ~f:(fun succ ->
                        Procdesc.IdMap.find_opt (Procdesc.Node.get_id succ) relocked
                        |> Option.value ~default:false ) )
            in
            let id = Procdesc.Node.get_id node in
            let before = Procdesc.IdMap.find_opt id relocked |> Option.value ~default:false in
            if Bool.equal before value then (relocked, changed)
            else (Procdesc.IdMap.add id value relocked, true) )
      in
      if changed then iterate relocked' else relocked'
    in
    iterate Procdesc.IdMap.empty
  in
  (* a formal qualifies when no node unlocks it without every path onwards locking it again *)
  List.fold formals ~init:Var.Set.empty ~f:(fun restoring (pvar, _) ->
      let unlocks =
        List.filter nodes ~f:(fun node -> Poly.equal (node_effect pvar node) (Some `Unlock))
      in
      if List.is_empty unlocks then restoring
      else
        let relocked = relocked_from pvar in
        let restored_after node =
          match Procdesc.Node.get_succs node with
          | [] ->
              false
          | succs ->
              List.for_all succs ~f:(fun succ ->
                  Procdesc.IdMap.find_opt (Procdesc.Node.get_id succ) relocked
                  |> Option.value ~default:false )
        in
        if List.for_all unlocks ~f:restored_after then Var.Set.add (Var.of_pvar pvar) restoring
        else restoring )


module TransferFunctions (CFG : ProcCfg.S) = struct
  module CFG = CFG
  module Domain = Domain

  type nonrec analysis_data = analysis_data

  let log_parse_error error pname actuals =
    L.debug Analysis Verbose "%s pname:%a actuals:%a@." error Procname.pp pname
      (PrettyPrintable.pp_collection ~pp_item:HilExp.pp)
      actuals


  let hilexp_of_sil ~add_deref (astate : Domain.t) silexp typ =
    (* If there is a structure like this
     * varA -> varB, varB -> SomeConstantLock (static class)
     * and there is code unlock(varB), we want to varB to resolve to SomeConstantLock
     * Unfortuantely, this can't be done directly, because SomeConstantLock is not an access expression
     * so we do it via side effects of constant_var *)
    let constant_var = ref None in
    let f_resolve_id var =
      Domain.VarDomain.get var astate.var_state
      |> Option.bind ~f:(function
        | StarvationDomain.AccessExpressionOrConst.AE exp ->
            Some exp
        | StarvationDomain.AccessExpressionOrConst.Const exp ->
            ( match !constant_var with
            | None ->
                ()
            | Some _e ->
                L.internal_error "Double resolved id %a in expression %a@\n" (Const.pp Pp.text) exp
                  Exp.pp silexp ) ;
            constant_var := Some exp ;
            None )
    in
    let hil = HilExp.of_sil ~include_array_indexes:false ~f_resolve_id ~add_deref silexp typ in
    let hil = match !constant_var with None -> hil | Some c -> HilExp.Constant c in
    hil


  let hilexp_of_sils ~add_deref astate silexps =
    List.map silexps ~f:(fun (exp, typ) -> hilexp_of_sil ~add_deref astate exp typ)


  let rec get_access_expr_or_const (hilexp : HilExp.t) =
    match hilexp with
    | AccessExpression access_exp ->
        Some (Domain.AccessExpressionOrConst.AE access_exp)
    | Constant c ->
        Some (Domain.AccessExpressionOrConst.Const c)
    | Cast (_, hilexp) | Exception hilexp | UnaryOperator (_, hilexp, _) ->
        get_access_expr_or_const hilexp
    | BinaryOperator _ | Closure _ | Sizeof _ ->
        None


  let get_access_expr (hilexp : HilExp.t) =
    match get_access_expr_or_const hilexp with
    | Some (Domain.AccessExpressionOrConst.AE access_exp) ->
        Some access_exp
    | _ ->
        None


  let get_access_expr_list actuals = List.map actuals ~f:get_access_expr

  let do_assume formals assume_exp (astate : Domain.t) =
    let open Domain in
    let add_thread_choice (acc : Domain.t) bool_value =
      let thread = if bool_value then ThreadDomain.UIThread else ThreadDomain.BGThread in
      {acc with thread}
    in
    let add_future_done_choice acc_exp (acc : Domain.t) bool_value =
      AttributeDomain.find_opt acc_exp acc.attributes
      |> Option.bind ~f:(function Attribute.FutureDoneGuard future -> Some future | _ -> None)
      |> Option.value_map ~default:acc ~f:(fun future ->
          let attributes =
            AttributeDomain.add future (Attribute.FutureDoneState bool_value) acc.attributes
          in
          {acc with attributes} )
    in
    let astate =
      match HilExp.get_access_exprs assume_exp with
      | [access_expr] when AttributeDomain.is_thread_guard access_expr astate.attributes ->
          HilExp.eval_boolean_exp access_expr assume_exp
          |> Option.fold ~init:astate ~f:add_thread_choice
      | [access_expr] when AttributeDomain.is_future_done_guard access_expr astate.attributes ->
          HilExp.eval_boolean_exp access_expr assume_exp
          |> Option.fold ~init:astate ~f:(add_future_done_choice access_expr)
      | _ ->
          astate
    in
    match (assume_exp : HilExp.t) with
    | (BinaryOperator (Eq, exp, null) | UnaryOperator (LNot, BinaryOperator (Ne, exp, null), _))
      when HilExp.is_null_literal null ->
        StarvationDomain.null_check formals exp astate
    | (BinaryOperator (Eq, null, exp) | UnaryOperator (LNot, BinaryOperator (Ne, null, exp), _))
      when HilExp.is_null_literal null ->
        StarvationDomain.null_check formals exp astate
    | _ ->
        astate


  (* get attribute of an expression, and if there is none, check if the expression can
     be implicitly ascribed a property (runnable/executor). *)
  let get_exp_attributes tenv exp (astate : Domain.t) =
    let open Domain in
    AttributeDomain.find_opt exp astate.attributes
    |> IOption.if_none_evalopt ~f:(fun () ->
        StarvationModels.get_executor_thread_annotation_constraint tenv exp
        |> Option.map ~f:(fun constr -> Attribute.WorkScheduler constr) )
    |> IOption.if_none_evalopt ~f:(fun () ->
        StarvationModels.get_run_method_from_runnable tenv exp
        |> Option.map ~f:(fun procname -> Attribute.Runnable procname) )


  let do_work_scheduling tenv callee actuals loc (astate : Domain.t) =
    let open Domain in
    let schedule_work (runnable, thread) =
      get_exp_attributes tenv runnable astate
      |> Option.bind ~f:(function Attribute.Runnable procname -> Some procname | _ -> None)
      |> Option.fold ~init:astate ~f:(Domain.schedule_work loc thread)
    in
    let work_opt =
      match get_access_expr_list actuals with
      | Some executor :: Some runnable :: _ when StarvationModels.schedules_work tenv callee ->
          let thread =
            get_exp_attributes tenv executor astate
            |> Option.bind ~f:(function Attribute.WorkScheduler c -> Some c | _ -> None)
            |> Option.value ~default:StarvationModels.ForUnknownThread
          in
          Some (runnable, thread)
      | Some runnable :: _ when StarvationModels.schedules_first_arg_on_ui_thread tenv callee ->
          Some (runnable, StarvationModels.ForUIThread)
      | _ :: Some runnable :: _ when StarvationModels.schedules_second_arg_on_ui_thread tenv callee
        ->
          Some (runnable, StarvationModels.ForUIThread)
      | Some runnable :: _ when StarvationModels.schedules_first_arg_on_bg_thread tenv callee ->
          Some (runnable, StarvationModels.ForNonUIThread)
      | _ ->
          None
    in
    Option.value_map work_opt ~default:astate ~f:schedule_work


  let do_assignment tenv formals lhs_access_exp rhs_exp (astate : Domain.t) =
    let astate =
      get_access_expr rhs_exp
      |> Option.bind ~f:(fun exp -> get_exp_attributes tenv exp astate)
      |> Option.value_map ~default:astate ~f:(fun attribute ->
          let attributes = Domain.AttributeDomain.add lhs_access_exp attribute astate.attributes in
          {astate with attributes} )
      |> Domain.assign_return formals ~lhs:lhs_access_exp ~rhs:rhs_exp
    in
    if HilExp.is_null_literal rhs_exp then astate
    else Domain.set_non_null formals lhs_access_exp astate


  let do_call ?(ignore_lock_state = false) ?release_held_locks
      {interproc= {proc_desc; tenv; analyze_dependency}; formals} lhs callee actuals loc
      (astate : Domain.t) =
    let open Domain in
    let procname = Procdesc.get_proc_name proc_desc in
    let make_ret_attr return_attribute = {empty_summary with return_attribute} in
    let make_thread thread = {empty_summary with thread} in
    let actuals_acc_exps = get_access_expr_list actuals in
    (* A lazy task keeps its meaning when it is copied or moved, and the ordinary way to hand
       one to [blockingWait] is through a local: [auto t = body(); blockingWait(std::move(t))]
       constructs the by-value argument from [t], so the call below sees a fresh temporary and
       not [t] itself. Carry the attribute across that construction, and across [std::move],
       so that waiting on a task held in a variable imports the body just as awaiting it does.
       This only moves an existing attribute onto another expression; the call is then handled
       exactly as before. *)
    let astate =
      let carried =
        List.find_map actuals_acc_exps ~f:(fun acc_exp_opt ->
            let open IOption.Let_syntax in
            let* acc_exp = acc_exp_opt in
            match Domain.AttributeDomain.find_opt acc_exp astate.attributes with
            | Some (Domain.Attribute.LazyCoroutine _ as attribute) ->
                Some attribute
            | _ ->
                None )
      in
      match carried with
      | None ->
          astate
      | Some attribute ->
          let destination =
            if Procname.is_constructor callee then
              (* ...but only into another lazy task. Anything else built FROM a task runs it
                 somewhere else -- a task bound to an executor, or a user awaitable wrapping
                 one -- and must not inherit the body's locks, which is the whole reason those
                 types are not in the list. The object being constructed is the receiver. *)
              if
                Procname.get_class_type_name callee
                |> Option.exists ~f:StarvationModels.is_lazy_coroutine_task_name
              then List.hd actuals_acc_exps |> Option.join
              else None
            else if Procname.is_std_move callee then Some lhs
            else None
          in
          Option.value_map destination ~default:astate ~f:(fun destination ->
              { astate with
                attributes= Domain.AttributeDomain.add destination attribute astate.attributes } )
    in
    let get_returned_executor_summary () =
      StarvationModels.get_returned_executor tenv callee actuals
      |> Option.map ~f:(fun thread_constraint -> make_ret_attr (WorkScheduler thread_constraint))
    in
    let get_thread_assert_summary () =
      match ConcurrencyModels.get_thread_assert_effect callee with
      | BackgroundThread ->
          Some (make_thread BGThread)
      | MainThread ->
          Some (make_thread UIThread)
      | MainThreadIfTrue ->
          Some (make_ret_attr ThreadGuard)
      | UnknownThread ->
          None
    in
    let get_future_is_done_summary () =
      if StarvationModels.is_future_is_done tenv callee actuals then
        List.hd actuals_acc_exps |> Option.join
        |> Option.map ~f:(fun future -> make_ret_attr (FutureDoneGuard future))
      else None
    in
    let get_mainLooper_summary () =
      if StarvationModels.is_getMainLooper tenv callee actuals then
        Some (make_ret_attr (Looper ForUIThread))
      else None
    in
    let get_callee_summary () =
      analyze_dependency callee |> AnalysisResult.to_option
      |> Option.map ~f:(fun (summary : summary) ->
          if ignore_lock_state then {summary with lock_state= LockState.top} else summary )
    in
    let treat_handler_constructor () =
      if StarvationModels.is_handler_constructor tenv callee actuals then
        match actuals_acc_exps with
        | Some receiver :: Some looper :: _ ->
            let constr =
              AttributeDomain.find_opt looper astate.attributes
              |> Option.bind ~f:(function Attribute.Looper c -> Some c | _ -> None)
              |> Option.value ~default:StarvationModels.ForUnknownThread
            in
            let attributes =
              AttributeDomain.add receiver (WorkScheduler constr) astate.attributes
            in
            Some {astate with attributes}
        | _ ->
            None
      else None
    in
    let treat_thread_constructor () =
      if StarvationModels.is_thread_constructor tenv callee actuals then
        match actuals_acc_exps with
        | Some receiver :: rest ->
            ( match rest with
              | Some exp1 :: Some exp2 :: _ ->
                  (* two additional arguments, either could be a runnable, see docs *)
                  [exp1; exp2]
              | Some runnable :: _ ->
                  (* either just one argument, or more but 2nd is not an access expression *)
                  [runnable]
              | _ ->
                  [] )
            |> List.map ~f:(fun r () -> StarvationModels.get_run_method_from_runnable tenv r)
            |> IList.eval_until_first_some
            |> Option.map ~f:(fun procname ->
                let attributes =
                  AttributeDomain.add receiver (Runnable procname) astate.attributes
                in
                {astate with attributes} )
        | _ ->
            None
      else None
    in
    (* Creating a lazy coroutine does not run its body: the frontend translates ramp and body as
       one procedure, so the callee's summary holds the BODY's critical pairs while at this call
       the task has only been built. Import nothing, and mark the value with what it will run so
       that an await or a blockingWait can import it there. Handing the task to an executor needs
       no handling: nothing was imported in the first place, which is the deferred behaviour. *)
    let treat_lazy_coroutine_creation () =
      match get_callee_summary () with
      | Some ({is_lazy_coroutine= true} : summary) ->
          (* a task is a by-value struct, so the callee is given an added return parameter and
             the value arrives through a temporary, not through the call's result ident; that
             temporary is what an await below will name *)
          let returned_exp =
            let has_added_return_param =
              Attributes.load callee
              |> Option.exists ~f:(fun (a : ProcAttributes.t) -> a.has_added_return_param)
            in
            if has_added_return_param then
              List.last actuals_acc_exps |> Option.join |> Option.value ~default:lhs
            else lhs
          in
          let task_is_returned =
            (* The attribute is intra-procedural, so if the task leaves as this procedure's
               return value we lose track of it and cannot re-import the body where it is
               finally awaited. Fall through to the ordinary call handling in that case: that
               is what happened before this change, and losing a real report is worse than
               keeping a creation-site one the caller may later turn out not to deserve. *)
            let attributes = Procdesc.get_attributes proc_desc in
            attributes.ProcAttributes.has_added_return_param
            &&
            match HilExp.AccessExpression.get_base returned_exp with
            | Var.ProgramVar pvar, _ ->
                List.last attributes.ProcAttributes.formals
                |> Option.exists ~f:(fun (name, _, _) -> Mangled.equal name (Pvar.get_name pvar))
            | Var.LogicalVar _, _ ->
                false
          in
          if task_is_returned then None
          else
            Some
              { astate with
                attributes=
                  Domain.AttributeDomain.add returned_exp
                    (Domain.Attribute.LazyCoroutine (callee, actuals))
                    astate.attributes }
      | _ ->
          None
    in
    (* ... and the places that DO run it on this thread: [co_await task] and
       [folly::coro::blockingWait(task)]. Whatever the body locks is held right here. *)
    let treat_coroutine_execution () =
      let runs_task_inline =
        Procname.equal callee BuiltinDecl.__builtin_cxx_co_await
        || StarvationModels.is_coroutine_blocking_wait callee
      in
      if runs_task_inline then
        List.find_map actuals_acc_exps ~f:(fun acc_exp_opt ->
            let open IOption.Let_syntax in
            let* acc_exp = acc_exp_opt in
            let* attribute = Domain.AttributeDomain.find_opt acc_exp astate.attributes in
            match (attribute : Domain.Attribute.t) with
            | LazyCoroutine (coro_procname, creation_actuals) ->
                let+ coro_summary = analyze_dependency coro_procname |> AnalysisResult.to_option in
                let subst =
                  (* the body's locks are written in terms of the COROUTINE's formals, so they
                     have to be substituted with the arguments it was created with; the only
                     actual here is the task itself *)
                  Lock.make_normalised_subst tenv ~guard_lock:(Domain.get_guard_lock astate) formals
                    creation_actuals
                in
                (* name the coroutine, not the await builtin, in the trace *)
                let callsite = CallSite.make coro_procname loc in
                Domain.integrate_summary ?release_held_locks ~tenv ~procname ~lhs ~subst formals
                  callsite astate coro_summary
            | _ ->
                None )
      else None
    in
    let treat_assume () =
      if StarvationModels.is_assume_true tenv callee actuals then
        List.hd actuals |> Option.map ~f:(fun exp -> do_assume formals exp astate)
      else None
    in
    let treat_arbitrary_code_exec () =
      if StarvationModels.may_execute_arbitrary_code tenv callee actuals then
        StarvationDomain.arbitrary_code_execution ~callee ~loc astate |> Option.some
      else None
    in
    (* constructor calls are special-cased because they side-effect the receiver and do not
       return anything *)
    let treat_modeled_summaries () =
      IList.eval_until_first_some
        [ get_returned_executor_summary
        ; get_thread_assert_summary
        ; get_future_is_done_summary
        ; get_mainLooper_summary
        ; get_callee_summary ]
      |> Option.map ~f:(fun summary ->
          let subst =
            Lock.make_normalised_subst tenv ~guard_lock:(Domain.get_guard_lock astate) formals
              actuals
          in
          let callsite = CallSite.make callee loc in
          Domain.integrate_summary ?release_held_locks ~tenv ~procname ~lhs ~subst formals callsite
            astate summary
          |> Domain.bind_return_alias ~callee ~lhs actuals summary )
    in
    IList.eval_until_first_some
      [ treat_handler_constructor
      ; treat_thread_constructor
      ; treat_coroutine_execution
      ; treat_lazy_coroutine_creation
      ; treat_assume
      ; treat_arbitrary_code_exec
      ; treat_modeled_summaries ]
    |> Option.value ~default:astate


  let is_cpp_constructor = function
    | Procname.ObjC_Cpp {kind= CPPConstructor _} ->
        true
    | _ ->
        false


  let is_rooted_at_formal_or_global formals acc_exp =
    let ((var, _) as base) = HilExp.AccessExpression.get_base acc_exp in
    Var.is_global var || FormalMap.is_formal base formals


  (** Like [do_call], but infers scoped guards from summaries. A constructor called on a local
      object, or a call returning one by value, that leaves exactly one lock held which the caller
      can express makes the object a guard of that lock if its destructor releases exactly one lock.
      Other locks left held by constructing an object not rooted at a formal or a global are
      released at once, as their release through the object cannot be expressed. A method called on
      a guard that releases (or acquires) exactly one lock the caller cannot express, ie one reached
      through the guard, unlocks (or locks) the guard. *)
  let do_call_with_inferred_guards
      ({interproc= {proc_desc; tenv; analyze_dependency}; formals} as analysis_data)
      ~assign_last_arg lhs callee actuals loc (astate : Domain.t) =
    let procname = Procdesc.get_proc_name proc_desc in
    let get_lock_state pname =
      analyze_dependency pname |> AnalysisResult.to_option
      |> Option.map ~f:(fun (summary : Domain.summary) -> summary.lock_state)
    in
    let lock_in_caller lock =
      let guard_lock = Domain.get_guard_lock astate in
      Domain.Lock.(apply_subst (make_normalised_subst tenv ~guard_lock formals actuals) lock)
    in
    (* the mode in which a callee leaving a single lock held holds it *)
    let held_mode lock_state =
      Option.bind lock_state ~f:(fun lock_state ->
          Domain.LockState.get_single_held_lock lock_state
          |> Option.map ~f:(Domain.LockState.get_held_mode lock_state) )
      |> Option.value ~default:ConcurrencyModels.UnknownMode
    in
    let destructor_releases_one_lock (obj : HilExp.t) =
      match obj with
      | AccessExpression
          (AddressOf (Base (_, {Typ.desc= Tstruct name | Tptr ({desc= Tstruct name}, _)}))) ->
          Tenv.lookup tenv name
          |> Option.bind ~f:(fun ({methods} : Struct.t) ->
              List.find_map methods ~f:(fun meth ->
                  let pname = Struct.name_of_tenv_method meth in
                  Option.some_if (Procname.is_destructor pname) pname ) )
          |> Option.bind ~f:get_lock_state
          |> Option.exists ~f:(fun lock_state ->
              (* a may-release: this only asks what KIND of class this is, and a destructor that
                 releases under a flag is still the releasing half of a guard. The release itself
                 is applied by [remove_guard] when the destructor runs, not from here. *)
              Option.is_some (Domain.LockState.get_single_may_unlocked_lock lock_state) )
      | _ ->
          false
    in
    (* the mirror of [destructor_releases_one_lock]: a reverse lock's destructor takes a lock *)
    let destructor_acquires_one_lock (obj : HilExp.t) =
      match obj with
      | AccessExpression
          (AddressOf (Base (_, {Typ.desc= Tstruct name | Tptr ({desc= Tstruct name}, _)}))) ->
          Tenv.lookup tenv name
          |> Option.bind ~f:(fun ({methods} : Struct.t) ->
              List.find_map methods ~f:(fun meth ->
                  let pname = Struct.name_of_tenv_method meth in
                  Option.some_if (Procname.is_destructor pname) pname ) )
          |> Option.bind ~f:get_lock_state
          |> Option.exists ~f:(fun lock_state ->
              Option.is_some (Domain.LockState.get_single_held_lock lock_state) )
      | _ ->
          false
    in
    let is_constructor = is_cpp_constructor callee in
    let initialised_object =
      if is_constructor then List.hd actuals
      else if assign_last_arg then List.last actuals
      else None
    in
    match (callee, actuals) with
    | Procname.ObjC_Cpp {kind= CPPDestructor _}, guard :: _
      when Domain.is_reverse_guard astate guard ->
        let astate = do_call ~ignore_lock_state:true analysis_data lhs callee actuals loc astate in
        Domain.remove_reverse_guard ~tenv ~procname ~loc astate guard
    | Procname.ObjC_Cpp {kind= CPPDestructor _}, guard :: _ when Domain.is_guard astate guard ->
        let astate = do_call ~ignore_lock_state:true analysis_data lhs callee actuals loc astate in
        Domain.remove_guard astate guard
    | Procname.ObjC_Cpp {kind= CPPMethod _}, guard :: _ when Domain.is_guard astate guard ->
        let astate = do_call analysis_data lhs callee actuals loc astate in
        let lock_state = get_lock_state callee in
        let has_single_guard_lock get_single_lock =
          Option.bind lock_state ~f:get_single_lock
          |> Option.exists ~f:(fun lock -> Option.is_none (lock_in_caller lock))
        in
        if has_single_guard_lock Domain.LockState.get_single_unlocked_lock then
          Domain.unlock_guard astate guard
        else if has_single_guard_lock Domain.LockState.get_single_held_lock then
          let mode = held_mode lock_state in
          Domain.lock_guard ~procname ~loc ~mode tenv astate guard
        else if Option.exists lock_state ~f:Domain.LockState.is_top then
          (* A wrapped built-in guard can leave no lock state in its method summary. Keep the
             body's critical pairs, but use its scoped capability contract for this guard. *)
          match ConcurrencyModels.get_scoped_capability_lock_effect tenv callee actuals with
          | Unlock [declared_guard] when HilExp.equal declared_guard guard ->
              Domain.unlock_guard astate guard
          | Lock [declared_guard] when HilExp.equal declared_guard guard ->
              Domain.lock_guard ~procname ~loc
                ~mode:(ConcurrencyModels.get_lock_mode callee)
                tenv astate guard
          | _ ->
              astate
        else astate
    | _ -> (
      match initialised_object with
      | Some obj
        when not (get_access_expr obj |> Option.exists ~f:(is_rooted_at_formal_or_global formals))
        -> (
          let guard_lock =
            match (obj : HilExp.t) with
            | AccessExpression (AddressOf (Base (ProgramVar _, _))) ->
                get_lock_state callee
                |> Option.bind ~f:Domain.LockState.get_single_held_lock
                |> Option.bind ~f:lock_in_caller
                |> Option.filter ~f:(fun _ -> destructor_releases_one_lock obj)
            | _ ->
                None
          in
          let reverse_guard_lock =
            match (obj : HilExp.t) with
            | AccessExpression (AddressOf (Base (ProgramVar _, _))) ->
                get_lock_state callee
                |> Option.bind ~f:Domain.LockState.get_single_unlocked_lock
                |> Option.bind ~f:lock_in_caller
                |> Option.filter ~f:(fun _ -> destructor_acquires_one_lock obj)
            | _ ->
                None
          in
          match (guard_lock, reverse_guard_lock) with
          | _, Some lock ->
              let astate =
                do_call ~ignore_lock_state:true analysis_data lhs callee actuals loc astate
              in
              Domain.add_reverse_guard astate obj [lock]
          | Some lock, None ->
              let astate =
                do_call ~ignore_lock_state:true analysis_data lhs callee actuals loc astate
              in
              let mode = held_mode (get_lock_state callee) in
              Domain.add_guard ~acquire_now:true ~procname ~loc ~mode tenv astate obj [lock]
          | None, None ->
              do_call ~release_held_locks:is_constructor analysis_data lhs callee actuals loc astate
          )
      | _ ->
          do_call analysis_data lhs callee actuals loc astate )


  let do_metadata (metadata : Sil.instr_metadata) astate =
    match metadata with ExitScope (vars, _) -> Domain.remove_dead_vars astate vars | _ -> astate


  let do_load tenv formals ~lhs rhs_exp rhs_typ (astate : Domain.t) =
    let lhs_var = fst lhs in
    let add_deref = match (lhs_var : Var.t) with LogicalVar _ -> true | ProgramVar _ -> false in
    let rhs_hil_exp =
      match hilexp_of_sil ~add_deref astate rhs_exp rhs_typ with
      | AccessExpression acc_exp as hil_exp ->
          Domain.FieldAliases.get acc_exp astate.field_aliases
          |> Option.value_map ~default:hil_exp ~f:(fun alias -> HilExp.AccessExpression alias)
      | hil_exp ->
          hil_exp
    in
    let astate =
      get_access_expr_or_const rhs_hil_exp
      |> Option.value_map ~default:astate ~f:(fun acc_exp ->
          {astate with var_state= Domain.VarDomain.set lhs_var acc_exp astate.var_state} )
    in
    let lhs_hil_acc_exp = HilExp.AccessExpression.base lhs in
    do_assignment tenv formals lhs_hil_acc_exp rhs_hil_exp astate


  let do_field_store formals typ lhs_acc_exp rhs_exp (astate : Domain.t) =
    let stored_pointer =
      match (lhs_acc_exp : HilExp.AccessExpression.t) with
      | FieldOffset _ when Typ.is_pointer typ && is_rooted_at_formal_or_global formals lhs_acc_exp
        ->
          get_access_expr rhs_exp |> Option.filter ~f:(is_rooted_at_formal_or_global formals)
      | _ ->
          None
    in
    { astate with
      field_aliases= Domain.FieldAliases.assign lhs_acc_exp stored_pointer astate.field_aliases }


  (** the callee may store into the memory reachable from its actuals, eg [this->mutex_] through
      [this] or through another pointer to the same object *)
  let forget_field_aliases_reachable_from tenv actuals (astate : Domain.t) =
    let forget_fields_of_pointee field_aliases actual =
      match
        get_access_expr actual
        |> Option.bind ~f:(fun exp -> HilExp.AccessExpression.get_typ exp tenv)
      with
      | Some {Typ.desc= Tptr ({desc= Tstruct name}, _)} ->
          Domain.FieldAliases.forget_fields field_aliases ~f:(fun field ->
              Tenv.mem_supers tenv name ~f:(fun super _ ->
                  Typ.Name.equal super (Fieldname.get_class_name field) ) )
      | _ ->
          field_aliases
    in
    let field_aliases =
      List.fold actuals ~init:astate.field_aliases ~f:(fun field_aliases actual ->
          let field_aliases = forget_fields_of_pointee field_aliases actual in
          get_access_expr actual
          |> Option.bind ~f:(fun acc_exp ->
              HilExp.AccessExpression.add_access acc_exp MemoryAccess.Dereference )
          |> Option.value_map ~default:field_aliases ~f:(fun pointee ->
              Domain.FieldAliases.assign pointee None field_aliases ) )
    in
    {astate with field_aliases}


  let do_cast tenv formals id base_typ actuals astate =
    match actuals with
    | [(e, typ); _sizeof] ->
        do_load tenv formals ~lhs:(Var.of_id id, base_typ) e typ astate
    | _ ->
        astate


  let check_function_pointer_model fn_ptr =
    match Config.starvation_c_function_pointer_models with
    | `Assoc models ->
        let pointer_name : string = Format.asprintf "%a" HilExp.pp fn_ptr in
        List.find_map
          ~f:(function
            | model_pointer_name, `String model_target
              when String.equal model_pointer_name pointer_name ->
                L.debug Analysis Verbose "Mapping %s -> %s" pointer_name model_target ;
                Some model_target
            | _ ->
                None )
          models
    | _ ->
        None


  let do_function_pointer_call analysis_data loc id typ fn_ptr sil_actuals astate =
    let ret_base = (Var.of_id id, typ) in
    let ret_exp = HilExp.AccessExpression.base ret_base in
    let actuals = hilexp_of_sils ~add_deref:false astate sil_actuals in
    let astate =
      match hilexp_of_sils ~add_deref:false astate [fn_ptr] with
      | [] ->
          astate
      | fn_ptr :: _rest -> (
        match check_function_pointer_model fn_ptr with
        | Some model_target ->
            let callee = Procname.from_string_c_fun model_target in
            do_call analysis_data ret_exp callee actuals loc astate
        | None ->
            astate )
    in
    astate


  let exec_instr (astate : Domain.t)
      ( {interproc= {proc_desc; tenv}; formals; escaped_formals; restoring_guard_formals} as
        analysis_data ) _ _ instr =
    let open ConcurrencyModels in
    let open StarvationModels in
    let get_lock_path = Domain.Lock.make_normalised tenv formals in
    let procname = Procdesc.get_proc_name proc_desc in
    let is_java = Procname.is_java procname in
    let do_lock ~mode locks loc astate =
      List.filter_map ~f:get_lock_path locks |> Domain.acquire ~tenv astate ~procname ~loc ~mode
    in
    let do_unlock locks astate = List.filter_map ~f:get_lock_path locks |> Domain.release astate in
    (* a guard passed by reference stands for its lock, which callers substitute, unless the
       guard escapes and may be relocked later, eg by a reverse lock. A destructor may also name
       one through a field of its object, as a reverse lock names the guard it keeps as [this->l_]:
       the destructor is the last point at which that object acts, so unlike an ordinary method it
       cannot be leaving the retaking to a later call of its own *)
    let is_destructor = Procname.is_destructor (Procdesc.get_proc_name proc_desc) in
    let is_guard_parameter (guard : HilExp.t) =
      match guard with
      | AccessExpression access_exp ->
          let ((var, _) as base) = HilExp.AccessExpression.get_base access_exp in
          (match access_exp with Base _ -> true | _ -> is_destructor)
          && FormalMap.is_formal base formals
          && (not (Domain.is_guard astate guard))
          && ( (not (Var.Set.mem var (Lazy.force escaped_formals)))
             || Var.Set.mem var (Lazy.force restoring_guard_formals) )
      | _ ->
          false
    in
    match (instr : Sil.instr) with
    | Metadata metadata ->
        do_metadata metadata astate
    | Prune (exp, _loc, _then_branch, _if_kind) ->
        let hil_exp = hilexp_of_sil ~add_deref:false astate exp StdTyp.boolean in
        do_assume formals hil_exp astate
    | Load {id} when Ident.is_none id ->
        astate
    | Load {id; e; typ} ->
        do_load tenv formals ~lhs:(Var.of_id id, typ) e typ astate
    | Store {e1= Lvar lhs_pvar; typ; e2} when Pvar.is_ssa_frontend_tmp lhs_pvar ->
        do_load tenv formals ~lhs:(Var.of_pvar lhs_pvar, typ) e2 typ astate
    | Store {e1; typ; e2} ->
        let rhs_hil_exp = hilexp_of_sil ~add_deref:false astate e2 typ in
        hilexp_of_sil ~add_deref:true astate e1 (Typ.mk_ptr typ)
        |> get_access_expr
        |> Option.value_map ~default:astate ~f:(fun lhs_hil_acc_exp ->
            let astate =
              if is_cpp_constructor procname then
                do_field_store formals typ lhs_hil_acc_exp rhs_hil_exp astate
              else astate
            in
            do_assignment tenv formals lhs_hil_acc_exp rhs_hil_exp astate )
    | Call (_, Const (Cfun callee), actuals, _, _)
      when should_skip_analysis tenv callee (hilexp_of_sils ~add_deref:false astate actuals) ->
        astate
    | Call ((id, base_typ), Const (Cfun callee), actuals, _, _)
      when Procname.equal callee BuiltinDecl.__cast ->
        do_cast tenv formals id base_typ actuals astate
    | Call ((id, typ), Const (Cfun callee), fn_ptr :: fn_args, loc, _)
      when Procname.equal callee BuiltinDecl.__call_c_function_ptr ->
        do_function_pointer_call analysis_data loc id typ fn_ptr fn_args astate
    | Call ((id, typ), Const (Cfun callee), sil_actuals, loc, {CallFlags.cf_assign_last_arg}) -> (
        let ret_base = (Var.of_id id, typ) in
        let actuals = hilexp_of_sils ~add_deref:false astate sil_actuals in
        let astate = forget_field_aliases_reachable_from tenv actuals astate in
        let lock_effect =
          match get_lock_effect callee actuals with
          | NoEffect
            when (not is_java) && (Procname.is_constructor callee || Procname.is_destructor callee)
            ->
              (* a guard whose constructor or destructor is defined: believe what it declares *)
              ConcurrencyModels.get_scoped_capability_lock_effect tenv callee actuals
          | lock_effect ->
              lock_effect
        in
        let mode = lazy (get_lock_mode callee) in
        match lock_effect with
        | Lock [guard] when Domain.is_guard astate guard ->
            (* a method of a scoped capability with [acquire_capability] and no argument *)
            Domain.lock_guard tenv astate guard ~procname ~loc ~mode:(Lazy.force mode)
        | Lock [guard] when is_guard_parameter guard ->
            get_lock_path guard
            |> Option.value_map ~default:astate
                 ~f:(Domain.acquire_or_restore ~tenv astate ~procname ~loc ~mode:(Lazy.force mode))
        | Lock locks ->
            do_lock ~mode:(Lazy.force mode) locks loc astate
        | GuardLock guard when is_guard_parameter guard ->
            get_lock_path guard
            |> Option.value_map ~default:astate
                 ~f:(Domain.acquire_or_restore ~tenv astate ~procname ~loc ~mode:(Lazy.force mode))
        | GuardLock guard ->
            Domain.lock_guard tenv astate guard ~procname ~loc ~mode:(Lazy.force mode)
        | GuardTransfer {guard; from} ->
            Domain.transfer_guard astate ~guard ~from
        | GuardConstruct {guard; locks; acquire_now} ->
            let lock_paths = List.filter_map locks ~f:get_lock_path in
            if List.length lock_paths < List.length locks then
              log_parse_error "Couldn't parse lock in guard constructor" callee actuals ;
            if List.is_empty lock_paths then astate
            else
              Domain.add_guard tenv astate guard lock_paths ~acquire_now ~procname ~loc
                ~mode:(Lazy.force mode)
        | Unlock [guard] when Domain.is_guard astate guard ->
            Domain.unlock_guard astate guard
        | Unlock locks ->
            do_unlock locks astate
        | GuardUnlock guard when is_guard_parameter guard ->
            do_unlock [guard] astate
        | GuardUnlock guard ->
            Domain.unlock_guard astate guard
        | GuardDestroy guard ->
            Domain.remove_guard astate guard
        | LockedIfTrue _ | LockedIfZero _ | GuardLockedIfTrue _ ->
            astate
        | NoEffect when is_synchronized_library_call tenv callee ->
            (* model a synchronized call without visible internal behaviour *)
            let locks = List.hd actuals |> Option.to_list in
            do_lock ~mode:Exclusive locks loc astate |> do_unlock locks
        | NoEffect when is_java && is_strict_mode_violation tenv callee actuals ->
            Domain.strict_mode_call ~callee ~loc astate
        | NoEffect when is_java && is_monitor_wait tenv callee actuals ->
            Domain.wait_on_monitor ~loc formals actuals astate
        | NoEffect when is_java && is_future_get tenv callee actuals ->
            Domain.future_get ~callee ~loc actuals astate
        | NoEffect when is_java ->
            let ret_exp = HilExp.AccessExpression.base ret_base in
            let astate = do_work_scheduling tenv callee actuals loc astate in
            if may_block tenv callee actuals then Domain.blocking_call ~callee ~loc astate
            else if may_do_ipc tenv callee actuals then Domain.ipc ~callee ~loc astate
            else if is_regex_op tenv callee actuals then Domain.regex_op ~callee ~loc astate
            else do_call analysis_data ret_exp callee actuals loc astate
        | NoEffect ->
            (* in C++/Obj C we only care about deadlocks, not starvation errors *)
            let ret_exp = HilExp.AccessExpression.base ret_base in
            do_call_with_inferred_guards analysis_data ~assign_last_arg:cf_assign_last_arg ret_exp
              callee actuals loc astate )
    | Call ((id, _), _, _, _, _) ->
        (* call havocs LHS *)
        Domain.remove_dead_vars astate [Var.of_id id]


  let pp_session_name _node fmt = F.pp_print_string fmt "starvation"
end

module Analyzer = AbstractInterpreter.MakeRPO (TransferFunctions (ProcCfg.Normal))

(** Compute the attributes (of static variables) set up by the class initializer. *)
let set_class_init_attributes procname (astate : Domain.t) =
  let open Domain in
  let attributes =
    ConcurrencyUtils.get_java_class_initializer_summary_of procname
    |> Option.value_map ~default:AttributeDomain.top ~f:(fun summary -> summary.attributes)
  in
  ({astate with attributes} : t)


(** Compute the attributes of instance variables that all constructors agree on. *)
let set_constructor_attributes ({InterproceduralAnalysis.proc_desc} as interproc) (astate : Domain.t)
    =
  let procname = Procdesc.get_proc_name proc_desc in
  let open Domain in
  (* make a local [this] variable, for replacing all constructor attribute map keys' roots *)
  let local_this = Pvar.mk Mangled.this procname |> Var.of_pvar in
  let make_local exp =
    (* contract here matches that of [StarvationDomain.summary_of_astate] *)
    let var, typ = HilExp.AccessExpression.get_base exp in
    if Var.is_global var then
      (* let expressions rooted at globals unchanged, these are probably from class initialiser *)
      exp
    else (
      assert (Var.is_this var) ;
      HilExp.AccessExpression.replace_base ~remove_deref_after_base:false (local_this, typ) exp )
  in
  let localize_attrs attributes =
    AttributeDomain.(fold (fun exp attr acc -> add (make_local exp) attr acc) attributes empty)
  in
  let attributes =
    ConcurrencyUtils.get_java_constructor_summaries_of interproc
    (* make instances of [this] local to the current procedure and select only the attributes *)
    |> List.map ~f:(fun (summary : Domain.summary) -> localize_attrs summary.attributes)
    (* join all the attribute maps together *)
    |> List.reduce ~f:AttributeDomain.join
    |> Option.value ~default:AttributeDomain.top
  in
  {astate with attributes}


let set_initial_attributes ({InterproceduralAnalysis.proc_desc} as interproc) astate =
  let procname = Procdesc.get_proc_name proc_desc in
  if not Config.starvation_whole_program then astate
  else
    match procname with
    | Procname.Java java_pname when Procname.Java.is_class_initializer java_pname ->
        (* we are analyzing the class initializer, don't go through on-demand again *)
        astate
    | Procname.Java java_pname when Procname.Java.(is_constructor java_pname || is_static java_pname)
      ->
        (* analyzing a constructor or static method, so we need the attributes established by the
           class initializer *)
        set_class_init_attributes interproc astate
    | Procname.Java _ ->
        (* we are analyzing an instance method, so we need constructor-established attributes
           which will include those by the class initializer *)
        set_constructor_attributes interproc astate
    | _ ->
        astate


let analyze_procedure ({InterproceduralAnalysis.proc_desc; tenv} as interproc) =
  let procname = Procdesc.get_proc_name proc_desc in
  if StarvationModels.should_skip_analysis tenv procname [] then None
  else
    let formals = FormalMap.make (Procdesc.get_attributes proc_desc) in
    let escaped_formals = lazy (get_escaped_formals proc_desc) in
    let restoring_guard_formals = lazy (get_restoring_guard_formals proc_desc) in
    let proc_data = {interproc; formals; escaped_formals; restoring_guard_formals} in
    let loc = Procdesc.get_loc proc_desc in
    let locks_for_synchronized_proc =
      if Procdesc.is_java_synchronized proc_desc || Procdesc.is_csharp_synchronized proc_desc then
        Domain.Lock.make_java_synchronized formals procname |> Option.to_list
      else []
    in
    let set_lock_state_for_synchronized_proc astate =
      Domain.acquire ~tenv astate ~procname ~loc ~mode:ConcurrencyModels.Exclusive
        locks_for_synchronized_proc
    in
    let release_lock_state_for_synchronized_proc astate =
      Domain.release astate locks_for_synchronized_proc
    in
    let set_thread_status_by_annotation (astate : Domain.t) =
      let thread =
        if ConcurrencyModels.annotated_as_worker_thread tenv procname then
          Domain.ThreadDomain.BGThread
        else if
          ConcurrencyModels.runs_on_ui_thread tenv procname
          && not (StarvationModels.is_android_background_callback tenv procname)
        then Domain.ThreadDomain.UIThread
        else
          ConcurrencyModels.annotated_as_named_thread procname
          |> Option.value_map ~f:(fun n -> Domain.ThreadDomain.NamedThread n) ~default:astate.thread
      in
      {astate with thread}
    in
    let set_ignore_blocking_calls_flag astate =
      if StarvationModels.is_annotated_nonblocking tenv procname then
        Domain.set_ignore_blocking_calls_flag astate
      else astate
    in
    let initial =
      Domain.initial
      (* set the attributes of instance variables set up by all constructors or the class initializer *)
      |> set_initial_attributes interproc
      |> set_lock_state_for_synchronized_proc |> set_thread_status_by_annotation
      |> set_ignore_blocking_calls_flag
    in
    Analyzer.compute_post proc_data ~initial proc_desc
    |> Option.map ~f:release_lock_state_for_synchronized_proc
    |> Option.map ~f:(Domain.summary_of_astate proc_desc)


(** A lock named independently of how a particular procedure spells it. [this->sessionMutex_],
    [this->sessionTracker_->sessionMutex_] and [this->tracker_->sessionMutex_] all denote the field
    [sessionMutex_] declared in [SessionTracker], so they get the same name. Two deadlock reports
    about the same unordered pair of canonical locks describe one root cause, whichever side of the
    pair they were found from and whichever caller they were found at. *)
module CanonicalLock = struct
  type t =
    | Field of Fieldname.t
    | Global of (Mangled.t * Typ.template_spec_info * SourceFile.t option)
    | Other of Domain.Lock.t
        (** a class object, or an address with neither a last field nor a global root. Keeping the
            address itself makes the name injective, so two locks that cannot be shown to be the
            same field are never merged. *)
  [@@deriving compare]

  let make lock =
    match Domain.Lock.get_last_field_or_global lock with
    | Some (First field) ->
        Field field
    | Some (Second global) ->
        Global (Domain.Lock.global_key global)
    | None ->
        Other lock


  let describe fmt = function
    | Field field ->
        MF.wrap_monospaced
          (fun fmt field ->
            F.fprintf fmt "%s::%s"
              (Typ.Name.name (Fieldname.get_class_name field))
              (Fieldname.get_field_name field) )
          fmt field
    | Global (mangled, _, _) ->
        MF.wrap_monospaced Mangled.pp fmt mangled
    | Other lock ->
        Domain.Lock.describe fmt lock
end

(** What a deadlock report is about: the kind of deadlock, and the unordered pair of canonical locks
    it is between. The kind is part of it because the pair alone does not separate the two kinds. An
    inversion between two distinct objects of one field, [a_.mutex_] against [b_.mutex_], has the
    canonical pair [(l, l)], exactly like a self deadlock on that field; both are real and both must
    be reported. *)
module CanonicalKey = struct
  type t =
    | SelfDeadlock of CanonicalLock.t
    | Inversion of CanonicalLock.t * CanonicalLock.t  (** ordered, so [(l, m)] and [(m, l)] agree *)
    | Cycle of CanonicalLock.t list
        (** the locks of a lock-order cycle of three or more locks, in the order the cycle takes
            them and rotated to start at the least, so that the cycle found from any of its locks is
            one key; not closed under reversal, as a cycle and its reverse are two lock orders *)
  [@@deriving compare]

  let self_deadlock lock = SelfDeadlock (CanonicalLock.make lock)

  let inversion lock other_lock =
    let l = CanonicalLock.make lock and m = CanonicalLock.make other_lock in
    if CanonicalLock.compare l m <= 0 then Inversion (l, m) else Inversion (m, l)


  (** the [n] rotations of a list of length [n] *)
  let rotations l =
    List.mapi l ~f:(fun i _ ->
        let prefix, suffix = List.split_n l i in
        suffix @ prefix )


  let cycle locks =
    let locks = List.map locks ~f:CanonicalLock.make in
    Cycle
      ( rotations locks
      |> List.min_elt ~compare:[%compare: CanonicalLock.t list]
      |> Option.value ~default:locks )


  (** names the locks this report stands for, so the reader can see what else it covers. The report
      itself keeps naming the concrete locks of one representative site: a canonical name says which
      field deadlocks, not which objects. *)
  let describe_scope fmt = function
    | SelfDeadlock l ->
        F.fprintf fmt "%a" CanonicalLock.describe l
    | Inversion (l, m) when Int.equal 0 (CanonicalLock.compare l m) ->
        (* two objects of one field, so naming it twice would say nothing *)
        F.fprintf fmt "two objects of %a" CanonicalLock.describe l
    | Inversion (l, m) ->
        F.fprintf fmt "%a and %a" CanonicalLock.describe l CanonicalLock.describe m
    | Cycle locks ->
        F.fprintf fmt "the cycle %a"
          (F.pp_print_list
             ~pp_sep:(fun fmt () -> F.pp_print_string fmt ", ")
             CanonicalLock.describe )
          locks
end

(** per-file report map, which takes care of deduplication *)
module ReportMap : sig
  type t

  val empty : t

  (** The report is at the first location; if that is a call that returned holding a lock, the
      locations down the call chain to the lock follow. With deduplication, one report is kept per
      issue type and list of locations. *)
  type report_add_t =
    Tenv.t -> ProcAttributes.t -> Location.t list -> Errlog.loc_trace -> string -> t -> t

  val add_arbitrary_code_execution_under_lock : report_add_t

  val add_deadlock :
       Tenv.t
    -> ProcAttributes.t
    -> CanonicalKey.t
    -> canonical_message:string
    -> Location.t list
    -> Errlog.loc_trace
    -> string
    -> t
    -> t
  (** [canonical_message] is used instead of [message] when deduplicating: it names the concrete
      locks of this site, as [message] does, and adds the canonical locks the one kept report stands
      for *)

  val fold_deadlock_keys : t -> init:'a -> f:(CanonicalKey.t -> 'a -> 'a) -> 'a
  (** the canonical keys of the deadlocks added, which are reported unless suppressed by their issue
      type *)

  val add_ipc : report_add_t

  val add_lockless_violation : report_add_t

  val add_regex_op : report_add_t

  val add_starvation : report_add_t

  val add_lock_on_ui_thread : report_add_t

  val add_strict_mode_violation : report_add_t

  val issue_log_of : t -> IssueLog.t

  val store_multi_file : t -> unit
  (** generate and store issue logs for all source files involved in this report map; for use in the
      whole-program mode only *)
end = struct
  type report_t =
    { issue_type: IssueType.t
    ; pname: Procname.t
    ; depth: int
    ; ltr: Errlog.loc_trace
    ; message: string
    ; canonical: (CanonicalKey.t * string) option
          (** for a deadlock, what it is about and the message to use when deduplicating *) }

  module LocsMap = Stdlib.Map.Make (struct
    type t = Location.t list [@@deriving compare]
  end)

  (** deadlocks are deduplicated per file and canonical key, not per location *)
  module DeadlockMap = Stdlib.Map.Make (struct
    type t = SourceFile.t * CanonicalKey.t [@@deriving compare]
  end)

  type t = report_t list IssueType.Map.t LocsMap.t

  type report_add_t =
    Tenv.t -> ProcAttributes.t -> Location.t list -> Errlog.loc_trace -> string -> t -> t

  let empty : t = LocsMap.empty

  let add_with_canonical tenv pattrs ?canonical locs ltr message issue_type loc_map =
    if Reporting.is_suppressed tenv pattrs issue_type then loc_map
    else
      let pname = ProcAttributes.get_proc_name pattrs in
      let report = {issue_type; pname; ltr; message; depth= -List.length ltr; canonical} in
      LocsMap.update locs
        (fun issue_map_opt ->
          let issue_map = Option.value issue_map_opt ~default:IssueType.Map.empty in
          IssueType.Map.update issue_type
            (fun reports_opt ->
              let reports = Option.value reports_opt ~default:[] in
              Some (report :: reports) )
            issue_map
          |> Option.some )
        loc_map


  let add tenv pattrs locs ltr message issue_type loc_map =
    add_with_canonical tenv pattrs locs ltr message issue_type loc_map


  let add_deadlock tenv pattrs key ~canonical_message locs ltr message map =
    add_with_canonical tenv pattrs ~canonical:(key, canonical_message) locs ltr message
      IssueType.deadlock map


  let fold_deadlock_keys loc_map ~init ~f =
    LocsMap.fold
      (fun _locs issue_map acc ->
        IssueType.Map.find_opt IssueType.deadlock issue_map
        |> Option.value ~default:[]
        |> List.fold ~init:acc ~f:(fun acc {canonical} ->
            Option.fold canonical ~init:acc ~f:(fun acc (key, _) -> f key acc) ) )
      loc_map init


  let add_ipc tenv pattrs locs ltr message map =
    add tenv pattrs locs ltr message IssueType.ipc_on_ui_thread map


  let add_regex_op tenv pattrs locs ltr message map =
    add tenv pattrs locs ltr message IssueType.regex_op_on_ui_thread map


  let add_starvation tenv pattrs locs ltr message map =
    add tenv pattrs locs ltr message IssueType.starvation map


  let add_strict_mode_violation tenv pattrs locs ltr message map =
    add tenv pattrs locs ltr message IssueType.strict_mode_violation map


  let add_lockless_violation tenv pattrs locs ltr message map =
    add tenv pattrs locs ltr message IssueType.lockless_violation map


  let add_lock_on_ui_thread tenv pattrs locs ltr message map =
    add tenv pattrs locs ltr message IssueType.lock_on_ui_thread map


  let add_arbitrary_code_execution_under_lock tenv pattrs locs ltr message map =
    add tenv pattrs locs ltr message IssueType.arbitrary_code_execution_under_lock map


  let deduplicated_issue_order =
    IssueType.
      [ deadlock
      ; lockless_violation
      ; ipc_on_ui_thread
      ; lock_on_ui_thread
      ; regex_op_on_ui_thread
      ; starvation
      ; strict_mode_violation
      ; arbitrary_code_execution_under_lock ]


  let issue_log_of loc_map =
    let log_report loc issue_log {issue_type; pname; ltr; message} =
      Reporting.log_issue_external ~issue_log pname ~loc ~ltr Starvation issue_type message
    in
    let mk_deduped_report ({message} as report) =
      { report with
        message= Printf.sprintf "%s Additional report(s) on the same line were suppressed." message
      }
    in
    let compare_reports r r' =
      match Int.compare r.depth r'.depth with
      | 0 ->
          String.compare r.message r'.message
      | result ->
          result
    in
    let log_reports loc issue_map issue_log issue =
      let reports = IssueType.Map.find_opt issue issue_map |> Option.value ~default:[] in
      if Config.deduplicate then
        let rep_opt =
          match reports with
          | [] ->
              None
          | [report] ->
              Some report
          | reports ->
              List.max_elt ~compare:compare_reports reports |> Option.map ~f:mk_deduped_report
        in
        Option.fold rep_opt ~init:issue_log ~f:(log_report loc)
      else List.fold reports ~init:issue_log ~f:(log_report loc)
    in
    (* A deadlock is one root cause per canonical key, however many procedures, callers and lock
       spellings reach it, so it is deduplicated over the whole file rather than per location.
       Keying on the key and not on the location is what keeps a self deadlock and an inversion
       reported on the same line apart.

       This does not depend on [Config.deduplicate]. That option asks for at most one report per
       line, which is a different and lossy question; grouping the reports that describe one pair of
       locks is right either way, and a run that turns the option off to keep every distinct race
       still wants one message per deadlock. Everything the option does elsewhere, including the
       per-location choice below for the other issue types and RacerD's own use of it, is
       unchanged. *)
    let keyed, unkeyed =
      LocsMap.fold
        (fun locs issue_map acc ->
          let loc = List.hd_exn locs in
          IssueType.Map.find_opt IssueType.deadlock issue_map
          |> Option.value ~default:[]
          |> List.fold ~init:acc ~f:(fun (keyed, unkeyed) report ->
              match report.canonical with
              | None ->
                  (* [add_deadlock] always supplies a key, so this is unreachable; keep such a
                     report at its own location rather than let it disappear here *)
                  (keyed, (loc, report) :: unkeyed)
              | Some (canonical_key, canonical_message) ->
                  let key = (loc.Location.file, canonical_key) in
                  let candidate = (loc, {report with message= canonical_message}) in
                  let better (loc', r') (loc, r) =
                    (* earliest site of the pair, then a deterministic message *)
                    match Location.compare loc' loc with
                    | 0 ->
                        String.compare r'.message r.message < 0
                    | c ->
                        c < 0
                  in
                  let keyed =
                    DeadlockMap.update key
                      (function
                        | Some incumbent when better incumbent candidate ->
                            Some incumbent
                        | _ ->
                            Some candidate )
                      keyed
                  in
                  (keyed, unkeyed) ) )
        loc_map (DeadlockMap.empty, [])
    in
    let log_location locs issue_map issue_log =
      List.fold deduplicated_issue_order ~init:issue_log ~f:(fun issue_log issue ->
          if IssueType.equal issue IssueType.deadlock then issue_log
          else log_reports (List.hd_exn locs) issue_map issue_log issue )
    in
    LocsMap.fold log_location loc_map IssueLog.empty
    |> DeadlockMap.fold (fun _key (loc, report) issue_log -> log_report loc issue_log report) keyed
    |> fun issue_log ->
    List.fold unkeyed ~init:issue_log ~f:(fun issue_log (loc, report) ->
        log_report loc issue_log report )


  let store_multi_file loc_map =
    let update_loc_map key value file_loc_map_opt =
      let file_loc_map = Option.value file_loc_map_opt ~default:LocsMap.empty in
      Some (LocsMap.add key value file_loc_map)
    in
    let source_map =
      LocsMap.fold
        (fun key value acc ->
          SourceFile.Map.update (List.hd_exn key).Location.file (update_loc_map key value) acc )
        loc_map SourceFile.Map.empty
    in
    SourceFile.Map.iter
      (fun file loc_map -> issue_log_of loc_map |> IssueLog.store ~checker:Starvation ~file)
      source_map
end

let should_report_deadlock_on_current_proc ~found_by_other_side current_elem endpoint_elem =
  let open Domain in
  (not Config.deduplicate)
  ||
  match (endpoint_elem.CriticalPair.elem.event, current_elem.CriticalPair.elem.event) with
  | _, (Ipc _ | MayBlock _ | MonitorWait _ | MustNotOccurUnderLock _ | RegexOp _ | StrictModeCall _)
  | (Ipc _ | MayBlock _ | MonitorWait _ | MustNotOccurUnderLock _ | RegexOp _ | StrictModeCall _), _
    ->
      (* should never happen *)
      L.die InternalError "Deadlock cannot occur without two lock events: %a" CriticalPair.pp
        current_elem
  | LockAcquire {locks= endpoint_locks}, LockAcquire {locks= current_locks} -> (
      (* first elem is a class object (see [lock_of_class]), so always report because the
         reverse ordering on the events will not occur since we don't search the class for static locks *)
      List.exists ~f:Lock.is_class_object endpoint_locks
      || (not (found_by_other_side ()))
      ||
      match List.compare Lock.compare_wrt_reporting endpoint_locks current_locks with
      | 0 ->
          (* the events of two calls to the same procedure have the same location *)
          [%compare: Location.t * Lock.t list]
            (current_elem.CriticalPair.loc, current_locks)
            (endpoint_elem.CriticalPair.loc, endpoint_locks)
          < 0
      | c ->
          c < 0 )


let should_report attrs =
  let procname = ProcAttributes.get_proc_name attrs in
  let should_report' procname =
    match procname with
    | Procname.Java java_pname ->
        (not (Procname.Java.is_autogen_method java_pname))
        && not (Procname.Java.is_class_initializer java_pname)
    | Procname.ObjC_Cpp _ ->
        true
    | Procname.C _ ->
        true
    | _ ->
        false
  in
  should_report' procname


let get_class_methods tenv clazz =
  Tenv.lookup tenv clazz
  |> Option.value_map ~default:[] ~f:(fun tstruct -> tstruct.Struct.methods)
  |> List.map ~f:Struct.name_of_tenv_method


let get_held_classes tenv (pair : Domain.CriticalPair.t) =
  Domain.Acquisitions.fold
    (fun (acquisition : Domain.Acquisition.t) acc ->
      Domain.Lock.get_path_classes tenv acquisition.elem.lock @ acc )
    pair.elem.acquisitions []


let is_private attrs = ProcAttributes.equal_access (ProcAttributes.get_access attrs) Private

(** the one procedure that performs every lock held at [pair], if there is exactly one *)
let single_acquiring_procname (pair : Domain.CriticalPair.t) =
  let procs =
    Domain.Acquisitions.fold
      (fun (acquisition : Domain.Acquisition.t) acc ->
        Procname.Set.add acquisition.elem.procname acc )
      pair.elem.acquisitions Procname.Set.empty
  in
  match Procname.Set.is_singleton_or_more procs with
  | IContainer.Singleton pname ->
      Some pname
  | IContainer.Empty | IContainer.More ->
      None


(** The callee that performs the whole deadlock [pname] is about, if [pname] merely inherits it. A
    caller that contributes neither of the two acquisitions only repeats its callee's report, at its
    own location and under its own spelling of the locks, which is how one root cause reaches every
    entry point of a service.

    The callee has to be reportable for this to be safe. A private one never reports (see
    [is_not_private] in [report_on_pair_with_file_peers]), so suppressing its callers as well would
    lose the root cause rather than deduplicate it.

    None of this applies to the whole-program mode. There a deadlock is reported where the two tasks
    are scheduled onto threads that conflict, not inside the task bodies: the procedure that
    performs the acquisitions is the body of something posted to an executor and never reports, so
    the scheduling caller is the only place the deadlock can appear. *)
let reportable_callee_holding_whole_deadlock ~pname pair =
  if Config.starvation_whole_program then None
  else
    match single_acquiring_procname pair with
    | Some acquiring
      when (not (Procname.equal acquiring pname))
           && Attributes.load acquiring
              |> Option.exists ~f:(fun attrs -> should_report attrs && not (is_private attrs)) ->
        Some acquiring
    | _ ->
        None


let inherits_whole_deadlock_from_callee ~pname pair =
  Option.is_some (reportable_callee_holding_whole_deadlock ~pname pair)


(** Will the two sides of the inversion be put together anywhere other than here? Two procedures are
    compared when one is among the other's peers, and peers are the procedures of one captured file
    (see [FilePeers], built in [reporting] from the procedures of the file under analysis), so in
    C/C++/ObjC that is the file boundary. Only callers reached through
    [reportable_callee_holding_whole_deadlock] get here, so the whole-program mode never does.

    Nothing else is claimed. The remaining route in [is_found_by_other_side], the methods of the
    classes on the paths of the locks, is not assumed here: for globals and for plain structs it
    finds nothing, and assuming it would again suppress a caller whose callees stay silent. *)
let sides_meet_elsewhere one other =
  Procname.is_clang one && Procname.is_clang other
  &&
  match (Attributes.load one, Attributes.load other) with
  | Some one_attrs, Some other_attrs ->
      SourceFile.equal one_attrs.ProcAttributes.translation_unit
        other_attrs.ProcAttributes.translation_unit
  | _, _ ->
      false


(** The callee reports the inversion in place of its callers only if the other side of it is some
    other procedure, and only if the two will actually be compared.

    Both halves lose the deadlock when they are wrong. If the two sides are the same callee reached
    from two call sites -- a [transfer(other)] taking its own lock and then another object's, called
    with the two objects swapped -- that callee has nothing to deadlock against on its own. If they
    are different callees in different files, neither is a peer of the other and neither of them
    ever puts the two together; only the caller does. *)
let inversion_is_reported_by_a_callee ~pname ~other_pname pair other_pair =
  match reportable_callee_holding_whole_deadlock ~pname pair with
  | None ->
      false
  | Some callee ->
      let other_side = single_acquiring_procname other_pair |> Option.value ~default:other_pname in
      (not (Procname.equal callee other_side)) && sides_meet_elsewhere callee other_side


(* initializers of globals normally run before any thread is started *)
let is_global_initializer pname = Option.is_some (Procname.get_global_name_of_initializer pname)

(** the summary of [pname] if it can be the other side of a report *)
let get_reportable_summary analyze_ondemand pname =
  Attributes.load pname
  |> Option.bind ~f:(fun attrs ->
      if should_report attrs && not (is_private attrs || is_global_initializer pname) then
        analyze_ondemand pname
      else None )


(** the reportable procedures of the file under analysis, with their critical pairs indexed by the
    locks they hold, so that the pairs holding a lock equal across threads to a given lock are among
    those indexed by it *)
module FilePeers : sig
  type t

  val empty : t

  val make : Domain.summary Procname.Map.t -> t

  val mem : Procname.t -> t -> bool

  val fold_pairs_holding :
       Tenv.t
    -> Domain.Lock.t
    -> t
    -> init:'a
    -> f:(Procname.t -> Domain.CriticalPair.t -> 'a -> 'a)
    -> 'a

  val fold_pairs : t -> init:'a -> f:(Procname.t -> Domain.CriticalPair.t -> 'a -> 'a) -> 'a
  (** every critical pair of the peers *)
end = struct
  module LockMap = PrettyPrintable.MakePPMap (Domain.Lock)

  type t =
    { summaries: Domain.summary Procname.Map.t
    ; pairs_by_held_lock: (Procname.t * Domain.CriticalPair.t) list LockMap.t }

  let empty = {summaries= Procname.Map.empty; pairs_by_held_lock= LockMap.empty}

  let make summaries =
    let open Domain in
    let add_pair pname tenv (pair : CriticalPair.t) pairs_by_held_lock =
      Acquisitions.elements pair.elem.acquisitions
      |> List.map ~f:(fun (acquisition : Acquisition.t) ->
          Lock.normalise_across_threads tenv acquisition.elem.lock )
      |> List.dedup_and_sort ~compare:Lock.compare
      |> List.fold ~init:pairs_by_held_lock ~f:(fun acc lock ->
          LockMap.update lock
            (fun pairs -> Some ((pname, pair) :: Option.value pairs ~default:[]))
            acc )
    in
    let add_summary pname summary acc =
      fold_critical_pairs_of_summary (add_pair pname (Exe_env.get_proc_tenv pname)) summary acc
    in
    { summaries
    ; pairs_by_held_lock=
        Procname.Map.fold add_summary summaries LockMap.empty |> LockMap.map List.rev }


  let mem pname {summaries} = Procname.Map.mem pname summaries

  let fold_pairs_holding tenv lock {pairs_by_held_lock} ~init ~f =
    LockMap.find_opt (Domain.Lock.normalise_across_threads tenv lock) pairs_by_held_lock
    |> Option.value ~default:[]
    |> List.fold ~init ~f:(fun acc (pname, pair) -> f pname pair acc)


  let fold_pairs {summaries} ~init ~f =
    Procname.Map.fold
      (fun pname summary acc -> Domain.fold_critical_pairs_of_summary (f pname) summary acc)
      summaries init
end

(* Note about how many times we report a deadlock: normally twice, at each trace starting point.
   Due to the fact we look for deadlocks in the summaries of the classes on the paths of the locks
   of a critical pair, this will fail when (a) the lock is of class type (ie as used in static sync
   methods), because then the root is an identifier of type java.lang.Class and (b) when the paths
   of the locks of one pair do not go through the class of the other method, eg when that method
   only takes locks through fields of other objects.
   The net effect of the above issues is that we will only see these locks in conflicting pairs
   once, as opposed to twice with all other deadlock pairs. For C/C++/ObjC, we also look in the
   summaries of the procedures of the current file, so a deadlock with a procedure of another file
   may also be seen only once. *)

(** whether reporting on [other_pair] of [other_pname] also finds its deadlock with [pair] of the
    current procedure [pname], so that only one of them needs to report it. It searches the
    procedures of the file of [other_pname] ([file_peers] if [other_pname] is one of them;
    C/C++/ObjC only) and the methods of the classes on the paths of the locks of [other_pair]. *)
let is_found_by_other_side tenv ~file_peers pname pair other_pname
    (other_pair : Domain.CriticalPair.t) =
  let open Domain in
  Config.starvation_whole_program
  || FilePeers.mem other_pname file_peers
  ||
  let held_classes = get_held_classes tenv other_pair in
  Event.get_acquired_locks other_pair.elem.event
  |> List.exists ~f:(fun other_lock ->
      Lock.get_path_classes tenv other_lock @ held_classes
      |> List.exists ~f:(fun clazz ->
          List.mem (get_class_methods tenv clazz) pname ~equal:Procname.equal )
      && CriticalPair.may_deadlock tenv ~lhs:other_pair ~lhs_lock:other_lock ~rhs:pair
         |> Option.is_some )


(** report warnings possible on the parallel composition of two threads/critical pairs
    [should_report_starvation] means [pair] is on the UI thread and not on a constructor *)
let report_on_parallel_composition_with_file_peers ~file_peers ~should_report_starvation tenv pattrs
    pair lock other_pname other_pair report_map =
  if is_private pattrs || Attributes.load other_pname |> Option.exists ~f:is_private then report_map
  else
    let open Domain in
    let pname = ProcAttributes.get_proc_name pattrs in
    let make_trace_and_locs () =
      let first_trace = CriticalPair.make_trace ~header:"[Trace 1] " pname pair in
      let second_trace = CriticalPair.make_trace ~header:"[Trace 2] " other_pname other_pair in
      let ltr = first_trace @ second_trace in
      let locs = CriticalPair.get_earliest_lock_or_call_locs ~procname:pname pair in
      (ltr, locs)
    in
    if CriticalPair.can_run_in_parallel pair other_pair then
      let acquisitions = other_pair.CriticalPair.elem.acquisitions in
      match other_pair.CriticalPair.elem.event with
      | (Ipc _ | MayBlock _ | RegexOp _) as event
        when should_report_starvation
             && Acquisitions.lock_is_held_in_other_thread tenv lock acquisitions ->
          let error_message =
            Format.asprintf
              "%a runs on UI thread and%a, which may be held by another thread which %a. This may \
               regress scroll performance or cause ANRs."
              pname_pp pname Lock.pp_locks lock Event.describe event
          in
          let ltr, locs = make_trace_and_locs () in
          ReportMap.add_starvation tenv pattrs locs ltr error_message report_map
      | MonitorWait {lock= monitor_lock}
        when should_report_starvation
             (* waiting releases only the monitor, so [lock] must be one of the other locks held *)
             && Acquisitions.exists
                  (fun (acq : Acquisition.t) ->
                    Lock.may_alias_across_threads tenv lock acq.elem.lock
                    && not (Lock.equal acq.elem.lock monitor_lock) )
                  acquisitions ->
          let error_message =
            Format.asprintf
              "%a runs on UI thread and%a, which may be held by another thread which %a. This may \
               regress scroll performance or cause ANRs."
              pname_pp pname Lock.pp_locks lock Event.describe other_pair.CriticalPair.elem.event
          in
          let ltr, locs = make_trace_and_locs () in
          ReportMap.add_starvation tenv pattrs locs ltr error_message report_map
      | LockAcquire _ -> (
        match CriticalPair.may_deadlock tenv ~lhs:pair ~lhs_lock:lock ~rhs:other_pair with
        | Some other_lock
          when should_report_deadlock_on_current_proc
                 ~found_by_other_side:(fun () ->
                   is_found_by_other_side tenv ~file_peers pname pair other_pname other_pair )
                 pair other_pair
               && not (inversion_is_reported_by_a_callee ~pname ~other_pname pair other_pair) ->
            let error_message =
              Format.asprintf
                "%a (Trace 1) and %a (Trace 2) acquire locks %a and %a in reverse orders." pname_pp
                pname pname_pp other_pname Lock.describe lock Lock.describe other_lock
            in
            let canonical_key = CanonicalKey.inversion lock other_lock in
            let canonical_message =
              Format.asprintf "%s Reported once for %a in this file." error_message
                CanonicalKey.describe_scope canonical_key
            in
            let ltr, locs = make_trace_and_locs () in
            ReportMap.add_deadlock tenv pattrs canonical_key ~canonical_message locs ltr
              error_message report_map
        | _ ->
            report_map )
      | _ ->
          report_map
    else report_map


let report_on_parallel_composition =
  report_on_parallel_composition_with_file_peers ~file_peers:FilePeers.empty


let report_on_pair_with_file_peers ~analyze_ondemand ~file_peers tenv pattrs
    (pair : Domain.CriticalPair.t) report_map =
  let open Domain in
  let pname = ProcAttributes.get_proc_name pattrs in
  let event = pair.elem.event in
  let should_report_starvation =
    CriticalPair.is_uithread pair && not (Procname.is_constructor pname)
  in
  let is_not_private = not (is_private pattrs) in
  let make_trace_and_locs () =
    let loc = CriticalPair.get_loc pair in
    let ltr = CriticalPair.make_trace ~include_acquisitions:false pname pair in
    (ltr, [loc])
  in
  match event with
  | Ipc _ when is_not_private && should_report_starvation ->
      let error_message =
        Format.asprintf
          "%a runs on UI thread and may perform blocking IPC, potentially regressing scroll \
           performance or causing ANRs; %a."
          pname_pp pname Event.describe event
      in
      let ltr, locs = make_trace_and_locs () in
      ReportMap.add_ipc tenv pattrs locs ltr error_message report_map
  | MayBlock _ when is_not_private && should_report_starvation ->
      let error_message =
        Format.asprintf
          "%a runs on UI thread and may block, potentially regressing scroll performance or \
           causing ANRs; %a."
          pname_pp pname Event.describe event
      in
      let ltr, locs = make_trace_and_locs () in
      ReportMap.add_starvation tenv pattrs locs ltr error_message report_map
  | MonitorWait _ when is_not_private && should_report_starvation ->
      let error_message =
        Format.asprintf
          "%a runs on UI thread and may block, potentially regressing scroll performance or \
           causing ANRs; %a."
          pname_pp pname Event.describe event
      in
      let ltr, locs = make_trace_and_locs () in
      ReportMap.add_starvation tenv pattrs locs ltr error_message report_map
  | RegexOp _ when is_not_private && should_report_starvation ->
      let error_message =
        Format.asprintf
          "%a runs on UI thread and may perform costly regular expression operations, potentially \
           regressing scroll performance; %a."
          pname_pp pname Event.describe event
      in
      let ltr, locs = make_trace_and_locs () in
      ReportMap.add_regex_op tenv pattrs locs ltr error_message report_map
  | StrictModeCall _ when is_not_private && should_report_starvation ->
      let error_message =
        Format.asprintf "%a runs on UI thread and may violate Strict Mode; %a." pname_pp pname
          Event.describe event
      in
      let ltr, locs = make_trace_and_locs () in
      ReportMap.add_strict_mode_violation tenv pattrs locs ltr error_message report_map
  | MustNotOccurUnderLock _ when not (Acquisitions.is_empty pair.elem.acquisitions) -> (
      (* warn only at the innermost procedure taking a lock around the final call *)
      let procs_with_acquisitions =
        Acquisitions.fold
          (fun (acquisition : Acquisition.t) acc -> Procname.Set.add acquisition.elem.procname acc)
          pair.elem.acquisitions Procname.Set.empty
      in
      match Procname.Set.is_singleton_or_more procs_with_acquisitions with
      | IContainer.Empty ->
          L.die InternalError "Found empty set of acquisitions after checking for non-emptiness.@\n"
      | IContainer.More ->
          (* acquisitions found in more than one proc, ignore *)
          report_map
      | IContainer.Singleton acquiring_pname when not (Procname.equal acquiring_pname pname) ->
          (* we are at a caller of the acquiring procname, so ignore *)
          report_map
      | IContainer.Singleton _ ->
          let error_message =
            Format.asprintf
              "%a %a under a lock; executed code may acquire arbitrary locks leading to potential \
               deadlock."
              pname_pp pname Event.describe event
          in
          let locs = CriticalPair.get_earliest_lock_or_call_locs ~procname:pname pair in
          let ltr = CriticalPair.make_trace pname pair in
          ReportMap.add_arbitrary_code_execution_under_lock tenv pattrs locs ltr error_message
            report_map )
  | LockAcquire _ when is_not_private && StarvationModels.is_annotated_lockless tenv pname ->
      let error_message =
        Format.asprintf "%a is annotated %s but%a." pname_pp pname
          (MF.monospaced_to_string Annotations.lockless)
          Event.describe event
      in
      let locs = CriticalPair.get_earliest_lock_or_call_locs ~procname:pname pair in
      let ltr = CriticalPair.make_trace pname pair in
      ReportMap.add_lockless_violation tenv pattrs locs ltr error_message report_map
  | LockAcquire {locks; thread} when is_not_private -> (
      let report_map =
        if ThreadDomain.is_uithread thread && should_report_starvation then
          let error_message =
            Format.asprintf "%a acquired in UI Thread!" (Format.pp_print_list Lock.pp_locks) locks
          in
          let ltr, locs = make_trace_and_locs () in
          ReportMap.add_lock_on_ui_thread tenv pattrs locs ltr error_message report_map
        else report_map
      in
      match
        List.find locks ~f:(fun lock -> Acquisitions.lock_is_held lock pair.elem.acquisitions)
      with
      | Some _ when inherits_whole_deadlock_from_callee ~pname pair ->
          (* warn only in the procedure that takes the lock it then re-takes, as the
             [MustNotOccurUnderLock] case above does, not at every caller of it *)
          report_map
      | Some lock ->
          let error_message =
            Format.asprintf "Potential self deadlock. %a%a twice." pname_pp pname Lock.pp_locks lock
          in
          let canonical_key = CanonicalKey.self_deadlock lock in
          let canonical_message =
            Format.asprintf "%s Reported once for %a in this file." error_message
              CanonicalKey.describe_scope canonical_key
          in
          let locs = CriticalPair.get_earliest_lock_or_call_locs ~procname:pname pair in
          let ltr = CriticalPair.make_trace ~header:"In method " pname pair in
          ReportMap.add_deadlock tenv pattrs canonical_key ~canonical_message locs ltr error_message
            report_map
      | None when Config.starvation_whole_program ->
          report_map
      | None when Acquisitions.is_empty pair.elem.acquisitions && not should_report_starvation ->
          (* a deadlock needs the other thread to take a lock held in [pair] *)
          report_map
      | None when is_global_initializer pname ->
          report_map
      | None ->
          let held_classes = get_held_classes tenv pair in
          List.fold locks ~init:report_map ~f:(fun acc lock ->
              (* report on the parallel composition of the current pair and any pair that can indeed
                 run in parallel among the pairs of the procedures of the file holding [lock], and
                 the summaries of the methods of the classes of the objects on the paths of the lock
                 in the lock acquisition and of the locks held *)
              let report_on_other_pair =
                report_on_parallel_composition_with_file_peers ~file_peers ~should_report_starvation
                  tenv pattrs pair lock
              in
              let acc =
                FilePeers.fold_pairs_holding tenv lock file_peers ~init:acc ~f:report_on_other_pair
              in
              Lock.get_path_classes tenv lock @ held_classes
              |> List.dedup_and_sort ~compare:Typ.Name.compare
              |> List.concat_map ~f:(get_class_methods tenv)
              |> List.fold ~init:acc ~f:(fun acc other_pname ->
                  if FilePeers.mem other_pname file_peers then acc
                  else
                    get_reportable_summary analyze_ondemand other_pname
                    |> Option.fold ~init:acc ~f:(fun acc summary ->
                        Domain.fold_critical_pairs_of_summary
                          (report_on_other_pair other_pname)
                          summary acc ) ) ) )
  | _ ->
      report_map


let report_on_pair = report_on_pair_with_file_peers ~file_peers:FilePeers.empty

(** Deadlocks on lock-order cycles of three locks.

    [CriticalPair.may_deadlock] pairs two critical sections that take the same two locks in reverse
    orders, a cycle of two locks in the lock-order graph. Three threads taking [a] then [b], [b]
    then [c] and [c] then [a] deadlock in the same way, but no two of them take two locks in reverse
    orders, so no comparison of two critical pairs finds them. This searches the lock-order graph of
    the critical pairs that the pairwise reports compare: those of the procedures of the file
    ([FilePeers], so C, C++ and Objective-C only) in the default mode, and the work set in the
    whole-program mode.

    A side of a cycle is a critical pair holding one lock while it acquires another, of a procedure
    where deadlocks are not suppressed. A cycle [l1 -> l2 -> l3 -> l1] is reported only when:
    - each lock joins two sides by [Lock.equal_across_threads], and none may denote distinct objects
      (array cells, opaque addresses). An inversion may join its two sides by the weaker
      [Lock.may_alias_across_threads], but a cycle needs more joins and their guesses compound;
    - at each join, the mode in which one side holds the lock certainly excludes the mode in which
      the other acquires it: readers sharing a lock do not wait for each other, and a lock taken in
      an unknown mode joins nothing;
    - the three locks are distinct;
    - every two of its sides, not only consecutive ones, can run in parallel and hold no lock in
      common, which [may_deadlock] requires of the two sides of an inversion: a lock both hold
      serialises them, unless both hold it in modes that certainly do not exclude each other;
    - it is the first such cycle, in a fixed order, through an edge of the graph, starting from a
      side of that edge that is not in an inversion already reported on the same two locks and valid
      by the rules above, which covers that side already. So there are at most as many cycles as
      edges, and a cycle all of whose sides are in such inversions is not reported again.

    Longer cycles are not searched, and the search stops after a fixed number of steps. *)
module LockCycles : sig
  val report :
       tenv_of:(Procname.t -> Tenv.t)
    -> (Procname.t * Domain.CriticalPair.t) list
    -> ReportMap.t
    -> ReportMap.t
end = struct
  module LockMap = PrettyPrintable.MakePPMap (Domain.Lock)

  module EdgeMap = Stdlib.Map.Make (struct
    type t = int * int [@@deriving compare]
  end)

  (** [pair] of [pname] holds [held] in [held_mode] while it acquires [acquired] in [acquired_mode]
  *)
  type side =
    { pname: Procname.t
    ; pair: Domain.CriticalPair.t
    ; held: Domain.Lock.t
    ; held_mode: ConcurrencyModels.lock_mode
    ; acquired: Domain.Lock.t
    ; acquired_mode: ConcurrencyModels.lock_mode
    ; locs: Location.t list  (** where a report whose first trace is this side goes *) }

  (** by report site first; a total order on all that a report shows or a choice below reads, so
      that none depends on the order in which the sides were found *)
  let compare_side s1 s2 =
    let key {pname; pair; held; held_mode; acquired; acquired_mode; locs} =
      ( locs
      , pname
      , held
      , held_mode
      , acquired
      , acquired_mode
      , pair.Domain.CriticalPair.loc
      , pair.Domain.CriticalPair.trace )
    in
    match
      [%compare:
        Location.t list
        * Procname.t
        * Domain.Lock.t
        * ConcurrencyModels.lock_mode
        * Domain.Lock.t
        * ConcurrencyModels.lock_mode
        * Location.t
        * CallSite.t list] (key s1) (key s2)
    with
    | 0 -> (
      match Domain.CriticalPair.compare s1.pair s2.pair with
      | 0 ->
          (* the acquisitions, compared by lock, may still differ in modes and sites *)
          let acquisitions (side : side) =
            Domain.Acquisitions.elements side.pair.elem.acquisitions
            |> List.map ~f:(fun (acquisition : Domain.Acquisition.t) ->
                (acquisition.elem.mode, acquisition.loc, List.map acquisition.trace ~f:CallSite.loc) )
          in
          [%compare: (ConcurrencyModels.lock_mode * Location.t * Location.t list) list]
            (acquisitions s1) (acquisitions s2)
      | c ->
          c )
    | c ->
        c


  let compare_cycle = List.compare compare_side

  (** Locks held around very many acquisitions, or many edges through one lock, make the search
      quadratic or worse, so it stops after this many steps, which can only lose cycles. *)
  let max_steps = 100_000

  exception Exhausted

  let sides_of ~step tenv sides (pname, (pair : Domain.CriticalPair.t)) =
    let open Domain in
    (* a lock taken in an unknown mode joins nothing, as it may wait for no one *)
    let known_mode mode = ConcurrencyModels.(not (equal_lock_mode mode UnknownMode)) in
    match pair.elem.event with
    | LockAcquire {locks; mode= acquired_mode}
      when known_mode acquired_mode
           && (not (Acquisitions.is_empty pair.elem.acquisitions))
           && not
                (List.exists locks ~f:(fun lock ->
                     Acquisitions.lock_is_held lock pair.elem.acquisitions ) ) ->
        (* a pair re-taking a lock it holds is a self deadlock, and is reported as one *)
        let locs = lazy (CriticalPair.get_earliest_lock_or_call_locs ~procname:pname pair) in
        let can_join lock = not (Lock.may_denote_distinct_objects lock) in
        Acquisitions.fold
          (fun (acquisition : Acquisition.t) sides ->
            let held = acquisition.elem.lock and held_mode = acquisition.elem.mode in
            List.fold locks ~init:sides ~f:(fun sides acquired ->
                step () ;
                if
                  known_mode held_mode && can_join held && can_join acquired
                  && not (Lock.equal_across_threads tenv held acquired)
                then
                  {pname; pair; held; held_mode; acquired; acquired_mode; locs= Lazy.force locs}
                  :: sides
                else sides ) )
          pair.elem.acquisitions sides
    | _ ->
        sides


  (** The lock-order graph: a node is a lock up to [equal_across_threads], which is an equivalence
      (the same global, or equal types and accesses), found through the coarser
      [normalise_across_threads]; each edge keeps its sides in [compare_side] order. *)
  let make_graph ~tenv_of ~step sides =
    let classes = ref LockMap.empty and count = ref 0 in
    let node_of tenv lock =
      let key = Domain.Lock.normalise_across_threads tenv lock in
      let members = LockMap.find_opt key !classes |> Option.value ~default:[] in
      match
        List.find members ~f:(fun (member, _) ->
            step () ;
            Domain.Lock.equal_across_threads tenv member lock )
      with
      | Some (_, node) ->
          node
      | None ->
          let node = !count in
          incr count ;
          classes := LockMap.add key ((lock, node) :: members) !classes ;
          node
    in
    List.fold sides ~init:EdgeMap.empty ~f:(fun graph side ->
        let tenv = tenv_of side.pname in
        EdgeMap.update
          (node_of tenv side.held, node_of tenv side.acquired)
          (fun edge_sides -> Some (side :: Option.value edge_sides ~default:[]))
          graph )
    |> EdgeMap.map (List.sort ~compare:compare_side)


  (** Calls [on_cycle] on at most one cycle through each edge: the first one found, taking the third
      locks in node order and the sides of each edge in [compare_side] order, so the same one
      whatever the order of the participants. It starts from a side of the edge that is not in a
      valid inversion with a side of the reverse edge, when [is_reported_inversion] says that an
      inversion on the two locks of the side is reported. *)
  let find_cycles ~tenv_of ~step ~is_reported_inversion ~on_cycle graph =
    let neighbours_of edge_end =
      EdgeMap.fold
        (fun edge _ neighbours ->
          let node, neighbour = edge_end edge in
          IInt.Map.update node
            (fun set -> Some (IInt.Set.add neighbour (Option.value set ~default:IInt.Set.empty)))
            neighbours )
        graph IInt.Map.empty
      |> IInt.Map.map (fun set -> (set, IInt.Set.cardinal set))
    in
    let successors = neighbours_of Fn.id and predecessors = neighbours_of (fun (u, v) -> (v, u)) in
    let neighbours map node =
      IInt.Map.find_opt node map |> Option.value ~default:(IInt.Set.empty, 0)
    in
    let sides_of_edge edge = EdgeMap.find_opt edge graph |> Option.value ~default:[] in
    (* [s1] acquires the lock that [s2] holds, in a mode that [s2]'s hold excludes *)
    let joins s1 s2 = Domain.LockMode.must_conflict s2.held_mode s1.acquired_mode in
    (* no lock both hold serialises them: both hold it in modes certainly not excluding each other *)
    let no_gate s1 s2 =
      let tenv = tenv_of s1.pname in
      Domain.Acquisitions.for_all
        (fun (acquisition1 : Domain.Acquisition.t) ->
          Domain.Acquisitions.for_all
            (fun (acquisition2 : Domain.Acquisition.t) ->
              step () ;
              not
                ( Domain.LockMode.may_conflict acquisition1.elem.mode acquisition2.elem.mode
                && Domain.Lock.may_alias_across_threads tenv acquisition1.elem.lock
                     acquisition2.elem.lock ) )
            s2.pair.elem.acquisitions )
        s1.pair.elem.acquisitions
    in
    let follows s1 s2 =
      step () ;
      joins s1 s2 && Domain.CriticalPair.can_run_in_parallel s1.pair s2.pair && no_gate s1 s2
    in
    (* an inversion of [s1] with a side of the reverse edge, valid by the same rules as a cycle and
       on two locks that an inversion is reported on, covers [s1] already *)
    let is_covered (u, v) s1 =
      is_reported_inversion s1
      && List.exists
           (sides_of_edge (v, u))
           ~f:(fun reverse -> follows s1 reverse && follows reverse s1)
    in
    EdgeMap.iter
      (fun (u, v) sides_uv ->
        (* the [w] with edges [v -> w] and [w -> u], scanning the smaller of the two sets *)
        let thirds =
          let ((_, succ_v_size) as succ_v) = neighbours successors v
          and ((_, pred_u_size) as pred_u) = neighbours predecessors u in
          let (scanned, _), (searched, _) =
            if succ_v_size <= pred_u_size then (succ_v, pred_u) else (pred_u, succ_v)
          in
          IInt.Set.filter
            (fun w ->
              step () ;
              (not (Int.equal w u)) && IInt.Set.mem w searched )
            scanned
          |> IInt.Set.elements
        in
        if not (List.is_empty thirds) then
          let starts = List.filter sides_uv ~f:(fun s1 -> not (is_covered (u, v) s1)) in
          let witness =
            List.find_map thirds ~f:(fun w ->
                let sides_vw = sides_of_edge (v, w) and sides_wu = sides_of_edge (w, u) in
                List.find_map starts ~f:(fun s1 ->
                    List.find_map sides_vw ~f:(fun s2 ->
                        if follows s1 s2 then
                          List.find_map sides_wu ~f:(fun s3 ->
                              Option.some_if (follows s2 s3 && follows s3 s1) [s1; s2; s3] )
                        else None ) ) )
          in
          Option.iter witness ~f:on_cycle )
      graph


  (** [a], [a and b], [a, b and c] *)
  let pp_enumeration pp fmt items =
    match List.rev items with
    | [] ->
        ()
    | [item] ->
        pp fmt item
    | last :: rev_others ->
        F.fprintf fmt "%a and %a"
          (F.pp_print_list ~pp_sep:(fun fmt () -> F.pp_print_string fmt ", ") pp)
          (List.rev rev_others) pp last


  let add_cycle ~tenv_of report_map cycle =
    match (cycle, Option.bind (List.hd cycle) ~f:(fun first -> Attributes.load first.pname)) with
    | first :: _, Some pattrs ->
        if Config.starvation_whole_program then
          (* see [StarvationGlobalAnalysis.report]: this runs outside the analysis callbacks *)
          Language.set_language (Procname.get_language first.pname) ;
        let locks = List.map cycle ~f:(fun side -> side.held) in
        let pp_side fmt (i, side) = F.fprintf fmt "%a (Trace %d)" pname_pp side.pname (i + 1) in
        let error_message =
          F.asprintf
            "%a acquire locks %a in a cycle: each holds one of them while it acquires the next."
            (pp_enumeration pp_side)
            (List.mapi cycle ~f:(fun i side -> (i, side)))
            (pp_enumeration Domain.Lock.describe)
            locks
        in
        let canonical_key = CanonicalKey.cycle locks in
        let canonical_message =
          F.asprintf "%s Reported once for %a in this file." error_message
            CanonicalKey.describe_scope canonical_key
        in
        let ltr =
          List.concat_mapi cycle ~f:(fun i side ->
              Domain.CriticalPair.make_trace
                ~header:(F.asprintf "[Trace %d] " (i + 1))
                side.pname side.pair )
        in
        ReportMap.add_deadlock (tenv_of first.pname) pattrs canonical_key ~canonical_message
          first.locs ltr error_message report_map
    | _ ->
        report_map


  module KeySet = Stdlib.Set.Make (CanonicalKey)

  let report ~tenv_of participants report_map =
    let suppressed = ref Procname.Map.empty in
    let is_suppressed pname =
      match Procname.Map.find_opt pname !suppressed with
      | Some is_suppressed ->
          is_suppressed
      | None ->
          let is_suppressed =
            Attributes.load pname
            |> Option.exists ~f:(fun attrs ->
                Reporting.is_suppressed (tenv_of pname) attrs IssueType.deadlock )
          in
          suppressed := Procname.Map.add pname is_suppressed !suppressed ;
          is_suppressed
    in
    let budget = ref max_steps in
    let step () = if !budget > 0 then decr budget else raise_notrace Exhausted in
    let reported_inversions =
      lazy
        (ReportMap.fold_deadlock_keys report_map ~init:KeySet.empty ~f:(fun key keys ->
             match (key : CanonicalKey.t) with Inversion _ -> KeySet.add key keys | _ -> keys ) )
    in
    let is_reported_inversion side =
      KeySet.mem (CanonicalKey.inversion side.held side.acquired) (Lazy.force reported_inversions)
    in
    let cycles = ref [] in
    ( try
        (* a side of a procedure where deadlocks are suppressed does not count, so that a cycle is
           reported when it has a witness all of whose sides are unsuppressed, whichever comes
           first. The sides are made within the budget, as a pair holding many locks while it takes
           many yields their product, and then sorted so that the search, and so where it stops,
           does not depend on the order of the participants, which in the whole-program mode is
           that of a hash set. *)
        let sides =
          List.fold participants ~init:[] ~f:(fun sides ((pname, _) as participant) ->
              if is_suppressed pname then sides
              else sides_of ~step (tenv_of pname) sides participant )
          |> List.sort ~compare:compare_side
        in
        make_graph ~tenv_of ~step sides
        |> find_cycles ~tenv_of ~step ~is_reported_inversion ~on_cycle:(fun cycle ->
            cycles := cycle :: !cycles )
      with Exhausted ->
        Stats.incr_starvation_lock_cycle_limit_hit () ;
        L.debug Analysis Quiet
          "starvation: the lock-order cycle search stopped after %d steps, so some cycles may be \
           missing@\n"
          max_steps ) ;
    (* each cycle read from its first report site *)
    List.map !cycles ~f:(fun cycle ->
        CanonicalKey.rotations cycle
        |> List.min_elt ~compare:compare_cycle
        |> Option.value ~default:cycle )
    |> List.dedup_and_sort ~compare:compare_cycle
    |> List.fold ~init:report_map ~f:(add_cycle ~tenv_of)
end

let report_lock_cycles participants report_map =
  let tenv_of = Exe_env.get_proc_tenv in
  let participants =
    List.filter participants ~f:(fun (pname, _) ->
        (not (is_global_initializer pname))
        && Attributes.load pname |> Option.exists ~f:(fun attrs -> not (is_private attrs)) )
  in
  LockCycles.report ~tenv_of participants report_map


let reporting {InterproceduralAnalysis.procedures; analyze_file_dependency} =
  if Config.starvation_whole_program then IssueLog.empty
  else
    let analyze_ondemand proc_name =
      analyze_file_dependency proc_name |> AnalysisResult.to_option
    in
    let file_peers =
      (* in C/C++/ObjC, locks are often globals or fields of structs without methods, and are taken
         in functions that are not methods of the class at the root of the lock *)
      List.fold procedures ~init:Procname.Map.empty ~f:(fun acc pname ->
          if Procname.is_clang pname then
            get_reportable_summary analyze_ondemand pname
            |> Option.value_map ~default:acc ~f:(fun summary -> Procname.Map.add pname summary acc)
          else acc )
      |> FilePeers.make
    in
    let report_on_proc tenv pattrs report_map payload =
      Domain.fold_critical_pairs_of_summary
        (report_on_pair_with_file_peers ~analyze_ondemand ~file_peers tenv pattrs)
        payload report_map
    in
    let report_procedure report_map procname =
      match Attributes.load procname with
      | None ->
          report_map
      | Some attributes ->
          analyze_file_dependency procname |> AnalysisResult.to_option
          |> Option.value_map ~default:report_map ~f:(fun summary ->
              let tenv = Exe_env.get_proc_tenv procname in
              if should_report attributes then report_on_proc tenv attributes report_map summary
              else report_map )
    in
    let participants =
      FilePeers.fold_pairs file_peers ~init:[] ~f:(fun pname pair participants ->
          (pname, pair) :: participants )
    in
    List.fold procedures ~init:ReportMap.empty ~f:report_procedure
    |> LockCycles.report ~tenv_of:Exe_env.get_proc_tenv participants
    |> ReportMap.issue_log_of

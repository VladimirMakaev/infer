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
module CallGlobalForStats = PulseCallOperations.GlobalForStats

let virtual_call_log_message ~caller ~callee_pname ~resolved_callee ~devirtualization_status
    ~call_as_unknown ~receiver_exp ~receiver_has_dynamic_type ~receiver_is_stack_local
    ~named_method_is_defined ~specialization_requested =
  let receiver_exp_kind =
    match (receiver_exp : Exp.t) with
    | Lvar _ ->
        "Lvar"
    | Lfield _ ->
        "Lfield"
    | Lindex _ ->
        "Lindex"
    | Var _ ->
        "Var"
    | _ ->
        "Other"
  in
  let proc_id proc = `String (Procname.to_unique_id proc) in
  let observation =
    `Assoc
      [ ("record_kind", `String "virtual_lookup")
      ; ("caller_id", proc_id caller)
      ; ("callee_id", Option.value_map callee_pname ~default:`Null ~f:proc_id)
      ; ("resolved_callee_id", Option.value_map resolved_callee ~default:`Null ~f:proc_id)
      ; ("devirtualization_status", `String devirtualization_status)
      ; ("call_as_unknown", `Bool call_as_unknown)
      ; ("receiver_exp_kind", `String receiver_exp_kind)
      ; ("receiver_has_dynamic_type", `Bool receiver_has_dynamic_type)
      ; ("receiver_is_stack_local", `Bool receiver_is_stack_local)
      ; ( "named_method_is_defined"
        , Option.value_map named_method_is_defined ~default:`Null ~f:(fun defined -> `Bool defined)
        )
      ; ("specialization_requested", `Bool specialization_requested) ]
    |> Yojson.Safe.to_string
  in
  let callee_name =
    Option.value_map callee_pname ~default:"<unresolved>"
      ~f:(F.asprintf "%a" Procname.pp_without_templates)
  in
  F.asprintf "Virtual Call[Pulse] : %s\tcall_observation=%s" callee_name observation


(** raised when we detect that pulse is using too much memory to stop the analysis of the current
    procedure *)
exception AboutToOOM

let report_topl_errors {InterproceduralAnalysis.proc_desc; err_log} summary =
  let f = function
    | ContinueProgram astate ->
        let pulse_is_manifest = PulseArithmetic.is_manifest astate in
        AbductiveDomain.Topl.report_errors proc_desc err_log ~pulse_is_manifest astate
    | _ ->
        ()
  in
  List.iter ~f summary


let report_tree_borrows_errors {InterproceduralAnalysis.proc_desc; err_log} summary =
  let f = function
    | ContinueProgram astate | ExceptionRaised astate ->
        PulseTreeBorrowsOperations.report_errors proc_desc err_log astate
    | Stopped stopped ->
        PulseTreeBorrowsOperations.report_errors proc_desc err_log
          (ExecutionDomain.summary_of_stopped_execution stopped)
  in
  List.iter ~f summary


let is_hack_async tenv pname =
  match IRAttributes.load pname with
  | None ->
      L.d_printfln "no attributes found for %a" Procname.pp_verbose pname ;
      Procname.is_hack_async_name pname
  | Some attrs ->
      L.d_printfln "attributes are %a" ProcAttributes.pp attrs ;
      attrs.ProcAttributes.is_async
      || Procname.is_hack_async_name pname
         && ( attrs.ProcAttributes.is_abstract
            || (not attrs.ProcAttributes.is_defined)
            ||
            match Procname.get_class_type_name pname with
            | None ->
                false
            | Some tn -> (
              match Tenv.lookup tenv tn with
              | None ->
                  false
              | Some str ->
                  Struct.is_hack_interface str ) )


let is_python_async pname =
  match IRAttributes.load pname with None -> false | Some attrs -> attrs.ProcAttributes.is_async


let is_not_implicit_or_copy_ctor_assignment pname =
  not
    (Option.exists (IRAttributes.load pname) ~f:(fun attrs ->
         attrs.ProcAttributes.is_cpp_implicit || attrs.ProcAttributes.is_cpp_copy_ctor
         || attrs.ProcAttributes.is_cpp_copy_assignment ) )


(** Only a constructor can be a move constructor: the name says so before the attributes have to be
    loaded, which matters to the callers that ask every method of a class. *)
let is_move_ctor pname =
  Procname.is_constructor pname
  && Option.exists (IRAttributes.load pname) ~f:(fun attrs -> attrs.ProcAttributes.is_cpp_move_ctor)


(** the class's own [operator=] taking an rvalue reference to it. An [operator=] converting from
    another type is not one: the contract that keeps a moved-from object usable is one a class
    states about itself. *)
let is_move_assignment_with_formals (formals : (Mangled.t * Typ.t * Annot.Item.t) list) pname =
  Procname.is_cpp_assignment_operator pname
  &&
  match (formals, Procname.get_class_type_name pname) with
  | [_this; (_, ({desc= Tptr (pointee, _)} as typ), _)], Some class_name ->
      Typ.is_rvalue_reference typ && Option.exists (Typ.name pointee) ~f:(Typ.Name.equal class_name)
  | _ ->
      false


(** a move constructor, or a move assignment operator *)
let is_move_operation proc_desc pname =
  is_move_ctor pname || is_move_assignment_with_formals (Procdesc.get_formals proc_desc) pname


(** the one move operation that writing [std::move] at a copy site would select: a copy that
    constructs is turned into a move construction, a copy assignment into a move assignment. *)
let is_selected_move_operation (from : Attribute.CopyOrigin.t) pname =
  match from with
  | CopyCtor | CopyToOptional | CopyInGetDefault ->
      is_move_ctor pname
  | CopyAssignment _ ->
      (* only an [operator=] can be a move assignment, as for [is_move_ctor] *)
      Procname.is_cpp_assignment_operator pname
      && IRAttributes.load pname
         |> Option.exists ~f:(fun (attrs : ProcAttributes.t) ->
             is_move_assignment_with_formals attrs.ProcAttributes.formals pname )


(** A class can give its move operations a copy of a [shared_ptr] member on purpose, so that a
    moved-from object keeps working. In source that is the same text as a move operation that copies
    a [shared_ptr] for no reason, and the two cannot be told apart, so neither is reported. *)
let is_shared_ptr_copied_into_field_of_move_operation proc_desc pname copied_into source_typ =
  match (copied_into : Attribute.CopiedInto.t) with
  | IntoField _ ->
      is_move_operation proc_desc pname
      && Option.exists source_typ ~f:(fun ({desc} as typ : Typ.t) ->
          let typ = match desc with Tptr (typ, _) -> typ | _ -> typ in
          Typ.is_shared_pointer typ )
  | IntoVar _ | IntoIntermediate _ ->
      false


(** Moving a pointer-free value copies it, so a copy of one has no cheaper alternative and there is
    nothing to report. This holds whether or not the class declares move operations: adding them
    would not help either. Only the copies the suggestion answers with a [std::move] are in scope: a
    reference avoids a copy whatever the type holds. A copy constructor binds the reference members
    of the copy to the same referents, as the move constructor would, so they do not count there. A
    copy assignment may assign through them, and an optional's converting constructor may build its
    value from another type by reading through them, so there they count. *)
let is_copy_of_pointer_free_type tenv copied_into (from : Attribute.CopyOrigin.t)
    ~in_conditional_arm source_typ =
  Diagnostic.unnecessary_copy_remedy_is_a_move ~from ~copied_into ~in_conditional_arm
  && Option.exists source_typ ~f:(fun ({desc} as typ : Typ.t) ->
      let typ = match desc with Tptr (typ, _) -> typ | _ -> typ in
      let skip_reference_members =
        match from with
        | CopyCtor ->
            true
        | CopyAssignment _ | CopyToOptional | CopyInGetDefault ->
            false
      in
      Tenv.is_pointer_free tenv ~skip_reference_members typ )


(** Whether this procedure is a move operation that copies. The unnecessary-copy checker has already
    found, inside the move operation's own body, a member it copies instead of moving, so no
    syntactic pattern is needed here. Only that body is read, and only one copy of it is kept: a
    copy the operation delegates to a helper belongs to the helper and is not seen here. *)
let move_operation_copies proc_desc pname non_disj_astate =
  is_move_operation proc_desc pname
  && PulseNonDisjunctiveDomain.get_copied
       ~ref_formals:(Procdesc.get_passed_by_ref_formals proc_desc)
       ~ptr_formals:(Procdesc.get_pointer_formals proc_desc)
       ~ref_captures:(Procdesc.get_captured_by_ref proc_desc)
       non_disj_astate
     |> List.exists ~f:(fun (copied_into, _, _, _, _, _, _) ->
         match (copied_into : Attribute.CopiedInto.t) with
         | IntoField _ | IntoIntermediate _ ->
             true
         | IntoVar _ ->
             false )


(** [std::move] is only worth suggesting if the move operation it selects moves. One that copies
    does the same work either way, so the suggestion is noise. The two operations are consulted
    separately: a type can move in one of them and copy in the other, and then only the one this
    copy site would reach decides. Reads the fact off that operation's summary, which costs one
    on-demand analysis of a procedure the copy site does not otherwise call. *)
let move_operation_of_copied_type_copies {InterproceduralAnalysis.tenv; analyze_dependency} pname
    from source_typ =
  Option.exists source_typ ~f:(fun ({desc} as typ : Typ.t) ->
      let typ = match desc with Tptr (typ, _) -> typ | _ -> typ in
      Option.exists (Typ.name typ) ~f:(fun name ->
          Option.exists (Tenv.lookup tenv name) ~f:(fun {Struct.methods} ->
              List.exists methods ~f:(fun ({name= callee} : Struct.tenv_method) ->
                  (not (Procname.equal callee pname))
                  && is_selected_move_operation from callee
                  &&
                  match analyze_dependency callee with
                  | Ok {PulseSummary.main= {non_disj}} ->
                      PulseNonDisjunctiveDomain.Summary.move_operation_copies non_disj
                  | Error _ ->
                      false ) ) ) )


let is_non_deleted_copy (tenv_method : Struct.tenv_method) =
  let pname = tenv_method.name in
  (* TODO: Default is set to true for now because we can't get the attributes of library calls right now. *)
  Option.value_map ~default:true (IRAttributes.load pname) ~f:(fun attrs ->
      attrs.ProcAttributes.is_cpp_copy_ctor && not attrs.ProcAttributes.is_cpp_deleted )


let is_type_copiable tenv typ =
  match typ with
  | {Typ.desc= Tstruct name} | {Typ.desc= Tptr ({desc= Tstruct name}, _)} -> (
    match Tenv.lookup tenv name with
    | None | Some {dummy= true} ->
        true
    | Some {methods} ->
        List.exists ~f:is_non_deleted_copy methods )
  | _ ->
      true


let get_loc_instantiated pname =
  IRAttributes.load pname |> Option.bind ~f:ProcAttributes.get_loc_instantiated


let is_copy_cted_into_var from copied_into =
  Attribute.CopiedInto.is_copied_into_var copied_into
  &&
  match (from : Attribute.CopyOrigin.t) with
  | CopyInGetDefault | CopyCtor ->
      true
  | CopyAssignment _ | CopyToOptional ->
      false


let is_pruned_by_constant_false node =
  Procdesc.Node.get_instrs node
  |> Instrs.exists ~f:(fun (instr : Sil.instr) ->
      match instr with Prune (cond, _, _, _) -> Exp.is_zero cond | _ -> false )


(** for each loop of the procedure, its nodes and the program variables declared in it; back edges
    that a constant false condition cuts, as in [do { ... } while (0)], do not make a loop *)
let loops_dls = DLS.new_key (fun () -> lazy (assert false))

let () =
  if Config.is_checker_enabled Pulse then
    AnalysisGlobalState.register_dls_with_proc_desc_and_tenv loops_dls ~init:(fun pdesc _ ->
        lazy
          ( Procdesc.Loop.get_loop_head_to_source_nodes pdesc
          |> Procdesc.NodeMap.filter_map (fun _ sources ->
              match List.filter sources ~f:(fun node -> not (is_pruned_by_constant_false node)) with
              | [] ->
                  None
              | sources ->
                  Some sources )
          |> Procdesc.Loop.get_loop_head_to_loop_nodes |> Procdesc.NodeMap.bindings
          |> List.map ~f:(fun (_, loop_nodes) ->
              let declared =
                Procdesc.NodeSet.fold
                  (fun node declared ->
                    Procdesc.Node.get_instrs node
                    |> Instrs.fold ~init:declared ~f:(fun declared (instr : Sil.instr) ->
                        match instr with
                        | Metadata (VariableLifetimeBegins {pvar}) ->
                            Pvar.Set.add pvar declared
                        | _ ->
                            declared ) )
                  loop_nodes Pvar.Set.empty
              in
              (loop_nodes, declared) ) ) )


(** Pulse may miss that a copy made in a loop is made again in the next iterations, for instance
    when it drops the disjuncts that come back to the head of the loop. Do not report copies into
    intermediates made in a loop, nor copies of a variable into a field made in a loop that the
    variable outlives, as the next iteration reads the variable again so it cannot be moved from. *)
let is_unnecessary_copy_in_loop node copied_into source_opt =
  let loops () =
    Lazy.force (DLS.get loops_dls)
    |> List.filter ~f:(fun (loop_nodes, _) -> Procdesc.NodeSet.mem node loop_nodes)
  in
  match
    ((copied_into : Attribute.CopiedInto.t), (source_opt : DecompilerExpr.source_expr option))
  with
  | IntoIntermediate _, _ ->
      not (List.is_empty (loops ()))
  | IntoField _, Some (PVar pvar, _) ->
      List.exists (loops ()) ~f:(fun (_, declared) -> not (Pvar.Set.mem pvar declared))
  | (IntoVar _ | IntoField _), _ ->
      false


(** A [constexpr] variable is computed while compiling, so copying into one costs nothing at run
    time and there is no copy for anyone to remove. *)
let is_copy_into_constexpr proc_desc (copied_into : Attribute.CopiedInto.t) =
  match copied_into with
  | IntoVar {copied_var} | IntoIntermediate {copied_var} ->
      Option.exists (Var.get_pvar copied_var) ~f:(fun pvar ->
          let name = Pvar.get_name pvar in
          List.exists (Procdesc.get_locals proc_desc)
            ~f:(fun {ProcAttributes.name= local_name; is_constexpr} ->
              is_constexpr && Mangled.equal local_name name ) )
  | IntoField _ ->
      false


(** Every call in the procedure: its callee, whether the frontend put its result in the last actual,
    and the program variables it takes. Built once per procedure, because the walk below runs for
    each reported copy and rebuilding this each time made the check quadratic.

    An actual naming a variable reaches a call in one of two shapes, and both have to be read. A
    local is passed by address, as [Lvar v]. A by-value PARAMETER is loaded first, so the frontend
    emits [n$k = *&v] and passes the identifier [n$k]; reading only [Lvar] would find no variable at
    all for such a call, which is why a copy whose source is a parameter never found a sibling.
    Identifiers are assigned once, so the load map below is unambiguous. *)
let calls_with_pvar_actuals proc_desc =
  let loaded_from = ref Ident.Map.empty in
  Procdesc.iter_instrs
    (fun _ instr ->
      match (instr : Sil.instr) with
      | Load {id; e= Lvar pvar} ->
          loaded_from := Ident.Map.add id pvar !loaded_from
      | _ ->
          () )
    proc_desc ;
  let loaded_from = !loaded_from in
  let calls = ref [] in
  Procdesc.iter_instrs
    (fun _ instr ->
      match (instr : Sil.instr) with
      | Call (_, e_fun, args, _, {cf_assign_last_arg; cf_injected_destructor}) ->
          let callee = match (e_fun : Exp.t) with Const (Cfun pname) -> Some pname | _ -> None in
          let pvars =
            List.filter_map args ~f:(fun (exp, _) ->
                match (exp : Exp.t) with
                | Lvar pvar ->
                    Some pvar
                | Var id ->
                    Ident.Map.find_opt id loaded_from
                | _ ->
                    None )
          in
          (* The destructors the frontend injects for the temporaries of an expression take those
             temporaries too, but they carry no value onwards. Keeping them would let the walk
             below mistake a cleanup for the call that consumes a result and stop one step early. *)
          let is_cleanup =
            cf_injected_destructor || Option.exists callee ~f:Procname.is_destructor
          in
          if (not is_cleanup) && not (List.is_empty pvars) then
            calls := (callee, cf_assign_last_arg, pvars) :: !calls
      | _ ->
          () )
    proc_desc ;
  Array.of_list !calls


(** Where a call puts its result, by the frontend's own conventions: a constructor writes the object
    it is called on, which is its first actual, and [cf_assign_last_arg] marks the calls whose
    result goes in the last one. A call that returns nothing has no result to pass on. *)
let call_result (callee, assign_last, pvars) =
  if Option.exists callee ~f:Procname.is_constructor then List.hd pvars
  else if assign_last then List.last pvars
  else None


(** The order the arguments of a call are evaluated in is unspecified, so an argument that reads the
    copied object can run after the [std::move] the advice suggests and then read a moved-from
    object. That is decided here from the call instructions rather than from the order the analysis
    happened to visit them in.

    A braced-init-list is NOT one of those unspecified-order cases: the standard sequences its
    clauses left to right, so a clause reading the object runs before a later clause copies it and
    moving there is safe. Nothing reaching this point tells such a call from a parenthesised one --
    the frontend gives [J j{a, b}] and [J j(a, b)] identical instructions, and the AST does not
    carry whether a constructor call came from braces -- so where the two meet at a constructor
    neither is suppressed. What that buys is narrow and worth stating exactly: a copy and a read
    that meet at a constructor are reported whether the call was braced or parenthesised, so no
    braced case is lost, at the price of still reporting the parenthesised ones, whose order really
    is unspecified. It says nothing about the other sequenced constructs -- a comma operator or a
    chained call is reported because its calls are never joined into one expression here, not
    because this knows they are sequenced.

    What the copy and the read have in common is found by walking UP from each, from a call to the
    call that consumes its result, until the two walks reach the same call. It is that meeting call,
    not the one the copy's temporary happens to feed first, that decides: in [J j{read(x), copy(s)}]
    the copy's temporary feeds an ordinary [copy], and only one level further up do the two clauses
    meet at the constructor. *)
let is_read_by_sibling_actual calls (copied_into : Attribute.CopiedInto.t)
    (source_opt : DecompilerExpr.source_expr option) =
  match (copied_into, source_opt) with
  | IntoIntermediate {copied_var}, Some (PVar source_pvar, _) ->
      Option.exists (Var.get_pvar copied_var) ~f:(fun copy_tmp ->
          let call i = calls.(i) in
          let indices = List.init (Array.length calls) ~f:Fn.id in
          let takes i pvar =
            let _, _, pvars = call i in
            List.mem pvars pvar ~equal:Pvar.equal
          in
          let inputs i =
            let _, _, pvars = call i in
            match call_result (call i) with
            | None ->
                pvars
            | Some result ->
                (* a call can take its own result slot only once, so dropping one occurrence is
                   enough and keeps a repeated actual like [f(v, v)] intact *)
                List.filter pvars ~f:(fun p -> not (Pvar.equal p result))
          in
          let defining_copy i = takes i copy_tmp && takes i source_pvar in
          (* the call that consumes this temporary, i.e. takes it as something other than its own
             result slot *)
          let consumer_of tmp =
            List.find indices ~f:(fun i ->
                List.mem (inputs i) tmp ~equal:Pvar.equal && not (defining_copy i) )
          in
          (* the calls enclosing this one, nearest first *)
          let rec upwards i seen =
            if List.mem seen i ~equal:Int.equal then []
            else
              i
              ::
              ( match call_result (call i) with
              | Some result when Pvar.is_frontend_tmp result -> (
                match consumer_of result with Some next -> upwards next (i :: seen) | None -> [] )
              | _ ->
                  [] )
          in
          let from_copy = match consumer_of copy_tmp with Some i -> upwards i [] | None -> [] in
          let meets_at_an_ordinary_call reader =
            let from_read = upwards reader [] in
            match List.find from_copy ~f:(fun i -> List.mem from_read i ~equal:Int.equal) with
            | None ->
                (* the two never meet, so they are not arguments of one expression after all *)
                false
            | Some meeting ->
                let callee, _, _ = call meeting in
                not (Option.exists callee ~f:Procname.is_constructor)
          in
          List.exists indices ~f:(fun i ->
              (not (defining_copy i)) && takes i source_pvar && meets_at_an_ordinary_call i ) )
  | _ ->
      false


(** Does [pvar] appear in any instruction the control flow can reach after [node]?

    This asks about the shape of the procedure, not about which paths the analysis explored, and
    that is the whole point. Whether an intermediate copy can become a move depends on the SOURCE
    not being read again afterwards, and the state-based answer to that is only as good as the
    states that got there: in a procedure with no normal exit the later instructions are never
    executed by the analysis, so "never used after" comes back vacuously true and a copy that cannot
    be a move looks like one that can.

    Over-approximating is the safe direction here. A use on a path that is infeasible, or one before
    the copy in the copying node itself, only costs a report. *)
let source_used_after_node node pvar =
  let uses_pvar (instr : Sil.instr) =
    match instr with
    | Metadata _ ->
        (* ExitScope and friends name variables for bookkeeping; they read nothing *)
        false
    | Call (_, _, _, _, {cf_injected_destructor= true}) ->
        (* destroying the source is not a reason to refuse the move: a moved-from object is
           still destroyed, and every by-value local has such a call *)
        false
    | Load {id} when Ident.is_none id ->
        (* a load whose result is thrown away: how the frontend materialises an object at the
           end of its scope, not a read that a move would break *)
        false
    | _ ->
        Sil.exps_of_instr instr
        |> List.exists ~f:(fun exp -> Exp.program_vars exp |> Sequence.exists ~f:(Pvar.equal pvar))
  in
  let rec walk to_visit visited =
    match to_visit with
    | [] ->
        false
    | n :: rest ->
        if Procdesc.NodeSet.mem n visited then walk rest visited
        else if Instrs.exists (Procdesc.Node.get_instrs n) ~f:uses_pvar then true
        else walk (Procdesc.Node.get_succs n @ rest) (Procdesc.NodeSet.add n visited)
  in
  (* strict successors: the copying node reads the source to make the copy, and that read is
     the copy itself, not a later use *)
  walk (Procdesc.Node.get_succs node) Procdesc.NodeSet.empty


(** Could this instruction write [var], as opposed to only reading it?

    Asked of code the analysis never explored, so there is no state to consult and the answer has to
    come from the instruction alone. A read cannot be what a dropped path was hiding: the point of
    the guard is that a modification may have gone unseen, and a copy that an unexplored region only
    reads is still a copy nothing modifies. Erring towards "could write" is the safe direction, so
    an unresolvable callee counts as one.

    Const-ness is what separates the two in practice: [str.length()] passes the copy to a const
    member function, while an assignment operator takes it mutably. *)
let instr_may_write_var var (instr : Sil.instr) =
  let mentions_var exp =
    Exp.program_vars exp |> Sequence.exists ~f:(fun pvar -> Var.equal var (Var.of_pvar pvar))
  in
  match instr with
  | Store {e1} ->
      mentions_var e1
  | Call (_, Const (Cfun callee), args, _, {cf_injected_destructor}) ->
      if cf_injected_destructor || Procname.is_destructor callee then
        (* destroying the copy is not modifying it, and every by-value local has such a call at the
           end of its scope: counting it would suppress every copy whose scope end the analysis did
           not reach, which is most of them *)
        false
      else
        let callee_attrs = IRAttributes.load callee in
        let formal_is_const index =
          match callee_attrs with
          | None ->
              (* the callee was not captured, so we cannot tell: assume it may write *)
              false
          | Some {ProcAttributes.formals; is_cpp_const_member_fun} ->
              (Int.equal index 0 && is_cpp_const_member_fun)
              || List.nth formals index
                 |> Option.exists ~f:(fun (_, formal_typ, _) -> Typ.is_ptr_to_const formal_typ)
        in
        List.existsi args ~f:(fun index (actual, _) ->
            mentions_var actual && not (formal_is_const index) )
  | Call (_, _, args, _, _) ->
      (* an indirect call we cannot resolve *)
      List.exists args ~f:(fun (actual, _) -> mentions_var actual)
  | Load _ | Prune _ | Metadata _ ->
      false


(** Is any node the copy's scope can reach one the analysis never explored?

    "This copy is never modified" is a claim about every execution that continues past the copy, so
    it can only be made from the parts of the procedure the analysis actually reached. Where the
    paths through a region were lost, the checker finds no modification in it because it looked at
    nothing there, and a copy that every real execution overwrites reads as untouched. Refusing to
    report is the honest answer: we did not establish the claim, rather than established its
    opposite.

    This generalises the [has_0_continue_program] suppression below, which asks the same question at
    the coarsest grain -- did ANY path reach the exit. A procedure can answer yes on one degenerate
    path and still have left the code that uses the copy unexplored.

    A node with no state because the analysis REFUTED it is not a gap, but it is indistinguishable
    from a dropped one here; separating the two needs the procedure-wide abandoned-state flag, so
    the caller checks that before consulting this. Dead code needs no such care:
    [is_node_unexplored] is already false for nodes the control flow cannot reach, so a scope
    containing unreachable code still reports. The walk also stops where the copy's scope does, so
    an unexplored region the copy does not outlive cannot suppress it.

    An unexplored node only counts if it could WRITE the copy. A region that merely reads it cannot
    be hiding a modification, and the copies worth keeping are mostly of that shape: read once in a
    loop the analysis gave up on, never assigned. Without this the guard takes them too. *)
let scope_has_unexplored_node ~is_node_unexplored ~copied_var node =
  let ends_scope n =
    Procdesc.Node.get_instrs n
    |> Instrs.exists ~f:(function
      | Sil.Metadata (ExitScope (vars, _)) ->
          List.mem vars copied_var ~equal:Var.equal
      | _ ->
          false )
  in
  let may_write_copy n =
    Procdesc.Node.get_instrs n |> Instrs.exists ~f:(instr_may_write_var copied_var)
  in
  let rec walk to_visit visited =
    match to_visit with
    | [] ->
        false
    | n :: rest ->
        if Procdesc.NodeSet.mem n visited then walk rest visited
        else if is_node_unexplored n && may_write_copy n then true
        else
          let visited = Procdesc.NodeSet.add n visited in
          (* a node that ends the scope is still checked, but nothing after it belongs to the copy *)
          if ends_scope n then walk rest visited
          else walk (Procdesc.Node.get_succs n @ rest) visited
  in
  walk (Procdesc.Node.get_succs node) Procdesc.NodeSet.empty


let report_unnecessary_copies ?(intermediates_only = false) ~is_node_unexplored
    ({InterproceduralAnalysis.proc_desc; tenv} as analysis_data) non_disj_astate =
  let pname = Procdesc.get_proc_name proc_desc in
  let reported = ref [] in
  (* lazy, so a procedure whose copies are all filtered out earlier never walks its instructions *)
  let calls = lazy (calls_with_pvar_actuals proc_desc) in
  if is_not_implicit_or_copy_ctor_assignment pname then
    PulseNonDisjunctiveDomain.get_copied
      ~ref_formals:(Procdesc.get_passed_by_ref_formals proc_desc)
      ~ptr_formals:(Procdesc.get_pointer_formals proc_desc)
      ~ref_captures:(Procdesc.get_captured_by_ref proc_desc)
      non_disj_astate
    |> List.filter ~f:(fun (copied_into, _, _, node, _, _, _) ->
        (* Only where the analysis abandoned states. A branch it refuted is not a gap: it proved
           that code cannot run, which is a sound gain in precision and must not cost a report --
           see [copy_scope_end_infeasible_bad]. Both look alike from one node (no surviving
           disjunct), so the procedure-wide flag is what tells them apart. This is the per-copy
           condition the scope-end gate was missing: that flag says some path was lost somewhere,
           and the walk below says whether any of it was in this copy's scope. *)
        (not (PulseNonDisjunctiveDomain.has_dropped_disjuncts non_disj_astate))
        ||
        match (copied_into : Attribute.CopiedInto.t) with
        | IntoIntermediate _ ->
            (* an intermediate dies with the full expression that creates it, so there is no
               later statement for an unexplored region to be hiding *)
            true
        | IntoVar {copied_var} ->
            not (scope_has_unexplored_node ~is_node_unexplored ~copied_var node)
        | IntoField _ ->
            (* A copy into a field names no variable, so there is nothing to look for in the
               unexplored code and no scope end to stop at: the guard would degenerate into
               "this procedure has an unexplored node anywhere after the copy", which suppresses
               whole files of good reports. Not being able to show the region is dangerous is not
               evidence that it is. *)
            true )
    |> List.filter ~f:(fun (copied_into, _, source_opt, node, _, _, _) ->
        (not intermediates_only)
        ||
        match ((copied_into : Attribute.CopiedInto.t), source_opt) with
        | IntoIntermediate _, Some (DecompilerExpr.PVar pvar, _) ->
            (* the intermediate itself cannot be modified later -- it dies with the full
                  expression -- but the advice to move is only sound if the source is not read
                  again, and here the analysis never got as far as finding out *)
            not (source_used_after_node node pvar)
        | IntoIntermediate _, _ ->
            (* no program variable to check: the source is a temporary or a return value,
                  which nothing later can name *)
            true
        | (IntoVar _ | IntoField _), _ ->
            false )
    |> List.iter
         ~f:(fun (copied_into, source_typ, source_opt, node, location, copied_location, from) ->
           let copy_name = Format.asprintf "%a" Attribute.CopiedInto.pp copied_into in
           let is_suppressed = PulseNonDisjunctiveOperations.has_copy_in copy_name in
           let location_instantiated = get_loc_instantiated pname in
           let has_no_move_operations =
             Option.exists source_typ ~f:(fun ({desc} as typ : Typ.t) ->
                 let typ = match desc with Tptr (typ, _) -> typ | _ -> typ in
                 Tenv.has_no_move_operations tenv typ )
           in
           let move_copies =
             (not has_no_move_operations)
             && move_operation_of_copied_type_copies analysis_data pname from source_typ
           in
           let diagnostic =
             Diagnostic.UnnecessaryCopy
               { copied_into
               ; source_typ
               ; move_copies
               ; source_opt
               ; location
               ; copied_location
               ; location_instantiated
               ; from
               ; has_no_move_operations
               ; in_conditional_arm=
                   Procdesc.Node.equal_nodekind (Procdesc.Node.get_kind node)
                     (Stmt_node ConditionalStmtBranch) }
           in
           if
             ( is_copy_cted_into_var from copied_into
             || Option.value_map ~default:true
                  ~f:(fun typ -> Typ.is_const_reference_on_source typ |> not)
                  source_typ )
             && (not (is_unnecessary_copy_in_loop node copied_into source_opt))
             && (not (is_copy_into_constexpr proc_desc copied_into))
             && (not
                   (is_shared_ptr_copied_into_field_of_move_operation proc_desc pname copied_into
                      source_typ ) )
             && (not (is_read_by_sibling_actual (Lazy.force calls) copied_into source_opt))
             && not
                  (is_copy_of_pointer_free_type tenv copied_into from
                     ~in_conditional_arm:
                       (Procdesc.Node.equal_nodekind (Procdesc.Node.get_kind node)
                          (Stmt_node ConditionalStmtBranch) )
                     source_typ )
           then
             if not (List.exists !reported ~f:(Diagnostic.equal diagnostic)) then (
               reported := diagnostic :: !reported ;
               PulseReport.report analysis_data ~is_suppressed ~latent:false diagnostic ) )


(* A method that overrides one it inherits does not get to choose its parameter types: the
   declaration it overrides fixes them, so passing a parameter by const reference instead would
   mean changing the base and every other implementation and caller along with it. The advice
   cannot be taken where it would be reported, so do not report it there. A method that overrides
   nothing keeps its report: whoever wrote that declaration owns its signature.

   The relation is clang's, recorded at capture time in [ProcAttributes.is_override]. It used to
   be reconstructed here by walking the type environment's supertypes and comparing signatures,
   and every step of that was a defect in its own right. The walk could only see supertypes the
   type environment happened to hold, so a base class declared in a header and merely inherited
   from was invisible and its real overrides were reported -- erratically, since whether the base
   got translated depended on what ELSE the translation unit did with it. The signature
   comparison could not see by-value parameter types at all, because [Procname.Parameter] keeps a
   name only for a pointer to a struct, so overloads were silenced; comparing the full formals
   instead then reported real overrides that differed only in a top-level [const], which is not
   part of a C++ function type. Asking clang settles all of it at once: aliases, typedefs, class
   templates, default arguments, cv-qualifiers and multiple inheritance are resolved before the
   edge is recorded, and Objective-C gets class-versus-instance for free because the two live in
   different method tables.

   Hiding is still not overriding: a method that merely shares a signature with a NON-virtual
   base method has no edge, and keeps its report. *)
let overrides_a_method proc_desc = (Procdesc.get_attributes proc_desc).ProcAttributes.is_override

let report_unnecessary_parameter_copies ({InterproceduralAnalysis.proc_desc; tenv} as analysis_data)
    non_disj_astate =
  let pname = Procdesc.get_proc_name proc_desc in
  if is_not_implicit_or_copy_ctor_assignment pname then
    let const_refable_parameters =
      PulseNonDisjunctiveDomain.get_const_refable_parameters non_disj_astate
    in
    if (not (List.is_empty const_refable_parameters)) && not (overrides_a_method proc_desc) then
      List.iter const_refable_parameters ~f:(fun (param, typ, location) ->
          if is_type_copiable tenv typ then
            let diagnostic =
              if Typ.is_shared_pointer typ then
                if NonDisjDomain.is_lifetime_extended param non_disj_astate then None
                else
                  let used_locations = NonDisjDomain.get_loaded_locations param non_disj_astate in
                  Some (Diagnostic.ReadonlySharedPtrParameter {param; typ; location; used_locations})
              else Some (Diagnostic.ConstRefableParameter {param; typ; location})
            in
            Option.iter diagnostic ~f:(fun diagnostic ->
                PulseReport.report analysis_data ~is_suppressed:false ~latent:false diagnostic ) )


let heap_size () = (Gc.quick_stat ()).heap_words

(* for printing the session name only, promise! *)
let current_specialization = AnalysisGlobalState.make_dls ~init:(fun () -> None)

let pp_space_specialization fmt =
  DLS.get current_specialization
  |> Option.iter ~f:(function _, Specialization.Pulse specialization ->
      F.fprintf fmt " (specialized: %a)" Specialization.Pulse.pp specialization )


module PulseTransferFunctions = struct
  module CFG = ProcCfg.ExceptionalNoSinkToExitEdge
  module DisjDomain = AbstractDomain.PairDisjunct (ExecutionDomain) (PathContext)
  module NonDisjDomain = NonDisjDomain

  type analysis_data = PulseSummary.t InterproceduralAnalysis.t

  let get_pvar_formals pname =
    IRAttributes.load pname |> Option.map ~f:ProcAttributes.get_pvar_formals


  let interprocedural_call disjunct_limit ({InterproceduralAnalysis.tenv} as analysis_data) path ret
      ~unresolved_reason ~call_as_unknown callee_pname call_exp func_args call_loc call_flags astate
      non_disj =
    let actuals =
      List.map func_args ~f:(fun FuncArg.{arg_payload; typ} ->
          (ValueOrigin.addr_hist arg_payload, typ) )
    in
    let call_kind_of call_exp : PulseOperations.call_kind =
      match call_exp with
      | Exp.Closure {captured_vars} ->
          ClosureCall captured_vars
      | Exp.Var id ->
          VarCall id
      | _ ->
          ResolvedCall
    in
    let eval_args_and_call ?tb_arg_exps callee_pname call_exp astate non_disj =
      let formals_opt = get_pvar_formals callee_pname in
      let call_kind = call_kind_of call_exp in
      if call_as_unknown then
        PulseCallOperations.call_as_unknown ~disjunct_limit analysis_data path call_loc callee_pname
          ~ret ~actuals ~formals_opt call_kind call_flags astate non_disj
      else
        PulseCallOperations.call ~disjunct_limit analysis_data path call_loc ?unresolved_reason
          ?tb_arg_exps callee_pname ~ret ~actuals ~formals_opt call_kind call_flags astate non_disj
    in
    match callee_pname with
    | Some callee_pname when not Config.pulse_intraprocedural_only ->
        let tb_arg_exps = List.map func_args ~f:(fun {FuncArg.exp} -> exp) in
        let res, non_disj, _, is_known_call =
          eval_args_and_call ~tb_arg_exps callee_pname call_exp astate non_disj
        in
        (res, non_disj, is_known_call)
    | _ ->
        ( (let<**> astate, _ = PulseOperations.eval_deref path call_loc call_exp astate in
           L.d_printfln "Skipping indirect call %a@\n" Exp.pp call_exp ;
           let astate =
             let arg_values = List.map actuals ~f:(fun ((value, _), _) -> value) in
             PulseOperations.conservatively_initialize_args arg_values astate
           in
           let<++> astate =
             PulseCallOperations.unknown_call tenv path call_loc (SkippedUnknownCall call_exp)
               callee_pname ~ret ~actuals ~formals_opt:None astate
           in
           astate )
        , non_disj
        , `UnknownCall )


  (** has an object just gone out of scope? *)
  let get_out_of_scope_object callee_pname actuals (flags : CallFlags.t) =
    (* injected destructors are precisely inserted where an object goes out of scope *)
    if flags.cf_injected_destructor then
      match (callee_pname, actuals) with
      | Some (Procname.ObjC_Cpp pname), [(Exp.Lvar pvar, typ)]
        when Pvar.is_local pvar
             && (not (Procname.ObjC_Cpp.is_inner_destructor pname))
             && not (Pvar.is_artificial pvar) ->
          (* ignore inner destructors, only trigger out of scope on the final destructor call *)
          Some (pvar, typ)
      | _ ->
          None
    else None


  (** [out_of_scope_access_expr] has just gone out of scope and in now invalid *)
  let exec_object_out_of_scope path call_loc (pvar, typ) exec_state =
    match (exec_state : ExecutionDomain.t) with
    | ContinueProgram astate | ExceptionRaised astate ->
        let gone_out_of_scope = Invalidation.GoneOutOfScope (pvar, typ) in
        let++ astate, out_of_scope_base =
          PulseOperations.eval path NoAccess call_loc (Exp.Lvar pvar) astate
        in
        (* invalidate [&x] *)
        PulseOperations.invalidate path
          (StackAddress (Var.of_pvar pvar, ValueHistory.epoch))
          call_loc gone_out_of_scope out_of_scope_base astate
        |> ExecutionDomain.continue
    | Stopped _ ->
        Sat (Ok exec_state)


  (** has an object just been destroyed by an EXPLICIT destructor call, [p->~T()]?

      An injected destructor marks a scope exit and is handled by [get_out_of_scope_object] above;
      this is the one the programmer wrote, after which the object is gone but its storage is not,
      so placement new may start a new lifetime there. Inner destructors run on sub-objects while
      the whole object is still alive and must not invalidate anything. An Objective-C [dealloc]
      ends a lifetime too and counts, but the name alone does not: it is a legal name for a C++
      method, and the first argument of a call to one is the receiver rather than an object anyone
      asked to destroy. *)
  let get_explicitly_destructed_object callee_pname actuals (flags : CallFlags.t) =
    if flags.cf_injected_destructor then None
    else
      match (callee_pname, actuals) with
      | Some (Procname.ObjC_Cpp pname), (receiver, _) :: _
        when Procname.ObjC_Cpp.is_cpp_destructor_or_objc_dealloc pname
             && not (Procname.ObjC_Cpp.is_inner_destructor pname) ->
          Some receiver
      | _ ->
          None


  (** the object the receiver points at was destroyed in place: its lifetime has ended, though the
      storage is still there *)
  let exec_object_destructed_in_place path call_loc receiver exec_state =
    match (exec_state : ExecutionDomain.t) with
    | ContinueProgram astate | ExceptionRaised astate ->
        let++ astate, destructed_base =
          PulseOperations.eval path NoAccess call_loc receiver astate
        in
        (* the receiver is a pointer value, not a named stack slot, so there is no access path to
           blame the invalidation on *)
        PulseOperations.invalidate path UntraceableAccess call_loc Invalidation.CppDestructedInPlace
          destructed_base astate
        |> ExecutionDomain.continue
    | Stopped _ ->
        Sat (Ok exec_state)


  (** [pthread_exit] and [thrd_exit] end only the calling thread: unlike at [exit()], memory
      reachable only from its stack is leaked *)
  let is_thread_exit pname =
    Procname.is_c pname
    && List.mem ["pthread_exit"; "thrd_exit"] (Procname.get_method pname) ~equal:String.equal


  let topl_small_step tenv loc procname arguments (return, return_type) exec_state_res =
    let arguments =
      List.map arguments ~f:(fun {FuncArg.arg_payload; typ} ->
          (ValueOrigin.value arg_payload, typ) )
    in
    let return = Var.of_id return in
    let do_astate astate =
      let return =
        Option.map
          ~f:(fun return_vo -> (ValueOrigin.value return_vo, return_type))
          (Stack.find_opt return astate)
      in
      let topl_event = PulseTopl.Call {return; arguments; procname} in
      AbductiveDomain.Topl.small_step tenv loc topl_event astate
    in
    let do_one_exec_state (exec_state : ExecutionDomain.t) : ExecutionDomain.t =
      match exec_state with
      | ContinueProgram astate ->
          ContinueProgram (do_astate astate)
      | ExceptionRaised _ | Stopped _ ->
          exec_state
    in
    List.map ~f:(PulseResult.map ~f:do_one_exec_state) exec_state_res


  let topl_store_step tenv path loc ~lhs ~rhs:_ astate =
    match (lhs : Exp.t) with
    | Lindex (arr, index) ->
        (let** _astate, (aw_array, _history) = PulseOperations.eval path Read loc arr astate in
         let++ _astate, (aw_index, _history) = PulseOperations.eval path Read loc index astate in
         let topl_event = PulseTopl.ArrayWrite {aw_array; aw_index} in
         AbductiveDomain.Topl.small_step tenv loc topl_event astate )
        |> PulseOperationResult.sat_ok
        |>
        (* don't emit Topl event if evals fail *)
        Option.value ~default:astate
    | _ ->
        astate


  (* assume that virtual calls are only made on instance methods where it makes sense, in which case
     the receiver is always the first argument if present *)
  let get_receiver _proc_name actuals =
    match actuals with receiver :: _ -> Some receiver | _ -> None


  let get_dynamic_type_name astate v =
    match PulseArithmetic.get_dynamic_type v astate with
    | Some {typ= {desc= Tstruct name}; source_file} ->
        Some (name, source_file)
    | Some {typ} ->
        L.d_printfln "dynamic type %a of %a is not a Tstruct" (Typ.pp_full Pp.text) typ
          AbstractValue.pp v ;
        None
    | None ->
        None


  type devirtualization_status =
    | ApproxDevirtualization
    | ExactDevirtualization
    | HackFunctionReference

  let find_override_for_virtual tenv astate receiver proc_name =
    let tenv_resolve_method tenv type_name proc_name =
      let method_exists proc_name methods = List.mem ~equal:Procname.equal methods proc_name in
      Tenv.resolve_method ~is_virtual:true ~method_exists tenv type_name proc_name
    in
    match get_dynamic_type_name astate receiver with
    | Some (dynamic_type_name, _) when Typ.Name.Hack.is_generated_curry dynamic_type_name -> (
      (* this is a ...$static_...$curry'.__invoke() call to a Hack function reference *)
      match Typ.Name.Hack.extract_curry_info dynamic_type_name with
      | None ->
          Result.Error (Tenv.mk_unresolved_data (Some CurryInfoNotFound))
      | Some (class_name, function_name) ->
          let arity = Procname.get_hack_arity proc_name in
          let proc_name = Procname.make_hack ~class_name:(Some class_name) ~function_name ~arity in
          L.d_printfln "function pointer on %a detected" Procname.pp_verbose proc_name ;
          (* TODO (dpichardie): we need to modify the first argument because this is not the expected class object *)
          Result.Ok (Tenv.MethodInfo.mk_class proc_name, HackFunctionReference) )
    | Some (dynamic_type_name, source_file_opt) ->
        (* if we have a source file then do the look up in the (local) tenv
           for that source file instead of in the tenv for the current file *)
        L.d_printfln "finding override for dynamic type %a, proc_name %a with sourcefile %a"
          Typ.Name.pp dynamic_type_name Procname.pp_verbose proc_name (Pp.option SourceFile.pp)
          source_file_opt ;
        let tenv =
          Option.bind source_file_opt ~f:Exe_env.get_source_tenv |> Option.value ~default:tenv
        in
        Result.map (tenv_resolve_method tenv dynamic_type_name proc_name) ~f:(fun method_info ->
            L.d_printfln "method_info is %a" Tenv.MethodInfo.pp method_info ;
            (method_info, ExactDevirtualization) )
    | None ->
        ( if Language.curr_language_is Hack then
            (* contrary to the Java frontend, the Hack frontends do not perform
               static resolution so we have to do it here *)
            match Procname.get_class_type_name proc_name with
            | None ->
                Result.Error (Tenv.mk_unresolved_data (Some ClassNameNotFound))
            | Some type_name ->
                tenv_resolve_method tenv type_name proc_name
          else Result.Ok (Tenv.MethodInfo.mk_class proc_name) )
        |> Result.map ~f:(fun method_info -> (method_info, ApproxDevirtualization))


  let string_of_devirtualization_status = function
    | ExactDevirtualization ->
        "exactly"
    | HackFunctionReference ->
        "exactly (through a Hack function reference)"
    | ApproxDevirtualization ->
        "approximately"


  let resolve_virtual_call tenv astate receiver proc_name_opt =
    Option.map proc_name_opt ~f:(fun proc_name ->
        match find_override_for_virtual tenv astate receiver proc_name with
        | Ok (info, devirtualization_status) ->
            let proc_name' = Tenv.MethodInfo.get_proc_name info in
            L.d_printfln "Dynamic dispatch: %a %s resolved to %a" Procname.pp_verbose proc_name
              (string_of_devirtualization_status devirtualization_status)
              Procname.pp_verbose proc_name' ;
            (info, devirtualization_status, Tenv.mk_unresolved_data None)
        | Error unresolved_data ->
            (Tenv.MethodInfo.mk_class proc_name, ApproxDevirtualization, unresolved_data) )


  let need_dynamic_type_specialization astate receiver_addr =
    AbductiveDomain.add_need_dynamic_type_specialization receiver_addr astate


  type overrides =
    { overridden_methods: unit Procname.Hash.t  (** the C++ methods that some subclass overrides *)
    ; classes_with_overridden_methods: unit Typ.Name.Hash.t
          (** the classes that have or inherit such a method with a body *) }

  (** the overrides of C++ methods in [tenv], the type environment of a file *)
  let cpp_overrides =
    let cache =
      let cache = SourceFile.Cache.create ~name:"cpp_overrides" in
      SourceFile.Cache.set_lru_mode cache ~lru_limit:(Some 16) ;
      cache
    in
    let compute tenv =
      let supers = Typ.Name.Hash.create 64 in
      let cpp_methods =
        Tenv.fold tenv ~init:[] ~f:(fun class_name {Struct.methods; supers= direct_supers} acc ->
            Typ.Name.Hash.replace supers class_name direct_supers ;
            List.fold methods ~init:acc ~f:(fun acc method_ ->
                let proc_name = Struct.name_of_tenv_method method_ in
                if Procname.is_cpp_method proc_name then (class_name, proc_name) :: acc else acc ) )
      in
      let get_supers class_name =
        Typ.Name.Hash.find_opt supers class_name |> Option.value ~default:[]
      in
      let overridden_methods = Procname.Hash.create 64 in
      let rec add_to_supers visited proc_name class_name =
        get_supers class_name
        |> List.fold ~init:visited ~f:(fun visited super ->
            if Typ.Name.Set.mem super visited then visited
            else (
              Procname.Hash.replace overridden_methods (Procname.replace_class proc_name super) () ;
              add_to_supers (Typ.Name.Set.add super visited) proc_name super ) )
      in
      List.iter cpp_methods ~f:(fun (class_name, proc_name) ->
          add_to_supers (Typ.Name.Set.singleton class_name) proc_name class_name |> ignore ) ;
      let has_overridden_method = Typ.Name.Hash.create 64 in
      List.iter cpp_methods ~f:(fun (class_name, proc_name) ->
          if
            Procname.Hash.mem overridden_methods proc_name
            && IRAttributes.load proc_name
               |> Option.exists ~f:(fun {ProcAttributes.is_defined} -> is_defined)
          then Typ.Name.Hash.replace has_overridden_method class_name true ) ;
      let rec inherits_overridden_method visited class_name =
        match Typ.Name.Hash.find_opt has_overridden_method class_name with
        | Some result ->
            result
        | None when Typ.Name.Set.mem class_name visited ->
            false
        | None ->
            let result =
              List.exists (get_supers class_name)
                ~f:(inherits_overridden_method (Typ.Name.Set.add class_name visited))
            in
            Typ.Name.Hash.replace has_overridden_method class_name result ;
            result
      in
      let classes_with_overridden_methods = Typ.Name.Hash.create 64 in
      Typ.Name.Hash.iter
        (fun class_name _ ->
          if inherits_overridden_method Typ.Name.Set.empty class_name then
            Typ.Name.Hash.replace classes_with_overridden_methods class_name () )
        supers ;
      {overridden_methods; classes_with_overridden_methods}
    in
    fun tenv source_file ->
      match SourceFile.Cache.lookup cache source_file with
      | Some overrides ->
          overrides
      | None ->
          let overrides = compute tenv in
          SourceFile.Cache.add cache source_file overrides ;
          overrides


  (** whether a subclass of the static type of the receiver overrides [proc_name] *)
  let is_overridden_cpp_method tenv source_file ~receiver_typ proc_name =
    Procname.is_cpp_method proc_name
    &&
    let proc_name =
      match receiver_typ with
      | {Typ.desc= Tptr ({desc= Tstruct (CppClass _ as receiver_class)}, _)} ->
          Procname.replace_class proc_name receiver_class
      | _ ->
          proc_name
    in
    Procname.Hash.mem (cpp_overrides tenv source_file).overridden_methods proc_name


  (** whether the object at [receiver], the value of [receiver_exp], has exactly its static type *)
  let receiver_has_exact_static_type proc_desc astate receiver_exp receiver =
    match (receiver_exp : Exp.t) with
    | Lvar _ | Lfield _ ->
        true
    | Lindex (Var _, _) ->
        (* subscript of a pointer *)
        false
    | Lindex _ ->
        true
    | Var _ ->
        (* the frontend passes class parameters by value as references *)
        Procdesc.get_passed_by_value_formals proc_desc
        |> List.exists ~f:(fun (pvar, typ) ->
            Typ.is_reference typ
            && Option.exists
                 (Stack.find_opt (Var.of_pvar pvar) astate)
                 ~f:(fun formal ->
                   Option.exists
                     (Memory.find_edge_opt (ValueOrigin.value formal) Dereference astate)
                     ~f:(fun (obj, _) -> AbstractValue.equal obj receiver) ) )
    | _ ->
        false


  (* Hack static methods can be overriden so we need class hierarchy walkup *)
  let resolve_hack_static_method path loc astate tenv proc_name opt_callee_pname =
    let resolve_method tenv type_name proc_name =
      let equal pname1 pname2 =
        String.equal (Procname.get_method pname1) (Procname.get_method pname2)
      in
      let is_already_resolved proc_name =
        (* these methods will never be found in Tenv but we can assume they exist *)
        Option.exists (Procname.get_class_type_name proc_name) ~f:(fun class_name ->
            List.mem ~equal:Typ.Name.equal
              [ TextualSil.hack_mixed_type_name
              ; TextualSil.hack_mixed_static_companion_type_name
              ; TextualSil.hack_builtins_type_name
              ; TextualSil.hack_root_type_name ]
              class_name )
      in
      let method_exists proc_name methods = List.mem ~equal methods proc_name in
      if is_already_resolved proc_name then (
        L.d_printfln "always_implemented %a" Procname.pp_verbose proc_name ;
        (None, Some (Tenv.MethodInfo.mk_class proc_name), Typ.Name.Set.empty) )
      else
        match Tenv.resolve_method ~method_exists tenv type_name proc_name with
        | Ok method_info ->
            (None, Some method_info, Typ.Name.Set.empty)
        | Error {missed_captures; unresolved_reason} ->
            (unresolved_reason, None, missed_captures)
    in
    (* In a Hack trait, try to replace [__self__$static] with the static class name where the
       [use] of the trait was located. This information is stored in the additional [self]
       argument hackc added to the trait. *)
    let resolve_self_in_trait astate static_class_name =
      let mangled = Mangled.from_string "self" in
      (* pvar is &self, we need to dereference it to access its dynamic type *)
      let pvar = Pvar.mk mangled proc_name in
      let astate, value = PulseOperations.eval_var path loc pvar astate in
      match
        PulseOperations.eval_access path Read loc value Dereference astate |> PulseResult.ok
      with
      | None ->
          (Some static_class_name, astate)
      | Some (astate, (value, _)) -> (
        match PulseArithmetic.get_dynamic_type value astate with
        | None ->
            (* No information is available from the [self] argument at this time, we need to
               wait for specialization *)
            (None, need_dynamic_type_specialization astate value)
        | Some dynamic_type_data ->
            (Typ.name dynamic_type_data.Formula.typ, astate) )
    in
    (* If we spot a call on [__parent__$static], we push further and get the parent of
       [__self__$static] *)
    let resolve_parent_in_trait astate static_class_name =
      let self_ty_name, astate = resolve_self_in_trait astate static_class_name in
      (* Now that we have the [self] type, locate its parent *)
      let parent = Option.bind self_ty_name ~f:(Tenv.get_parent tenv) in
      (parent, astate)
    in
    let trait_resolution astate static_class_name =
      let maybe_origin = Typ.Name.Hack.static_companion_origin static_class_name |> Typ.Name.name in
      if String.equal "__self__" maybe_origin then resolve_self_in_trait astate static_class_name
      else if String.equal "__parent__" maybe_origin then
        resolve_parent_in_trait astate static_class_name
      else (Some static_class_name, astate)
    in
    let record_call_resolution (_resolution : TransitiveInfo.Callees.resolution) astate =
      (* TODO(dpichardie): record static call resolution here but for now we focus on virtual calls *)
      astate
    in
    (* Similar to IOption.Let_syntax but threading [astate] along the way *)
    let ( let* ) (opt, env) f = match opt with None -> (None, None, env) | Some v -> f (v, env) in
    let* callee_pname, astate = (opt_callee_pname, astate) in
    match Procname.get_class_type_name callee_pname with
    | None ->
        (None, Some (Tenv.MethodInfo.mk_class callee_pname), astate)
    | Some static_class_name ->
        let* static_class_name, astate = trait_resolution astate static_class_name in
        L.d_printfln "hack static dispatch from %a in class name %a" Procname.pp_verbose
          callee_pname Typ.Name.pp static_class_name ;
        let unresolved_reason, opt_callee, missed_captures =
          resolve_method tenv static_class_name callee_pname
        in
        let astate =
          match opt_callee with
          | None ->
              record_call_resolution Unresolved astate
          | Some _ ->
              record_call_resolution ResolvedUsingStaticType astate
        in
        let astate = AbductiveDomain.add_missed_captures missed_captures astate in
        (unresolved_reason, opt_callee, astate)


  let improve_receiver_static_type astate receiver proc_name_opt =
    if Language.curr_language_is Hack then
      let open IOption.Let_syntax in
      let* proc_name = proc_name_opt in
      match AbductiveDomain.AddressAttributes.get_static_type receiver astate with
      | Some typ_name ->
          let improved_proc_name = Procname.replace_class proc_name typ_name in
          L.d_printfln "Propagating declared type to improve callee name: %a replaced by %a"
            Procname.pp_verbose proc_name Procname.pp_verbose improved_proc_name ;
          Some improved_proc_name
      | _ ->
          proc_name_opt
    else proc_name_opt


  type model_search_result =
    | OCamlModel of PulseModelsImport.model * Procname.t
    | InvalidSpecializedCall of Typ.Name.t
    | NoModel

  (* When Hack traits are involved, we need to compute and pass an additional argument that is a
     token to find the right class name for [self].

     [hackc] adds [self] argument at the end of the signature. *)
  let add_self_for_hack_traits path location astate method_info func_args =
    let hack_kind = Option.bind method_info ~f:Tenv.MethodInfo.get_hack_kind in
    match hack_kind with
    | Some (IsTrait {in_class}) ->
        let exp, arg_payload, astate =
          let arg_payload, astate =
            PulseModelsHack.get_static_companion ~model_desc:"add_self_for_hack_traits" path
              location in_class astate
          in
          let self_id = Ident.create_fresh Ident.kprimed in
          let astate = PulseOperations.write_id self_id arg_payload astate in
          (Exp.Var self_id, arg_payload, astate)
        in
        let static_used = Typ.Name.Hack.static_companion in_class in
        let typ = Typ.mk_struct static_used |> Typ.mk_ptr in
        let self = {FuncArg.exp; typ; arg_payload= ValueOrigin.unknown arg_payload} in
        (astate, func_args @ [self])
    | Some IsClass | None ->
        (astate, func_args)


  let modify_receiver_if_hack_function_reference path location astate callee_pname func_args =
    let open IOption.Let_syntax in
    ( match func_args with
      | ({FuncArg.arg_payload= value} as arg) :: args
        when Option.exists callee_pname ~f:Procname.is_hack_late_binding ->
          let function_addr_hist = ValueOrigin.addr_hist value in
          let* dynamic_type_name, _ = function_addr_hist |> fst |> get_dynamic_type_name astate in
          if Typ.Name.Hack.is_generated_curry dynamic_type_name then
            let this_field = Fieldname.make dynamic_type_name "this" in
            let+ astate, class_object =
              PulseOperations.eval_deref_access path Read location function_addr_hist
                (FieldAccess this_field) astate
              |> PulseResult.ok
            in
            (astate, {arg with arg_payload= ValueOrigin.unknown class_object} :: args)
          else None
      | _ ->
          None )
    |> Option.value ~default:(astate, func_args)


  let is_hack_abstract_class_being_initialized tenv astate callee_pname func_args =
    let open IOption.Let_syntax in
    let get_receiver_type tenv astate func_args =
      match func_args with
      | {FuncArg.arg_payload= value} :: _ ->
          let addr, _ = ValueOrigin.addr_hist value in
          let* dynamic_type_name, _ = get_dynamic_type_name astate addr in
          let* tstruct = Tenv.lookup tenv dynamic_type_name in
          Some (tstruct, dynamic_type_name)
      | [] ->
          None
    in
    if Language.curr_language_is Hack && Procname.is_hack_construct callee_pname then
      let* tstruct, type_name = get_receiver_type tenv astate func_args in
      if Struct.is_hack_abstract_class tstruct then Some type_name else None
    else None


  let is_receiver_hack_builder tenv astate pname receiver =
    let open IOption.Let_syntax in
    let get_receiver_type_name astate receiver =
      let addr, _ = ValueOrigin.addr_hist receiver in
      let* type_name, _ = get_dynamic_type_name astate addr in
      Some type_name
    in
    if Procname.is_hack_internal pname then false
    else
      let receiver_type_name = get_receiver_type_name astate receiver in
      Option.exists receiver_type_name ~f:(fun receiver_type_name ->
          let res =
            List.exists Config.hack_builder_patterns ~f:(fun Config.{class_name} ->
                PatternMatch.is_subtype tenv receiver_type_name
                  (HackClass (HackClassName.make class_name)) )
          in
          L.d_printfln "doing builder receiver check for type %a, result is %b" Typ.Name.pp
            receiver_type_name res ;
          res )


  let is_hack_builder_consumer tenv pname =
    match Procname.get_class_type_name pname with
    | Some (HackClass _ as tn) ->
        let res =
          List.exists Config.hack_builder_patterns ~f:(fun Config.{class_name; finalizers} ->
              PatternMatch.is_subtype tenv tn (HackClass (HackClassName.make class_name))
              && List.mem finalizers (Procname.get_method pname) ~equal:String.equal )
        in
        L.d_printfln "doing builder finalizer check, result is %b" res ;
        res
    | _ ->
        false


  (* Necessary for the cases whenever finalizer is defined in a trait *)
  let is_hack_builder_receiver_consumer tenv astate pname receiver =
    let res =
      is_receiver_hack_builder tenv astate pname receiver
      && List.exists Config.hack_builder_patterns ~f:(fun Config.{receiver_finalizers} ->
          Option.exists receiver_finalizers ~f:(fun receiver_finalizers ->
              let pname = Procname.get_method pname in
              List.exists receiver_finalizers ~f:(fun finalizer_prefix ->
                  String.is_prefix pname ~prefix:finalizer_prefix ) ) )
    in
    L.d_printfln "doing builder finalizer check, result is %b" res ;
    res


  let lookup_virtual_method_info {InterproceduralAnalysis.tenv; proc_desc} path func_args call_loc
      astate callee_pname default_info =
    let caller = Procdesc.get_proc_name proc_desc in
    (* A separate record kind/label keeps resolved lookups out of the unknown-call census. It can
       be joined to the skip-reason record by caller, location and resolved callee. All additional
       state/attribute reads and formatting are gated by the existing logging options. *)
    let log_resolution astate receiver receiver_exp devirtualization_status resolved_callee
        ~call_as_unknown ~specialization_requested =
      if Config.pulse_log_unknown_calls || Option.is_some Config.pulse_log_unknown_calls_sampled
      then (
        let message =
          lazy
            (virtual_call_log_message ~caller ~callee_pname ~resolved_callee
               ~devirtualization_status ~call_as_unknown ~receiver_exp
               ~receiver_has_dynamic_type:
                 (Option.is_some (PulseArithmetic.get_dynamic_type receiver astate))
               ~receiver_is_stack_local:(AbductiveDomain.is_address_of_local astate receiver)
               ~named_method_is_defined:
                 ( Option.bind callee_pname ~f:IRAttributes.load
                 |> Option.map ~f:(fun {ProcAttributes.is_defined} -> is_defined) )
               ~specialization_requested )
        in
        let loc = lazy (F.asprintf "%a" Location.pp_file_pos call_loc) in
        if Config.pulse_log_unknown_calls then
          StatsLogging.log_message_with_location ~label:"virtual_call_resolution_pulse"
            ~loc:(Lazy.force loc) ~message:(Lazy.force message) ;
        Option.iter Config.pulse_log_unknown_calls_sampled ~f:(fun sample_rate ->
            StatsLogging.log_message_with_location_sampled
              ~label:(lazy "virtual_call_resolution_pulse")
              ~loc ~message ~sample_rate ) )
    in
    let record_call_resolution_if_closure resolution astate =
      if
        Config.pulse_monitor_transitive_callees
        && Option.exists callee_pname ~f:Procname.is_hack_invoke
      then
        AbductiveDomain.record_call_resolution ~caller:proc_desc call_loc Closure resolution astate
      else astate
    in
    match get_receiver callee_pname func_args with
    | None ->
        L.internal_error "No receiver on virtual call@\n" ;
        (None, default_info, astate, false)
    | Some {FuncArg.arg_payload= receiver; exp= receiver_exp; typ= receiver_typ} -> (
      match
        improve_receiver_static_type astate (ValueOrigin.value receiver) callee_pname
        |> resolve_virtual_call tenv astate (ValueOrigin.value receiver)
      with
      | Some (info, HackFunctionReference, {missed_captures; unresolved_reason= unresolved_reason1})
        ->
          L.d_printfln "virtual call is a HackFunctionReference" ;
          let callee = Tenv.MethodInfo.get_proc_name info in
          let unresolved_reason2, info_opt, astate =
            resolve_hack_static_method path call_loc astate tenv caller (Some callee)
          in
          let info = Option.value ~default:info info_opt in
          let astate =
            record_call_resolution_if_closure ResolvedUsingDynamicType astate
            |> AbductiveDomain.add_missed_captures missed_captures
          in
          log_resolution astate (ValueOrigin.value receiver) receiver_exp "hack_function_reference"
            (Some (Tenv.MethodInfo.get_proc_name info))
            ~call_as_unknown:false ~specialization_requested:false ;
          (Option.first_some unresolved_reason1 unresolved_reason2, Some info, astate, false)
      | Some (info, ExactDevirtualization, {missed_captures; unresolved_reason}) ->
          L.d_printfln "virtual call is fully resolved" ;
          let astate =
            record_call_resolution_if_closure ResolvedUsingDynamicType astate
            |> AbductiveDomain.add_missed_captures missed_captures
          in
          log_resolution astate (ValueOrigin.value receiver) receiver_exp "exact"
            (Some (Tenv.MethodInfo.get_proc_name info))
            ~call_as_unknown:false ~specialization_requested:false ;
          (unresolved_reason, Some info, astate, false)
      | Some (info, ApproxDevirtualization, {missed_captures; unresolved_reason}) ->
          L.d_printfln "virtual call is approximately resolved" ;
          let astate =
            record_call_resolution_if_closure Unresolved astate
            |> AbductiveDomain.add_missed_captures missed_captures
          in
          let proc_name = Tenv.MethodInfo.get_proc_name info in
          let call_as_unknown =
            is_overridden_cpp_method tenv (Procdesc.get_attributes proc_desc).translation_unit
              ~receiver_typ proc_name
            && not
                 (receiver_has_exact_static_type proc_desc astate receiver_exp
                    (ValueOrigin.value receiver) )
          in
          if call_as_unknown then
            L.d_printfln "the method is overridden, treating the call as unknown" ;
          let astate =
            if Procname.is_cpp_method proc_name && not call_as_unknown then
              (* no dynamic type known to this file resolves the call to another method *)
              astate
            else need_dynamic_type_specialization astate (ValueOrigin.value receiver)
          in
          log_resolution astate (ValueOrigin.value receiver) receiver_exp "approximate"
            (Some proc_name) ~call_as_unknown
            ~specialization_requested:
              (not (Procname.is_cpp_method proc_name && not call_as_unknown)) ;
          (unresolved_reason, Some info, astate, call_as_unknown)
      | None ->
          L.d_printfln "virtual call is unresolved" ;
          let astate = record_call_resolution_if_closure Unresolved astate in
          log_resolution astate (ValueOrigin.value receiver) receiver_exp "unresolved" None
            ~call_as_unknown:false ~specialization_requested:false ;
          (None, None, astate, false) )


  let rec load_is_hack_variadic_attribute callee_procname =
    let open IOption.Let_syntax in
    match IRAttributes.load callee_procname with
    | Some {ProcAttributes.hack_variadic_position} ->
        let+ n = hack_variadic_position in
        (n, callee_procname)
    | None ->
        let* arity = Procname.get_hack_arity callee_procname in
        if arity <= 0 then (
          L.d_printfln "no attribute found for %a" Procname.pp_verbose callee_procname ;
          None )
        else
          let* callee_procname = Procname.decr_hack_arity callee_procname in
          load_is_hack_variadic_attribute callee_procname


  (* If the callee is declared variadic
        foo(param_0, ..., param_(n-1), variadic param_n)
     end call with
        foo(exp_0, ..., exp_(n-1), exp_n, ..., exp_(n+k-1))
     at call site we shrink [func_args] to contain only n values. The n_th value is a fresh
     vector that contain the value corresponding to [exp_n, ..., exp_(n+k-1)] *)
  let prepare_args_if_hack_variadic dispatch_call_eval_args analysis_data path ret func_args
      call_loc astate callee_procname =
    (let open IOption.Let_syntax in
     let* callee_procname in
     let* n, callee_procname = load_is_hack_variadic_attribute callee_procname in
     let func_args, variadic_args = List.split_n func_args n in
     let model_data =
       { PulseModelsImport.analysis_data
       ; dispatch_call_eval_args
       ; path
       ; callee_procname
       ; location= call_loc
       ; ret
       ; call_flags= CallFlags.default }
     in
     let args =
       List.map variadic_args ~f:(fun {FuncArg.arg_payload} -> ValueOrigin.addr_hist arg_payload)
     in
     let+ vec, astate =
       PulseModelsHack.build_vec_for_variadic_callee model_data args astate |> SatUnsat.sat
     in
     let exp = Exp.Var (Ident.create_fresh Ident.kprimed) in
     let typ = Typ.mk_struct TextualSil.hack_vec_type_name |> Typ.mk_ptr in
     let vec_func_arg = {FuncArg.exp; typ; arg_payload= ValueOrigin.unknown vec} in
     let func_args = func_args @ [vec_func_arg] in
     let pp fmt {FuncArg.arg_payload} = ValueOrigin.value arg_payload |> AbstractValue.pp fmt in
     L.d_printfln "variadic call with %a(%a) with %a = vec[%a]" Procname.pp_unique_id
       callee_procname (Pp.seq ~sep:"," pp) func_args pp vec_func_arg (Pp.seq ~sep:"," pp)
       variadic_args ;
     (astate, Some callee_procname, func_args) )
    |> Option.value ~default:(astate, callee_procname, func_args)


  (** like [new], record the dynamic type of a local object when its constructor runs, if its class
      has a method with a body that a subclass overrides *)
  let record_dynamic_type_of_constructed_local tenv proc_desc callee_pname func_args call_loc astate
      =
    match (callee_pname, func_args) with
    | ( Some callee_pname
      , { FuncArg.exp= Lvar pvar
        ; typ= {desc= Tptr ({desc= Tstruct (CppClass _ as class_name)}, _)}
        ; arg_payload }
        :: _ )
      when Procname.is_constructor callee_pname
           && Pvar.is_local pvar
           && Typ.Name.Hash.mem
                (cpp_overrides tenv (Procdesc.get_attributes proc_desc).translation_unit)
                  .classes_with_overridden_methods class_name ->
        let addr = ValueOrigin.value arg_payload in
        if Option.is_some (PulseArithmetic.get_dynamic_type addr astate) then astate
        else
          (* without qualifiers, which would make the type differ from the one of a specialization
             on it, e.g. for a const temporary *)
          PulseArithmetic.and_dynamic_type_is_unsafe addr (Typ.mk_struct class_name) call_loc astate
    | _ ->
        astate


  let rec dispatch_call_eval_args disjunct_limit
      ({InterproceduralAnalysis.tenv; proc_desc} as analysis_data) path ret call_exp func_args
      call_loc call_flags astate non_disj callee_pname =
    let actuals = List.map func_args ~f:(fun {FuncArg.exp; typ} -> (exp, typ)) in
    let astate =
      record_dynamic_type_of_constructed_local tenv proc_desc callee_pname func_args call_loc astate
    in
    let unresolved_reason, method_info, ret, actuals, func_args, astate, call_as_unknown =
      let default_info = Option.map ~f:Tenv.MethodInfo.mk_class callee_pname in
      if call_flags.CallFlags.cf_virtual then
        let unresolved_reason, method_info, astate, call_as_unknown =
          lookup_virtual_method_info analysis_data path func_args call_loc astate callee_pname
            default_info
        in
        (unresolved_reason, method_info, ret, actuals, func_args, astate, call_as_unknown)
      else if Language.curr_language_is Hack then
        (* In Hack, a static method can be inherited. *)
        let proc_name = Procdesc.get_proc_name proc_desc in
        let unresolved_reason, info, astate =
          resolve_hack_static_method path call_loc astate tenv proc_name callee_pname
        in
        (* Don't drop the initial [callee_pname]: even though we couldn't refine it, we can still
           use it to match against taint configs and such. *)
        ( unresolved_reason
        , Option.first_some info default_info
        , ret
        , actuals
        , func_args
        , astate
        , false )
      else (None, default_info, ret, actuals, func_args, astate, false)
    in
    let callee_pname = Option.map ~f:Tenv.MethodInfo.get_proc_name method_info in
    let astate =
      if Config.pulse_transitive_access_enabled then
        PulseTransitiveAccessChecker.record_call tenv callee_pname call_loc astate
      else astate
    in
    let caller_is_closure_wrapper = (Procdesc.get_attributes proc_desc).is_closure_wrapper in
    let is_python_async =
      Language.curr_language_is Python
      && Option.exists ~f:is_python_async callee_pname
      && not caller_is_closure_wrapper
    in
    let caller_is_hack_wrapper = (Procdesc.get_attributes proc_desc).is_hack_wrapper in
    (* if it's an async call, we're going to wrap the result in an [Awaitable], so we need to create
       a fresh [Ident.t] for the call to return to *)
    let ret, ret_and_name_saved_for_hack_async =
      match callee_pname with
      | Some proc_name
        when Language.curr_language_is Hack && is_hack_async tenv proc_name
             && not caller_is_hack_wrapper ->
          L.d_printfln "about to make asynchronous call of %a, ret=%a" Procname.pp_verbose proc_name
            Ident.pp (fst ret) ;
          ((Ident.create_fresh Ident.kprimed, snd ret), Some (ret, proc_name))
      | _ ->
          (ret, None)
    in
    let astate, func_args = add_self_for_hack_traits path call_loc astate method_info func_args in
    let astate, callee_pname, func_args =
      if Language.curr_language_is Hack then
        prepare_args_if_hack_variadic
          (dispatch_call_eval_args disjunct_limit)
          analysis_data path ret func_args call_loc astate callee_pname
      else (astate, callee_pname, func_args)
    in
    let astate, func_args =
      modify_receiver_if_hack_function_reference path call_loc astate callee_pname func_args
    in
    let astate =
      if Language.curr_language_is Hack then
        match (callee_pname, func_args) with
        | Some callee_pname, {FuncArg.arg_payload= arg} :: _
          when is_hack_builder_consumer tenv callee_pname
               || is_hack_builder_receiver_consumer tenv astate callee_pname arg ->
            L.d_printfln "**it's a builder consumer" ;
            AddressAttributes.set_hack_builder (ValueOrigin.value arg) Attribute.Builder.Discardable
              astate
        | Some callee_pname, {FuncArg.arg_payload= arg} :: _
          when is_receiver_hack_builder tenv astate callee_pname arg ->
            L.d_printfln "**builder is called via %a and is non-discardable now" Procname.pp_verbose
              callee_pname ;
            AddressAttributes.set_hack_builder (ValueOrigin.value arg)
              Attribute.Builder.NonDiscardable astate
        | _, _ ->
            astate
      else astate
    in
    let astate =
      match (callee_pname, func_args) with
      | Some callee_pname, [{FuncArg.arg_payload= arg}] when Procname.is_std_move callee_pname ->
          AddressAttributes.add_one (ValueOrigin.value arg) StdMoved astate
      | _, _ ->
          astate
    in
    let astate =
      List.fold func_args ~init:astate ~f:(fun acc {FuncArg.arg_payload= arg; exp} ->
          match exp with
          | Cast (typ, _) when Typ.is_rvalue_reference typ ->
              AddressAttributes.add_one (ValueOrigin.value arg) StdMoved acc
          | _ ->
              acc )
    in
    let model_search_result =
      match callee_pname with
      | Some callee_pname -> (
        match is_hack_abstract_class_being_initialized tenv astate callee_pname func_args with
        | Some specialized_type ->
            InvalidSpecializedCall specialized_type
        | None -> (
          match PulseModels.dispatch_builtins callee_pname func_args with
          | Some monadic_dsl ->
              let model = PulseModelsDSL.Syntax.start_model monadic_dsl in
              OCamlModel (model, callee_pname)
          | None ->
              PulseModels.dispatch tenv callee_pname func_args
              |> Option.value_map ~default:NoModel ~f:(fun model ->
                  OCamlModel (model, callee_pname) ) ) )
      | None ->
          (* unresolved function pointer, etc.: skip *)
          NoModel
    in
    let has_continue_program astates =
      List.exists astates ~f:(function
        | Ok (ContinueProgram _astate) | Recoverable (ContinueProgram _astate, _) ->
            true
        | _ ->
            false )
    in
    (* do interprocedural call then destroy objects going out of scope *)
    let exec_states_res, non_disj, call_was_unknown =
      match model_search_result with
      | OCamlModel (model, callee_procname) ->
          L.d_printfln "Found ocaml model for call@\n" ;
          let astate =
            if
              Language.curr_language_is Clang
              && not (PulseModelsCpp.preserves_string_proofs tenv callee_procname)
            then AbductiveDomain.declare_unknown_values astate
            else astate
          in
          let astate =
            let arg_values =
              List.map func_args ~f:(fun {FuncArg.arg_payload= value} -> ValueOrigin.value value)
            in
            PulseOperations.conservatively_initialize_args arg_values astate
          in
          let astates, non_disj =
            model
              { analysis_data
              ; dispatch_call_eval_args= dispatch_call_eval_args disjunct_limit
              ; path
              ; callee_procname
              ; location= call_loc
              ; ret
              ; call_flags }
              astate non_disj
          in
          if Config.log_pulse_disjunct_increase_after_model_call && List.length astates > 1 then
            L.debug Analysis Quiet "[disjunct-increase] from %a, model %a has added %d disjuncts\n"
              Location.pp_file_pos call_loc Procname.pp_verbose callee_procname
              (List.length astates - 1) ;
          if has_continue_program astates then CallGlobalForStats.node_is_not_stuck () ;
          (List.take astates disjunct_limit, non_disj, `KnownCall)
      | InvalidSpecializedCall specialized_type ->
          let trace = Trace.Immediate {location= call_loc; history= ValueHistory.epoch} in
          let result =
            FatalError (PotentialInvalidSpecializedCall {astate; specialized_type; trace}, [])
          in
          ([result], non_disj, `UnknownCall)
      | NoModel ->
          PerfEvent.(log (fun logger -> log_begin_event logger ~name:"pulse interproc call" ())) ;
          let r =
            interprocedural_call disjunct_limit analysis_data path ret ~unresolved_reason
              ~call_as_unknown callee_pname call_exp func_args call_loc call_flags astate non_disj
          in
          PerfEvent.(log (fun logger -> log_end_event logger ())) ;
          r
    in
    ( if Config.pulse_test_observability then
        let route, reason =
          match model_search_result with
          | OCamlModel _ ->
              ("model", "selected_model")
          | InvalidSpecializedCall _ ->
              ("unknown", "invalid_specialized_call")
          | NoModel -> (
            match call_was_unknown with
            | `KnownCall ->
                ("body", "summary_application")
            | `UnknownCall ->
                ("unknown", if call_as_unknown then "unresolved_call" else "summary_unavailable") )
        in
        PulseTestObservability.call
          ~caller:(Procdesc.get_proc_name analysis_data.proc_desc)
          ~callee:callee_pname ~loc:call_loc ~route ~reason ) ;
    let exec_states_res =
      let one_state exec_state_res =
        let* exec_state = exec_state_res in
        match exec_state with
        | ContinueProgram astate ->
            let call_event =
              match callee_pname with
              | None ->
                  Either.First call_exp
              | Some proc_name ->
                  Either.Second proc_name
            in
            let call_was_unknown =
              match call_was_unknown with `UnknownCall -> true | `KnownCall -> false
            in
            if call_was_unknown then Stats.incr_pulse_unknown_calls () ;
            let ret_opt = PulseOperations.read_id (fst ret) astate in
            let+ astate =
              let astate_after_call =
                match ret_and_name_saved_for_hack_async with
                | Some (saved_ret, saved_name) -> (
                    L.d_printfln "returned from asynchronous call" ;
                    match ret_opt with
                    | None ->
                        L.d_printfln "couldn't find ret in state" ;
                        astate
                    | Some (rv, vh) ->
                        L.d_printfln "async return value %a" AbstractValue.pp rv ;
                        let (md : PulseModelsImport.model_data) =
                          { PulseModelsImport.analysis_data
                          ; dispatch_call_eval_args= dispatch_call_eval_args disjunct_limit
                          ; path
                          ; callee_procname= saved_name
                          ; location= call_loc
                          ; ret
                          ; call_flags }
                        in
                        let awaitable_val, astate =
                          let reason () =
                            F.asprintf "could not make new awaitable for %a" AbstractValue.pp rv
                          in
                          Option.value
                            ( (* This is a bit ugly because we're out of the DSL monad here,
                                 but it seems better not to keep writing new lower-level stuff *)
                              PulseModelsDSL.unsafe_to_astate_transformer {reason; source= __POS__}
                                (PulseModelsHack.make_new_awaitable (rv, vh))
                                (Model "Awaitable", md) astate
                            |> SatUnsat.sat )
                            ~default:((rv, vh), astate)
                        in
                        PulseOperations.write_id (fst saved_ret) awaitable_val astate
                    (* Note that it's now the Awaitable object itself that's marked as HackAsync *)
                    )
                | _ ->
                    astate
              in
              let* astate =
                PulseRetainCycleChecker.check_retain_cycles_call tenv call_loc func_args ret_opt
                  astate_after_call
              in
              PulseTaintOperations.call tenv path call_loc ret ~call_was_unknown call_event
                func_args astate
              |> PulseResult.map ~f:(fun astate ->
                  match PulseOperations.read_id (fst ret) astate with
                  | Some (rv, _) when is_python_async ->
                      PulseOperations.allocate Attribute.Awaitable call_loc rv astate
                  | _ ->
                      astate )
            in
            ContinueProgram astate
        | ExceptionRaised astate ->
            (* clear any builder attributes if we threw so as not to over-report *)
            L.d_printfln "clearing builder attributes on exception" ;
            let astate = AbductiveDomain.finalize_all_hack_builders astate in
            Ok (ExceptionRaised astate)
        | Stopped _ as exec_state ->
            Ok exec_state
      in
      List.map exec_states_res ~f:one_state
    in
    let exec_states_res =
      if Topl.is_active () then
        match callee_pname with
        | Some callee_pname ->
            topl_small_step tenv call_loc callee_pname func_args ret exec_states_res
        | None ->
            (* skip, as above for non-topl *) exec_states_res
      else exec_states_res
    in
    let exec_states_res =
      match get_out_of_scope_object callee_pname actuals call_flags with
      | Some pvar_typ ->
          L.d_printfln "%a is going out of scope" Pvar.pp_value (fst pvar_typ) ;
          List.filter_map exec_states_res ~f:(fun exec_state ->
              exec_state >>>= exec_object_out_of_scope path call_loc pvar_typ |> SatUnsat.sat )
      | None ->
          exec_states_res
    in
    let exec_states_res =
      match get_explicitly_destructed_object callee_pname actuals call_flags with
      | Some receiver ->
          L.d_printfln "%a was destroyed in place" Exp.pp receiver ;
          List.filter_map exec_states_res ~f:(fun exec_state ->
              exec_state >>>= exec_object_destructed_in_place path call_loc receiver |> SatUnsat.sat )
      | None ->
          exec_states_res
    in
    ( ( if Option.exists callee_pname ~f:IRAttributes.is_no_return then
          let ignore_leaks = not (Option.exists callee_pname ~f:is_thread_exit) in
          (* a [[noreturn]] callee with no model: its name is all we have to go on, and a name we
             do not recognise is [UnknownExit] rather than a guess *)
          let exit =
            { ExecutionDomain.location= call_loc
            ; kind=
                Option.value_map callee_pname ~default:ExecutionDomain.UnknownExit
                  ~f:ExecutionDomain.exit_kind_of_no_return_callee
            ; fatal_callee= callee_pname
            ; failure_origins=
                Attribute.FailureOriginSet.empty
                (* [force_exit_program] fills this in from the state it is about to summarise *) }
          in
          List.filter_map exec_states_res ~f:(fun exec_state_res ->
              (let+ exec_state = exec_state_res in
               PulseSummary.force_exit_program ~ignore_leaks ~exit analysis_data path call_loc
                 exec_state
               |> SatUnsat.sat )
              |> PulseResult.of_some )
        else exec_states_res )
    , non_disj )


  let eval_function_call_args path call_exp actuals call_loc astate =
    let** astate, callee_pname = PulseOperations.eval_proc_name path call_loc call_exp astate in
    (* special case for objc dispatch models *)
    let callee_pname, call_exp, actuals =
      match callee_pname with
      | Some callee_pname when ObjCDispatchModels.is_model callee_pname -> (
        match ObjCDispatchModels.get_dispatch_closure_opt actuals with
        | Some (block_name, closure_exp, args) ->
            (Some block_name, closure_exp, args)
        | None ->
            (Some callee_pname, call_exp, actuals) )
      | _ ->
          (callee_pname, call_exp, actuals)
    in
    (* evaluate all actuals *)
    let++ astate, rev_actuals =
      PulseOperationResult.list_fold actuals ~init:(astate, [])
        ~f:(fun (astate, rev_func_args) (actual_exp, actual_typ) ->
          let++ astate, actual_evaled =
            PulseOperations.eval_to_value_origin path Read call_loc actual_exp astate
          in
          ( astate
          , FuncArg.{exp= actual_exp; arg_payload= actual_evaled; typ= actual_typ} :: rev_func_args
          ) )
    in
    (astate, call_exp, callee_pname, List.rev rev_actuals)


  let dispatch_call limit analysis_data path ret call_exp actuals call_loc flags astate non_disj =
    let ( let<**> ) x f = bind_sat_result non_disj x f in
    let<**> astate, call_exp, callee_pname, func_args =
      eval_function_call_args path call_exp actuals call_loc astate
    in
    dispatch_call_eval_args limit analysis_data path ret call_exp func_args call_loc flags astate
      non_disj callee_pname


  (* [get_dealloc_from_dynamic_types vars_types loc] returns a dealloc procname and vars and
     type needed to execute a call to dealloc for the given variables for which the dynamic type
     is an Objective-C class. *)
  let get_dealloc_from_dynamic_types dynamic_types_unreachable =
    let get_dealloc (var, typ) =
      Typ.name typ
      |> Option.bind ~f:(fun name ->
          let cls_typ = Typ.mk (Typ.Tstruct name) in
          match Var.get_ident var with
          | Some id when Typ.is_objc_class cls_typ ->
              let ret_id = Ident.create_fresh Ident.knormal in
              let dealloc = Procname.make_objc_dealloc name in
              let typ = Typ.mk_ptr cls_typ in
              Some (ret_id, id, typ, dealloc)
          | _ ->
              None )
    in
    List.filter_map ~f:get_dealloc dynamic_types_unreachable


  (* Count strong references reachable from the stack for each RefCounted
     object in memory and set that count to their respective
     __infer_mode_reference_count field by calling the __objc_set_ref_count
     builtin *)
  let set_ref_counts limit astate non_disj location path
      ({InterproceduralAnalysis.tenv} as analysis_data) =
    let find_var_opt astate addr =
      Stack.fold
        (fun var var_addr_vo var_opt ->
          if AbstractValue.equal addr (ValueOrigin.value var_addr_vo) then Some var else var_opt )
        astate None
    in
    let ref_counts = PulseRefCounting.count_references tenv astate in
    AbstractValue.Map.fold
      (fun addr count (astates, non_disj, ret_vars) ->
        let ret_vars = ref ret_vars in
        let astates, non_disj =
          NonDisjDomain.bind (astates, non_disj) ~f:(fun astate non_disj ->
              match astate with
              | ExceptionRaised _ | Stopped _ ->
                  ([astate], non_disj)
              | ContinueProgram astate as default_astate ->
                  (let open IOption.Let_syntax in
                   let* self_var = find_var_opt astate addr in
                   let+ {Formula.typ} = PulseArithmetic.get_dynamic_type addr astate in
                   let ret_id = Ident.create_fresh Ident.knormal in
                   ret_vars := Var.of_id ret_id :: !ret_vars ;
                   let ret = (ret_id, StdTyp.void) in
                   let call_flags = CallFlags.default in
                   let call_exp = Exp.Const (Cfun BuiltinDecl.__objc_set_ref_count) in
                   let actuals =
                     [ (Var.to_exp self_var, typ)
                     ; (Exp.Const (Cint (IntLit.of_int count)), StdTyp.uint) ]
                   in
                   let call_instr = Sil.Call (ret, call_exp, actuals, location, call_flags) in
                   L.d_printfln ~color:Pp.Orange "@\nExecuting injected instr:%a@\n@."
                     (Sil.pp_instr Pp.text ~print_types:true)
                     call_instr ;
                   let execs, non_disj =
                     dispatch_call limit analysis_data path ret call_exp actuals location call_flags
                       astate non_disj
                   in
                   (PulseReport.report_exec_results analysis_data path location execs, non_disj) )
                  |> Option.value ~default:([default_astate], non_disj) )
        in
        (astates, non_disj, !ret_vars) )
      ref_counts
      ([ContinueProgram astate], non_disj, [])


  (* In the case of variables that point to Objective-C classes for which we have a dynamic type, we
     add and execute calls to dealloc. The main advantage of adding this calls
     is that some memory could be freed in dealloc, and we would be reporting a leak on it if we
     didn't call it. *)
  let execute_injected_dealloc_calls limit analysis_data path vars astate non_disj location =
    let used_ids = Stack.keys astate |> List.filter_map ~f:(fun var -> Var.get_ident var) in
    Ident.update_name_generator used_ids ;
    let call_dealloc (astate_list, non_disj) (ret_id, id, typ, dealloc) =
      let ret = (ret_id, StdTyp.void) in
      let call_flags = CallFlags.default in
      let call_exp = Exp.Const (Cfun dealloc) in
      let actuals = [(Exp.Var id, typ)] in
      let call_instr = Sil.Call (ret, call_exp, actuals, location, call_flags) in
      L.d_printfln ~color:Pp.Orange "@\nExecuting injected instr:%a@\n@."
        (Sil.pp_instr Pp.text ~print_types:true)
        call_instr ;
      NonDisjDomain.bind (astate_list, non_disj) ~f:(fun (astate : ExecutionDomain.t) non_disj ->
          match astate with
          | ExceptionRaised _ | Stopped _ ->
              ([astate], non_disj)
          | ContinueProgram astate ->
              let execs, non_disj =
                dispatch_call limit analysis_data path ret call_exp actuals location call_flags
                  astate non_disj
              in
              (PulseReport.report_exec_results analysis_data path location execs, non_disj) )
    in
    let dynamic_types_unreachable =
      PulseOperations.get_dynamic_type_unreachable_values vars astate
    in
    let dealloc_data = get_dealloc_from_dynamic_types dynamic_types_unreachable in
    let ret_vars = List.map ~f:(fun (ret_id, _, _, _) -> Var.of_id ret_id) dealloc_data in
    L.d_printfln ~color:Pp.Orange
      "Executing injected call to dealloc for vars (%a) that are exiting the scope@."
      (Pp.seq ~sep:"," Var.pp) vars ;
    let astates, non_disj =
      List.fold ~f:call_dealloc dealloc_data ~init:([ContinueProgram astate], non_disj)
    in
    (astates, non_disj, ret_vars)


  let remove_vars vars location astates =
    List.filter_map astates ~f:(fun (exec_state : ExecutionDomain.t) ->
        match exec_state with
        | Stopped _ ->
            Some exec_state
        | ContinueProgram astate -> (
          match PulseOperations.remove_vars vars location astate with
          | Sat astate ->
              Some (ContinueProgram astate)
          | Unsat unsat_info ->
              SatUnsat.log_unsat unsat_info ;
              None )
        | ExceptionRaised astate -> (
          match PulseOperations.remove_vars vars location astate with
          | Sat astate ->
              Some (ExceptionRaised astate)
          | Unsat unsat_info ->
              SatUnsat.log_unsat unsat_info ;
              None ) )


  let exit_scope limit vars location path astate astate_n
      ({InterproceduralAnalysis.proc_desc; tenv} as analysis_data) =
    if Procname.is_java (Procdesc.get_proc_name proc_desc) then
      (remove_vars vars location [ContinueProgram astate], astate_n)
    else
      (* Some RefCounted variables must not be removed at their ExitScope
         because they may still be referenced by someone and that reference may
         be destroyed in the future. In that case, we would miss the opportunity
         to properly dealloc the object if it were removed from the stack,
         leading to potential FP memory leaks *)
      let vars =
        if Config.objc_synthesize_dealloc then PulseRefCounting.removable_vars tenv astate vars
        else vars
      in
      (* Prepare objects in memory before calling any dealloc:
         - set the number of unique strong references accessible from the
          stack to each object's respective __infer_mode_reference_count
          field by calling the __objc_set_ref_count modelled function
         This needs to be done before any call to dealloc because dealloc's
         behavior depends on this ref count and one's dealloc may call
         another's. Consequently, they each need to be up to date beforehand.
         The return variables of the calls to __objc_set_ref_count must be
         removed *)
      let astates, non_disj, ret_vars =
        if Config.objc_synthesize_dealloc then
          set_ref_counts limit astate astate_n location path analysis_data
        else ([ContinueProgram astate], astate_n, [])
      in
      (* Here we add and execute calls to dealloc for Objective-C objects
         before removing the variables. The return variables of those calls
         must be removed as welll *)
      let astates, astate_n, ret_vars =
        List.fold_left astates ~init:([], NonDisjDomain.bottom, ret_vars)
          ~f:(fun ((acc_astates, acc_astate_n, acc_ret_vars) as acc) astate ->
            match astate with
            | ContinueProgram astate ->
                let astates, astate_n, ret_vars =
                  execute_injected_dealloc_calls limit analysis_data path vars astate non_disj
                    location
                in
                ( astates @ acc_astates
                , NonDisjDomain.join acc_astate_n astate_n
                , ret_vars @ acc_ret_vars )
            | _ ->
                acc )
      in
      (* OPTIM: avoid re-allocating [vars] when [ret_vars] is empty
         (in particular if no ObjC objects are involved), but otherwise
         assume [ret_vars] is potentially larger than [vars] and so
         append [vars] to [ret_vars]. *)
      let vars_to_remove = if List.is_empty ret_vars then vars else List.rev_append vars ret_vars in
      ( remove_vars vars_to_remove location astates
      , PulseNonDisjunctiveOperations.mark_modified_copies_and_parameters vars astates astate_n )


  let and_is_int_if_integer_type (typ : Typ.t) v astate =
    match typ.desc with
    | Tint ikind ->
        PulseArithmetic.and_is_int v ikind astate
    | _ ->
        Sat (Ok astate)


  (** like loaded values, call results are in the range of their integer type *)
  let and_is_int_ret (ret_id, (ret_typ : Typ.t)) astates =
    match ret_typ.desc with
    | Tint ikind ->
        List.filter_map astates ~f:(fun (exec_state : ExecutionDomain.t) ->
            match exec_state with
            | ContinueProgram astate -> (
              match PulseOperations.read_id ret_id astate with
              | None ->
                  Some exec_state
              | Some (ret_value, _) -> (
                match PulseArithmetic.and_is_int ret_value ikind astate with
                | Sat (Ok astate) ->
                    Some (ContinueProgram astate)
                | Sat (Recoverable _ | FatalError _) ->
                    Some exec_state
                | Unsat _ ->
                    None ) )
            | ExceptionRaised _ | Stopped _ ->
                Some exec_state )
    | _ ->
        astates


  let check_modified_before_destructor args call_exp astate astate_n =
    match ((call_exp : Exp.t), args) with
    | (Const (Cfun proc_name) | Closure {name= proc_name}), _ :: (Exp.Lvar pvar, _) :: _
      when Pvar.is_cpp_temporary pvar
           && Option.exists (IRAttributes.load proc_name) ~f:(fun (attrs : ProcAttributes.t) ->
               attrs.is_cpp_move_ctor && attrs.is_cpp_implicit ) ->
        (* An implicit move consumes a compiler temporary before its destructor. Inspect the
           copy before transferring its fields, as we do before destroying it. *)
        let var = Var.of_pvar pvar in
        PulseNonDisjunctiveOperations.mark_modified_copies_and_parameters_on_abductive [var] astate
          astate_n
        |> NonDisjDomain.checked_via_destructor var
    | (Const (Cfun proc_name) | Closure {name= proc_name}), (Exp.Lvar pvar, _) :: _
      when Procname.is_destructor proc_name ->
        let var = Var.of_pvar pvar in
        if Pvar.is_cpp_temporary pvar && NonDisjDomain.is_checked_via_destructor var astate_n then
          astate_n
        else
          PulseNonDisjunctiveOperations.mark_modified_copies_and_parameters_on_abductive [var]
            astate astate_n
          |> NonDisjDomain.checked_via_destructor var
    | _ ->
        astate_n


  let check_config_usage {InterproceduralAnalysis.proc_desc} loc exp astate =
    let pname = Procdesc.get_proc_name proc_desc in
    let trace = Trace.Immediate {location= loc; history= ValueHistory.epoch} in
    Sequence.fold (Exp.free_vars exp) ~init:(Ok astate) ~f:(fun acc var ->
        Option.value_map (PulseOperations.read_id var astate) ~default:acc ~f:(fun addr_hist ->
            let* acc in
            PulseOperations.check_used_as_branch_cond addr_hist ~pname_using_config:pname
              ~branch_location:loc ~location:loc trace acc ) )


  (** whether [condition] can hold in [astate]; the pruned states are thrown away, so this only
      answers the question and does not commit the path to the answer *)
  let is_satisfiable proc_desc path location ~condition astate =
    PulseOperations.prune proc_desc path location ~condition astate
    |> List.exists ~f:(function SatUnsat.Sat _ -> true | SatUnsat.Unsat _ -> false)


  let max_inlined_global_constant_cells = 64

  (** whether values of type [typ] have no volatile parts and are made of at most
      [max_inlined_global_constant_cells] scalars and pointers *)
  let is_inlinable_on_access tenv typ =
    let open IOption.Let_syntax in
    let bounded cells = Option.some_if (cells <= max_inlined_global_constant_cells) cells in
    (* the number of cells of [typ], if it is within the bound and [typ] has no volatile parts *)
    let rec cells (typ : Typ.t) =
      if Typ.is_volatile typ.quals then None
      else
        match typ.desc with
        | Tint _ | Tfloat _ | Tptr _ | Tfun _ ->
            Some 1
        | Tstruct name ->
            let* {Struct.fields} = Tenv.lookup tenv name in
            List.fold fields ~init:(Some 0) ~f:(fun total ({typ} : Struct.field) ->
                let* total in
                let* field_cells = cells typ in
                bounded (total + field_cells) )
        | Tarray {elt; length= Some length} ->
            let* length = IntLit.to_int length in
            if length <= 0 then Some 0
            else
              let* elt_cells = cells elt in
              if Int.equal elt_cells 0 then Some 0
              else
                Option.some_if
                  (length <= max_inlined_global_constant_cells / elt_cells)
                  (length * elt_cells)
        | Tarray {length= None} | Tvoid | TVar _ ->
            None
    in
    Option.is_some (cells typ)


  let set_global_astates ?(access = `Use) limit path
      ({InterproceduralAnalysis.proc_desc; tenv; analyze_dependency} as analysis_data) exp typ loc
      astate non_disj =
    (* volatile and weak constants may have values other than the one given by their initializer *)
    let is_global_constant pvar =
      Pvar.(
        is_global pvar
        && (is_const pvar || is_compile_constant pvar)
        && (not (is_volatile pvar))
        && not (is_weak pvar) )
    in
    let is_global_func_pointer pvar =
      Pvar.is_global pvar && Typ.is_pointer_to_function typ
      && Config.pulse_inline_global_init_func_pointer
    in
    (* Inline initializers of global constants or global function pointers when they are being
       used, once per path. This addresses nullptr false positives by pruning infeasible paths
       global_var != global_constant_value, where global_constant_value is the value of global_var,
       and resolves calls through function pointers stored in global constants. Array elements are
       not followed to avoid copying whole constant tables into the state. *)
    let rec get_global_constant ~typ (exp : Exp.t) =
      match exp with
      | Lvar pvar when is_global_constant pvar ->
          Some (pvar, typ)
      | Lfield ({exp}, _, struct_typ) ->
          get_global_constant ~typ:(Some struct_typ) exp
      | _ ->
          None
    in
    let proc_name = Procdesc.get_proc_name proc_desc in
    (* storing the address of a constant array would copy the whole table into the state, and in a
       global initializer the initializers of constants that point to each other would each inline
       all the constants reachable from them *)
    let is_skipped_stored_address pvar =
      match access with
      | `AddressStored ->
          Pvar.is_constant_array pvar
          || Option.is_some (Procname.get_global_name_of_initializer proc_name)
      | `Use | `Written ->
          false
    in
    let global_opt =
      match (access, (exp : Exp.t)) with
      | _, Lvar pvar when is_global_func_pointer pvar ->
          Some pvar
      | `Use, Lvar pvar when is_global_constant pvar ->
          (* the cells written by an initializer are copied into the summaries of all the callers:
             only inline small constants. Only globals of array or struct type are recorded, the
             others are scalars. *)
          let declared_typ =
            List.Assoc.find (Procdesc.get_globals proc_desc) ~equal:Pvar.equal pvar
          in
          Option.some_if (Option.for_all declared_typ ~f:(is_inlinable_on_access tenv)) pvar
      | _ ->
          (* same as above, for the fields of constants, constants that are written to, and
             constants whose address is stored *)
          let typ =
            match (access, typ.Typ.desc) with
            | `AddressStored, Tptr (pointee, _) ->
                Some pointee
            | `AddressStored, _ ->
                None
            | (`Use | `Written), _ ->
                Some typ
          in
          get_global_constant ~typ exp
          |> Option.bind ~f:(fun (pvar, global_typ) ->
              Option.some_if
                ( (not (is_skipped_stored_address pvar))
                && Option.exists global_typ ~f:(is_inlinable_on_access tenv) )
                pvar )
    in
    (* an initializer that reads non-constant globals may compute another value here than at
       start-up *)
    let initializer_reads_non_constant_globals pvar init_pname =
      is_global_constant pvar
      &&
      match analyze_dependency init_pname with
      | Ok {PulseSummary.main= {pre_post_list}} ->
          List.exists pre_post_list ~f:(function
            | ContinueProgram summary ->
                AbductiveDomain.Summary.reads_global summary ~f:(fun global ->
                    Pvar.is_global global
                    && (not (Pvar.equal global pvar))
                    && not (is_global_constant global) )
            | _ ->
                false )
      | Error _ ->
          false
    in
    match global_opt with
    | Some pvar -> (
      match Pvar.get_initializer_pname pvar with
      | Some init_pname when not (Procname.equal proc_name init_pname) ->
          let astate, (global_addr, _) = PulseOperations.eval_var path loc pvar astate in
          if
            AddressAttributes.is_global_initializer_called global_addr astate
            (* unknown code may have written to the constant after casting its constness away *)
            && not (AddressAttributes.has_unknown_effect global_addr astate)
            || initializer_reads_non_constant_globals pvar init_pname
          then ([astate], non_disj)
          else (
            L.d_printfln_escaped "Found initializer for %a" (Pvar.pp Pp.text) pvar ;
            let call_flags = CallFlags.default in
            (* a primed identifier cannot clash with the identifiers of the current procedure *)
            let ret_id = Ident.create_fresh Ident.kprimed in
            let no_error_states, non_disj =
              dispatch_call limit analysis_data path (ret_id, StdTyp.void) (Const (Cfun init_pname))
                [] loc call_flags astate non_disj
            in
            let no_error_states =
              List.filter_map no_error_states ~f:(function
                | Ok (ContinueProgram astate) ->
                    Some (Stack.remove_vars [Var.of_id ret_id] astate)
                | _ ->
                    (* ignore errors in global initializers *)
                    None )
            in
            let astates = if List.is_empty no_error_states then [astate] else no_error_states in
            (astates, non_disj) )
      | _ ->
          ([astate], non_disj) )
    | None ->
        ([astate], non_disj)


  let add_verbose_never_return_info proc_desc instr loc =
    let caller_name = Procdesc.get_proc_name proc_desc in
    L.debug Analysis Quiet "[pulse-info]At %a, function %a, the call %a never returns@\n"
      Location.pp_file_pos loc Procname.pp_verbose caller_name
      (Sil.pp_instr ~print_types:false Pp.text)
      instr


  (* Is the lvalue accessed by a [Load] or a [Store] volatile-qualified? A [Store]'s type is the
     lvalue's own type and carries the qualifier, but C++ strips cv-qualifiers from the prvalue of
     a non-class lvalue-to-rvalue conversion, so a [Load]'s type never does: for a field access the
     qualifier is recovered from the field's declared type instead. A dereference of a bare
     volatile pointer keeps no pointer type at all in SIL, so there is nothing left to recover it
     from -- see FP_volatile_scalar_read_ok in the tests. *)
  let rec accessed_lvalue_is_volatile tenv (typ : Typ.t) (exp : Exp.t) =
    Typ.is_volatile typ.quals
    ||
    match exp with
    | Lfield ({exp= _}, fieldname, struct_typ) ->
        Struct.fld_typ_opt ~lookup:(Tenv.lookup tenv) fieldname struct_typ
        |> Option.exists ~f:(fun (field_typ : Typ.t) -> Typ.is_volatile field_typ.quals)
    | Cast (cast_typ, exp) ->
        accessed_lvalue_is_volatile tenv cast_typ exp
    | _ ->
        false


  let and_type_info tenv path loc typ rhs_exp rhs_vo astate =
    let rhs_addr = ValueOrigin.value rhs_vo in
    and_is_int_if_integer_type typ rhs_addr astate
    >>|| PulseOperations.hack_propagates_type_on_load tenv path loc rhs_exp rhs_addr
    >>|| PulseOperations.add_static_type_objc_swift_class tenv typ rhs_addr loc


  let exec_instr_aux limit ({PathContext.timestamp} as path) (astate : ExecutionDomain.t)
      (astate_n : NonDisjDomain.t) ({InterproceduralAnalysis.tenv; proc_desc} as analysis_data)
      cfg_node (instr : Sil.instr) : ExecutionDomain.t list * PathContext.t * NonDisjDomain.t =
    match astate with
    | Stopped _
    (* an exception has been raised, we skip the other instructions until we enter in
       exception edge *)
    | ExceptionRaised _ ->
        (* L.debug Analysis Quiet "exec_instr: ExceptionRaised/ExitProgram \n"; *)
        ([astate], path, astate_n)
    | ContinueProgram astate -> (
      match instr with
      | Load {id= lhs_id; e= Lfield _ as rhs_exp; loc} when Language.curr_language_is Python ->
          (* note: Python frontend only uses load during closure calls, for captured arguments *)
          let astates =
            (let++ astate, rhs_addr = PulseOperations.eval path Read loc rhs_exp astate in
             PulseOperations.write_load_id lhs_id (ValueOrigin.unknown rhs_addr) astate )
            |> SatUnsat.to_list
            |> PulseReport.report_results analysis_data path loc
          in
          (astates, path, astate_n)
      | Load {id= lhs_id; e= rhs_exp; loc; typ} ->
          (* [lhs_id := *rhs_exp] *)
          let load_non_disj = ref astate_n in
          let model_opt = PulseLoadInstrModels.dispatch ~load:rhs_exp in
          let deref_rhs astate =
            (let** astate, rhs_vo =
               match model_opt with
               | None ->
                   (* no model found: evaluate the expression as normal *)
                   PulseOperations.eval_deref_to_value_origin path
                     ~volatile_access:(accessed_lvalue_is_volatile tenv typ rhs_exp)
                     loc rhs_exp astate
               | Some model ->
                   (* we are loading from something modelled; apply the model *)
                   let++ astate, addr_hist = model {path; location= loc} astate in
                   (astate, ValueOrigin.unknown addr_hist)
             in
             ( match (typ.Typ.desc, rhs_vo) with
             | ( Tptr ({desc= Tstruct (CppClass _)}, (Pk_lvalue_reference | Pk_rvalue_reference))
               , ValueOrigin.InMemory {src= src, _; dest= dst, _} ) ->
                 load_non_disj := NonDisjDomain.record_closure_load ~src ~dst astate !load_non_disj
             | _ ->
                 () ) ;
             and_type_info tenv path loc typ rhs_exp rhs_vo astate
             >>|| PulseOperations.write_load_id lhs_id rhs_vo )
            |> SatUnsat.to_list
            |> PulseReport.report_results analysis_data path loc
          in
          let astates, astate_n =
            (* call the initializer for certain globals to populate their values, unless we already
               have a model for it *)
            if Option.is_some model_opt then ([astate], astate_n)
            else set_global_astates limit path analysis_data rhs_exp typ loc astate astate_n
          in
          let astate_n =
            match rhs_exp with
            | Lvar pvar ->
                NonDisjDomain.set_load loc timestamp lhs_id (Var.of_pvar pvar) astate_n
            | _ ->
                astate_n
          in
          load_non_disj := astate_n ;
          let astates = List.concat_map astates ~f:deref_rhs in
          let astates, path, non_disj = (astates, path, !load_non_disj) in
          let astates =
            let procname = Procdesc.get_proc_name proc_desc in
            List.concat_map astates ~f:(fun astate ->
                match astate with
                | ContinueProgram astate ->
                    let astates =
                      [ PulseTaintOperations.load procname tenv path loc ~lhs:(lhs_id, typ)
                          ~rhs:rhs_exp astate ]
                    in
                    PulseReport.report_results analysis_data path loc astates
                | _ ->
                    [astate] )
          in
          let astates =
            if Config.pulse_transitive_access_enabled then
              PulseTransitiveAccessChecker.record_load rhs_exp loc astates
            else astates
          in
          let astates =
            if Config.is_checker_enabled TreeBorrows then
              List.map astates ~f:(function
                | ContinueProgram astate ->
                    ContinueProgram
                      (PulseTreeBorrowsOperations.exec_load ~id:lhs_id ~e:rhs_exp ~typ ~loc astate)
                | other ->
                    other )
            else astates
          in
          (List.take astates limit, path, non_disj)
      | Store {e1= lhs_exp; e2= rhs_exp; loc; typ} ->
          (* [*lhs_exp := rhs_exp] *)
          let event =
            match lhs_exp with
            | Lvar v when Pvar.is_return v ->
                ValueHistory.Returned (loc, timestamp)
            | _ ->
                ValueHistory.Assignment (loc, timestamp)
          in
          let astate_n =
            Exp.program_vars lhs_exp
            |> Sequence.fold ~init:astate_n ~f:(fun astate_n pvar ->
                NonDisjDomain.set_store loc timestamp pvar astate_n )
          in
          let astates, astate_n =
            (* globals written to are initialized first too, otherwise a later access would undo the
               write by running the initializer *)
            set_global_astates ~access:`AddressStored limit path analysis_data rhs_exp typ loc
              astate astate_n
            |> NonDisjDomain.bind
                 ~f:(set_global_astates ~access:`Written limit path analysis_data lhs_exp typ loc)
          in
          let astate_n = NonDisjDomain.set_captured_variables rhs_exp astate_n in
          let store_non_disj = ref astate_n in
          let volatile_access = accessed_lvalue_is_volatile tenv typ lhs_exp in
          let exec_store astate =
            let** astate, rhs_value_origin =
              PulseOperations.eval_to_value_origin path NoAccess loc rhs_exp astate
            in
            let rhs_addr, rhs_history = ValueOrigin.addr_hist rhs_value_origin in
            let** astate, lhs_value_origin =
              PulseOperations.eval_to_value_origin path ~volatile_access Write loc lhs_exp astate
            in
            let lhs_addr = ValueOrigin.value lhs_value_origin in
            let lhs_addr_hist = ValueOrigin.addr_hist lhs_value_origin in
            store_non_disj :=
              PulseNonDisjunctiveOperations.mark_written_copy ~address:lhs_addr astate
                !store_non_disj ;
            let is_escape () =
              match lhs_exp with
              | Lvar pvar ->
                  Pvar.is_global pvar || Pvar.is_return pvar
              | _ ->
                  let local_roots =
                    Procdesc.get_locals proc_desc
                    |> List.concat_map ~f:(fun {ProcAttributes.name; typ} ->
                        match typ.Typ.desc with
                        | Tstruct _ | Tarray _ ->
                            let pvar = Pvar.mk name (Procdesc.get_proc_name proc_desc) in
                            Stack.find_opt (Var.of_pvar pvar) astate
                            |> Option.value_map ~default:[] ~f:(fun vo ->
                                let root = ValueOrigin.value vo in
                                root
                                :: ( Memory.find_edge_opt root Dereference astate
                                   |> Option.to_list |> List.map ~f:fst ) )
                        | _ ->
                            [] )
                  in
                  let owned =
                    AbductiveDomain.reachable_addresses_from (Stdlib.List.to_seq local_roots)
                      ~edge_filter:(function
                        | FieldAccess _ | ArrayAccess _ -> true | Dereference -> false )
                      astate `Post
                  in
                  not (AbstractValue.Set.mem lhs_addr owned)
            in
            store_non_disj :=
              NonDisjDomain.record_closure_store loc timestamp ~rhs_addr ~is_escape astate
                !store_non_disj ;
            ( match rhs_exp with
            | Closure _ ->
                store_non_disj :=
                  NonDisjDomain.record_closure_load ~src:rhs_addr ~dst:lhs_addr astate
                    !store_non_disj
            | _ ->
                () ) ;
            let hist = ValueHistory.sequence event rhs_history in
            let** astate = and_is_int_if_integer_type typ rhs_addr astate in
            let** astate =
              PulseOperations.cleanup_attribute_store proc_desc path loc astate ~lhs_exp ~rhs_exp
            in
            let=* astate =
              PulseTaintOperations.store tenv path loc ~lhs:lhs_exp
                ~rhs:(rhs_exp, rhs_value_origin, typ) astate
            in
            let astate =
              if
                Option.is_some
                  (AbductiveDomain.AddressAttributes.get_valid_returned_from_unknown rhs_addr astate)
              then AbductiveDomain.apply_unknown_effect hist lhs_addr astate
              else astate
            in
            let+* astate =
              match lhs_exp with
              | Lfield ({exp}, fieldname, _) when Language.curr_language_is Python ->
                  let+* astate, ref = PulseOperations.eval path Read loc exp astate in
                  PulseOperations.write_field path loc ~ref fieldname ~obj:(rhs_addr, hist) astate
              | _ when PulseModelsCpp.InitializerList.is_type typ ->
                  Sat
                    (PulseModelsCpp.InitializerList.copy_value path loc ~src:(rhs_addr, hist)
                       ~dst:lhs_addr_hist astate )
              | _ ->
                  Sat
                    (PulseOperations.write_deref_with_origin ~tenv ~proc_desc ~element_typ:typ path
                       ~volatile_access loc ~ref:lhs_value_origin ~obj:(rhs_addr, hist) astate )
            in
            let* astate =
              PulseRetainCycleChecker.check_retain_cycles_store tenv loc (rhs_addr, hist) astate
            in
            let astate =
              if Topl.is_active () then
                topl_store_step tenv path loc ~lhs:lhs_exp ~rhs:rhs_exp astate
              else astate
            in
            let astate =
              if Config.is_checker_enabled TreeBorrows then
                PulseTreeBorrowsOperations.exec_store ~lhs:lhs_exp ~rhs:rhs_exp ~typ ~loc astate
              else astate
            in
            match lhs_exp with
            | Lvar pvar when Pvar.is_return pvar ->
                PulseOperations.check_address_escape loc proc_desc path rhs_addr rhs_history astate
            | _ ->
                Ok astate
          in
          let results =
            List.concat_map astates ~f:(fun astate -> exec_store astate |> SatUnsat.to_list)
          in
          let astates = PulseReport.report_results analysis_data path loc results in
          (List.take astates limit, path, !store_non_disj)
      | Call (ret, call_exp, actuals, loc, call_flags) ->
          let astate_n = check_modified_before_destructor actuals call_exp astate astate_n in
          let astates, astate_n =
            List.fold actuals ~init:([astate], astate_n) ~f:(fun (astates, astate_n) (exp, typ) ->
                NonDisjDomain.bind (astates, astate_n) ~f:(fun astate astate_n ->
                    set_global_astates limit path analysis_data exp typ loc astate astate_n ) )
          in
          let astates = List.take astates limit in
          (* [astates_before] are the states after we evaluate args but before we apply the callee. This is needed for PulseNonDisjunctiveOperations to determine whether we are copying from something pointed to by [this].  *)
          CallGlobalForStats.init_before_call () ;
          let astates, astate_n, astates_before, closure_calls =
            let astates_before = ref [] in
            let closure_calls = ref [] in
            let res, post_astate_n, _ =
              List.rev astates
              |> List.fold ~init:([], NonDisjDomain.bottom, 0)
                   ~f:(fun (astates, post_astate_n, n_disjuncts) astate ->
                     if n_disjuncts >= limit then
                       ( astates
                       , NonDisjDomain.remember_dropped_disjuncts
                           [(ContinueProgram astate, path)]
                           astate_n
                       , n_disjuncts )
                     else
                       let disjunct_calls = ref [] in
                       let new_astates, astate_n =
                         let ( let<**> ) x f = bind_sat_result astate_n x f in
                         let<**> astate, call_exp, callee_pname, func_args =
                           eval_function_call_args path call_exp actuals loc astate
                         in
                         let astate_n =
                           List.fold func_args ~init:astate_n
                             ~f:(fun astate_n {FuncArg.exp; arg_payload} ->
                               match exp with
                               | Closure _ ->
                                   NonDisjDomain.record_closure_store loc timestamp
                                     ~rhs_addr:(ValueOrigin.value arg_payload)
                                     ~is_escape:(fun () -> false)
                                     astate astate_n
                               | _ ->
                                   astate_n )
                         in
                         (* stash the intermediate "before" [astate] here because the result monad does
                                  not accept more complicated types than lists of states (we need a pair of the
                                  before astate and the list of results) *)
                         astates_before := astate :: !astates_before ;
                         disjunct_calls :=
                           ( astate
                           , callee_pname
                           , List.map func_args ~f:(fun {FuncArg.arg_payload} ->
                                 ValueOrigin.value arg_payload ) )
                           :: !disjunct_calls ;
                         dispatch_call_eval_args (limit - n_disjuncts) analysis_data path ret
                           call_exp func_args loc call_flags astate astate_n callee_pname
                       in
                       let afters = List.filter_map new_astates ~f:PulseResult.ok in
                       let astate_n =
                         PulseNonDisjunctiveOperations.mark_modified_copies_eagerly afters astate_n
                       in
                       List.iter !disjunct_calls ~f:(fun (before, callee, actuals) ->
                           closure_calls := (before, callee, actuals, afters) :: !closure_calls ) ;
                       ( new_astates @ astates
                       , NonDisjDomain.join post_astate_n astate_n
                       , List.length new_astates + n_disjuncts ) )
            in
            let astates_before = !astates_before in
            ( PulseReport.report_exec_results analysis_data path loc res
            , post_astate_n
            , astates_before
            , !closure_calls )
          in
          if not (CallGlobalForStats.is_node_not_stuck ()) then (
            if Config.log_pulse_coverage then add_verbose_never_return_info proc_desc instr loc ;
            CallGlobalForStats.one_call_is_stuck () ) ;
          let astates = and_is_int_ret ret astates in
          let astate_n, astates =
            let pname = Procdesc.get_proc_name proc_desc in
            let integer_type_widths = Exe_env.get_integer_type_widths pname in
            PulseNonDisjunctiveOperations.call integer_type_widths tenv proc_desc cfg_node path loc
              ~call_exp ~actuals ~astates_before astates astate_n
          in
          let astate_n =
            List.fold closure_calls ~init:astate_n
              ~f:(fun astate_n (astate, callee, actuals, afters) ->
                let unknown_effect addr astate =
                  AddressAttributes.find_opt `Post addr astate
                  |> Option.bind ~f:Attributes.get_unknown_effect
                in
                let has_new_unknown_effect root =
                  List.exists afters ~f:(function
                    | ContinueProgram after ->
                        let rec check visited addr =
                          if AbstractValue.Set.mem addr visited then false
                          else
                            let visited = AbstractValue.Set.add addr visited in
                            let changed =
                              match (unknown_effect addr after, unknown_effect addr astate) with
                              | Some (call, hist), Some (old_call, old_hist) ->
                                  let was_havoced =
                                    match
                                      ( AddressAttributes.get_written_to addr after
                                      , AddressAttributes.get_written_to addr astate )
                                    with
                                    | Some (written, _), Some (old_written, _) ->
                                        not (Int.equal (written :> int) (old_written :> int))
                                    | Some _, None ->
                                        true
                                    | None, _ ->
                                        false
                                  in
                                  was_havoced
                                  || not
                                       ( CallEvent.equal call old_call
                                       && ValueHistory.equal hist old_hist )
                              | Some _, None ->
                                  true
                              | None, _ ->
                                  false
                            in
                            changed
                            || Memory.find_edge_opt addr Dereference after
                               |> Option.exists ~f:(fun (pointee, _) -> check visited pointee)
                        in
                        check AbstractValue.Set.empty root
                    | _ ->
                        false )
                in
                NonDisjDomain.record_closure_call loc timestamp ~callee ~actuals
                  ~has_new_unknown_effect astate astate_n )
          in
          let astate_n = NonDisjDomain.set_passed_to loc timestamp call_exp actuals astate_n in
          let astate_n =
            match (call_exp : Exp.t) with
            | Const (Cfun callee) when Procname.equal callee BuiltinDecl.__builtin_cxx_co_await ->
                NonDisjDomain.record_suspension loc timestamp astate_n
            | _ ->
                astate_n
          in
          let astate_n =
            List.fold actuals ~init:astate_n ~f:(fun astate_n (exp, _) ->
                NonDisjDomain.set_captured_variables exp astate_n )
          in
          (astates, path, astate_n)
      | Prune (condition, loc, _is_then_branch, Ik_switch_exhaustive_fallback)
        when is_satisfiable proc_desc path loc
               ~condition:(Exp.UnOp (Unop.LNot, condition, None))
               astate ->
          (* The switch names every enumerator, so this edge needs a value the enumeration does not
             name. Such a value is legal, but nothing here shows the program produces one, and
             inventing one makes every variable the switch assigns look untouched. Keep the edge
             only once the scrutinee is known to match no enumerator. *)
          ([], path, astate_n)
      | Prune (condition, loc, _is_then_branch, _if_kind) ->
          let results =
            let<*> astate = check_config_usage analysis_data loc condition astate in
            PulseOperations.prune proc_desc path loc ~condition astate
            |> List.concat_map ~f:(fun prune_result ->
                let<++> astate, _ = prune_result in
                astate )
          in
          let astates = PulseReport.report_exec_results analysis_data path loc results in
          (List.take astates limit, path, astate_n)
      | Metadata (ExitScope (vars, location)) ->
          let exec_states, non_disj =
            exit_scope limit vars location path astate astate_n analysis_data
          in
          (exec_states, path, non_disj)
      | Metadata (VariableLifetimeBegins {pvar; typ; loc; is_cpp_structured_binding})
        when not (Pvar.is_global pvar) ->
          let set_uninitialized = (not is_cpp_structured_binding) && not (Typ.is_folly_coro typ) in
          ( [ PulseOperations.realloc_pvar tenv path ~set_uninitialized pvar typ loc astate
              |> ExecutionDomain.continue ]
          , path
          , astate_n )
      | Metadata (VariableLifetimeBegins {pvar; loc})
        when Option.exists (Pvar.get_initializer_pname pvar)
               ~f:(Procname.equal (Procdesc.get_proc_name proc_desc)) ->
          (* we are analyzing the initializer of the global [pvar]: the attribute ends up in its
             summary so that callers do not inline it again, see [set_global_astates] *)
          let astate, (addr, _) = PulseOperations.eval_var path loc pvar astate in
          ( [ContinueProgram (AddressAttributes.add_one addr GlobalInitializerCalled astate)]
          , path
          , astate_n )
      | Metadata (LoopEntry {header_id}) ->
          let id = Procdesc.Node.unsafe_int_to_id header_id in
          let astate = AbductiveDomain.init_loop_header_info id astate in
          if
            Config.pulse_eternal
            && AbductiveDomain.get_loop_invariant_under_inference id astate |> Option.is_none
          then (
            L.debug Analysis Quiet
              "[LOOP INVARIANT]     loop entry at node %a - starting abstract execution@\n"
              Procdesc.Node.pp_id id ;
            AnalysisState.set_active_loop id ;
            let abstracted_astate =
              PulseEternal.abstract astate
              |> AbductiveDomain.add_loop_invariant_under_inference ~entry:(Some astate) id
            in
            ([ContinueProgram astate; ContinueProgram abstracted_astate], path, astate_n) )
          else ([ContinueProgram astate], path, astate_n)
      | Metadata (LoopExit {header_id}) ->
          let id = Procdesc.Node.unsafe_int_to_id header_id in
          let astate = AbductiveDomain.remove_loop_header_info id astate in
          if
            Config.pulse_eternal
            && AbductiveDomain.get_loop_invariant_under_inference id astate |> Option.is_some
          then (
            L.debug Analysis Quiet
              "[LOOP INVARIANT]     exiting loop %a at node %a - removing abstract execution@\n"
              Procdesc.Node.pp_id id Procdesc.Node.pp_id (Procdesc.Node.get_id cfg_node) ;
            ([], path, astate_n) )
          else ([ContinueProgram astate], path, astate_n)
      | Metadata (LoopBackEdge {header_id}) ->
          let id = Procdesc.Node.unsafe_int_to_id header_id in
          if Config.pulse_eternal then
            match AbductiveDomain.get_loop_invariant_under_inference id astate with
            | Some {previous_astate_at_header; astate_entry= Some astate_entry}
              when List.exists previous_astate_at_header ~f:(fun astate_at_loop_head ->
                       AbstractValue.throwaway_context
                       @@ fun () -> PulseEternal.implies astate (astate_entry, astate_at_loop_head) )
              ->
                let location = Procdesc.Node.get_loc cfg_node in
                (* typically we get back only one [AbortProgram] state but it could also be zero if we
                 discover the summary is UNSAT *)
                let exec_states =
                  AccessResult.of_result path
                    (Error (ReportableError {astate; diagnostic= InfiniteLoopError {location}}))
                  |> PulseReport.report_result analysis_data path location
                in
                (exec_states, path, astate_n)
            | _ ->
                ([ContinueProgram astate], path, astate_n)
          else
            let timestamp = path.PathContext.timestamp in
            let astate = AbductiveDomain.push_loop_header_info id timestamp astate in
            let {AbductiveDomain.loop_header_info} = astate in
            if PulseLoopHeaderInfo.has_previous_iteration_same_path_stamp id loop_header_info then
              let location = Procdesc.Node.get_loc cfg_node in
              (* typically we get back only one [AbortProgram] state but it could also be zero if
               we discover the summary is UNSAT *)
              let exec_states =
                AccessResult.of_result path
                  (Error (ReportableError {astate; diagnostic= InfiniteLoopError {location}}))
                |> PulseReport.report_result analysis_data path location
              in
              (exec_states, path, astate_n)
            else ([ContinueProgram astate], path, astate_n)
      | Metadata
          ( Abstract _
          | CatchEntry _
          | Nullify _
          | Skip
          | TryEntry _
          | TryExit _
          | UnevaluatedMention _
          | VariableLifetimeBegins _ ) ->
          ([ContinueProgram astate], path, astate_n) )


  let exec_instr_with_oom_protection_and_path_update ~limit ((astate, path), astate_n) analysis_data
      cfg_node instr : DisjDomain.t list * NonDisjDomain.t =
    let heap_size = heap_size () in
    ( match Config.pulse_max_heap with
    | Some max_heap_size when heap_size > max_heap_size ->
        let pname = Procdesc.get_proc_name analysis_data.InterproceduralAnalysis.proc_desc in
        L.internal_error
          "OOM danger: heap size is %d words, more than the specified threshold of %d words. \
           Aborting the analysis of the procedure %a to avoid running out of memory.@\n"
          heap_size max_heap_size Procname.pp_verbose pname ;
        (* If we'd not compact, then heap remains big, and we'll keep skipping procedures until
           the runtime decides to compact. *)
        Gc.compact () ;
        raise_notrace AboutToOOM
    | _ ->
        () ) ;
    let astates, path, astate_n =
      exec_instr_aux limit path astate astate_n analysis_data cfg_node instr
    in
    ( List.map astates ~f:(fun exec_state -> (exec_state, PathContext.post_exec_instr path))
    , astate_n )


  let exec_instr_with_bottom_non_disj ~limit one_disj_astate analysis_data cfg_node instr =
    exec_instr_with_oom_protection_and_path_update ~limit one_disj_astate analysis_data cfg_node
      instr


  (** For [AbstractInterpreter] functor only: in the disjunctive analysis, set the non-disjunctive
      domain to bottom at the start. This allows the disjunctive analysis to proceed on a single
      disjunct and to compute potential over-approximate states separately from other disjuncts so
      that we can join all of them after executing one instruction.

      TODO: make sure we don't forget to execute any new intermediate over-approximate states when
      performing the inner steps of executing the instruction. As long as we only produce disjunct
      lists from these steps things are ok but if we start spilling into the over-approximate state
      (for instance after a summary application) then things get iffy. *)
  let exec_instr ~limit (astate_path, astate_n) analysis_data cfg_node instr =
    let astate_n = NonDisjDomain.for_disjunct_exec_instr astate_n in
    exec_instr_with_bottom_non_disj ~limit (astate_path, astate_n) analysis_data cfg_node instr


  let exec_instr_non_disj non_disj analysis_data cfg_node instr =
    NonDisjDomain.exec non_disj ~exec_instr:(fun exec_state_path_non_disj ->
        exec_instr_with_oom_protection_and_path_update ~limit:1 exec_state_path_non_disj
          analysis_data cfg_node instr )


  let remember_dropped_disjuncts = NonDisjDomain.remember_dropped_disjuncts

  let non_disj_of_non_executable disjuncts non_disj =
    if
      List.for_all disjuncts ~f:(function
        | ExecutionDomain.Stopped (ExitProgram _), _ ->
            true
        | _ ->
            false )
    then
      (* exiting disjuncts do not reach the next join, so they must not contribute to it *)
      if Config.pulse_non_disj_bottom_after_exit then
        NonDisjDomain.bottom_keeping_dropped_disjuncts non_disj
      else NonDisjDomain.top_keeping_dropped_disjuncts non_disj
    else NonDisjDomain.top


  let pp_session_name _node fmt = F.fprintf fmt "Pulse%t" pp_space_specialization

  let pp_disjunct kind fmt (exec_astate, path) =
    ExecutionDomain.pp_with_kind kind (Some path) fmt exec_astate


  let pp_non_disj kind fmt non_disj = NonDisjDomain.pp_with_kind kind fmt non_disj
end

let summary_count_channel =
  lazy
    (let output_dir = Filename.concat Config.results_dir "pulse" in
     IUnix.mkdir_p output_dir ;
     let filename = Format.asprintf "pulse-summary-count-%a.txt" Pid.pp (IUnix.getpid ()) in
     let channel = Filename.concat output_dir filename |> Out_channel.create in
     let close_channel () = Out_channel.close_no_err channel in
     Epilogues.register ~f:close_channel ~description:"close summary_count_channel for Pulse" ;
     channel )


module DisjunctiveAnalyzer =
  AbstractInterpreter.MakeDisjunctive
    (PulseTransferFunctions)
    (struct
      type disjunct = PulseTransferFunctions.DisjDomain.t

      type non_disj = NonDisjDomain.t

      let observe_post = None

      let observe_widen = None

      let join_policy = TransferFunctions.UnderApproximateAfter Config.pulse_max_disjuncts

      let widen_policy =
        TransferFunctions.UnderApproximateAfterNumIterations Config.pulse_widen_threshold
    end)

(** {2 Procedure-local continuation of a certified finite loop}

    A loop that {!PulseLoopCertificate} proves finite may lose its feasible exit to the widening or
    to the disjunct cap. The ordinary analysis of such a procedure runs exactly as for any other; it
    only records the first executable state, arriving on a backedge, that the head rejects. Once the
    ordinary analysis, its summary and its diagnostics are complete, that state alone is executed
    again through the certified loop and the acyclic code after it, under its own work bound and its
    own timer. Nothing it computes reaches the summary; its diagnostics are kept only if it ends
    without failing, and its leak candidates never replace an ordinary one. *)
module LoopRecovery = struct
  module Certificate = PulseLoopCertificate
  module IdMap = Procdesc.IdMap
  module IdSet = Procdesc.IdSet

  type disjunct = PulseTransferFunctions.DisjDomain.t

  type posts = disjunct list * NonDisjDomain.t

  (** what the ordinary analysis did at a loop head the first time its join or widening discarded
      states: the states it kept, and the posts of the head's predecessors at that point *)
  type snapshot = {head: Procdesc.Node.t; kept: disjunct list; pred_posts: posts IdMap.t}

  type recorder =
    { proc_desc: Procdesc.t
    ; mutable head_pred_posts: posts IdMap.t
          (** the latest post of each predecessor of a loop head *)
    ; mutable snapshots: snapshot list  (** first discard at each head, latest first *) }

  let recorder : recorder option DLS.key = AnalysisGlobalState.make_dls ~init:(fun () -> None)

  let observe fmt =
    if Config.pulse_test_observability then L.progress ("[loop-continuation] " ^^ fmt ^^ "@.")
    else F.ifprintf F.std_formatter fmt


  (** the post of a loop head's predecessor: what reaches the head along that edge *)
  let observe_post node disjuncts non_disj =
    Option.iter (DLS.get recorder) ~f:(fun r ->
        if List.exists (Procdesc.Node.get_succs node) ~f:(Procdesc.is_loop_head r.proc_desc) then
          r.head_pred_posts <-
            IdMap.add (Procdesc.Node.get_id node) (disjuncts, non_disj) r.head_pred_posts )


  (** keep references to the head's predecessors' posts and to the kept states; nothing is computed
      on the ordinary analysis' time *)
  let observe_widen node ~rejected kept =
    Option.iter (DLS.get recorder) ~f:(fun r ->
        if rejected && not (List.exists r.snapshots ~f:(fun {head} -> Procdesc.Node.equal head node))
        then
          let pred_posts =
            List.fold (Procdesc.Node.get_preds node) ~init:IdMap.empty ~f:(fun acc pred ->
                let id = Procdesc.Node.get_id pred in
                match IdMap.find_opt id r.head_pred_posts with
                | Some posts ->
                    IdMap.add id posts acc
                | None ->
                    acc )
          in
          r.snapshots <- {head= node; kept; pred_posts} :: r.snapshots )


  (** run the ordinary analysis [f] of a candidate procedure, recording its snapshots *)
  let record proc_desc ~f =
    let saved = DLS.get recorder in
    let r = {proc_desc; head_pred_posts= IdMap.empty; snapshots= []} in
    DLS.set recorder (Some r) ;
    let result = Exn.protect ~finally:(fun () -> DLS.set recorder saved) ~f in
    (result, List.rev r.snapshots)


  type seed =
    {component: Certificate.component; head: Procdesc.Node.t; state: disjunct; nd: NonDisjDomain.t}

  (* Pulse forgets heap edges of a node past [pulse_recency_limit]; a state that may already have
     forgotten some is not continued *)
  let may_have_forgotten (d : disjunct) =
    match fst d with
    | ContinueProgram astate ->
        let saturated (heap : BaseMemory.t) =
          BaseMemory.exists
            (fun _ edges ->
              BaseMemory.Edges.fold edges ~init:0 ~f:(fun n _ -> n + 1)
              >= Config.pulse_recency_limit )
            heap
        in
        saturated (astate.AbductiveDomain.post :> BaseDomain.t).heap
        || saturated (astate.AbductiveDomain.pre :> BaseDomain.t).heap
    | _ ->
        true


  (* Prefer the discarded state holding the most allocations: the cut-off hides what happens to
     them. The choice is deterministic and only orders actual discarded states. *)
  let score (d : disjunct) =
    match fst d with
    | ContinueProgram astate ->
        BaseAddressAttributes.fold
          (fun _ attrs score ->
            if Option.is_some (Attribute.Attributes.get_allocated_not_freed attrs) then score + 1
            else score )
          (astate.AbductiveDomain.post :> BaseDomain.t).attrs 0
    | _ ->
        0


  (** in snapshot order, for each certified component its first snapshot at one of its heads, and a
      backedge state that head did not keep; at most [origin_limit] *)
  let select_seeds certificate snapshots =
    List.fold snapshots ~init:[] ~f:(fun seeds {head; kept; pred_posts} ->
        let id = Procdesc.Node.get_id head in
        match Certificate.find certificate id with
        | Some c
          when IdSet.mem id c.heads
               && List.length seeds < Certificate.origin_limit
               && not
                    (List.exists seeds ~f:(fun {component} ->
                         Procdesc.Node.equal_id component.head c.head ) ) -> (
            let candidates =
              IdMap.fold
                (fun source target acc ->
                  if not (Procdesc.Node.equal_id target id) then acc
                  else
                    match IdMap.find_opt source pred_posts with
                    | None ->
                        acc
                    | Some (disjuncts, nd) ->
                        (* a kept backedge state is physically among [kept] *)
                        List.filter_map disjuncts ~f:(fun d ->
                            match fst d with
                            | ContinueProgram _ when not (List.exists kept ~f:(phys_equal d)) ->
                                Some (score d, d, nd)
                            | _ ->
                                None )
                        @ acc )
                c.backedge_sources []
            in
            (* the best-scored state no kept state covers: the semantic comparison runs only until
               it is found, which picks the same state as filtering first *)
            match
              List.stable_sort candidates ~compare:(fun (x, _, _) (y, _, _) -> Int.compare y x)
              |> List.find ~f:(fun (_, d, _) ->
                  not
                    (List.exists kept ~f:(fun k ->
                         PulseTransferFunctions.DisjDomain.leq ~lhs:d ~rhs:k ) ) )
            with
            | Some (_, state, nd) ->
                seeds @ [{component= c; head; state; nd}]
            | None ->
                seeds )
        | _ ->
            seeds )


  exception Decline of string

  let is_scheduler_exception = function
    | RestartSchedulerException.ProcnameAlreadyLocked _
    | MissingDependencyException.MissingDependencyException
    | RecursiveCycleException.RecursiveCycle _ ->
        true
    | _ ->
        false


  (** The replay never starts an analysis, never asks for a specialization and records no
      dependency: a captured callee's summary must have been obtained beforehand; a callee with no
      captured body is treated as such without asking. *)
  let lane_analysis_data (analysis_data : PulseSummary.t InterproceduralAnalysis.t) ~summaries =
    let analyze_dependency ?specialization callee =
      match (specialization, Procname.Map.find_opt callee summaries) with
      | Some _, _ ->
          Result.Error AnalysisResult.AnalysisFailed
      | None, Some (Result.Ok summary) ->
          Result.Ok summary
      | None, Some (Result.Error _) ->
          raise_notrace (Decline "captured callee without summary")
      | None, None ->
          if
            Option.exists (PulseLoopCertificate.attributes callee)
              ~f:(fun {ProcAttributes.is_defined} -> is_defined )
          then raise_notrace (Decline "captured callee without summary")
          else Result.Error AnalysisResult.UnknownProcedure
    in
    {analysis_data with InterproceduralAnalysis.analyze_dependency; add_errlog= (fun _ _ -> ())}


  let exit_diagnostics analysis_data specialization ~exit_function node_loc
      ~convert_normal_to_exceptional posts =
    List.iter posts ~f:(fun (state, non_disj) ->
        let local_posts, _ =
          exit_function Certificate.states_per_traversal analysis_data node_loc [state] non_disj
        in
        let local_posts =
          List.filter_map local_posts ~f:(fun ((state, path) as post) ->
              match (state : ExecutionDomain.t) with
              | ContinueProgram astate when convert_normal_to_exceptional ->
                  Some (ExceptionRaised astate, path)
              | ContinueProgram _ | ExceptionRaised _ | Stopped (AbortProgram _ | ExitProgram _) ->
                  Some post
              | Stopped _ ->
                  (* latent outcomes need a caller *)
                  None )
        in
        PulseSummary.of_posts analysis_data specialization node_loc local_posts NonDisjDomain.bottom
        |> ignore )


  (** execute [seed] through its component's region: at most [states_per_traversal] states per node
      and backedge count, a state no stronger than one already executed at a node is not executed
      again; exceeding the certified backedges or the instruction weight declines *)
  let explore analysis_data specialization ~exit_function proc_desc seed =
    let c = seed.component in
    let exit_id = Procdesc.Node.get_id (Procdesc.get_exit_node proc_desc) in
    let exn_sink_id = Option.map (Procdesc.get_exn_sink proc_desc) ~f:Procdesc.Node.get_id in
    let work = ref 0 in
    let admitted = Hashtbl.Poly.create () in
    let executed = Hashtbl.Poly.create () in
    let queue = Queue.create () in
    let admit node backedges ((d, nd) as state) =
      let id = Procdesc.Node.get_id node in
      let previous = Option.value (Hashtbl.find executed id) ~default:[] in
      let weaker (d0, nd0) =
        PulseTransferFunctions.DisjDomain.leq ~lhs:d ~rhs:d0 && NonDisjDomain.leq ~lhs:nd ~rhs:nd0
      in
      let count = Option.value (Hashtbl.find admitted (id, backedges)) ~default:0 in
      if count < Certificate.states_per_traversal && not (List.exists previous ~f:weaker) then (
        Hashtbl.set admitted ~key:(id, backedges) ~data:(count + 1) ;
        Hashtbl.set executed ~key:id ~data:(state :: previous) ;
        Queue.enqueue queue (node, backedges, state) )
    in
    let exec_node node (d, nd) =
      AnalysisState.set_node node ;
      Instrs.fold (Procdesc.Node.get_instrs node)
        ~init:[(d, nd)]
        ~f:(fun states instr ->
          List.concat_map states ~f:(fun (d, nd) ->
              incr work ;
              if !work > c.weight then raise_notrace (Decline "work bound") ;
              Timer.check_timeout () ;
              let posts, nd' =
                PulseTransferFunctions.exec_instr ~limit:Certificate.states_per_traversal (d, nd)
                  analysis_data node instr
              in
              let nd' =
                NonDisjDomain.join nd'
                  (PulseTransferFunctions.exec_instr_non_disj nd analysis_data node instr)
              in
              List.map posts ~f:(fun d -> (d, nd')) ) )
    in
    admit seed.head 0 (seed.state, seed.nd) ;
    while not (Queue.is_empty queue) do
      let node, backedges, state = Queue.dequeue_exn queue in
      let posts = exec_node node state in
      let id = Procdesc.Node.get_id node in
      if Procdesc.Node.equal_id id exit_id then
        exit_diagnostics analysis_data specialization ~exit_function (Procdesc.Node.get_loc node)
          ~convert_normal_to_exceptional:false posts
      else if Option.exists exn_sink_id ~f:(Procdesc.Node.equal_id id) then
        exit_diagnostics analysis_data specialization ~exit_function (Procdesc.Node.get_loc node)
          ~convert_normal_to_exceptional:true posts
      else
        List.iter posts ~f:(fun ((d, nd) : disjunct * _) ->
            let successors, d =
              match fst d with
              | ContinueProgram _ ->
                  (Procdesc.Node.get_succs node, d)
              | ExceptionRaised _ ->
                  ( Procdesc.Node.get_exn node
                  , PulseTransferFunctions.DisjDomain.exceptional_to_normal d )
              | Stopped _ ->
                  ([], d)
            in
            List.iter successors ~f:(fun succ ->
                let succ_id = Procdesc.Node.get_id succ in
                if IdSet.mem succ_id c.region then
                  (* only a traversed backedge of the component counts *)
                  let backedges =
                    match IdMap.find_opt id c.backedge_sources with
                    | Some target when Procdesc.Node.equal_id target succ_id ->
                        backedges + 1
                    | _ ->
                        backedges
                  in
                  if backedges > c.backedges then raise_notrace (Decline "certified backedges")
                  else admit succ backedges (d, nd) ) )
    done ;
    !work


  (** After the ordinary analysis, its summary and its diagnostics: certify the procedure, select at
      most [origin_limit] seeds and replay each under its own timer; an origin that does not
      complete leaves no diagnostic. Under a shared total time budget nothing is attempted. *)
  let replay (analysis_data : PulseSummary.t InterproceduralAnalysis.t) specialization
      ~exit_function proc_name proc_desc snapshots =
    if Option.is_none Config.timeout_total && not (List.is_empty snapshots) then (
      let saved_node = AnalysisState.get_node () in
      let saved_limit = AnalysisState.get_remaining_disjuncts () in
      (* nothing read from here on is a dependency of the procedure's summary *)
      let saved_analyzed = DLS.get Dependencies.currently_under_analysis in
      DLS.set Dependencies.currently_under_analysis None ;
      Exn.protect
        ~finally:(fun () ->
          DLS.set Dependencies.currently_under_analysis saved_analyzed ;
          AnalysisState.set_node_opt saved_node ;
          Option.iter saved_limit ~f:AnalysisState.set_remaining_disjuncts )
        ~f:(fun () ->
          Timer.time (Checker Pulse)
            ~on_timeout:(fun _ -> observe "abandon %a reason=timeout" Procname.pp proc_name)
            ~f:(fun () ->
              let certificate = Certificate.compute analysis_data.tenv proc_desc in
              List.iter (select_seeds certificate snapshots) ~f:(fun seed ->
                  let c = seed.component in
                  let origin =
                    F.asprintf "%a:%a" Procname.pp_unique_id proc_name Procdesc.Node.pp_id c.head
                  in
                  observe "seed head=%a at=%a %a" Procdesc.Node.pp_id c.head Procdesc.Node.pp_id
                    (Procdesc.Node.get_id seed.head) Certificate.pp_component c ;
                  if c.inert && Int.equal (score seed.state) 0 then
                    (* the remaining traversals and the code after the loop can report nothing, and
                       the state holds no resource that could leak *)
                    observe "finish origin=%s kept=false reason=nothing-to-find" origin
                  else if may_have_forgotten seed.state then
                    observe "finish origin=%s kept=false reason=seed-at-heap-recency-limit" origin
                  else
                    (* Summaries of the certified captured callees, all loop-free leaves whose
                       summaries cannot depend on who asks first. They are asked for only when no
                       call-chain limit could make the answer depend on the asker. *)
                    let summaries =
                      if Option.is_some Config.ondemand_callchain_limit then Procname.Map.empty
                      else
                        Procname.Set.fold
                          (fun callee acc ->
                            Procname.Map.add callee (analysis_data.analyze_dependency callee) acc )
                          c.defined_callees Procname.Map.empty
                    in
                    let log = Errlog.empty () in
                    let outcome =
                      match
                        AnalysisState.set_remaining_disjuncts Certificate.states_per_traversal ;
                        PulseReport.in_auxiliary_scope {origin; log} ~f:(fun () ->
                            PulseCallOperations.without_unknown_fallback ~f:(fun () ->
                                PulseHeapAbstractionGuard.with_tracking ~f:(fun () ->
                                    explore
                                      (lane_analysis_data analysis_data ~summaries)
                                      specialization ~exit_function proc_desc seed ) ) )
                      with
                      | work ->
                          Result.Ok work
                      | exception Decline reason ->
                          Result.Error reason
                      | exception PulseCallOperations.Unknown_fallback ->
                          Result.Error "captured callee summary not applied"
                      | exception PulseHeapAbstractionGuard.Decline ->
                          Result.Error "heap-recency"
                      | exception Timer.Timeout _ ->
                          Result.Error "timeout"
                      | exception exn when not (is_scheduler_exception exn) ->
                          Result.Error (Printf.sprintf "failure %s" (Exn.to_string exn))
                    in
                    let reports = Errlog.fold (fun _ _ n -> n + 1) log 0 in
                    match outcome with
                    | Result.Ok work ->
                        Errlog.update analysis_data.err_log log ;
                        observe "finish origin=%s kept=true work=%d weight=%d reports=%d" origin
                          work c.weight reports
                    | Result.Error reason ->
                        PulseReport.drop_auxiliary_leaks origin ;
                        observe "finish origin=%s kept=false reason=%s weight=%d dropped_reports=%d"
                          origin reason c.weight reports ) ) ) )
end

module RecordingAnalyzer =
  AbstractInterpreter.MakeDisjunctive
    (PulseTransferFunctions)
    (struct
      type disjunct = PulseTransferFunctions.DisjDomain.t

      type non_disj = NonDisjDomain.t

      let observe_post = Some LoopRecovery.observe_post

      let observe_widen = Some LoopRecovery.observe_widen

      let join_policy = TransferFunctions.UnderApproximateAfter Config.pulse_max_disjuncts

      let widen_policy =
        TransferFunctions.UnderApproximateAfterNumIterations Config.pulse_widen_threshold
    end)

let with_html_debug_node node ~desc ~f =
  AnalysisCallbacks.html_debug_new_node_session node
    ~pp_name:(fun fmt -> F.fprintf fmt "%s%t" desc pp_space_specialization)
    ~f


let set_uninitialize_prop path tenv ({ProcAttributes.loc} as proc_attrs) astate =
  let pname = ProcAttributes.get_proc_name proc_attrs in
  if Procname.is_hack_constinit pname then
    let ( let* ) x f = match x with None -> astate | Some x -> f x in
    let* name = Procname.get_class_type_name pname in
    let fields = Tenv.get_fields_trans tenv name in
    let class_global_var = PulseModelsHack.get_static_companion_var name in
    let typ = Typ.mk_struct name in
    List.fold fields ~init:astate
      ~f:(fun astate {Struct.name= fld; typ= {Typ.quals= fld_quals}; annot} ->
        if Annot.Item.is_abstract annot && Typ.is_const fld_quals then
          match
            PulseOperations.eval path NoAccess loc
              (Lfield ({exp= Lvar class_global_var; is_implicit= false}, fld, typ))
              astate
          with
          | Sat (Ok (astate, (v, _))) ->
              AbductiveDomain.AddressAttributes.add_one v (Uninitialized (Const fld)) astate
          | _ ->
              astate
        else astate )
  else astate


let assume_notnull_params {ProcAttributes.proc_name; formals} astate =
  List.fold formals ~init:astate ~f:(fun astate (mangled, _typ, anno) ->
      if Annot.Item.is_notnull anno then
        (let open IOption.Let_syntax in
         let var = Pvar.mk mangled proc_name |> Var.of_pvar in
         let* addr_var = Stack.find_opt var astate >>| ValueOrigin.addr_hist in
         let astate, (addr, _) = Memory.eval_edge addr_var Dereference astate in
         PulseArithmetic.and_positive addr astate |> PulseOperationResult.sat_ok )
        |> Option.value ~default:astate
      else astate )


(** A constructor builds an object that does not exist yet, so no live object of its class is
    already at [this]: [this] is not one of the constructor's own reference parameters of that
    class.

    Without this, a copy or move constructor that reaches a self-comparison keeps a disjunct whose
    precondition says the two ARE equal. [operator=] opening with [if (this == &from) return *this;]
    is the usual way of writing one, and a move constructor written as
    [T(T&& from) : T() { *this = std::move(from); }] inherits it. A caller that constructs one
    object's field from another object's field then has to satisfy that precondition by making the
    two field addresses one value, and it cannot refute it: a field access carries no offset
    arithmetic, so knowing the two objects are distinct says nothing about their fields. From then
    on the two fields are the same cell, and ending the lifetime of either reports a
    use-after-lifetime on the other.

    Only parameters that are REFERENCES to the same class are assumed distinct from [this]. A raw
    pointer is left alone: passing the address of storage to a constructor that builds an object
    there is how placement new is written. *)
let assume_this_differs_from_reference_params {ProcAttributes.proc_name; formals} astate =
  match formals with
  | (this_mangled, {Typ.desc= Tptr ({desc= Tstruct class_name}, _)}, _) :: other_formals
    when Language.curr_language_is Clang && Procname.is_constructor proc_name ->
      let is_reference_to_the_class ({Typ.desc} as typ) =
        Typ.is_reference typ
        &&
        match desc with
        | Typ.Tptr ({desc= Tstruct name}, _) ->
            Typ.Name.equal name class_name
        | _ ->
            false
      in
      let value_of mangled astate =
        let open IOption.Let_syntax in
        let var = Pvar.mk mangled proc_name |> Var.of_pvar in
        let+ addr_var = Stack.find_opt var astate >>| ValueOrigin.addr_hist in
        Memory.eval_edge addr_var Dereference astate
      in
      if List.exists other_formals ~f:(fun (_, typ, _) -> is_reference_to_the_class typ) then
        match value_of this_mangled astate with
        | None ->
            astate
        | Some (astate, (this_value, _)) ->
            List.fold other_formals ~init:astate ~f:(fun astate (mangled, typ, _) ->
                if is_reference_to_the_class typ then
                  match value_of mangled astate with
                  | None ->
                      astate
                  | Some (astate, (param_value, _)) ->
                      PulseArithmetic.and_not_equal (AbstractValueOperand this_value)
                        (AbstractValueOperand param_value) astate
                      |> PulseOperationResult.sat_ok |> Option.value ~default:astate
                else astate )
      else astate
  | _ ->
      astate


let add_dynamic_type_on_params_with_final_type tenv {ProcAttributes.proc_name; formals; loc} astate
    =
  if Language.curr_language_is Java && Config.pulse_final_types_are_exact then
    let is_final typ_name =
      Tenv.lookup tenv typ_name
      |> Option.exists ~f:(fun {Struct.annots} -> Annot.Item.is_final annots)
    in
    let add_dynamic_type astate addr typ_name =
      let phi' =
        PulseFormula.add_dynamic_type_unsafe addr (Typ.mk_struct typ_name) loc
          astate.AbductiveDomain.path_condition
      in
      AbductiveDomain.set_path_condition phi' astate
    in
    List.fold formals ~init:astate ~f:(fun astate (mangled, typ, _anno) ->
        match typ with
        | {Typ.desc= Tptr ({desc= Tstruct typ_name}, _)} when is_final typ_name ->
            (let open IOption.Let_syntax in
             let var = Pvar.mk mangled proc_name |> Var.of_pvar in
             let+ addr_var = Stack.find_opt var astate >>| ValueOrigin.addr_hist in
             let astate, (addr, _) = Memory.eval_edge addr_var Dereference astate in
             add_dynamic_type astate addr typ_name )
            |> Option.value ~default:astate
        | _ ->
            astate )
  else astate


let tree_borrows_init_formals proc_attrs specialization astate =
  if Config.is_checker_enabled TreeBorrows then
    let tree_borrows =
      match specialization with
      | Some spec ->
          spec.Specialization.Pulse.tree_borrows
      | None ->
          Specialization.Pulse.TreeBorrows.bottom
    in
    PulseTreeBorrowsOperations.init_formals
      (ProcAttributes.get_pvar_formals proc_attrs)
      ~tree_borrows astate
  else astate


let initial tenv proc_attrs specialization location =
  let path = PathContext.initial in
  let initial_astate =
    AbductiveDomain.mk_initial tenv proc_attrs
    |> Option.value_map specialization ~default:Fun.id ~f:(fun spec ->
        PulseSpecialization.apply spec location )
    |> PulseSummary.initial_with_positive_self proc_attrs
    |> PulseTaintOperations.taint_initial tenv proc_attrs
    |> set_uninitialize_prop path tenv proc_attrs
    |> assume_notnull_params proc_attrs
    |> assume_this_differs_from_reference_params proc_attrs
    |> add_dynamic_type_on_params_with_final_type tenv proc_attrs
    |> tree_borrows_init_formals proc_attrs specialization
  in
  [(ContinueProgram initial_astate, path)]


(* the compiler evaluates constexpr initializers, and the summary of the initializer of a global
   too big to be inlined is not used *)
let is_non_inlinable_constexpr_initializer tenv proc_desc =
  let proc_name = Procdesc.get_proc_name proc_desc in
  (Procdesc.get_attributes proc_desc).is_ret_constexpr
  && Option.is_some (Procname.get_global_name_of_initializer proc_name)
  && Procdesc.find_map_instrs proc_desc ~f:(function
       | Sil.Metadata (VariableLifetimeBegins {pvar; typ})
         when Option.exists (Pvar.get_initializer_pname pvar) ~f:(Procname.equal proc_name) ->
           Some typ
       | _ ->
           None )
     |> Option.exists ~f:(fun typ -> not (PulseTransferFunctions.is_inlinable_on_access tenv typ))


let should_analyze tenv proc_desc =
  let proc_name = Procdesc.get_proc_name proc_desc in
  let matches regex =
    Str.string_match regex (Procname.to_unique_id proc_name) 0
    || Str.string_match regex (Procname.to_string proc_name) 0
  in
  (not (Option.exists Config.pulse_skip_procedures ~f:matches))
  && (not (Procdesc.is_too_big Pulse ~max_cfg_size:Config.pulse_max_cfg_size proc_desc))
  && not (is_non_inlinable_constexpr_initializer tenv proc_desc)


let exit_function limit analysis_data location posts non_disj_astate =
  let astates, astate_n =
    List.fold_left posts ~init:([], non_disj_astate)
      ~f:(fun (acc_astates, astate_n) (exec_state, path) ->
        match exec_state with
        | ExceptionRaised _ | Stopped _ ->
            ((exec_state, path) :: acc_astates, astate_n)
        | ContinueProgram astate ->
            let vars =
              Stack.fold
                (fun var _ vars -> if Var.is_return var then vars else var :: vars)
                astate []
            in
            let astates, astate_n =
              PulseTransferFunctions.exit_scope limit vars location path astate astate_n
                analysis_data
            in
            ( ( PulseTransferFunctions.remove_vars vars location astates
              |> List.map ~f:(fun exec_state -> (exec_state, path)) )
              @ acc_astates
            , astate_n ) )
  in
  (List.rev astates, astate_n)


let log_summary_count proc_name summary =
  let counts =
    let summary_kinds = List.map ~f:ExecutionDomain.to_name summary in
    let map =
      let incr_or_one val_opt = Some (match val_opt with Some v -> v + 1 | None -> 1) in
      let update acc s = IString.Map.update s incr_or_one acc in
      List.fold summary_kinds ~init:IString.Map.empty ~f:update
    in
    let alist = List.map ~f:(fun (s, i) -> (s, `Int i)) (IString.Map.bindings map) in
    let alist =
      match PulseModelsErlang.Custom.exists_db_model proc_name with
      | true ->
          ("ErlangDBModel", `Int 1) :: alist
      | false ->
          alist
    in
    let pname = F.asprintf "%a" Procname.pp_verbose proc_name in
    `Assoc (("procname", `String pname) :: alist)
  in
  Yojson.Basic.to_channel (Lazy.force summary_count_channel) counts ;
  Out_channel.output_char (Lazy.force summary_count_channel) '\n'


(** Did the analysis fail to get a state for [node], although the control flow can reach it?

    The two ways a node can have no state are not the same thing and must not be confused. Code the
    CFG cannot reach -- the tail of a function after an unconditional return -- is dead, and the
    analysis is right to have nothing for it. Code the CFG can reach but the analysis stopped short
    of, because the paths through it were refuted by capped arithmetic or dropped by the disjunct
    budget, is a gap in what we know. Only the second kind is reported here, which is why the
    reachability test comes first.

    Built once per procedure: the reachability walk is shared by every caller. *)
let mk_is_node_unexplored proc_desc invariant_map =
  let add, mem =
    let open Procdesc in
    let set = NodeHashSet.create 32 in
    let add node = NodeHashSet.add node set in
    let mem node = NodeHashSet.mem set node in
    (add, mem)
  in
  let rec visit node =
    if mem node then ()
    else (
      add node ;
      Procdesc.Node.get_succs node |> List.iter ~f:visit )
  in
  Procdesc.get_start_node proc_desc |> visit ;
  let has_continue_program results =
    let f one_result = match one_result with ContinueProgram _astate, _ -> true | _ -> false in
    List.exists results ~f
  in
  fun node ->
    let id = Procdesc.Node.get_id node in
    if not (mem node) then false
    else if not (DisjunctiveAnalyzer.InvariantMap.mem id invariant_map) then true
    else
      let significant_node node =
        Procdesc.Node.get_instrs node
        |> Instrs.exists ~f:(function Store _ | Call _ -> true | _ -> false)
      in
      let {AbstractInterpreter.State.post= disjs, _} =
        DisjunctiveAnalyzer.InvariantMap.find id invariant_map
      in
      (not (has_continue_program disjs)) && significant_node node


let log_number_of_unreachable_nodes proc_desc ~is_node_unexplored =
  let proc_name = Procdesc.get_proc_name proc_desc in
  let node_is_a_return node =
    let exit_node = Procdesc.get_exit_node proc_desc in
    let exn_sink_node = Procdesc.get_exn_sink proc_desc in
    let succs = Procdesc.Node.get_succs node in
    List.mem succs exit_node ~equal:Procdesc.Node.equal
    && not (Option.mem exn_sink_node node ~equal:Procdesc.Node.equal)
  in
  let nodes = Procdesc.get_nodes proc_desc in
  let exists_a_return_node_with_0_disjunct, exists_a_node_with_0_disjunct =
    List.fold_until nodes ~init:(false, false)
      ~f:(fun acc node ->
        if is_node_unexplored node then
          let node_is_a_return = node_is_a_return node in
          if Config.log_pulse_coverage then (
            L.debug Analysis Quiet "[pulse-info]At %a, function %a, the %snode %a is unreachable@\n"
              Location.pp_file_pos (Procdesc.Node.get_loc node) Procname.pp_verbose proc_name
              (if node_is_a_return then "exit " else "")
              Procdesc.Node.pp node ;
            Continue (node_is_a_return || fst acc, true) )
          else if node_is_a_return then Stop (true, true)
          else (* [fst acc] has to be false, other we would have stop before *)
            Continue (false, true)
        else Continue acc )
      ~finish:Fn.id
  in
  if exists_a_return_node_with_0_disjunct then
    Stats.incr_pulse_summaries_with_some_unreachable_returns () ;
  if exists_a_node_with_0_disjunct then Stats.incr_pulse_summaries_with_some_unreachable_nodes ()


let python_register_info_per_source_lines proc_desc initial invariant_map =
  let nodes = Procdesc.get_nodes proc_desc in
  let get_info (disjs, _) =
    let pp_disjs fmt = function
      | [(ContinueProgram astate, path)] ->
          PulsePp.pp ~simplified:true Pp.TEXT (Some path) fmt astate
      | [_] ->
          F.fprintf fmt "not a valid execution state"
      | [] ->
          F.fprintf fmt "0 disjsuncts"
      | l ->
          F.fprintf fmt "%d disjsuncts" (List.length l)
    in
    F.asprintf "'''%a\n'''" pp_disjs disjs
  in
  let start_node = Procdesc.get_start_node proc_desc in
  let start_loc = Procdesc.Node.get_loc start_node in
  let info = get_info initial in
  SourcePrinter.add_info_before ~sourcefile:start_loc.file ~line:start_loc.line ~info ;
  List.iter nodes ~f:(fun node ->
      let id = Procdesc.Node.get_id node in
      DisjunctiveAnalyzer.extract_post id invariant_map
      |> Option.iter ~f:(fun inv ->
          let loc = Procdesc.Node.get_loc node in
          let info = get_info inv in
          SourcePrinter.add_info_after ~sourcefile:loc.file ~line:loc.line ~info ) )


let analyze_body specialization ({InterproceduralAnalysis.tenv; proc_desc} as analysis_data) =
  let proc_name = Procdesc.get_proc_name proc_desc in
  let proc_attrs = Procdesc.get_attributes proc_desc in
  let location = Procdesc.get_loc proc_desc in
  let integer_type_widths = Exe_env.get_integer_type_widths proc_name in
  let initial =
    with_html_debug_node (Procdesc.get_start_node proc_desc) ~desc:"initial state creation"
      ~f:(fun () ->
        let initial_disjuncts = initial tenv proc_attrs specialization location in
        let initial_non_disj =
          PulseNonDisjunctiveOperations.init_const_refable_parameters proc_desc integer_type_widths
            tenv
            (List.map initial_disjuncts ~f:fst)
            NonDisjDomain.bottom
        in
        (initial_disjuncts, initial_non_disj) )
  in
  let analyze_with ~invariant_map =
    if Config.source_debug then
      python_register_info_per_source_lines proc_desc initial invariant_map ;
    let is_node_unexplored = mk_is_node_unexplored proc_desc invariant_map in
    log_number_of_unreachable_nodes proc_desc ~is_node_unexplored ;
    if CallGlobalForStats.is_one_call_stuck () then Stats.incr_pulse_summaries_unsat_for_caller () ;
    let limit = Option.value_exn (AnalysisState.get_remaining_disjuncts ()) in
    let has_0_continue_program {PulseSummary.pre_post_list} =
      let f one_result = match one_result with ContinueProgram _astate -> false | _ -> true in
      List.for_all pre_post_list ~f
    in
    let process_postconditions node posts_opt ~convert_normal_to_exceptional =
      match posts_opt with
      | Some (posts, non_disj_astate) ->
          let node_loc = Procdesc.Node.get_loc node in
          let node_id = Procdesc.Node.get_id node in
          let posts, non_disj_astate =
            (* Do final cleanup at the end of procdesc
             Forget path contexts on the way, we don't propagate them across functions *)
            exit_function limit analysis_data node_loc posts non_disj_astate
          in
          let posts =
            if convert_normal_to_exceptional then
              List.map posts ~f:(fun ((exec_state, path) as post) ->
                  match exec_state with ContinueProgram x -> (ExceptionRaised x, path) | _ -> post )
            else posts
          in
          let summary =
            PulseSummary.of_posts analysis_data specialization node_loc posts non_disj_astate
          in
          let is_exit_node =
            Procdesc.Node.equal_id node_id (Procdesc.Node.get_id (Procdesc.get_exit_node proc_desc))
          in
          let summary =
            if is_exit_node then
              let objc_nil_summary = PulseSummary.mk_objc_nil_messaging_summary tenv proc_attrs in
              Option.value_map objc_nil_summary ~default:summary ~f:(fun objc_nil_summary ->
                  PulseSummary.add_disjunctive_pre_post objc_nil_summary summary )
            else summary
          in
          if Config.pulse_transitive_access_enabled then
            PulseTransitiveAccessChecker.report_errors analysis_data summary ;
          report_topl_errors analysis_data summary.pre_post_list ;
          PulseFatalOnNullable.report_errors analysis_data posts ;
          if Config.is_checker_enabled TreeBorrows then
            report_tree_borrows_errors analysis_data summary.pre_post_list ;
          let has_0_continue_program = has_0_continue_program summary in
          (* Do not report unnecessary copy issues when no continue program, because the analysis
           may have missed the statements that modify the copied objects.

           Intermediates are the exception, and reporting them here is what keeps the result
           independent of which other translation units happen to be captured. An intermediate
           does not outlive the full expression that creates it, so no later statement can
           modify it and there is nothing for a truncated analysis to have missed. The copies
           this suppression was added for are the ones that can: a copy assigned into a variable
           and a parameter that could have been a reference both live on. Without the exception,
           resolving a callee that never returns -- which only happens when its own unit is in
           the same results directory -- silently deletes the report. *)
          report_unnecessary_copies ~intermediates_only:has_0_continue_program ~is_node_unexplored
            analysis_data non_disj_astate ;
          if not has_0_continue_program then
            report_unnecessary_parameter_copies analysis_data non_disj_astate ;
          if move_operation_copies proc_desc (Procdesc.get_proc_name proc_desc) non_disj_astate then
            { summary with
              non_disj=
                PulseNonDisjunctiveDomain.Summary.set_move_operation_copies true
                  summary.PulseSummary.non_disj }
          else summary
      | None ->
          PulseSummary.empty
    in
    let report_on_and_return_summaries summary =
      if Config.trace_topl then
        L.debug Analysis Quiet "ToplTrace: dropped %d disjuncts in %a@\n"
          (PulseTopl.Debug.get_dropped_disjuncts_count ())
          Procname.pp_unique_id
          (Procdesc.get_proc_name proc_desc) ;
      let summary_count = List.length summary.PulseSummary.pre_post_list in
      Stats.add_pulse_summaries_count summary_count ;
      if has_0_continue_program summary then Stats.incr_pulse_summaries_count_0_continue_program () ;
      if Config.pulse_log_summary_count then
        log_summary_count proc_name summary.PulseSummary.pre_post_list ;
      (* needed to record the stats corresponding to the metadata *)
      let metadata = DisjunctiveAnalyzer.get_cfg_metadata () in
      ( if Config.pulse_test_observability then
          let outcome = function
            | ContinueProgram _ ->
                "continue"
            | ExceptionRaised _ ->
                "exception"
            | Stopped (ExitProgram _) ->
                "exit"
            | Stopped (AbortProgram _) ->
                "manifest"
            | Stopped (ConditionalManifestIssue _) ->
                "conditional_manifest"
            | Stopped (LatentAbortProgram _ | LatentInvalidAccess _ | LatentSpecializedTypeIssue _)
              ->
                "latent"
          in
          PulseTestObservability.complete proc_name
            ~outcomes:(List.map summary.PulseSummary.pre_post_list ~f:outcome)
            ~dropped_disjuncts:(AbstractInterpreter.DisjunctiveMetadata.dropped_disjuncts metadata)
            ~interrupted_loops:(AbstractInterpreter.DisjunctiveMetadata.interrupted_loops metadata)
      ) ;
      Some summary
    in
    let exn_sink_node_opt = Procdesc.get_exn_sink proc_desc in
    let summaries_at_exn_sink =
      (* We extract postconditions from the exceptions sink. *)
      match exn_sink_node_opt with
      | Some esink_node ->
          with_html_debug_node esink_node ~desc:"pulse summary creation (for exception sink node)"
            ~f:(fun () ->
              process_postconditions ~convert_normal_to_exceptional:true esink_node
                (DisjunctiveAnalyzer.extract_post (Procdesc.Node.get_id esink_node) invariant_map) )
      | None ->
          PulseSummary.empty
    in
    let exit_node = Procdesc.get_exit_node proc_desc in
    with_html_debug_node exit_node ~desc:"pulse summary creation" ~f:(fun () ->
        let summaries_for_exit =
          process_postconditions ~convert_normal_to_exceptional:false exit_node
            (DisjunctiveAnalyzer.extract_post (Procdesc.Node.get_id exit_node) invariant_map)
        in
        let exit_esink_summaries = PulseSummary.join summaries_for_exit summaries_at_exn_sink in
        report_on_and_return_summaries exit_esink_summaries )
  in
  if not (PulseLoopCertificate.is_candidate proc_desc) then
    analyze_with ~invariant_map:(DisjunctiveAnalyzer.exec_pdesc analysis_data ~initial proc_desc)
  else
    let invariant_map, snapshots =
      LoopRecovery.record proc_desc ~f:(fun () ->
          RecordingAnalyzer.exec_pdesc analysis_data ~initial proc_desc )
    in
    let result = analyze_with ~invariant_map in
    (* the ordinary analysis, its summary and its diagnostics are complete *)
    LoopRecovery.replay analysis_data specialization ~exit_function proc_name proc_desc snapshots ;
    result


let analyze specialization ({InterproceduralAnalysis.proc_desc} as analysis_data) =
  let run () =
    PulseReport.with_specialization analysis_data specialization ~f:(fun () ->
        analyze_body specialization analysis_data )
  in
  if Config.pulse_test_observability then (
    PulseTestObservability.start proc_desc ;
    try run ()
    with exn ->
      IExn.reraise_after exn ~f:(fun () ->
          let reason =
            match exn with
            | Timer.Timeout _ ->
                "timeout"
            | Timer.TotalTimeout _ ->
                "total_timeout"
            | AboutToOOM ->
                "heap_budget"
            | _ ->
                "exception"
          in
          PulseTestObservability.incomplete (Procdesc.get_proc_name proc_desc) ~reason ) )
  else run ()


let checker ?specialization ({InterproceduralAnalysis.proc_desc; tenv} as analysis_data) =
  let open IOption.Let_syntax in
  if should_analyze tenv proc_desc then (
    DLS.set current_specialization specialization ;
    try
      match specialization with
      | None ->
          let+ pre_post_list = analyze None analysis_data in
          { PulseSummary.main= pre_post_list
          ; specialized= Specialization.Pulse.Map.empty
          ; failed= Specialization.Pulse.Map.empty }
      | Some (current_summary, Specialization.Pulse specialization) ->
          let+ pre_post_list = analyze (Some specialization) analysis_data in
          let specialized =
            Specialization.Pulse.Map.add specialization pre_post_list
              current_summary.PulseSummary.specialized
          in
          {current_summary with PulseSummary.specialized}
    with AboutToOOM ->
      (* We trigger GC to avoid skipping the next procedure that will be analyzed. *)
      Gc.major () ;
      (* Keep the summaries computed so far, but do not record the specialization as failed: the
         heap size depends on what was analyzed before, so a later attempt may succeed. *)
      Option.map specialization ~f:fst )
  else (
    if Config.pulse_test_observability then
      PulseTestObservability.incomplete
        (Procdesc.get_proc_name proc_desc)
        ~reason:
          ( if Procdesc.is_too_big Pulse ~max_cfg_size:Config.pulse_max_cfg_size proc_desc then
              "cfg_budget"
            else "configured_skip_or_initializer" ) ;
    None )


let is_already_specialized (Pulse specialization : Specialization.t) (summary : PulseSummary.t) =
  Specialization.Pulse.Map.mem specialization summary.specialized
  || PulseSummary.is_failed specialization summary


let mark_specialization_failed (Pulse specialization : Specialization.t) summary =
  PulseSummary.add_failed specialization summary

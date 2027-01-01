(*
 * Copyright (c) 2009-2013, Monoidics ltd.
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

open! IStd
module L = Logging

(** add Abstract instructions into the IR to give hints about when abstraction should be performed
*)
module AddAbstractionInstructions = struct
  let process pdesc =
    let open Procdesc in
    (* true if there is a succ node s.t.: it is an exit node, or the succ of >1 nodes *)
    let converging_node node =
      let is_exit node = match Node.get_kind node with Node.Exit_node -> true | _ -> false in
      let succ_nodes = Node.get_succs node in
      if List.exists ~f:is_exit succ_nodes then true
      else
        match succ_nodes with [] -> false | [h] -> List.length (Node.get_preds h) > 1 | _ -> false
    in
    let node_requires_abstraction node =
      match Node.get_kind node with
      | Node.Start_node | Node.Join_node ->
          false
      | Node.Exit_node | Node.Stmt_node _ | Node.Prune_node _ | Node.Skip_node _ ->
          converging_node node
    in
    let do_node node =
      let loc = Node.get_last_loc node in
      if node_requires_abstraction node then Node.append_instrs node [Sil.Metadata (Abstract loc)]
    in
    Procdesc.iter_nodes do_node pdesc
end

let objc_get_first_arg_typ = function
  | [(_, {Typ.desc= Tptr ({desc= Tstruct ((ObjcClass _ | ObjcProtocol _) as objc_class)}, _)})] ->
      Some objc_class
  | _ ->
      None


(** In ObjC, [NSObject.copy] returns the object returned by [copyWithZone:] on the given class. This
    method must be implemented if the class complies with [NSCopying] protocol. Since we don't have
    access to NSObject's code, to follow calls into [copyWithZone:], we replace such [copy] calls
    with calls to [copyWithZone] when i) such a method exists in the class and 2) class conforms to
    NSCopying protocol.

    TODO: handle calls into superclasses.

    Even though [NSObject] doesn't itself conform to [NSCopying], it supports the above pattern.
    Hence, we consider all subclasses that extend it to conform to the protocol. Similarly for:
    [mutableCopy] -> [mutableCopyWithZone:] for classes implementing [NSMutableCopying] protocol. *)
module ReplaceObjCCopy = struct
  type copy_kind =
    {protocol: string; method_name: string; method_with_zone: string; is_mutable: bool}

  let get_copy_kind_opt pname =
    let matches_nsobject_proc method_name =
      String.equal (Procname.get_method pname) method_name
      && Procname.get_class_type_name pname
         |> Option.exists ~f:(fun type_name -> String.equal (Typ.Name.name type_name) "NSObject")
    in
    if matches_nsobject_proc "copy" then
      Some
        { protocol= "NSCopying"
        ; method_name= "copy"
        ; method_with_zone= "copyWithZone:"
        ; is_mutable= false }
    else if matches_nsobject_proc "mutableCopy" then
      Some
        { protocol= "NSMutableCopying"
        ; method_name= "mutableCopy"
        ; method_with_zone= "mutableCopyWithZone:"
        ; is_mutable= true }
    else None


  let method_exists_in_sources pdesc ~method_name ~class_name =
    let pname = Procdesc.get_proc_name pdesc in
    let procs = SourceFiles.get_procs_in_file pname in
    List.exists procs ~f:(fun pn ->
        let class_name_opt = Procname.get_class_name pn in
        String.equal method_name (Procname.get_method pn)
        && Option.exists class_name_opt ~f:(String.equal class_name) )


  let get_replaced_instr {protocol; method_name; method_with_zone; is_mutable} pdesc tenv args
      ret_id_typ loc flags =
    match objc_get_first_arg_typ args with
    | Some cl ->
        let class_name = Typ.Name.name cl in
        if
          ( PatternMatch.ObjectiveC.conforms_to ~protocol tenv class_name
          || PatternMatch.ObjectiveC.implements "NSObject" tenv class_name )
          && method_exists_in_sources pdesc ~method_name:method_with_zone ~class_name
        then (
          let pname = Procname.make_objc_copyWithZone cl ~is_mutable in
          let function_exp = Exp.Const (Const.Cfun pname) in
          (* Zone parameter is ignored: Memory zones are no longer
             used by Objective-C. We still need to satisfy the
             signature though. *)
          L.(debug Capture Verbose) "REPLACING %s with '%s'@\n" method_name method_with_zone ;
          Some
            (Sil.Call
               ( ret_id_typ
               , function_exp
               , args @ [(Exp.null, StdTyp.Objc.pointer_to_nszone)]
               , loc
               , flags ) ) )
        else None
    | _ ->
        None


  let process tenv pdesc ret_id_typ callee args loc flags =
    get_copy_kind_opt callee
    |> Option.bind ~f:(fun copy_kind ->
        get_replaced_instr copy_kind pdesc tenv args ret_id_typ loc flags )
end

module ReplaceObjCOverridden = struct
  let may_be_super_call class_name_opt object_name =
    Option.exists class_name_opt ~f:(Typ.Name.equal object_name)


  let get_overridden_method_opt tenv ~caller_class_name ~callee args =
    let open IOption.Let_syntax in
    let* sup_class_name = Procname.get_class_type_name callee in
    let* sub_class_name = objc_get_first_arg_typ args in
    if
      PatternMatch.is_subtype tenv sub_class_name sup_class_name
      && not (may_be_super_call caller_class_name sub_class_name)
    then
      let callee' = Procname.replace_class callee sub_class_name in
      if Option.is_some (Procdesc.load callee') then Some callee' else None
    else None


  let process tenv caller ret_id_typ callee args loc flags =
    get_overridden_method_opt tenv
      ~caller_class_name:(Procname.get_class_type_name caller)
      ~callee args
    |> Option.map ~f:(fun overridden_method ->
        Logging.d_printfln_escaped "Replace overridden method %a to %a" Procname.pp callee
          Procname.pp overridden_method ;
        Sil.Call (ret_id_typ, Const (Cfun overridden_method), args, loc, flags) )
end

module ReplaceObjCMethodCall = struct
  let process tenv pdesc caller =
    let replace_method instr =
      match (instr : Sil.instr) with
      | Call (ret_id_typ, Const (Cfun callee), args, loc, flags) ->
          IOption.if_none_evalopt
            (ReplaceObjCCopy.process tenv pdesc ret_id_typ callee args loc flags) ~f:(fun () ->
              ReplaceObjCOverridden.process tenv caller ret_id_typ callee args loc flags )
          |> Option.value ~default:instr
      | _ ->
          instr
    in
    Procdesc.replace_instrs pdesc ~f:(fun node instr ->
        NodePrinter.with_session node ~kind:`ComputePre
          ~pp_name:(fun fmt -> Format.pp_print_string fmt "Replace ObjC method")
          ~f:(fun () -> replace_method instr) )
    |> ignore
end

(** Find synthetic (including access and bridge) Java methods in the procedure and inline them in
    the cfg.

    This is a horrible hack that inlines only *one* instruction ouf of the callee. This works only
    on some synthetic methods that have a particular shape. *)
module InlineJavaSyntheticMethods = struct
  (** Inline a synthetic (access or bridge) method. *)
  let inline_synthetic_method ((ret_id, _) as ret) etl pdesc loc_call : Sil.instr option =
    let found instr instr' =
      L.debug Analysis Verbose
        "inline_synthetic_method translated the call %a as %a (original instr %a)@\n" Procname.pp
        (Procdesc.get_proc_name pdesc)
        (Sil.pp_instr ~print_types:true Pp.text)
        instr'
        (Sil.pp_instr ~print_types:true Pp.text)
        instr ;
      Some instr'
    in
    let do_instr instr =
      match (instr, etl) with
      | Sil.Load {e= Exp.Lfield ({exp= Exp.Var _}, fn, ft); typ}, [(* getter for fields *) (e1, _)]
        ->
          let instr' =
            Sil.Load
              {id= ret_id; e= Exp.Lfield ({exp= e1; is_implicit= false}, fn, ft); typ; loc= loc_call}
          in
          found instr instr'
      | Sil.Load {e= Exp.Lfield ({exp= Exp.Lvar pvar}, fn, ft); typ}, [] when Pvar.is_global pvar ->
          (* getter for static fields *)
          let instr' =
            Sil.Load
              { id= ret_id
              ; e= Exp.Lfield ({exp= Exp.Lvar pvar; is_implicit= false}, fn, ft)
              ; typ
              ; loc= loc_call }
          in
          found instr instr'
      | Sil.Store {e1= Exp.Lfield (_, fn, ft); typ}, [(* setter for fields *) (e1, _); (e2, _)] ->
          let instr' =
            Sil.Store
              {e1= Exp.Lfield ({exp= e1; is_implicit= false}, fn, ft); typ; e2; loc= loc_call}
          in
          found instr instr'
      | Sil.Store {e1= Exp.Lfield ({exp= Exp.Lvar pvar; is_implicit= false}, fn, ft); typ}, [(e1, _)]
        when Pvar.is_global pvar ->
          (* setter for static fields *)
          let instr' =
            Sil.Store
              { e1= Exp.Lfield ({exp= Exp.Lvar pvar; is_implicit= false}, fn, ft)
              ; typ
              ; e2= e1
              ; loc= loc_call }
          in
          found instr instr'
      | Sil.Call (_, Exp.Const (Const.Cfun pn), etl', _, cf), _
        when Int.equal (List.length etl') (List.length etl) ->
          let instr' = Sil.Call (ret, Exp.Const (Const.Cfun pn), etl, loc_call, cf) in
          found instr instr'
      | Sil.Call (_, Exp.Const (Const.Cfun pn), etl', _, cf), _
        when Int.equal (List.length etl' + 1) (List.length etl) ->
          let etl1 =
            match List.rev etl with
            (* remove last element *)
            | _ :: l ->
                List.rev l
            | [] ->
                assert false
          in
          let instr' = Sil.Call (ret, Exp.Const (Const.Cfun pn), etl1, loc_call, cf) in
          found instr instr'
      | _ ->
          None
    in
    Procdesc.find_map_instrs ~f:do_instr pdesc


  let process pdesc =
    let is_generated_for_lambda proc_name =
      let method_name = Procname.get_method proc_name in
      String.is_substring ~substring:Config.java_lambda_marker_infix_generated_by_javalib
        method_name
      || String.is_prefix ~prefix:Config.java_lambda_marker_prefix_generated_by_javac method_name
    in
    let should_inline proc_name =
      (not (is_generated_for_lambda proc_name))
      &&
      match Attributes.load proc_name with
      | None ->
          false
      | Some attributes ->
          let is_access =
            match proc_name with
            | Procname.Java java_proc_name ->
                Procname.Java.is_access_method java_proc_name
            | _ ->
                false
          in
          let is_synthetic = attributes.is_synthetic_method in
          let is_bridge = attributes.is_bridge_method in
          is_access || is_bridge || is_synthetic
    in
    let instr_inline_synthetic_method _node (instr : Sil.instr) =
      match instr with
      | Call (ret_id_typ, Const (Cfun pn), etl, loc, _) when should_inline pn ->
          Option.bind (Procdesc.load pn) ~f:(fun proc_desc_callee ->
              inline_synthetic_method ret_id_typ etl proc_desc_callee loc )
          |> Option.value ~default:instr
      | _ ->
          instr
    in
    Procdesc.replace_instrs pdesc ~f:instr_inline_synthetic_method |> ignore
end

(** perform liveness analysis and insert Nullify/Remove_temps instructions into the IR to make it
    easy for analyses to do abstract garbage collection *)
module Liveness = struct
  module VarDomain = Liveness.Domain

  (** The locals whose address may already have been taken and that may be assigned further along
      some path. Liveness counts an assignment as a kill, so a local whose address was stored
      earlier is dead between that store and the assignment. Ending its scope there makes the
      assignment create a new cell that the stored address does not point at, and
      [h.pp = &p; p = &x; *h.pp] reads the old value of [p]. Keeping the local in scope until its
      last assignment makes the assignment write the cell that the stored address points at. Before
      its address is taken nothing can point at the local, and a new cell is harmless.
      [VariableLifetimeBegins] starts a new object and ends both ranges, so a local declared with an
      initializer in a loop body is still a new cell in each iteration. The frontend emits no
      [VariableLifetimeBegins] for a declaration without an initializer: such a local keeps its cell
      across iterations once its address is taken. *)
  module WrittenLater = struct
    (** the local that [instr] assigns as a whole *)
    let assigned_pvar (instr : Sil.instr) =
      match instr with
      | Store {e1= Lvar pvar} ->
          Some pvar
      | Call (_, _, actuals, _, {CallFlags.cf_assign_last_arg= true}) -> (
        match List.last actuals with Some (Exp.Lvar pvar, _) -> Some pvar | _ -> None )
      | _ ->
          None


    module Vars = AbstractDomain.FiniteSet (Var)

    (** the assignments reached along normal successors, and those reached through an exceptional
        successor (a handler) *)
    module Domain = AbstractDomain.PairWithBottom (Vars) (Vars)

    module TransferFunctions (CFG : ProcCfg.S) = struct
      module CFG = CFG
      module Domain = Domain

      (** the address-taken locals that are assigned somewhere in the procedure *)
      type analysis_data = Pvar.Set.t

      let exec_instr (normal, exn) assigned_address_taken _ _ (instr : Sil.instr) =
        let normal =
          match instr with
          | Metadata (VariableLifetimeBegins {pvar}) ->
              Vars.remove (Var.of_pvar pvar) normal
          | _ -> (
            match assigned_pvar instr with
            | Some pvar when Pvar.Set.mem pvar assigned_address_taken ->
                Vars.add (Var.of_pvar pvar) normal
            | _ ->
                normal )
        in
        (* any instruction of the node may throw to the handler, so its assignments are reached from
           before the instruction too; the normal successors' facts stay killed *)
        (Vars.union normal exn, exn)


      let join_all astates ~into =
        List.fold astates ~init:into ~f:(fun acc astate ->
            Some (Option.value_map acc ~default:astate ~f:(fun acc -> Domain.join acc astate)) )


      let filter_normal (normal, _) = (normal, Vars.bottom)

      let filter_exceptional (_, exn) = (Vars.bottom, exn)

      let transform_on_exceptional_edge (normal, _) = (Vars.bottom, normal)

      let pp_session_name _node fmt = Format.pp_print_string fmt "written later"
    end

    module CFG = ProcCfg.Backward (ProcCfg.Exceptional)
    module Iter = AbstractInterpreter.MakeBackwardRPO (TransferFunctions (CFG))

    (** forward: the locals whose address may have been taken so far, by the rules of [AddressTaken]
    *)
    module TakenSoFar (CFG : ProcCfg.S) = struct
      module CFG = CFG
      module Domain = AddressTaken.Domain
      module Taken = AddressTaken.TransferFunctions (CFG)

      type analysis_data = unit

      let exec_instr astate () node idx (instr : Sil.instr) =
        match instr with
        | Metadata (VariableLifetimeBegins {pvar}) ->
            Domain.remove pvar astate
        | _ ->
            Taken.exec_instr astate () node idx instr


      let pp_session_name _node fmt = Format.pp_print_string fmt "address taken so far"
    end

    module TakenIter = AbstractInterpreter.MakeRPO (TakenSoFar (ProcCfg.Exceptional))

    type t =
      { written: Domain.t AbstractInterpreter.State.t Iter.InvariantMap.t
      ; taken: AddressTaken.Domain.t AbstractInterpreter.State.t TakenIter.InvariantMap.t }

    (** [None] when no address-taken local is assigned, which is the common case. The locals a
        closure captured by reference never leave the scope early and are left out. *)
    let compute proc_desc ~address_taken ~captured_by_ref =
      let assigned_address_taken =
        if AddressTaken.Domain.is_empty address_taken then Pvar.Set.empty
        else
          Procdesc.fold_instrs proc_desc ~init:Pvar.Set.empty ~f:(fun acc _node instr ->
              match assigned_pvar instr with
              | Some pvar
                when AddressTaken.Domain.mem pvar address_taken
                     && not (Pvar.Set.mem pvar captured_by_ref) ->
                  Pvar.Set.add pvar acc
              | _ ->
                  acc )
      in
      if Pvar.Set.is_empty assigned_address_taken then None
      else
        let written =
          Iter.exec_cfg (CFG.from_pdesc proc_desc) ~initial:Domain.bottom assigned_address_taken
        in
        let taken =
          TakenIter.exec_cfg
            (ProcCfg.Exceptional.from_pdesc proc_desc)
            ~initial:AddressTaken.Domain.empty ()
        in
        Some {written; taken}


    let add_kept written taken vars =
      Vars.fold
        (fun var vars ->
          match Var.get_pvar var with
          | Some pvar when AddressTaken.Domain.mem pvar taken ->
              VarDomain.add var vars
          | _ ->
              vars )
        written vars


    (* note: [written] is backward, so its post and pre are reversed; as in liveness, the state
       before a node is the normal part, which already holds the handlers' assignments, and the
       state after it joins both parts *)
    let add_before t node_id vars =
      match t with
      | None ->
          vars
      | Some {written; taken} -> (
        match (Iter.extract_post node_id written, TakenIter.extract_pre node_id taken) with
        | Some (written, _), Some taken ->
            add_kept written taken vars
        | _ ->
            vars )


    let add_after t node_id vars =
      match t with
      | None ->
          vars
      | Some {written; taken} -> (
        match (Iter.extract_pre node_id written, TakenIter.extract_post node_id taken) with
        | Some (normal, exn), Some taken ->
            add_kept (Vars.union normal exn) taken vars
        | _ ->
            vars )
  end

  (** computes the non-nullified reaching definitions at the end of each node by building on the
      results of a liveness analysis to be precise, what we want to compute is:

      to_nullify := (live_before U non_nullifed_reaching_defs) - live_after

      non_nullified_reaching_defs := non_nullified_reaching_defs - to_nullify

      Note that this can't be done with by combining the results of reaching definitions and
      liveness after the fact, nor can it be done with liveness alone. We will insert nullify
      instructions for each pvar in to_nullify afer we finish the analysis. Nullify instructions
      speed up the analysis by enabling it to GC state that will no longer be read. *)
  module NullifyTransferFunctions = struct
    (** (reaching non-nullified vars) * (vars to nullify) *)
    module Domain = AbstractDomain.Pair (VarDomain) (VarDomain)

    module CFG = ProcCfg.Exceptional

    type analysis_data = Liveness.t * WrittenLater.t option

    let postprocess ((reaching_defs, _) as astate) node (liveness_inv_map, written_later) =
      let node_id = Procdesc.Node.get_id (CFG.Node.underlying_node node) in
      match
        (Liveness.live_before node_id liveness_inv_map, Liveness.live_after node_id liveness_inv_map)
      with
      | Some live_before, Some live_after ->
          let live_before = WrittenLater.add_before written_later node_id live_before in
          let live_after = WrittenLater.add_after written_later node_id live_after in
          let to_nullify = VarDomain.diff (VarDomain.union live_before reaching_defs) live_after in
          let reaching_defs' = VarDomain.diff reaching_defs to_nullify in
          (reaching_defs', to_nullify)
      | _, _ ->
          astate


    let last_instr_in_node =
      let cache_node =
        DLS.new_key (fun () -> Procdesc.Node.dummy (Procname.from_string_c_fun ""))
      in
      let cache_instr = DLS.new_key (fun () -> Sil.skip_instr) in
      fun node ->
        let get_last_instr () =
          CFG.instrs node |> Instrs.last |> Option.value ~default:Sil.skip_instr
        in
        if phys_equal node (DLS.get cache_node) then DLS.get cache_instr
        else
          let last_instr = get_last_instr () in
          DLS.set cache_node node ;
          DLS.set cache_instr last_instr ;
          last_instr


    let is_last_instr_in_node instr node = phys_equal (last_instr_in_node node) instr

    let exec_instr ((active_defs, to_nullify) as astate) analysis_data node _ (instr : Sil.instr) =
      let astate' =
        match instr with
        | Load {id= lhs_id} ->
            (VarDomain.add (Var.of_id lhs_id) active_defs, to_nullify)
        | Call ((id, _), _, actuals, _, {CallFlags.cf_assign_last_arg}) ->
            let active_defs = VarDomain.add (Var.of_id id) active_defs in
            let active_defs =
              if cf_assign_last_arg then
                match IList.split_last_rev actuals with
                | Some ((Exp.Lvar pvar, _), _) ->
                    VarDomain.add (Var.of_pvar pvar) active_defs
                | _ ->
                    active_defs
              else active_defs
            in
            (active_defs, to_nullify)
        | Store {e1= Exp.Lvar lhs_pvar} ->
            (VarDomain.add (Var.of_pvar lhs_pvar) active_defs, to_nullify)
        | Metadata (VariableLifetimeBegins {pvar}) ->
            (VarDomain.add (Var.of_pvar pvar) active_defs, to_nullify)
        | Store _
        | Prune _
        | Metadata
            ( Abstract _
            | CatchEntry _
            | ExitScope _
            | LoopBackEdge _
            | LoopEntry _
            | LoopExit _
            | Skip
            | TryEntry _
            | TryExit _
            | UnevaluatedMention _ ) ->
            astate
        | Metadata (Nullify _) ->
            L.die InternalError
              "%a: found NULLIFY instructions while doing the nullify pre-analysis; did the \
               pre-analysis run twice?"
              Procname.pp
              (Procdesc.Node.get_proc_name node)
      in
      if is_last_instr_in_node instr node then postprocess astate' node analysis_data else astate'


    let pp_session_name _node fmt = Format.pp_print_string fmt "nullify"
  end

  module NullifyAnalysis = AbstractInterpreter.MakeRPO (NullifyTransferFunctions)

  (** The locals that a closure built in this procedure captured BY REFERENCE. The closure reads
      them when it runs, which can be long after the capture, but liveness cannot see that read: the
      call site passes the closure, not the variable. Without this they are nullified and their
      scope exited right after the capture, and an assignment to one of them afterwards creates a
      fresh cell that the closure does not point at -- so the closure goes on reading the value the
      variable held when it was captured, and `close(fd); fd = other;` under a guard lambda looks
      like a double close.

      A capture BY VALUE copies into the closure and is unaffected, which is also how the two are
      told apart here: the frontend records a by-reference capture as the variable's address
      ([Lvar pvar]) and a by-value one as the temporary holding the copy. *)
  let captured_by_ref_pvars proc_desc =
    Procdesc.fold_instrs proc_desc ~init:Pvar.Set.empty ~f:(fun acc _node instr ->
        List.fold (Sil.exps_of_instr instr) ~init:acc ~f:(fun acc exp ->
            Exp.fold_captured exp acc ~f:(fun acc (captured_exp : Exp.t) ->
                match captured_exp with Lvar pvar -> Pvar.Set.add pvar acc | _ -> acc ) ) )


  let add_nullify_instrs proc_desc liveness_inv_map =
    let address_taken_vars =
      if Procname.is_java (Procdesc.get_proc_name proc_desc) then AddressTaken.Domain.empty
        (* can't take the address of a variable in Java *)
      else
        let initial = AddressTaken.Domain.empty in
        match AddressTaken.Analyzer.compute_post () ~initial proc_desc with
        | Some post ->
            post
        | None ->
            AddressTaken.Domain.empty
    in
    let nullify_proc_cfg = ProcCfg.Exceptional.from_pdesc proc_desc in
    let initial = (VarDomain.bottom, VarDomain.bottom) in
    (* only nullify pvars that are local; don't nullify those that can escape, and treat a local
       a closure captured by reference as one of those: it is still read, through the closure,
       after liveness believes it dead *)
    let captured_by_ref = captured_by_ref_pvars proc_desc in
    let written_later =
      WrittenLater.compute proc_desc ~address_taken:address_taken_vars ~captured_by_ref
    in
    let nullify_inv_map =
      NullifyAnalysis.exec_cfg nullify_proc_cfg (liveness_inv_map, written_later) ~initial
    in
    let is_local pvar =
      (not (Liveness.is_always_in_scope proc_desc pvar)) && not (Pvar.Set.mem pvar captured_by_ref)
    in
    let prepend_node_nullify_instructions loc pvars instrs =
      List.fold pvars ~init:instrs ~f:(fun instrs pvar ->
          if is_local pvar && not (Pvar.is_artificial pvar) then
            Sil.Metadata (Nullify (pvar, loc)) :: instrs
          else instrs )
    in
    let node_deadvars_instruction loc vars =
      let local_vars =
        List.rev_filter vars ~f:(function
          | Var.ProgramVar pvar ->
              is_local pvar
          | Var.LogicalVar _ ->
              true )
      in
      if List.is_empty local_vars then None else Some (Sil.Metadata (ExitScope (local_vars, loc)))
    in
    Container.iter nullify_proc_cfg ~fold:ProcCfg.Exceptional.fold_nodes ~f:(fun node ->
        match NullifyAnalysis.extract_post (ProcCfg.Exceptional.Node.id node) nullify_inv_map with
        | Some (_, to_nullify) ->
            let dead_vars, pvars_to_nullify =
              VarDomain.fold
                (fun var (dead_vars, pvars_to_nullify) ->
                  let dead_vars = if Var.is_artificial var then dead_vars else var :: dead_vars in
                  let pvars_to_nullify =
                    match Var.get_pvar var with
                    | Some pvar when not (AddressTaken.Domain.mem pvar address_taken_vars) ->
                        (* We nullify all address taken variables at the end of the procedure. This is
                           to avoid setting heap values to 0 that may be aliased somewhere else. *)
                        pvar :: pvars_to_nullify
                    | _ ->
                        pvars_to_nullify
                  in
                  (dead_vars, pvars_to_nullify) )
                to_nullify ([], [])
            in
            let loc = Procdesc.Node.get_last_loc node in
            Option.to_list (node_deadvars_instruction loc dead_vars)
            |> prepend_node_nullify_instructions loc pvars_to_nullify
            |> Procdesc.Node.append_instrs node
        | None ->
            () ) ;
    (* nullify all address taken variables at the end of the procedure *)
    if not (AddressTaken.Domain.is_empty address_taken_vars) then
      let exit_node = ProcCfg.Exceptional.exit_node nullify_proc_cfg in
      let exit_loc = Procdesc.Node.get_last_loc exit_node in
      prepend_node_nullify_instructions exit_loc
        (AddressTaken.Domain.elements address_taken_vars)
        []
      |> Procdesc.Node.append_instrs exit_node


  let process proc_desc =
    let liveness_inv_map = Liveness.compute proc_desc in
    add_nullify_instrs proc_desc liveness_inv_map
end

(** pre-analysis to cut control flow after calls to functions whose type indicates they do not
    return *)
module NoReturn = struct
  let has_noreturn_call tenv node =
    Procdesc.Node.get_instrs node
    |> Instrs.exists ~f:(fun (instr : Sil.instr) ->
        match instr with
        | Call (_, Const (Cfun proc_name), _, _, _) ->
            Attributes.is_no_return proc_name
            || NoReturnModels.dispatch tenv proc_name |> Option.value ~default:false
        | _ ->
            false )


  let process tenv proc_desc =
    let exit_node = Procdesc.get_exit_node proc_desc in
    Procdesc.iter_nodes
      (fun node ->
        if has_noreturn_call tenv node then
          Procdesc.set_succs node ~normal:(Some [exit_node]) ~exn:None )
      proc_desc
end

module InjectTraitInterfaceConstinit = struct
  let update_ident_generator pdesc =
    let idents =
      Procdesc.fold_instrs pdesc ~init:Ident.Set.empty ~f:(fun acc _ instr ->
          List.fold (Sil.exps_of_instr instr) ~init:acc ~f:(fun acc exp ->
              Sequence.fold (Exp.free_vars exp) ~init:acc ~f:(fun acc ident ->
                  Ident.Set.add ident acc ) ) )
    in
    Ident.update_name_generator (Ident.Set.elements idents)


  let inject_trait_interface_constinit tenv pdesc =
    let extra_supers =
      let pname = Procdesc.get_proc_name pdesc in
      Option.value_map (Procname.get_class_type_name pname) ~default:[] ~f:(fun name ->
          Tenv.get_hack_direct_used_traits_interfaces tenv name )
    in
    if not (List.is_empty extra_supers) then
      match Procdesc.get_pvar_formals pdesc with
      | (this_pvar, this_typ) :: _ ->
          update_ident_generator pdesc ;
          let entry_node = Procdesc.get_start_node pdesc in
          let instrs =
            let loc = Procdesc.Node.get_loc entry_node in
            let this_id = Ident.create_fresh Ident.knormal in
            let this_load = Sil.Load {id= this_id; e= Lvar this_pvar; typ= this_typ; loc} in
            let constinit_calls =
              let ret_typ = Procdesc.get_ret_type pdesc in
              let arg = [(Exp.Var this_id, this_typ)] in
              List.map extra_supers ~f:(fun (trait_or_interface, super) ->
                  let is_trait =
                    match trait_or_interface with `Trait -> true | `Interface -> false
                  in
                  let ret_id = Ident.create_none () in
                  let constinit = Procname.get_hack_static_constinit ~is_trait super in
                  Sil.Call ((ret_id, ret_typ), Const (Cfun constinit), arg, loc, CallFlags.default) )
            in
            this_load :: constinit_calls
          in
          let succs = Procdesc.Node.get_succs entry_node in
          List.iter succs ~f:(fun succ -> Procdesc.Node.prepend_instrs succ instrs)
      | [] ->
          L.internal_error "Error loading the `$this` formal from constinit@\n"


  let process tenv pdesc =
    NodePrinter.with_session (Procdesc.get_start_node pdesc) ~kind:`ComputePre
      ~pp_name:(fun fmt -> Format.pp_print_string fmt "Inject trait/interface constinit")
      ~f:(fun () -> inject_trait_interface_constinit tenv pdesc)
end

(** pre-analysis to remove nodes unreachable from start node *)
module RemoveDeadNodes = struct
  let process proc_desc =
    let visited = Procdesc.NodeHashSet.create 16 in
    let queue = Queue.create ~capacity:(Procdesc.size proc_desc) () in
    let visit n = Procdesc.NodeHashSet.add n visited in
    let enqueue n = Queue.enqueue queue n in
    enqueue (Procdesc.get_start_node proc_desc) ;
    let rec bfs () =
      match Queue.dequeue queue with
      | None ->
          ()
      | Some n when Procdesc.NodeHashSet.mem visited n ->
          bfs ()
      | Some n ->
          visit n ;
          Procdesc.Node.get_succs n @ Procdesc.Node.get_exn n |> List.iter ~f:enqueue ;
          bfs ()
    in
    bfs () ;
    (* do not remove the exit/exn nodes *)
    Procdesc.get_exit_node proc_desc |> visit ;
    Procdesc.get_exn_sink proc_desc |> Option.iter ~f:visit ;
    (* remove unvisited nodes *)
    Procdesc.get_nodes proc_desc
    |> List.filter ~f:(fun n -> not (Procdesc.NodeHashSet.mem visited n))
    |> List.iter ~f:(Procdesc.remove_node proc_desc)
end

let do_preanalysis tenv pdesc =
  NodePrinter.with_html_printing_disabled_if (not Config.preanalysis_html) ~f:(fun () ->
      let proc_name = Procdesc.get_proc_name pdesc in
      if Procname.is_java proc_name || Procname.is_csharp proc_name then
        InlineJavaSyntheticMethods.process pdesc ;
      (* NOTE: It is important that this preanalysis stays before Liveness *)
      if not (Procname.is_java proc_name || Procname.is_csharp proc_name) then
        (* Apply dynamic selection of copy and overriden methods *)
        ReplaceObjCMethodCall.process tenv pdesc proc_name ;
      if Procname.is_hack_constinit proc_name then InjectTraitInterfaceConstinit.process tenv pdesc ;
      Liveness.process pdesc ;
      AddAbstractionInstructions.process pdesc ;
      if Procname.is_java proc_name then Devirtualizer.process pdesc tenv ;
      NoReturn.process tenv pdesc ;
      RemoveDeadNodes.process pdesc )

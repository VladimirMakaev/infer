(*
 * Copyright (c) Meta Platforms, Inc. and affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

open! IStd
open PulseBasicInterface
module Domain = PulseAbductiveDomain
module Execution = PulseExecutionDomain
module Path = PulsePathContext

let program_vars exp =
  Sequence.fold (Exp.program_vars exp) ~init:Pvar.Set.empty ~f:(fun vars pvar ->
      Pvar.Set.add pvar vars )


let load_definitions proc_desc =
  Procdesc.fold_instrs proc_desc ~init:(Ident.Map.empty, Ident.Set.empty)
    ~f:(fun (definitions, conflicting) _ instr ->
      match instr with
      | Sil.Load {id; e} when not (Ident.Set.mem id conflicting) -> (
        match Ident.Map.find_opt id definitions with
        | None ->
            (Ident.Map.add id e definitions, conflicting)
        | Some previous when Exp.equal previous e ->
            (definitions, conflicting)
        | Some _ ->
            (Ident.Map.remove id definitions, Ident.Set.add id conflicting) )
      | _ ->
          (definitions, conflicting) )
  |> fst


let reads definitions exp =
  let rec visit depth seen exp =
    let direct = program_vars exp in
    if depth > 8 then direct
    else
      Sequence.fold (Exp.free_vars exp) ~init:direct ~f:(fun vars id ->
          if Ident.Set.mem id seen then vars
          else
            match Ident.Map.find_opt id definitions with
            | None ->
                vars
            | Some loaded ->
                Pvar.Set.union vars (visit (depth + 1) (Ident.Set.add id seen) loaded) )
  in
  visit 0 Ident.Set.empty exp


let is_self_step definitions pvar rhs =
  let rec loaded_from_pvar = function
    | Exp.Cast (_, exp) ->
        loaded_from_pvar exp
    | Exp.Var id ->
        Option.exists (Ident.Map.find_opt id definitions) ~f:(fun exp ->
            match Exp.ignore_cast exp with Exp.Lvar source -> Pvar.equal source pvar | _ -> false )
    | _ ->
        false
  in
  match Exp.ignore_cast rhs with
  | Exp.BinOp ((PlusA _ | MinusA _ | PlusPI | MinusPI), value, Const (Cint step)) ->
      loaded_from_pvar value && not (IntLit.iszero step)
  | _ ->
      false


let escaped_variables proc_desc =
  (* Address-taking anywhere in the procedure excludes indirect writes through aliases. A direct
     scalar load/store is not address-taking; neither are references in lifetime metadata. *)
  Procdesc.fold_instrs proc_desc ~init:Pvar.Set.empty ~f:(fun escaped _ instr ->
      let add exp escaped = Pvar.Set.union escaped (program_vars exp) in
      match instr with
      | Sil.Load {e= Lvar _} ->
          escaped
      | Load {e} ->
          add e escaped
      | Store {e1= Lvar _; e2} ->
          add e2 escaped
      | Store {e1; e2} ->
          add e2 (add e1 escaped)
      | Call (_, callee, actuals, _, _) ->
          List.fold actuals ~init:(add callee escaped) ~f:(fun escaped (actual, _) ->
              add actual escaped )
      | Prune (exp, _, _, _) ->
          add exp escaped
      | Metadata _ ->
          escaped )


let node_use_def definitions node =
  let use_exp exp (used, defined) =
    (Pvar.Set.union used (Pvar.Set.diff (reads definitions exp) defined), defined)
  in
  Instrs.fold (Procdesc.Node.get_instrs node) ~init:(Pvar.Set.empty, Pvar.Set.empty)
    ~f:(fun state instr ->
      match instr with
      | Sil.Load {e} ->
          use_exp e state
      | Store {e1= Lvar pvar; e2} ->
          let used, defined = use_exp e2 state in
          (used, Pvar.Set.add pvar defined)
      | Store {e1; e2} ->
          use_exp e2 (use_exp e1 state)
      | Call (_, callee, actuals, _, _) ->
          List.fold actuals ~init:(use_exp callee state) ~f:(fun state (actual, _) ->
              use_exp actual state )
      | Prune (exp, _, _, _) ->
          use_exp exp state
      | Metadata _ ->
          state )


let live_at_head definitions head nodes =
  (* Compute ordinary backward liveness within this loop, not all variables mentioned by it.
     Give up conservatively on oversized CFGs or a propagation that exhausts its budget. *)
  if Procdesc.NodeSet.cardinal nodes > 256 then Pvar.Set.empty
  else
    let use_defs =
      Procdesc.NodeSet.fold
        (fun node map -> Procdesc.NodeMap.add node (node_use_def definitions node) map)
        nodes Procdesc.NodeMap.empty
    in
    let rec propagate remaining live =
      if remaining <= 0 then Pvar.Set.empty
      else
        let live, changed =
          Procdesc.NodeSet.fold
            (fun node (live, changed) ->
              let successors = Procdesc.Node.get_succs node @ Procdesc.Node.get_exn node in
              let after =
                List.fold successors ~init:Pvar.Set.empty ~f:(fun after successor ->
                    Pvar.Set.union after
                      (Option.value
                         (Procdesc.NodeMap.find_opt successor live)
                         ~default:Pvar.Set.empty ) )
              in
              let used, defined = Procdesc.NodeMap.find node use_defs in
              let before = Pvar.Set.union used (Pvar.Set.diff after defined) in
              let previous =
                Option.value (Procdesc.NodeMap.find_opt node live) ~default:Pvar.Set.empty
              in
              ( Procdesc.NodeMap.add node before live
              , changed || not (Pvar.Set.equal before previous) ) )
            nodes (live, false)
        in
        if changed then propagate (remaining - 1) live
        else Option.value (Procdesc.NodeMap.find_opt head live) ~default:Pvar.Set.empty
    in
    propagate 64 Procdesc.NodeMap.empty


let carried_variables_with definitions escaped head nodes =
  let candidates, unsupported =
    Procdesc.NodeSet.fold
      (fun node acc ->
        Instrs.fold (Procdesc.Node.get_instrs node) ~init:acc
          ~f:(fun (candidates, unsupported) instr ->
            match instr with
            | Sil.Store {e1= Lvar pvar; e2; typ}
              when Pvar.is_local pvar && not (Pvar.is_return pvar) ->
                let scalar = match typ.Typ.desc with Tint _ | Tptr _ -> true | _ -> false in
                if scalar && (not (Typ.is_volatile typ.quals)) && is_self_step definitions pvar e2
                then (Pvar.Set.add pvar candidates, unsupported)
                else (candidates, Pvar.Set.add pvar unsupported)
            | _ ->
                (candidates, unsupported) ) )
      nodes (Pvar.Set.empty, Pvar.Set.empty)
  in
  let excluded = Pvar.Set.union unsupported escaped in
  Pvar.Set.inter (Pvar.Set.diff candidates excluded) (live_at_head definitions head nodes)


let carried_variables proc_desc head nodes =
  carried_variables_with (load_definitions proc_desc) (escaped_variables proc_desc) head nodes


let loop_carried = DLS.new_key (fun () -> lazy Procdesc.NodeMap.empty)

let () =
  AnalysisGlobalState.register_dls_with_proc_desc_and_tenv loop_carried ~init:(fun proc_desc _ ->
      lazy
        (let definitions = load_definitions proc_desc in
         let escaped = escaped_variables proc_desc in
         Procdesc.Loop.get_loop_head_to_source_nodes proc_desc
         |> Procdesc.Loop.get_loop_head_to_loop_nodes
         |> Procdesc.NodeMap.mapi (fun head nodes ->
             carried_variables_with definitions escaped head nodes ) ) )


let latest_continuing disjuncts =
  List.fold disjuncts ~init:None ~f:(fun latest (execution, (path : Path.t)) ->
      match execution with
      | Execution.ContinueProgram astate -> (
        match latest with
        | Some (_, previous) when Timestamp.compare previous.Path.timestamp path.timestamp >= 0 ->
            latest
        | _ ->
            Some (astate, path) )
      | Execution.ExceptionRaised _ | Execution.Stopped _ ->
          latest )


let havoc_carried carried node path astate =
  Pvar.Set.fold
    (fun pvar astate ->
      match
        if Pvar.is_local pvar && not (Pvar.is_return pvar) then
          Domain.Stack.find_opt (Var.of_pvar pvar) astate
        else None
      with
      | None ->
          astate
      | Some origin -> (
          let address, history = ValueOrigin.addr_hist origin in
          match Domain.Memory.find_edge_opt address Dereference astate with
          | None ->
              astate
          | Some (_, value_history) ->
              Domain.Memory.add_edge path (address, history) Dereference
                (AbstractValue.mk_fresh (), value_history)
                (Procdesc.Node.get_loc node) astate ) )
    carried astate


let seed node disjuncts =
  let open IOption.Let_syntax in
  let* carried = Procdesc.NodeMap.find_opt node (Lazy.force (DLS.get loop_carried)) in
  let* original, path = latest_continuing disjuncts in
  let astate = havoc_carried carried node path original in
  if phys_equal original astate then None
  else
    (* Refresh storage, not immutable loaded values: derived IDs, unrelated cells and pointee
       mutations remain intact. Ordinary head transfer reloads the guard from the new storage. *)
    Some
      ( Execution.ContinueProgram (Domain.init_loop_header_info (Procdesc.Node.get_id node) astate)
      , path )

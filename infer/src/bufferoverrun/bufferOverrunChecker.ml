(*
 * Copyright (c) 2016-present, Programming Research Laboratory (ROPAS)
 *                             Seoul National University, Korea
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

open! IStd
open! AbstractDomain.Types
module BoSummary = BufferOverrunAnalysisSummary
module BoUtils = BufferOverrunUtils
module CFG = BufferOverrunAnalysis.CFG
module Dom = BufferOverrunDomain
module F = Format
module L = Logging
module Models = BufferOverrunModels
module PO = BufferOverrunProofObligations
module Sem = BufferOverrunSemantics
module Trace = BufferOverrunTrace

module UnusedBranch = struct
  type t = {node: CFG.Node.t; location: Location.t; condition: Exp.t; true_branch: bool}

  let report {InterproceduralAnalysis.proc_desc; err_log} {location; condition; true_branch} =
    let desc =
      let err_desc =
        let i = match condition with Exp.Const (Const.Cint i) -> i | _ -> IntLit.zero in
        Localise.desc_condition_always_true_false i None location
      in
      F.asprintf "%a" Localise.pp_error_desc err_desc
    in
    let issue_type =
      if true_branch then IssueType.condition_always_false else IssueType.condition_always_true
    in
    let ltr = [Errlog.make_trace_element 0 location "Here" []] in
    Reporting.log_issue proc_desc err_log ~loc:location ~ltr BufferOverrunChecker issue_type desc
end

module UnusedBranches = struct
  type t = UnusedBranch.t list

  let empty = []

  let report analysis_data unused_branches =
    List.iter unused_branches ~f:(UnusedBranch.report analysis_data)
end

module UnreachableStatement = struct
  type t = {location: Location.t}

  let report {InterproceduralAnalysis.proc_desc; err_log} {location} =
    let ltr = [Errlog.make_trace_element 0 location "Here" []] in
    Reporting.log_issue proc_desc err_log ~loc:location ~ltr BufferOverrunChecker
      IssueType.unreachable_code_after "Unreachable code after statement"
end

module UnreachableStatements = struct
  type t = UnreachableStatement.t list

  let empty = []

  let report analysis_data unreachable_statements =
    List.iter unreachable_statements ~f:(UnreachableStatement.report analysis_data)
end

module Checks = struct
  type t =
    { cond_set: PO.ConditionSet.checked_t
    ; unused_branches: UnusedBranches.t
    ; unreachable_statements: UnreachableStatements.t }

  let empty =
    { cond_set= PO.ConditionSet.empty
    ; unused_branches= UnusedBranches.empty
    ; unreachable_statements= UnreachableStatements.empty }
end

module ExitStatement = struct
  (* check that we are the last significant instruction
   * of a procedure (no more significant instruction)
   * or of a block (goes directly to a node with multiple predecessors)
   *)
  let rec is_end_of_block_or_procedure (cfg : CFG.t) node rem_instrs =
    Instrs.for_all rem_instrs ~f:Sil.instr_is_auxiliary
    &&
    match IContainer.singleton_or_more node ~fold:(CFG.fold_succs cfg) with
    | IContainer.Empty ->
        true
    | Singleton succ ->
        (* [succ] is a join, i.e. [node] is the end of a block *)
        IContainer.mem_nth succ 1 ~fold:(CFG.fold_preds cfg)
        || is_end_of_block_or_procedure cfg succ (CFG.instrs succ)
    | More ->
        false
end

let add_unreachable_code (cfg : CFG.t) (node : CFG.Node.t) instr rem_instrs (checks : Checks.t) =
  match instr with
  | Sil.Prune (_, _, _, (Ik_land_lor | Ik_bexp)) ->
      checks
  | Sil.Prune (condition, location, true_branch, _) ->
      let unused_branch = UnusedBranch.{node; location; condition; true_branch} in
      {checks with unused_branches= unused_branch :: checks.unused_branches}
  (* special case for `exit` when we're at the end of a block / procedure *)
  | Sil.Call (_, Const (Cfun pname), _, _, _)
    when String.equal (Procname.get_method pname) "exit"
         && ExitStatement.is_end_of_block_or_procedure cfg node rem_instrs ->
      checks
  | _ ->
      let location = Sil.location_of_instr instr in
      let unreachable_statement = UnreachableStatement.{location} in
      {checks with unreachable_statements= unreachable_statement :: checks.unreachable_statements}


let check_binop_array_access :
       IntegerWidths.t
    -> is_plus:bool
    -> e1:Exp.t
    -> e2:Exp.t
    -> Location.t
    -> Dom.Mem.t
    -> PO.ConditionSet.checked_t
    -> PO.ConditionSet.checked_t =
 fun integer_type_widths ~is_plus ~e1 ~e2 location mem cond_set ->
  let arr = Sem.eval integer_type_widths e1 mem in
  let idx = Sem.eval integer_type_widths e2 mem in
  let latest_prune = Dom.Mem.get_latest_prune mem in
  BoUtils.Check.array_access ~arr ~idx ~is_plus ~last_included:false ~latest_prune location cond_set


let check_binop :
       IntegerWidths.t
    -> bop:Binop.t
    -> e1:Exp.t
    -> e2:Exp.t
    -> Location.t
    -> Dom.Mem.t
    -> PO.ConditionSet.checked_t
    -> PO.ConditionSet.checked_t =
 fun integer_type_widths ~bop ~e1 ~e2 location mem cond_set ->
  match bop with
  | Binop.PlusPI ->
      check_binop_array_access integer_type_widths ~is_plus:true ~e1 ~e2 location mem cond_set
  | Binop.MinusPI ->
      check_binop_array_access integer_type_widths ~is_plus:false ~e1 ~e2 location mem cond_set
  | _ ->
      cond_set


let check_expr_for_array_access :
       ?sub_expr_only:bool
    -> reduce_index_sums:bool
    -> IntegerWidths.t
    -> Exp.t
    -> Location.t
    -> Dom.Mem.t
    -> PO.ConditionSet.checked_t
    -> PO.ConditionSet.checked_t =
 fun ?(sub_expr_only = false) ~reduce_index_sums integer_type_widths exp location mem cond_set ->
  let rec check_sub_expr exp cond_set =
    match exp with
    | Exp.Lindex (array_exp, index_exp) ->
        cond_set |> check_sub_expr array_exp |> check_sub_expr index_exp
        |> BoUtils.Check.lindex ~reduce_index_sums integer_type_widths ~array_exp ~index_exp
             ~last_included:false mem location
    | Exp.BinOp (_, e1, e2) ->
        cond_set |> check_sub_expr e1 |> check_sub_expr e2
    | Exp.Lfield ({exp= e}, _, _) | Exp.UnOp (_, e, _) | Exp.Exn e ->
        check_sub_expr e cond_set
    | Exp.Cast (_, e) ->
        check_sub_expr e cond_set
    | Exp.Closure {captured_vars} ->
        List.fold captured_vars ~init:cond_set ~f:(fun cond_set (e, _) ->
            check_sub_expr e cond_set )
    | Exp.Var _ | Exp.Lvar _ | Exp.Const _ | Exp.Sizeof _ ->
        cond_set
  in
  let cond_set = check_sub_expr exp cond_set in
  if sub_expr_only then cond_set
  else
    match exp with
    | Exp.Var _ ->
        let arr = Sem.eval integer_type_widths exp mem in
        let idx = Dom.Val.Itv.zero in
        let latest_prune = Dom.Mem.get_latest_prune mem in
        BoUtils.Check.array_access ~arr ~idx ~is_plus:true ~last_included:false ~latest_prune
          location cond_set
    | Exp.BinOp (bop, e1, e2) ->
        check_binop integer_type_widths ~bop ~e1 ~e2 location mem cond_set
    | _ ->
        cond_set


let check_binop_for_integer_overflow integer_type_widths pname bop ~lhs ~rhs location mem cond_set =
  match bop with
  | Binop.MinusA (Some typ) when Typ.ikind_is_unsigned typ && Exp.is_zero lhs && Exp.is_const rhs ->
      cond_set
  | Binop.PlusA (Some _) | Binop.MinusA (Some _) | Binop.Mult (Some _) ->
      let lhs_v = Sem.eval integer_type_widths lhs mem in
      let rhs_v = Sem.eval integer_type_widths rhs mem in
      let latest_prune = Dom.Mem.get_latest_prune mem in
      BoUtils.Check.binary_operation integer_type_widths pname bop ~lhs:lhs_v ~rhs:rhs_v
        ~latest_prune location cond_set
  | _ ->
      cond_set


(* An unsigned subtraction that wraps around is defined behaviour: it matters only if something
   reads the wrapped value.  In the reverse-iteration idiom

     for (size_t i = n; i-- > 0;) { use(i); }

   the subtraction wraps exactly when the guard fails, that is on the branch that leaves the loop,
   where [i] has gone out of scope and nothing can read it.  Asking whether [i] is live at the
   store itself would not see this, because the loop body reads [i] on the other branch: the
   question has to be asked per successor, on the branches where the stored value may still be
   negative.  A variable that outlives the loop is read on the exiting branch, so an underflow
   that escapes the loop is still reported. *)
module DeadWrap = struct
  (* Searching forward for the variable's name only finds a later read if the read names it.  An
     alias made before the subtraction defeats that: `size_t *p = &i;` ahead of the loop, and the
     wrapped value is read as `*p` without `i` appearing again.  So a variable whose address is
     used as a value anywhere in the procedure is treated as readable and never judged dead,
     wherever that use sits relative to the wrap.  Reading the variable is a [Load] from it and
     assigning to it is a [Store] into it; any other mention of it is its address. *)
  let takes_address_of pvar instr =
    let in_exp e = Exp.program_vars e |> Sequence.exists ~f:(Pvar.equal pvar) in
    match (instr : Sil.instr) with
    | Load {e= Exp.Lvar p} when Pvar.equal p pvar ->
        false
    | Load {e} ->
        in_exp e
    | Store {e1= Exp.Lvar p; e2} when Pvar.equal p pvar ->
        in_exp e2
    | Store {e1; e2} ->
        in_exp e1 || in_exp e2
    | Prune (e, _, _, _) ->
        in_exp e
    | Call (_, e, args, _, _) ->
        in_exp e || List.exists args ~f:(fun (arg, _) -> in_exp arg)
    | Metadata _ ->
        false


  let is_aliased cfg pvar =
    CFG.fold_nodes cfg ~init:false ~f:(fun acc node ->
        acc || Instrs.exists (CFG.instrs node) ~f:(takes_address_of pvar) )


  let reads_pvar pvar instr =
    let in_exp e = Exp.program_vars e |> Sequence.exists ~f:(Pvar.equal pvar) in
    match (instr : Sil.instr) with
    | Load {e} ->
        in_exp e
    | Store {e1; e2} ->
        (* assigning TO the variable is not a read of it, anything else is *)
        (match e1 with Exp.Lvar p when Pvar.equal p pvar -> false | _ -> in_exp e1) || in_exp e2
    | Prune (e, _, _, _) ->
        in_exp e
    | Call (_, e, args, _, _) ->
        in_exp e || List.exists args ~f:(fun (arg, _) -> in_exp arg)
    | Metadata _ ->
        false


  (* ExitScope describes normal-flow liveness and can precede a handler read. Collect everything
     reachable from an exceptional edge without using that metadata or the normal invariant
     map. The bounded traversal is shared by every candidate in the procedure. *)
  let handler_read_nodes proc_desc =
    (* Only successors are needed. Building an exceptional-predecessor map would be quadratic
       for a handler with many incoming edges, before the traversal budget can apply. *)
    let roots =
      Procdesc.fold_nodes proc_desc ~init:[] ~f:(fun roots node ->
          List.rev_append (Procdesc.Node.get_exn node) roots )
    in
    let rec visit fuel seen pending nodes =
      match pending with
      | [] ->
          Some nodes
      | node :: rest ->
          let id = Procdesc.Node.get_id node in
          if Procdesc.IdSet.mem id seen then visit fuel seen rest nodes
          else if fuel <= 0 then None
          else
            let pending =
              List.rev_append (Procdesc.Node.get_exn node)
                (List.rev_append (Procdesc.Node.get_succs node) rest)
            in
            visit (fuel - 1) (Procdesc.IdSet.add id seen) pending (node :: nodes)
    in
    visit 1000 Procdesc.IdSet.empty roots []


  let ends_scope_of pvar instr =
    match (instr : Sil.instr) with
    | Metadata (ExitScope (vars, _)) ->
        List.exists vars ~f:(fun var -> Var.get_pvar var |> Option.exists ~f:(Pvar.equal pvar))
    | _ ->
        false


  (* The original normal-flow proof, including overwritten values. Handler observations are
     checked separately; giving up either search keeps the report. *)
  let rec no_read_from cfg pvar ~fuel visited node =
    if fuel <= 0 then false
    else
      let id = CFG.Node.id node in
      if List.mem visited id ~equal:CFG.Node.equal_id then true
      else
        let visited = id :: visited in
        let instrs = CFG.instrs node in
        if Instrs.exists instrs ~f:(reads_pvar pvar) then false
        else if Instrs.exists instrs ~f:(ends_scope_of pvar) then true
        else
          CFG.fold_succs cfg node ~init:true ~f:(fun acc succ ->
              acc && no_read_from cfg pvar ~fuel:(fuel - 1) visited succ )


  let is_dead cfg inv_map handler_nodes node pvar =
    let may_be_negative_at succ =
      (* the POST state: on a branch guarded by a prune, the pruned state is what the wrapped
         value has to be judged against *)
      match BufferOverrunAnalysis.extract_state (CFG.Node.id succ) inv_map with
      | Some {AbstractInterpreter.State.post= Dom.Mem.Reachable _ as post} ->
          let itv = Dom.Val.get_itv (Dom.Mem.find (AbsLoc.Loc.of_pvar pvar) post) in
          not (Boolean.is_true (Itv.le_sem Itv.zero itv))
      | _ ->
          (* No normal-flow state to identify a wrapped branch. The read search does not prune
             exceptional paths using this invariant map. *)
          false
    in
    (* Only a local that is not the return variable can be dead here: anything else escapes the
       procedure, and the caller is where the condition would be reported. *)
    if (not (Pvar.is_local pvar)) || Pvar.is_return pvar || is_aliased cfg pvar then false
    else
      (* Require that some successor actually carries the wrapped value.  Without one there is
         nothing identifying the branch the wrap takes - a concrete subtraction is already folded
         to its wrapped result - and suppressing would be vacuous. *)
      let saw_negative = ref false in
      let dead =
        CFG.fold_succs cfg node ~init:true ~f:(fun acc succ ->
            if may_be_negative_at succ then (
              saw_negative := true ;
              acc && no_read_from cfg pvar ~fuel:1000 [] succ )
            else acc )
      in
      !saw_negative && dead
      &&
      match Lazy.force handler_nodes with
      | None ->
          false
      | Some nodes ->
          not
            (List.exists nodes ~f:(fun node ->
                 Instrs.exists (Procdesc.Node.get_instrs node) ~f:(reads_pvar pvar) ) )
end

(* Skip only the outermost operation of a store's right-hand side, still checking its operands. *)
let rec check_expr_for_integer_overflow integer_type_widths pname exp location mem cond_set =
  match exp with
  | Exp.UnOp (_, e, _)
  | Exp.Exn e
  | Exp.Lfield ({exp= e}, _, _)
  | Exp.Cast (_, e)
  | Exp.Sizeof {dynamic_length= Some e} ->
      check_expr_for_integer_overflow integer_type_widths pname e location mem cond_set
  | Exp.BinOp (bop, lhs, rhs) ->
      cond_set
      |> check_binop_for_integer_overflow integer_type_widths pname bop ~lhs ~rhs location mem
      |> check_expr_for_integer_overflow integer_type_widths pname lhs location mem
      |> check_expr_for_integer_overflow integer_type_widths pname rhs location mem
  | Exp.Lindex (e1, e2) ->
      cond_set
      |> check_expr_for_integer_overflow integer_type_widths pname e1 location mem
      |> check_expr_for_integer_overflow integer_type_widths pname e2 location mem
  | Exp.Closure {captured_vars} ->
      List.fold captured_vars ~init:cond_set ~f:(fun cond_set (e, _) ->
          check_expr_for_integer_overflow integer_type_widths pname e location mem cond_set )
  | Exp.Var _ | Exp.Const _ | Exp.Lvar _ | Exp.Sizeof {dynamic_length= None} ->
      cond_set


let instantiate_cond :
       is_args_ref:bool
    -> IntegerWidths.t
    -> Procname.t
    -> (Pvar.t * Typ.t) list
    -> (Exp.t * Typ.t) list
    -> (Exp.t * CapturedVar.t) list
    -> Dom.Mem.t
    -> BufferOverrunCheckerSummary.t
    -> Location.t
    -> PO.ConditionSet.checked_t =
 fun ~is_args_ref integer_type_widths callee_pname callee_formals args captured_vars caller_mem
     callee_cond location ->
  let eval_sym_trace =
    Sem.mk_eval_sym_trace ~is_args_ref integer_type_widths callee_formals args captured_vars
      caller_mem
  in
  let latest_prune = Dom.Mem.get_latest_prune caller_mem in
  PO.ConditionSet.subst callee_cond.BufferOverrunCheckerSummary.conditions eval_sym_trace
    callee_pname location latest_prune


type checks_summary = BufferOverrunCheckerSummary.t

type get_checks_summary = Procname.t -> checks_summary option

let check_call ~reduce_index_sums get_checks_summary get_summary get_formals pname tenv
    integer_type_widths node callee_pname args captured_vars location mem cond_set =
  let cond_set =
    List.fold args ~init:cond_set ~f:(fun cond_set (exp, _) ->
        check_expr_for_integer_overflow integer_type_widths pname exp location mem cond_set )
  in
  let fun_arg_list = List.map args ~f:(fun (exp, typ) -> {FuncArg.exp; typ; arg_payload= ()}) in
  match Models.Call.dispatch tenv callee_pname fun_arg_list with
  | Some {Models.check} ->
      let model_env =
        let node_hash = CFG.Node.hash node in
        BoUtils.ModelEnv.mk_model_env callee_pname ~caller_pname:pname ~reduce_index_sums ~node_hash
          location tenv integer_type_widths get_summary
      in
      check model_env mem cond_set
  | None -> (
      let {BoUtils.ReplaceCallee.pname= callee_pname; args; is_args_ref} =
        BoUtils.ReplaceCallee.replace_make_shared tenv get_formals callee_pname args
      in
      match (get_checks_summary callee_pname, get_formals callee_pname) with
      | Some callee_condset, Some callee_formals ->
          instantiate_cond ~is_args_ref integer_type_widths callee_pname callee_formals args
            captured_vars mem callee_condset location
          |> PO.ConditionSet.join cond_set
      | _, _ ->
          (* unknown call / no inferbo payload *) cond_set )


let check_instr :
       reduce_index_sums:bool
    -> get_checks_summary
    -> BoSummary.get_summary
    -> BoUtils.get_formals
    -> Procname.t
    -> Tenv.t
    -> IntegerWidths.t
    -> (CFG.Node.t -> Pvar.t -> bool)
    -> CFG.Node.t
    -> Sil.instr
    -> Dom.Mem.t
    -> PO.ConditionSet.checked_t
    -> PO.ConditionSet.checked_t =
 fun ~reduce_index_sums get_checks_summary get_summary get_formals pname tenv integer_type_widths
     is_dead_wrap node instr mem cond_set ->
  match instr with
  | Sil.Load {e= exp; loc= location} ->
      cond_set
      |> check_expr_for_array_access ~reduce_index_sums integer_type_widths exp location mem
      |> check_expr_for_integer_overflow integer_type_widths pname exp location mem
  | Sil.Store {e1= lexp; e2= rexp; loc= location} ->
      let check_rexp_for_integer_overflow cond_set =
        match (lexp, rexp) with
        | Exp.Lvar pvar, Exp.BinOp (Binop.MinusA (Some typ), e1, e2)
          when Typ.ikind_is_unsigned typ && is_dead_wrap node pvar ->
            (* the wrapped value is never read: check the operands only *)
            cond_set
            |> check_expr_for_integer_overflow integer_type_widths pname e1 location mem
            |> check_expr_for_integer_overflow integer_type_widths pname e2 location mem
        | _ ->
            check_expr_for_integer_overflow integer_type_widths pname rexp location mem cond_set
      in
      cond_set
      |> check_expr_for_array_access ~reduce_index_sums integer_type_widths lexp location mem
      |> check_expr_for_array_access ~sub_expr_only:true ~reduce_index_sums integer_type_widths rexp
           location mem
      |> check_expr_for_integer_overflow integer_type_widths pname lexp location mem
      |> check_rexp_for_integer_overflow
  | Sil.Call (_, Const (Cfun callee_pname), args, location, _) ->
      check_call ~reduce_index_sums get_checks_summary get_summary get_formals pname tenv
        integer_type_widths node callee_pname args [] location mem cond_set
  | Sil.Call (_, Closure {name= callee_pname; captured_vars}, args, location, _) ->
      check_call ~reduce_index_sums get_checks_summary get_summary get_formals pname tenv
        integer_type_widths node callee_pname args captured_vars location mem cond_set
  | Sil.Prune (exp, location, _, _) ->
      check_expr_for_integer_overflow integer_type_widths pname exp location mem cond_set
  | _ ->
      cond_set


let print_debug_info : Sil.instr -> Dom.Mem.t -> PO.ConditionSet.checked_t -> unit =
 fun instr pre cond_set ->
  L.(debug BufferOverrun Verbose) "@\n@\n================================@\n" ;
  L.(debug BufferOverrun Verbose) "@[<v 2>Pre-state : @,%a" Dom.Mem.pp pre ;
  L.(debug BufferOverrun Verbose) "@]@\n@\n%a" (Sil.pp_instr ~print_types:true Pp.text) instr ;
  L.(debug BufferOverrun Verbose) "@\n@\n@[<v 2>%a" PO.ConditionSet.pp cond_set ;
  L.(debug BufferOverrun Verbose) "@]@\n" ;
  L.(debug BufferOverrun Verbose) "================================@\n@."


let check_instrs :
       reduce_index_sums:bool
    -> get_checks_summary
    -> BoSummary.get_summary
    -> BoUtils.get_formals
    -> Procname.t
    -> Tenv.t
    -> IntegerWidths.t
    -> (CFG.Node.t -> Pvar.t -> bool)
    -> CFG.t
    -> CFG.Node.t
    -> Instrs.not_reversed_t
    -> Dom.Mem.t AbstractInterpreter.State.t
    -> Checks.t
    -> Checks.t =
 fun ~reduce_index_sums get_checks_summary get_summary get_formals pname tenv integer_type_widths
     is_dead_wrap cfg node instrs state checks ->
  match state with
  | _ when Instrs.is_empty instrs ->
      checks
  | {AbstractInterpreter.State.pre= Dom.Mem.(Unreachable | ExcRaised)} ->
      checks
  | {AbstractInterpreter.State.pre= Reachable _ as pre; post} ->
      if Instrs.nth_exists instrs 1 then L.(die InternalError) "Did not expect several instructions" ;
      let instr = Instrs.nth_exn instrs 0 in
      let checks =
        match post with
        | Dom.Mem.(Unreachable | ExcRaised) ->
            add_unreachable_code cfg node instr Instrs.empty checks
        | Dom.Mem.Reachable _ ->
            checks
      in
      let cond_set =
        check_instr ~reduce_index_sums get_checks_summary get_summary get_formals pname tenv
          integer_type_widths is_dead_wrap node instr pre checks.cond_set
      in
      print_debug_info instr pre cond_set ;
      {checks with cond_set}


let check_node :
       reduce_index_sums:bool
    -> get_checks_summary
    -> BoSummary.get_summary
    -> BoUtils.get_formals
    -> Procname.t
    -> Tenv.t
    -> IntegerWidths.t
    -> (CFG.Node.t -> Pvar.t -> bool)
    -> CFG.t
    -> BufferOverrunAnalysis.invariant_map
    -> Checks.t
    -> CFG.Node.t
    -> Checks.t =
 fun ~reduce_index_sums get_checks_summary get_summary get_formals pname tenv integer_type_widths
     is_dead_wrap cfg inv_map checks node ->
  match BufferOverrunAnalysis.extract_state (CFG.Node.id node) inv_map with
  | Some state ->
      let instrs = CFG.instrs node in
      check_instrs ~reduce_index_sums get_checks_summary get_summary get_formals pname tenv
        integer_type_widths is_dead_wrap cfg node instrs state checks
  | _ ->
      checks


(** Whether the intervals of a procedure enclose the values they stand for, which an index sum needs
    before it is reduced where it is checked (see [Sem.eval_array_index]). Itv evaluates integer
    arithmetic on unbounded integers: once a result may leave the range of its type, a value stored,
    compared, converted or widened from it can differ from the C value, and so can a branch decided
    on it. Unknown calls are assumed to leave the memory they are passed unchanged, and a callee
    passes its values to its callers. The first operation that may wrap has exact operands, so if
    none may wrap, every interval is exact. An index sum that only its check reads is exempt: a C
    array subscript read or written, or the index of [std::vector]'s [operator[]] or [at], whose
    models do not use the index. *)
module ExactValues = struct
  let bounds v =
    match Dom.Val.get_itv v with
    | Bottom ->
        None
    | NonBottom itv ->
        Some
          (Bounds.Bound.get_const (Itv.ItvPure.lb itv), Bounds.Bound.get_const (Itv.ItvPure.ub itv))


  (** the result of an operation: its bounds are known and in the range of [ikind] *)
  let result_fits integer_type_widths ikind v =
    match bounds v with
    | None ->
        true
    | Some (Some lb, Some ub) ->
        let lower, upper = IntegerWidths.range_of_ikind integer_type_widths ikind in
        Z.leq lower lb && Z.leq ub upper
    | Some _ ->
        false


  (** a loaded or returned value: no known bound is outside the range of [ikind] *)
  let value_fits integer_type_widths ikind v =
    match bounds v with
    | None ->
        true
    | Some (lb, ub) ->
        let lower, upper = IntegerWidths.range_of_ikind integer_type_widths ikind in
        Option.for_all lb ~f:(Z.leq lower) && Option.for_all ub ~f:(fun ub -> Z.leq ub upper)


  let is_index_sum (exp : Exp.t) =
    match exp with
    | BinOp (PlusA (Some ikind), _, _) ->
        Typ.ikind_is_unsigned ikind && not (Typ.equal_ikind ikind IBool)
    | _ ->
        false


  let index_sum_of_access (exp : Exp.t) =
    match exp with Lindex (_, index) when is_index_sum index -> Some index | _ -> None


  let vector_index =
    QualifiedCppName.Match.of_fuzzy_qual_names ["std::vector::operator[]"; "std::vector::at"]


  (** a container whose size the abstraction tracks *)
  let is_sized_container name =
    List.exists ["std::vector"; "std::basic_string"; "std::array"; "std::initializer_list"]
      ~f:(fun prefix -> String.is_prefix ~prefix (Typ.Name.name name) )


  let is_std_allocator (arg : Typ.template_arg) =
    match arg with
    | TType {desc= Tstruct name} ->
        String.is_prefix ~prefix:"std::allocator" (Typ.Name.name name)
    | _ ->
        false


  (** no integer is reachable from a value of type [typ], through its fields, bases and pointers, so
      an unknown callee writing through a pointer to it leaves no integer interval stale. A sized
      container holds its size as an integer of the abstraction, unless it is [dying]: the object a
      destructor is called on cannot be read afterwards. A type without a definition is not
      integer-free. *)
  let integer_free tenv ~dying typ =
    let rec go ~dying visited (typ : Typ.t) =
      match typ.desc with
      | Tint _ | TVar _ ->
          None
      | Tfloat _ | Tvoid | Tfun _ ->
          Some visited
      | Tptr (t, _) | Tarray {elt= t} ->
          go ~dying:false visited t
      | Tstruct name -> (
          if Typ.Name.Set.mem name visited then Some visited
          else if is_sized_container name then
            if dying then
              (* its own storage cannot be read again: what the destructor may write are the
                 elements it destroys, with the standard allocator *)
              match Typ.Name.get_template_spec_info name with
              | Some (Template {args= TType element :: others})
                when List.for_all others ~f:is_std_allocator ->
                  go ~dying:false visited element
              | _ ->
                  None
            else None
          else
            match Tenv.lookup tenv name with
            | None ->
                None
            | Some {fields; supers} ->
                let visited = Typ.Name.Set.add name visited in
                let visited =
                  List.fold_until supers ~init:visited
                    ~f:(fun visited super ->
                      match go ~dying:false visited (Typ.mk_struct super) with
                      | Some visited ->
                          Continue visited
                      | None ->
                          Stop None )
                    ~finish:Option.some
                in
                Option.bind visited ~f:(fun visited ->
                    List.fold_until fields ~init:visited
                      ~f:(fun visited (field : Struct.field) ->
                        match go ~dying:false visited field.typ with
                        | Some visited ->
                            Continue visited
                        | None ->
                            Stop None )
                      ~finish:Option.some ) )
    in
    Option.is_some (go ~dying Typ.Name.Set.empty typ)


  let rec exp_is_exact integer_type_widths mem ~exempt (exp : Exp.t) =
    let sub e = exp_is_exact integer_type_widths mem ~exempt e in
    let fits ikind = result_fits integer_type_widths ikind (Sem.eval integer_type_widths exp mem) in
    match exp with
    | BinOp ((PlusA (Some ikind) | MinusA (Some ikind) | Mult (Some ikind)), e1, e2) ->
        sub e1 && sub e2 && (Option.exists exempt ~f:(phys_equal exp) || fits ikind)
    | BinOp (Shiftlt, e1, e2) ->
        (* the operands are promoted to [int] at least: a result in its range did not wrap *)
        sub e1 && sub e2 && fits IInt
    | BinOp (MinusPP, e1, e2) ->
        sub e1 && sub e2 && fits ILong
    | UnOp ((Neg | BNot), e, Some {desc= Tint ikind}) ->
        sub e && fits ikind
    | Cast ({desc= Tint ikind}, e) ->
        sub e && value_fits integer_type_widths ikind (Sem.eval integer_type_widths exp mem)
    | BinOp (_, e1, e2) | Lindex (e1, e2) ->
        sub e1 && sub e2
    | UnOp (_, e, _)
    | Exn e
    | Lfield ({exp= e}, _, _)
    | Cast (_, e)
    | Sizeof {dynamic_length= Some e} ->
        sub e
    | Closure {captured_vars} ->
        List.for_all captured_vars ~f:(fun (e, _) -> sub e)
    | Var _ | Lvar _ | Const _ | Sizeof {dynamic_length= None} ->
        true


  let instr_is_exact get_checks_summary tenv integer_type_widths (instr : Sil.instr) ~pre ~post =
    let exact ?exempt e = exp_is_exact integer_type_widths pre ~exempt e in
    let returns = match post with Dom.Mem.Reachable _ -> true | _ -> false in
    let ret_fits (id, typ) =
      (not returns)
      || Option.for_all (Typ.get_ikind_opt typ) ~f:(fun ikind ->
          value_fits integer_type_widths ikind (Dom.Mem.find (AbsLoc.Loc.of_id id) post) )
    in
    match instr with
    | Load {id; e; typ} ->
        exact ?exempt:(index_sum_of_access e) e && ret_fits (id, typ)
    | Store {e1; e2} ->
        exact ?exempt:(index_sum_of_access e1) e1 && exact e2
    | Prune (e, _, _, _) ->
        exact e
    | Call (ret, callee, args, _, _) -> (
        let callee_pname =
          match callee with Const (Cfun pname) | Closure {name= pname} -> Some pname | _ -> None
        in
        let args_exact ~exempt_index =
          List.for_all args ~f:(fun (e, _) ->
              exact ?exempt:(if exempt_index && is_index_sum e then Some e else None) e )
        in
        let model =
          Option.bind callee_pname ~f:(fun pname ->
              Models.Call.dispatch tenv pname
                (List.map args ~f:(fun (exp, typ) -> {FuncArg.exp; typ; arg_payload= ()})) )
        in
        match (callee_pname, model) with
        | Some pname, Some _ ->
            args_exact
              ~exempt_index:
                (QualifiedCppName.Match.match_qualifiers vector_index
                   (Procname.get_qualifiers pname) )
            && ret_fits ret
        | _ ->
            args_exact ~exempt_index:false && ret_fits ret
            && ( (not returns)
               ||
               let summary = Option.bind callee_pname ~f:get_checks_summary in
               Option.exists summary ~f:(fun {BufferOverrunCheckerSummary.exact_values} ->
                   exact_values )
               ||
               (* An unknown callee, or one whose own values may differ from the C values, reaches
                  this procedure through its integer result and through what its pointer
                  arguments let it write (writing globals is assumed not to happen, as everywhere
                  in this analysis). An unknown callee's result is unknown. *)
               let returns_integer = Option.is_some (Typ.get_ikind_opt (snd ret)) in
               let destructor = Option.exists callee_pname ~f:Procname.is_destructor in
               (Option.is_none summary || not returns_integer)
               && List.for_alli args ~f:(fun i (e, (typ : Typ.t)) ->
                   match (e, typ.desc) with
                   | Exp.Const _, _ ->
                       true
                   | _, Tptr (pointee, _) ->
                       Typ.is_const pointee.quals
                       || integer_free tenv ~dying:(destructor && Int.equal i 0) pointee
                   | _ ->
                       true ) ) )
    | Metadata _ ->
        true


  let compute get_checks_summary tenv integer_type_widths cfg inv_map =
    CFG.fold_nodes cfg ~init:true ~f:(fun exact node ->
        exact
        &&
        match BufferOverrunAnalysis.extract_state (CFG.Node.id node) inv_map with
        | Some {AbstractInterpreter.State.pre= Reachable _ as pre; post} ->
            Instrs.for_all (CFG.instrs node) ~f:(fun instr ->
                instr_is_exact get_checks_summary tenv integer_type_widths instr ~pre ~post )
        | _ ->
            true )
end

type checks = Checks.t

let compute_checks :
       reduce_index_sums:bool
    -> get_checks_summary
    -> BoSummary.get_summary
    -> BoUtils.get_formals
    -> Procname.t
    -> Tenv.t
    -> IntegerWidths.t
    -> (CFG.Node.t -> Pvar.t -> bool)
    -> CFG.t
    -> BufferOverrunAnalysis.invariant_map
    -> checks =
 fun ~reduce_index_sums get_checks_summary get_summary get_formals pname tenv integer_type_widths
     is_dead_wrap cfg inv_map ->
  CFG.fold_nodes cfg
    ~f:
      (check_node ~reduce_index_sums get_checks_summary get_summary get_formals pname tenv
         integer_type_widths is_dead_wrap cfg inv_map )
    ~init:Checks.empty


let report_errors ({InterproceduralAnalysis.proc_desc; err_log} as analysis_data)
    {Checks.cond_set; unused_branches; unreachable_statements} =
  UnusedBranches.report analysis_data unused_branches ;
  UnreachableStatements.report analysis_data unreachable_statements ;
  let report cond trace issue_type =
    let location = PO.ConditionTrace.get_report_location trace in
    let description ~markup = PO.description ~markup cond trace in
    let trace =
      let description = description ~markup:false in
      Trace.Issue.make_err_trace ~description (PO.ConditionTrace.get_val_traces trace)
      |> Errlog.concat_traces
    in
    Reporting.log_issue proc_desc err_log ~loc:location ~ltr:trace BufferOverrunChecker issue_type
      (description ~markup:true)
  in
  PO.ConditionSet.report_errors ~report cond_set


let get_checks_summary : checks -> exact_values:bool -> checks_summary =
 fun Checks.
       { cond_set
       ; unused_branches= _ (* intra-procedural *)
       ; unreachable_statements= _ (* intra-procedural *) } ~exact_values ->
  {conditions= PO.ConditionSet.for_summary cond_set; exact_values}


let checker ({InterproceduralAnalysis.proc_desc; tenv; analyze_dependency} as analysis_data) =
  let open IOption.Let_syntax in
  let proc_name = Procdesc.get_proc_name proc_desc in
  let integer_type_widths = Exe_env.get_integer_type_widths proc_name in
  let+ inv_map =
    BufferOverrunAnalysis.cached_compute_invariant_map
      (InterproceduralAnalysis.bind_payload_opt analysis_data ~f:snd)
  in
  let underlying_exit_node = Procdesc.get_exit_node proc_desc in
  let pp_name f = F.pp_print_string f "bufferoverrun check" in
  AnalysisCallbacks.html_debug_new_node_session ~pp_name underlying_exit_node ~f:(fun () ->
      let cfg = CFG.from_pdesc proc_desc in
      let checks =
        let open IOption.Let_syntax in
        let get_checks_summary callee_pname =
          analyze_dependency callee_pname |> AnalysisResult.to_option >>= fst
        in
        let get_summary callee_pname =
          analyze_dependency callee_pname |> AnalysisResult.to_option >>= snd
        in
        let get_formals callee_pname =
          Attributes.load callee_pname >>| ProcAttributes.get_pvar_formals
        in
        let handler_nodes = lazy (DeadWrap.handler_read_nodes proc_desc) in
        let is_dead_wrap node pvar = DeadWrap.is_dead cfg inv_map handler_nodes node pvar in
        let exact_values =
          ExactValues.compute get_checks_summary tenv integer_type_widths cfg inv_map
        in
        ( compute_checks ~reduce_index_sums:exact_values get_checks_summary get_summary get_formals
            proc_name tenv integer_type_widths is_dead_wrap cfg inv_map
        , exact_values )
      in
      let checks, exact_values = checks in
      report_errors analysis_data checks ;
      get_checks_summary checks ~exact_values )

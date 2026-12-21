(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

open! IStd
module F = Format
module L = Logging

type exec_node_schedule_result = ReachedFixPoint | DidNotReachFixPoint

module VisitCount : sig
  type t = private int

  val first_time : t

  val succ : t -> t
end = struct
  type t = int

  let first_time = 1

  let succ visit_count =
    let visit_count' = visit_count + 1 in
    if visit_count' > Config.max_widens then
      L.die InternalError
        "Exceeded max widening threshold %d. Please check your widening operator or increase the \
         threshold"
        Config.max_widens ;
    visit_count'
end

module State = struct
  type 'a t = {pre: 'a; post: 'a; visit_count: VisitCount.t}

  let pre {pre} = pre

  let post {post} = post
end

(** use this as [pp_instr] everywhere a SIL CFG is expected *)
let pp_sil_instr _ instr =
  Some (fun f -> F.fprintf f "@[<h>%a;@]@;" (Sil.pp_instr ~print_types:false Pp.text) instr)


module type S = sig
  module TransferFunctions : TransferFunctions.SIL

  module InvariantMap = TransferFunctions.CFG.Node.IdMap

  type invariant_map = TransferFunctions.Domain.t State.t InvariantMap.t

  val compute_post :
       ?do_narrowing:bool
    -> ?pp_instr:(TransferFunctions.Domain.t -> Sil.instr -> (Format.formatter -> unit) option)
    -> TransferFunctions.analysis_data
    -> initial:TransferFunctions.Domain.t
    -> Procdesc.t
    -> TransferFunctions.Domain.t option

  val exec_cfg :
       ?do_narrowing:bool
    -> TransferFunctions.CFG.t
    -> TransferFunctions.analysis_data
    -> initial:TransferFunctions.Domain.t
    -> invariant_map

  val exec_pdesc :
       ?do_narrowing:bool
    -> TransferFunctions.analysis_data
    -> initial:TransferFunctions.Domain.t
    -> Procdesc.t
    -> invariant_map

  val extract_post : InvariantMap.key -> 'a State.t InvariantMap.t -> 'a option

  val extract_pre : InvariantMap.key -> 'a State.t InvariantMap.t -> 'a option

  val extract_state : InvariantMap.key -> 'a InvariantMap.t -> 'a option
end

module type Make = functor (TransferFunctions : TransferFunctions.SIL) ->
  S with module TransferFunctions = TransferFunctions

module type TransferFunctions = sig
  include TransferFunctions.SIL

  val join_all : Domain.t list -> into:Domain.t option -> Domain.t option
  (** Joins the abstract states from predecessors. It returns [None] when the given list is empty
      and [into] is [None]. *)

  val filter_normal : Domain.t -> Domain.t
  (** Refines the abstract state to select non-exceptional concrete states. Should return bottom if
      no such states exist *)

  val filter_exceptional : Domain.t -> Domain.t
  (** Refines the abstract state to select exceptional concrete states. Should return bottom if no
      such states exist *)

  val transform_on_exceptional_edge : Domain.t -> Domain.t
  (** Change the nature normal/exceptional when flowing through an exceptional edge. For a forward
      analysis, it should turn an exceptional state into normal. For a backward analysis, it should
      turn a normal state into exceptional. *)
end

(** internal module that extends transfer functions *)
module type NodeTransferFunctions = sig
  include TransferFunctions

  val exec_node_instrs :
       Domain.t State.t option
    -> exec_instr:(ProcCfg.InstrNode.instr_index -> Domain.t -> Sil.instr -> Domain.t)
    -> Domain.t
    -> _ Instrs.t
    -> Domain.t
  (** specifies how to symbolically execute the instructions of a node, using [exec_instr] to go
      over a single instruction *)

  val pp_domain : Pp.print_kind -> F.formatter -> Domain.t -> unit
  (** some checkers may want to do custom pretty printing for HTML debug *)
end

(** most transfer functions will use this simple [Instrs.fold] approach *)
module SimpleNodeTransferFunctions (T : TransferFunctions.SIL) = struct
  include T

  let pp_domain = Pp.escape_xml Domain.pp

  let join_all x ~into =
    List.fold x ~init:into ~f:(fun acc astate ->
        Some (Option.value_map acc ~default:astate ~f:(fun acc -> Domain.join acc astate)) )


  (* Warning: we provide a very simple default implementation for the three next functions. If
     you really wish to take into account exceptions, you may need to seriously add an exceptional
     state in your abstract domain. *)
  let filter_normal x = x

  let filter_exceptional x = x

  let transform_on_exceptional_edge x = x

  let exec_node_instrs _old_state_opt ~exec_instr pre instrs =
    Instrs.foldi ~init:pre instrs ~f:exec_instr
end

module BackwardNodeTransferFunction (T : TransferFunctions) = struct
  include T

  let pp_domain = Pp.escape_xml Domain.pp

  (*
     In a backward block, each instruction should receive the normal states from is successor instr,
     plus the exceptional states from the successor nodes
         instr1; <-- ingoing exn edge from exceptional successor nodes
         instr2; <-- ingoing exn edge from exceptional successor nodes
         intrs3; <-- ingoing exn edge from exceptional successor nodes
          ^
          |-- ingoing normal edge from normal successor nodes

     We assume the backward post does not have an exceptional state.
  *)
  let exec_node_instrs _old_state_opt ~exec_instr pre instrs =
    let pre_exn = filter_exceptional pre in
    let f idx astate instr = exec_instr idx (Domain.join astate pre_exn) instr in
    Instrs.foldi ~init:pre instrs ~f
end

module DisjunctiveMetadata = struct
  (** information about the analysis of a single procedure with [MakeDisjunctiveTransferFunctions]
  *)
  type t =
    { dropped_disjuncts: int
          (** how many disjuncts were discarded due to hitting the max disjuncts limit *)
    ; interrupted_loops: int  (** how many loops hit the max unrolling limit without converging *)
    }

  let empty = {dropped_disjuncts= 0; interrupted_loops= 0}

  let dropped_disjuncts metadata = metadata.dropped_disjuncts

  let interrupted_loops metadata = metadata.interrupted_loops

  let pp fmt ({dropped_disjuncts; interrupted_loops} [@warning "+missing-record-field-pattern"]) =
    F.fprintf fmt "dropped_disjuncts= %d;@ interrupted_loops= %d" dropped_disjuncts
      interrupted_loops


  (* The metadata for a procedure is kept in a reference to make it easier to keep an accurate track
     of metadata since otherwise we would need to carry the metadata around the analysis while being
     careful to avoid double-counting. With a reference this is simpler to achieve as we can simply
     update it whenever a relevant action is taken (eg dropping a disjunct). *)
  let proc_metadata = AnalysisGlobalState.make_dls ~init:(fun () -> empty)

  let add_dropped_disjuncts dropped_disjuncts =
    Utils.with_dls proc_metadata ~f:(fun proc_metadata ->
        {proc_metadata with dropped_disjuncts= proc_metadata.dropped_disjuncts + dropped_disjuncts} )


  let incr_interrupted_loops () =
    Utils.with_dls proc_metadata ~f:(fun proc_metadata ->
        {proc_metadata with interrupted_loops= proc_metadata.interrupted_loops + 1} )


  let record_cfg_stats {dropped_disjuncts; interrupted_loops} =
    Stats.add_pulse_disjuncts_dropped dropped_disjuncts ;
    Stats.add_pulse_interrupted_loops interrupted_loops ;
    ()


  (* JFL measurement (local, uncommitted): per-procedure cap-event counters *)
  let n_cap_counters = 16

  let cap_counters =
    AnalysisGlobalState.make_dls ~init:(fun () -> Array.create ~len:n_cap_counters 0)


  let bump_cap i n =
    let a = DLS.get cap_counters in
    a.(i) <- a.(i) + n


  let get_cap_counters () = Array.copy (DLS.get cap_counters)
end

(* JFL measurement (local, uncommitted): 0 = engine unchanged, 1 = option A (Fatal exits do not
   count toward the cap; they get their own cap), 2 = option B (live disjuncts first: Fatal exits
   only fill the room the live ones leave), 3 = option C (one Fatal exit per call: repeats of an
   exit with the same location and fatal callee are dropped where a noreturn call creates exits
   and where a callee's exits are applied; no cap change), 4 = option D (C, plus disjunct lists
   treat two Fatal exits with the same location and fatal callee as equal: see
   [PulseExecutionDomain]) *)
let jfl_mode =
  lazy
    ( match Sys.getenv "JFLMODE" with
    | Some "A" ->
        1
    | Some "B" ->
        2
    | Some "C" ->
        3
    | Some "D" ->
        4
    | _ ->
        0 )


(* JFL: the cap changes of A and B; every other mode leaves the caps as the engine has them *)
let jfl_live_first () = match Lazy.force jfl_mode with 1 | 2 -> true | _ -> false

(* JFL: C and D drop repeated Fatal exits at a call *)
let jfl_dedup_call_exits () = match Lazy.force jfl_mode with 3 | 4 -> true | _ -> false

(** build a disjunctive domain and transfer functions *)
module MakeDisjunctiveTransferFunctions
    (T : TransferFunctions.DisjReady)
    (DConfig : TransferFunctions.DisjunctiveConfig) =
struct
  module CFG = T.CFG

  type analysis_data = T.analysis_data

  let disjunct_limit =
    match DConfig.join_policy with UnderApproximateAfter max_states -> max_states


  let has_geq_disj ~leq ~than:disj disjs =
    List.exists disjs ~f:(fun disj' -> leq ~lhs:disj ~rhs:disj')


  let add_dropped_disjuncts dropped non_disj =
    DisjunctiveMetadata.add_dropped_disjuncts (List.length dropped) ;
    T.remember_dropped_disjuncts dropped non_disj


  (* JFL measurement: one cap event = one place where disjuncts were dropped to fit the cap.
     site: 0 instruction, 1 node post, 2 merge join, 3 widening *)
  let jfl_is_fatal = T.DisjDomain.is_fatal_exit

  let jfl_record_cap site ~kept ~dropped =
    if not (List.is_empty dropped) then (
      let f_k = List.count kept ~f:jfl_is_fatal in
      let f_d = List.count dropped ~f:jfl_is_fatal in
      let s_k = List.count kept ~f:(fun d -> not (T.DisjDomain.is_executable d)) in
      let e_d = List.count dropped ~f:T.DisjDomain.is_executable in
      let bump = DisjunctiveMetadata.bump_cap in
      bump 0 1 ;
      if f_k > 0 then bump 1 1 ;
      if f_k + f_d > 0 then bump 2 1 ;
      if e_d > 0 then bump 10 1 ;
      if e_d > 0 && f_k > 0 then (
        bump 3 1 ;
        bump (6 + site) 1 ;
        bump 5 (min e_d f_k) ) ;
      if e_d > 0 && s_k > 0 then bump 4 1 )


  (* the disjuncts of [rhs] that a join silently discards when [lhs] is already full: the base
     join returns early without listing them as dropped *)
  let jfl_silently_dropped ~limit ~lhs ~rhs =
    if (not (phys_equal lhs rhs)) && List.length lhs >= limit then
      List.filter rhs ~f:(fun d -> not (List.mem lhs d ~equal:phys_equal))
    else []


  let jfl_count_live l = List.count l ~f:(fun d -> not (jfl_is_fatal d))

  module Domain = struct
    (** a list [[x1; x2; ...; xN]] represents a disjunction [x1 ∨ x2 ∨ ... ∨ xN] *)
    type t = T.DisjDomain.t list * T.NonDisjDomain.t

    (** [append_no_duplicates_up_to leq ~limit from ~into ~into_length] is a triple where

        - the first element is [List.take ((rev from') @ into) limit] where [from'] is [from] minus
          any element that is greater than an element in [into] according to [leq]

        - the second element is the length of the first element

        - the third element is the list of dropped elements in [from]

        - the fourth element is the length of the third element. This is an over-approximation of
          how many elements from the [(rev from') @ into] were dropped to fit within [limit]; the
          over-approximation comes from the fact that leftover elements of [from] are not checked
          for inclusion in [into] so it could be that some of them would have been left out
          regardless of the limit. *)
    let append_no_duplicates_up_to leq ~limit from ~into ~into_length =
      let rec aux acc n_acc from =
        match from with
        | hd :: tl when n_acc < limit ->
            (* check with respect to the original [into] and not [acc] as we assume lists of
               disjuncts are already deduplicated *)
            if has_geq_disj ~leq ~than:hd into then
              (* [hd] implies one of the states in [into]; skip it
                 ([(a=>b) => (a\/b <=> b)]) *)
              aux acc n_acc tl
            else aux (hd :: acc) (n_acc + 1) tl
        | _ ->
            (* [from] is empty or [n_acc ≥ limit], either way we are done *)
            (acc, n_acc, from, List.length from)
      in
      aux into into_length from


    let length_and_cap_to_limit n l =
      let length = List.length l in
      let n_dropped = max 0 (length - n) in
      let dropped, kept = List.split_n l n_dropped in
      (kept, dropped, min length n)


    (** Ignore states in [lhs] that are over-approximated in [rhs] according to [leq] and
        vice-versa. Favors keeping states in [lhs]. Returns no more than [limit] disjuncts. *)
    let join_up_to_with_leq ~limit leq ~into:lhs rhs =
      let lhs, dropped_from_lhs, lhs_length = length_and_cap_to_limit limit lhs in
      if phys_equal lhs rhs || lhs_length >= limit then (lhs, lhs_length, dropped_from_lhs)
      else
        (* this filters only in one direction for now, could be worth doing both ways *)
        let kept, kept_length, dropped, _ =
          append_no_duplicates_up_to leq ~limit (List.rev rhs) ~into:lhs ~into_length:lhs_length
        in
        (kept, kept_length, dropped_from_lhs @ dropped)


    (* JFL: [join_up_to_with_leq] plus the full list of what it dropped (silent drops included),
       for the counters only; the third component is what the engine is told, as before *)
    let jfl_join ~limit leq ~into rhs =
      let kept, n, dropped = join_up_to_with_leq ~limit leq ~into rhs in
      (kept, n, dropped, dropped @ jfl_silently_dropped ~limit ~lhs:into ~rhs)


    (* JFL: mode 0 = the engine's join. Modes A/B join the live part (everything but Fatal exits)
       under [limit] exactly as before, then the Fatal exits under their own limit: [disjunct_limit]
       (A) or the room the live part leaves (B). The count returned is the LIVE count, so the
       greedy loop of [exec_instr] spends its budget on live disjuncts only. Evicted Fatal exits
       are not reported as dropped: they are stopped paths, and dropping one abandons no state. *)
    let join_up_to_with_leq_mode ~limit leq ~into:lhs rhs =
      match Lazy.force jfl_mode with
      | 0 | 3 | 4 ->
          jfl_join ~limit leq ~into:lhs rhs
      | mode ->
          let fatal_l, live_l = List.partition_tf lhs ~f:jfl_is_fatal in
          let fatal_r, live_r = List.partition_tf rhs ~f:jfl_is_fatal in
          let live, n_live, dropped_live, all_live = jfl_join ~limit leq ~into:live_l live_r in
          let fatal_limit = if Int.equal mode 1 then disjunct_limit else max 0 (limit - n_live) in
          let fatal, _, _, all_fatal = jfl_join ~limit:fatal_limit leq ~into:fatal_l fatal_r in
          (fatal @ live, n_live, dropped_live, all_live @ all_fatal)


    let join_up_to_mode ~limit ~into rhs =
      join_up_to_with_leq_mode ~limit (fun ~lhs ~rhs -> T.DisjDomain.equal_fast lhs rhs) ~into rhs


    (* [join_all] is used instead of [join] but the API requires this function to be present *)
    let join _ _ = assert false

    (** check if elements of [disj] appear in [of_] in the same order, using pointer equality on
        abstract states to compare elements quickly *)
    let rec is_trivial_subset disj ~of_ =
      match (disj, of_) with
      | [], _ ->
          true
      | x :: disj', y :: of' when T.DisjDomain.equal_fast x y ->
          is_trivial_subset disj' ~of_:of'
      | _, _ :: of' ->
          is_trivial_subset disj ~of_:of'
      | _, [] ->
          false


    let leq ~lhs ~rhs =
      phys_equal lhs rhs
      || is_trivial_subset (fst lhs) ~of_:(fst rhs)
         && T.NonDisjDomain.leq ~lhs:(snd lhs) ~rhs:(snd rhs)


    let pp_active_in_disjs fmt disjs =
      let pp fmt disj =
        match T.DisjDomain.is_active_loop disj with
        | Some id ->
            Procdesc.Node.pp_id fmt id
        | None ->
            F.pp_print_char fmt '_'
      in
      F.fprintf fmt "[%a]" (Pp.semicolon_seq pp) disjs


    let widen ~prev ~next ~num_iters =
      let max_iter =
        match DConfig.widen_policy with UnderApproximateAfterNumIterations max_iter -> max_iter
      in
      if phys_equal prev next then prev
      else if num_iters > max_iter then (
        L.d_printfln "Iteration %d is greater than max iter %d, stopping." num_iters max_iter ;
        DisjunctiveMetadata.incr_interrupted_loops () ;
        prev )
      else
        let into = fst prev in
        let post_disj, _, dropped, dropped_all =
          join_up_to_with_leq_mode ~limit:disjunct_limit T.DisjDomain.leq ~into (fst next)
        in
        jfl_record_cap 3 ~kept:post_disj ~dropped:dropped_all ;
        let next_non_disj = T.NonDisjDomain.widen ~prev:(snd prev) ~next:(snd next) ~num_iters in
        let res =
          if leq ~lhs:(post_disj, next_non_disj) ~rhs:prev then prev
          else (post_disj, add_dropped_disjuncts dropped next_non_disj)
        in
        if Config.pulse_eternal then
          AnalysisState.get_node ()
          |> Option.iter ~f:(fun node ->
              L.debug Analysis Quiet "[LOOP INVARIANT]     widen at %a = %a@\n" Procdesc.Node.pp
                node pp_active_in_disjs (fst next) ) ;
        res


    let pp_ (pp_kind : Pp.print_kind) f (disjuncts, non_disj) =
      let pp_disjuncts f disjuncts =
        List.iteri (List.rev disjuncts) ~f:(fun i disjunct ->
            F.fprintf f "#%d: @[%a@]@;" i (T.pp_disjunct pp_kind) disjunct )
      in
      F.fprintf f "@[<v>%d disjuncts:@;%a%a@]" (List.length disjuncts) pp_disjuncts disjuncts
        (Pp.html_collapsible_block ~name:"Non-disjunctive state" pp_kind (T.pp_non_disj pp_kind))
        non_disj


    let pp = pp_ TEXT
  end

  let pp_domain = Domain.pp_

  (* JFL: the engine's merge join with the limit as a parameter, also returning what it dropped;
     [~engine_drop:false] does not tell the engine about the drops (evicted Fatal exits) *)
  let join_all_disj_astates_lim ~engine_drop ~limit ~into:(disjs_into, nd_into) astates =
    let leq ~lhs ~rhs = T.DisjDomain.equal_fast lhs rhs in
    let rec join_hd res nd res_n to_join =
      if res_n >= limit then
        let nd, dropped =
          Fqueue.fold to_join ~init:(nd, []) ~f:(fun (nd, dropped) disjuncts ->
              let nd =
                if engine_drop then (
                  DisjunctiveMetadata.add_dropped_disjuncts (List.length disjuncts) ;
                  T.remember_dropped_disjuncts disjuncts nd )
                else nd
              in
              (nd, disjuncts @ dropped) )
        in
        (res, nd, dropped)
      else
        match Fqueue.dequeue to_join with
        | None ->
            (res, nd, [])
        | Some ([], to_join) ->
            join_hd res nd res_n to_join
        | Some (hd :: tl, to_join) ->
            let res, res_n =
              if has_geq_disj ~leq ~than:hd res then (res, res_n) else (hd :: res, res_n + 1)
            in
            join_hd res nd res_n (Fqueue.enqueue to_join tl)
    in
    let to_join =
      List.map astates ~f:(fun (disjuncts, _) -> List.rev disjuncts) |> Fqueue.of_list
    in
    join_hd disjs_into nd_into (List.length disjs_into) to_join


  let join_all_disj_astates ~into:(disjs_into, nd_into) astates =
    match Lazy.force jfl_mode with
    | 0 | 3 | 4 ->
        let res, nd, dropped =
          join_all_disj_astates_lim ~engine_drop:true ~limit:disjunct_limit
            ~into:(disjs_into, nd_into) astates
        in
        jfl_record_cap 2 ~kept:res ~dropped ;
        (res, nd)
    | mode ->
        let part f = List.map astates ~f:(fun (l, nd) -> (List.filter l ~f, nd)) in
        let is_live d = not (jfl_is_fatal d) in
        let live, nd, dropped_live =
          join_all_disj_astates_lim ~engine_drop:true ~limit:disjunct_limit
            ~into:(List.filter disjs_into ~f:is_live, nd_into)
            (part is_live)
        in
        let fatal_limit =
          if Int.equal mode 1 then disjunct_limit else max 0 (disjunct_limit - List.length live)
        in
        let fatal, nd, dropped_fatal =
          join_all_disj_astates_lim ~engine_drop:false ~limit:fatal_limit
            ~into:(List.filter disjs_into ~f:jfl_is_fatal, nd)
            (part jfl_is_fatal)
        in
        let res = fatal @ live in
        jfl_record_cap 2 ~kept:res ~dropped:(dropped_live @ dropped_fatal) ;
        (res, nd)


  let join_all astates ~into =
    match (astates, into) with
    | [], _ ->
        into
    | [astate], None ->
        Some astate
    | _ :: _, _ ->
        let into = Option.value into ~default:([], T.NonDisjDomain.bottom) in
        let d, nd = join_all_disj_astates astates ~into in
        let nd = List.fold astates ~init:nd ~f:(fun acc (_, nd) -> T.NonDisjDomain.join acc nd) in
        Some (d, nd)


  (* "nothing here can carry the non-disjunctive state forward". Having no disjunct at all is the
     original case; a disjunct that ended in a FATAL exit is the same situation, because it is a
     path that stopped. The distinction used to be invisible: a failing assertion whose branch the
     frontend deleted produced no disjunct, while one whose branch survives produces a stopped
     one, and whether [nd] is preserved must not depend on which of those two the frontend
     happened to emit. [List.for_all] on the empty list is [true], so this subsumes the old
     [List.is_empty] test rather than replacing it. *)
  let no_disjunct_carries_on l = List.for_all l ~f:T.DisjDomain.is_fatal_exit

  let filter_disjuncts ~f ((l, nd) : Domain.t) =
    let filtered = List.filter l ~f in
    if
      List.is_empty filtered
      &&
      (* TODO(non-disj): once [nd] detects unreachability accurately we can replace the last
            condition with something like [not (T.NonDisjDomain.is_executable nd)] that tests if we
            can carry on executing using the non-disjunctive state *)
      not (no_disjunct_carries_on l)
    then ([], T.NonDisjDomain.bottom)
    else (filtered, nd)


  let filter_normal x = filter_disjuncts x ~f:T.DisjDomain.is_normal

  let filter_exceptional x = filter_disjuncts x ~f:T.DisjDomain.is_exceptional

  let transform_on_exceptional_edge x =
    let l, nd = filter_exceptional x in
    (List.map ~f:T.DisjDomain.exceptional_to_normal l, nd)


  let use_balanced_disjunct_strategy () = Config.pulse_balanced_disjuncts_strategy

  let exec_instr (pre_disjuncts, pre_non_disj) analysis_data node _ instr =
    (* [remaining_disjuncts] is the number of remaining disjuncts taking into account disjuncts
       already recorded in the post of a node (and therefore that will stay there).  It is always
       set from [exec_node_instrs], so [remaining_disjuncts] should always be [Some _]. *)
    let global_limit = Option.value_exn (AnalysisState.get_remaining_disjuncts ()) in
    let jfl_live_mode = jfl_live_first () in
    let nb_pre = List.length pre_disjuncts in
    let (disjuncts, non_disj_astates), dropped, dropped_all, _, _ =
      List.foldi (List.rev pre_disjuncts)
        ~init:(([], []), [], [], 0, 0)
        ~f:(fun
            i
            (((post, non_disj_astates) as post_astate), dropped, dropped_all, n_disjuncts, extra)
            pre_disjunct
          ->
          if
            n_disjuncts >= global_limit
            && (not (use_balanced_disjunct_strategy ()))
            && not (jfl_live_mode && jfl_is_fatal pre_disjunct)
          then (
            L.d_printfln "@[<v2>Reached max disjuncts limit, skipping disjunct #%d@;@]" i ;
            (post_astate, pre_disjunct :: dropped, pre_disjunct :: dropped_all, n_disjuncts, 0) )
          else
            let limit =
              if use_balanced_disjunct_strategy () then
                (global_limit / nb_pre) + extra + if i < global_limit % nb_pre then 1 else 0
              else global_limit
            in
            L.with_indent ~escape_result:false "Executing instruction from disjunct #%d" i
              ~f:(fun () ->
                (* check timeout once per disjunct to execute instead of once for all disjuncts *)
                Timer.check_timeout () ;
                let disjuncts', non_disj' =
                  T.exec_instr ~limit (pre_disjunct, pre_non_disj) analysis_data node instr
                in
                ( if Config.write_html then
                    let n = List.length disjuncts' in
                    L.d_printfln "@[Got %d disjunct%s back@]" n (if Int.equal n 1 then "" else "s")
                ) ;
                let limit =
                  if use_balanced_disjunct_strategy () then n_disjuncts + limit else limit
                in
                let post_disj', n, new_dropped, new_dropped_all =
                  Domain.join_up_to_mode ~limit ~into:post disjuncts'
                in
                ( (post_disj', non_disj' :: non_disj_astates)
                , new_dropped @ dropped
                , new_dropped_all @ dropped_all
                , n
                , limit - n ) ) )
    in
    jfl_record_cap 0 ~kept:disjuncts ~dropped:dropped_all ;
    let post_non_disj = T.exec_instr_non_disj pre_non_disj analysis_data node instr in
    let non_disj =
      if no_disjunct_carries_on disjuncts then post_non_disj
      else List.fold ~init:post_non_disj ~f:T.NonDisjDomain.join non_disj_astates
    in
    let non_disj = add_dropped_disjuncts dropped non_disj in
    (disjuncts, non_disj)


  let exec_node_instrs old_state_opt ~exec_instr (pre, pre_non_disj) instrs =
    let new_pre, old_pre =
      Option.value_map old_state_opt ~default:(pre, []) ~f:(fun {State.pre= old_pre, _; _} ->
          List.partition_tf pre ~f:(fun disj ->
              not (List.mem ~equal:T.DisjDomain.equal_fast old_pre disj) ) )
    in
    ( if Config.pulse_eternal then
        let active_loops =
          List.filter_map pre ~f:T.DisjDomain.is_active_loop |> Procdesc.IdSet.of_list
        in
        AnalysisState.set_active_loops active_loops ) ;
    let current_post =
      match old_state_opt with
      | None ->
          ([], T.NonDisjDomain.bottom)
      | Some {State.post= post_disjuncts, post_non_disjunct; _} ->
          (post_disjuncts, post_non_disjunct)
    in
    let limit =
      if not (jfl_live_first ()) then disjunct_limit - List.length (fst current_post)
      else disjunct_limit - jfl_count_live (fst current_post)
    in
    AnalysisState.set_remaining_disjuncts limit ;
    let disjuncts, non_disj_astates =
      Instrs.foldi instrs ~init:(new_pre, pre_non_disj) ~f:exec_instr
    in
    let disjuncts, _, dropped, dropped_all =
      Domain.join_up_to_mode ~limit:disjunct_limit ~into:(fst current_post) disjuncts
    in
    jfl_record_cap 1 ~kept:disjuncts ~dropped:dropped_all ;
    let non_disj_astates = add_dropped_disjuncts dropped non_disj_astates in
    let non_disj_astates = T.NonDisjDomain.join (snd current_post) non_disj_astates in
    let non_disjunct =
      if
        Config.pulse_prevent_non_disj_top
        || List.exists disjuncts ~f:T.DisjDomain.is_executable
        || no_disjunct_carries_on disjuncts
      then
        if not (List.is_empty old_pre) then
          (* HACK: When we drop disjuncts due to the disjunct limit, we may lose some information on
             the non-disjunctive abstract state, i.e. [pre_non_disj], which can result in false
             positives.  To mitigate the issue, join [pre_non_disj] when dropping disjuncts even
             though joining without running [exec_instr] is, strictly speaking,
             incorrect/unsound. *)
          T.NonDisjDomain.join non_disj_astates pre_non_disj
        else non_disj_astates
      else
        (* When there is no executable disjunct, we did not actually execute the instructions.
           Instead, we passed the non-executable disjuncts to the next node unchanged.  While this
           is fine for disjunctive abstract states, it is not for non-disjunctive abstract state,
           e.g. the unnecessary copy checker since it may miss some modifications of copied values.
           To mitigate the issue, return top when all disjuncts are non-executable. *)
        T.non_disj_of_non_executable disjuncts non_disj_astates
    in
    (disjuncts, non_disjunct)


  let pp_session_name node f = T.pp_session_name node f
end

module AbstractInterpreterCommon (TransferFunctions : NodeTransferFunctions) = struct
  module CFG = TransferFunctions.CFG
  module Node = CFG.Node
  module TransferFunctions = TransferFunctions
  module InvariantMap = TransferFunctions.CFG.Node.IdMap
  module Domain = TransferFunctions.Domain

  type invariant_map = Domain.t State.t InvariantMap.t

  (** extract the state of node [n] from [inv_map] *)
  let extract_state node_id inv_map = InvariantMap.find_opt node_id inv_map

  (** extract the postcondition of node [n] from [inv_map] *)
  let extract_post node_id inv_map = extract_state node_id inv_map |> Option.map ~f:State.post

  (** extract the precondition of node [n] from [inv_map] *)
  let extract_pre node_id inv_map = extract_state node_id inv_map |> Option.map ~f:State.pre

  let pp_domain_html = TransferFunctions.pp_domain HTML

  let debug_absint_widen_operation num_iters ~prev ~next ~result =
    let pp_next f =
      if phys_equal next prev then F.pp_print_string f "= PREV" else pp_domain_html f next
    in
    let pp_result f =
      if phys_equal result prev then F.pp_print_string f "= PREV"
      else if phys_equal result next then F.pp_print_string f "= NEXT"
      else pp_domain_html f result
    in
    L.d_printfln "WIDEN(num_iters= %d)@\n@\nPREV:   %a@\nNEXT:  %t@\nRESULT: %t@." num_iters
      pp_domain_html prev pp_next pp_result


  let debug_absint_join_operation (`Join (inputs, into, result)) =
    let pp_into f =
      Option.iter into ~f:(fun into -> F.fprintf f "@[<2>INTO:@ %a@]@\n@\n" pp_domain_html into)
    in
    (* We set the max number of [inputs] as 99, which is the number of predecessor nodes, but we
           do not expect it to be hit in usual CFGs. *)
    L.d_printfln "JOIN@\n@\n@[<v>INPUTS:@,%a@]@\n@\n%t@[<2>RESULT:@ %a@]@\n"
      (IList.pp_print_list ~max:99 (fun f (node, astate) ->
           F.fprintf f "@[<2>FROM Node %a:@ @[%a@]@]" Procdesc.Node.pp (Node.underlying_node node)
             pp_domain_html astate ) )
      inputs pp_into pp_domain_html result


  (** reference to log errors only at the innermost recursive call *)
  let logged_error = DLS.new_key (fun () -> false)

  let dump_html f pre post_result =
    let pp_post_error f (exn, _, instr) =
      F.fprintf f "Analysis stopped in `%a` by error: %a."
        (Sil.pp_instr ~print_types:false Pp.text)
        instr Exn.pp exn
    in
    let pp_post f post =
      match post with
      | Ok astate_post ->
          if phys_equal astate_post pre then F.pp_print_string f "STATE UNCHANGED"
          else F.fprintf f "STATE:@\n@[%a@]" pp_domain_html astate_post
      | Error err ->
          pp_post_error f err
    in
    F.fprintf f "%a" pp_post post_result


  let call_once_in_ten =
    let n = DLS.new_key (fun () -> 0) in
    fun ~f () ->
      let n_val = DLS.get n in
      if n_val >= 10 then (
        f () ;
        DLS.set n 0 )
      else DLS.set n (n_val + 1)


  let exec_node_instrs old_state_opt ~pp_instr proc_data node pre =
    let instrs = CFG.instrs node in
    if Config.write_html then L.d_printfln "PRE STATE:@\n@[%a@]@\n" pp_domain_html pre ;
    let exec_instr idx pre instr =
      call_once_in_ten ~f:!WorkerPoolState.update_heap_words () ;
      AnalysisState.set_instr instr ;
      let pp_result f result = dump_html f pre result in
      let result =
        let pp_instr =
          match pp_instr pre instr with
          | Some ppf ->
              ppf
          | None ->
              fun fmt -> F.fprintf fmt "<unknown>"
        in
        L.with_indent ~name_color:Blue ~collapsible:true ~pp_result ~escape_result:false
          "exec_instr %t" pp_instr ~f:(fun () ->
            try
              let post = TransferFunctions.exec_instr pre proc_data node idx instr in
              Timer.check_timeout () ;
              (* don't forget to reset this so we output messages for future errors too *)
              DLS.set logged_error false ;
              Ok post
            with exn ->
              (* delay reraising to get a chance to write the debug HTML *)
              let backtrace = Stdlib.Printexc.get_raw_backtrace () in
              Error (exn, backtrace, instr) )
      in
      match result with
      | Ok post ->
          post
      | Error (exn, backtrace, instr) ->
          ( match exn with
          | RecursiveCycleException.RecursiveCycle _
          | RestartSchedulerException.ProcnameAlreadyLocked _
          | MissingDependencyException.MissingDependencyException
          | Timer.Timeout _
          | Timer.TotalTimeout _ ->
              (* this isn't an error; don't log it *)
              ()
          | _ ->
              if not (DLS.get logged_error) then (
                L.internal_error "In instruction %a@\n"
                  (Sil.pp_instr ~print_types:true Pp.text)
                  instr ;
                DLS.set logged_error true ) ) ;
          Stdlib.Printexc.raise_with_backtrace exn backtrace
    in
    (* hack to ensure that we call [exec_instr] on a node even if it has no instructions *)
    let instrs = if Instrs.is_empty instrs then Instrs.singleton Sil.skip_instr else instrs in
    TransferFunctions.exec_node_instrs old_state_opt ~exec_instr pre instrs


  (* Note on narrowing operations: we defines the narrowing operations simply to take a smaller one.
     So, as of now, the termination of narrowing is not guaranteed in general. *)
  let exec_node ~pp_instr analysis_data node ~is_loop_head ~is_narrowing astate_pre inv_map =
    let node_id = Node.id node in
    let update_inv_map inv_map new_pre old_state_opt =
      let new_post = exec_node_instrs old_state_opt ~pp_instr analysis_data node new_pre in
      let new_visit_count =
        match old_state_opt with
        | None ->
            VisitCount.first_time
        | Some {State.visit_count; _} ->
            VisitCount.succ visit_count
      in
      InvariantMap.add node_id
        {State.pre= new_pre; post= new_post; visit_count= new_visit_count}
        inv_map
    in
    let inv_map, converged =
      if InvariantMap.mem node_id inv_map then
        let old_state = InvariantMap.find node_id inv_map in
        let new_pre =
          if is_loop_head && not is_narrowing then (
            let num_iters = (old_state.State.visit_count :> int) in
            let prev = old_state.State.pre in
            let next = astate_pre in
            let result = Domain.widen ~prev ~next ~num_iters in
            if Config.write_html then debug_absint_widen_operation num_iters ~prev ~next ~result ;
            result )
          else astate_pre
        in
        if
          if is_narrowing then
            (old_state.State.visit_count :> int) > Config.max_narrows
            || Domain.leq ~lhs:old_state.State.pre ~rhs:new_pre
          else Domain.leq ~lhs:new_pre ~rhs:old_state.State.pre
        then (inv_map, ReachedFixPoint)
        else if is_narrowing && not (Domain.leq ~lhs:new_pre ~rhs:old_state.State.pre) then (
          L.d_printfln "Terminate narrowing because old and new states are not comparable: %a@."
            Node.pp_id node_id ;
          (inv_map, ReachedFixPoint) )
        else (update_inv_map inv_map new_pre (Some old_state), DidNotReachFixPoint)
      else
        (* first time visiting this node *)
        (update_inv_map inv_map astate_pre None, DidNotReachFixPoint)
    in
    ( match converged with
    | ReachedFixPoint ->
        L.d_printfln "Fixpoint reached.@."
    | DidNotReachFixPoint ->
        () ) ;
    (inv_map, converged)


  (* shadowed for HTML debug *)
  let exec_node ~pp_instr proc_data node ~is_loop_head ~is_narrowing astate_pre inv_map =
    AnalysisCallbacks.html_debug_new_node_session (Node.underlying_node node)
      ~kind:(if is_narrowing then `ExecNodeNarrowing else `ExecNode)
      ~pp_name:(TransferFunctions.pp_session_name node)
      ~f:(fun () ->
        exec_node ~pp_instr proc_data node ~is_loop_head ~is_narrowing astate_pre inv_map )


  let compute_pre cfg node inv_map =
    let extract_post_ pred = extract_post (Node.id pred) inv_map in
    let filter_and_join ~fold ~filter into =
      let astates =
        fold cfg node ~init:[] ~f:(fun acc pred ->
            Option.value_map (extract_post_ pred) ~default:acc ~f:(fun astate ->
                (pred, filter astate) :: acc ) )
      in
      let res = TransferFunctions.join_all (List.map astates ~f:snd) ~into in
      if
        Config.write_html
        &&
        let astates_len = List.length astates in
        astates_len >= 2 || (Int.equal astates_len 1 && Option.is_some into)
      then Option.iter res ~f:(fun res -> debug_absint_join_operation (`Join (astates, into, res))) ;
      res
    in
    filter_and_join ~fold:CFG.fold_normal_preds ~filter:TransferFunctions.filter_normal None
    |> filter_and_join ~fold:CFG.fold_exceptional_preds
         ~filter:TransferFunctions.transform_on_exceptional_edge


  (* shadowed for HTML debug *)
  let compute_pre cfg node inv_map =
    AnalysisCallbacks.html_debug_new_node_session (Node.underlying_node node) ~kind:`ComputePre
      ~pp_name:(TransferFunctions.pp_session_name node) ~f:(fun () -> compute_pre cfg node inv_map )


  (** compute and return an invariant map for [pdesc] *)
  let make_exec_pdesc ~exec_cfg_internal analysis_data ~do_narrowing ~initial proc_desc =
    exec_cfg_internal ~pp_instr:pp_sil_instr (CFG.from_pdesc proc_desc) analysis_data ~do_narrowing
      ~initial


  (** compute and return the postcondition of [pdesc] *)
  let make_compute_post ~exec_cfg_internal ?(pp_instr = pp_sil_instr) analysis_data ~do_narrowing
      ~initial proc_desc =
    let cfg = CFG.from_pdesc proc_desc in
    let inv_map = exec_cfg_internal ~pp_instr cfg analysis_data ~do_narrowing ~initial in
    extract_post (Node.id (CFG.exit_node cfg)) inv_map
end

module MakeWithScheduler
    (Scheduler : Scheduler.S)
    (NodeTransferFunctions : NodeTransferFunctions with module CFG = Scheduler.CFG) =
struct
  include AbstractInterpreterCommon (NodeTransferFunctions)

  let rec exec_worklist ~pp_instr cfg analysis_data work_queue inv_map =
    match Scheduler.pop work_queue with
    | Some (_, [], work_queue') ->
        exec_worklist ~pp_instr cfg analysis_data work_queue' inv_map
    | Some (node, _, work_queue') ->
        let inv_map_post, work_queue_post =
          match compute_pre cfg node inv_map with
          | Some astate_pre -> (
              let is_loop_head = CFG.is_loop_head (CFG.proc_desc cfg) node in
              match
                exec_node ~pp_instr analysis_data node ~is_loop_head ~is_narrowing:false astate_pre
                  inv_map
              with
              | inv_map, ReachedFixPoint ->
                  (inv_map, work_queue')
              | inv_map, DidNotReachFixPoint ->
                  (inv_map, Scheduler.schedule_succs work_queue' node) )
          | None ->
              (inv_map, work_queue')
        in
        exec_worklist ~pp_instr cfg analysis_data work_queue_post inv_map_post
    | None ->
        inv_map


  (** compute and return an invariant map for [cfg] *)
  let exec_cfg_internal ~pp_instr cfg analysis_data ~do_narrowing:_ ~initial =
    let start_node = CFG.start_node cfg in
    let inv_map, _did_not_reach_fix_point =
      exec_node ~pp_instr analysis_data start_node ~is_loop_head:false ~is_narrowing:false initial
        InvariantMap.empty
    in
    let work_queue = Scheduler.schedule_succs (Scheduler.empty cfg) start_node in
    exec_worklist ~pp_instr cfg analysis_data work_queue inv_map


  let exec_cfg ?do_narrowing:_ = exec_cfg_internal ~pp_instr:pp_sil_instr ~do_narrowing:false

  let exec_pdesc ?do_narrowing:_ = make_exec_pdesc ~exec_cfg_internal ~do_narrowing:false

  let compute_post ?do_narrowing:_ = make_compute_post ~exec_cfg_internal ~do_narrowing:false
end

module MakeRPONode (T : NodeTransferFunctions) =
  MakeWithScheduler (Scheduler.ReversePostorder (T.CFG)) (T)
module MakeRPO (T : TransferFunctions.SIL) = MakeRPONode (SimpleNodeTransferFunctions (T))

module MakeWTONode (TransferFunctions : NodeTransferFunctions) = struct
  include AbstractInterpreterCommon (TransferFunctions)

  let debug_wto wto node =
    let underlying_node = Node.underlying_node node in
    AnalysisCallbacks.html_debug_new_node_session underlying_node ~kind:`WTO
      ~pp_name:(TransferFunctions.pp_session_name node) ~f:(fun () ->
        let pp_node fmt node = node |> Node.id |> Node.pp_id fmt in
        L.d_printfln "%a" (WeakTopologicalOrder.Partition.pp ~pp_node) wto ;
        let loop_heads =
          wto |> IContainer.to_rev_list ~fold:WeakTopologicalOrder.Partition.fold_heads |> List.rev
        in
        L.d_printfln "Loop heads: %a" (Pp.seq pp_node) loop_heads )


  let exec_wto_node ~pp_instr cfg proc_data inv_map node ~is_loop_head ~is_narrowing =
    match compute_pre cfg node inv_map with
    | Some astate_pre ->
        exec_node ~pp_instr proc_data node ~is_loop_head ~is_narrowing astate_pre inv_map
    | None ->
        L.internal_error "Could not compute the pre of a node in %a@\n" Procname.pp
          (Procdesc.Node.get_proc_name (Node.underlying_node node)) ;
        (inv_map, DidNotReachFixPoint)


  (* [WidenThenNarrow] mode is to narrow the outermost loops eagerly, so that over-approximated
     widened values do not flow to the following code.

     Problem: There are two phases for finding a fixpoint, widening and narrowing.  First, it finds
     a fixpoint with widening, in function level.  After that, it finds a fixpoint with narrowing.
     A problem is that sometimes an overly-approximated, imprecise, values by widening are flowed to
     the following loops.  They are hard to narrow in the narrowing phase because there is a cycle
     preventing it.

     To mitigate the problem, it tries to do narrowing, in loop level, right after it found a
     fixpoint of a loop.  Thus, it narrows before the widened values are flowed to the following
     loops.  In order to guarantee the termination of the analysis, this eager narrowing is applied
     only to the outermost loops or when the first visits of each loops. *)
  type mode = Widen | WidenThenNarrow | Narrow

  let is_narrowing_of = function Widen | WidenThenNarrow -> false | Narrow -> true

  let rec exec_wto_component ~pp_instr cfg proc_data inv_map head ~is_loop_head ~mode
      ~is_first_visit rest =
    let is_narrowing = is_narrowing_of mode in
    match exec_wto_node ~pp_instr cfg proc_data inv_map head ~is_loop_head ~is_narrowing with
    | inv_map, ReachedFixPoint ->
        if is_narrowing && is_first_visit then
          exec_wto_rest ~pp_instr cfg proc_data inv_map head ~mode ~is_first_visit rest
        else inv_map
    | inv_map, DidNotReachFixPoint ->
        exec_wto_rest ~pp_instr cfg proc_data inv_map head ~mode ~is_first_visit rest


  and exec_wto_rest ~pp_instr cfg proc_data inv_map head ~mode ~is_first_visit rest =
    let inv_map = exec_wto_partition ~pp_instr cfg proc_data ~mode ~is_first_visit inv_map rest in
    exec_wto_component ~pp_instr cfg proc_data inv_map head ~is_loop_head:true ~mode
      ~is_first_visit:false rest


  and exec_wto_partition ~pp_instr cfg proc_data ~mode ~is_first_visit inv_map
      (partition : CFG.Node.t WeakTopologicalOrder.Partition.t) =
    match partition with
    | Empty ->
        inv_map
    | Node {node; next} ->
        let inv_map =
          exec_wto_node ~pp_instr cfg proc_data ~is_narrowing:(is_narrowing_of mode) inv_map node
            ~is_loop_head:false
          |> fst
        in
        exec_wto_partition ~pp_instr cfg proc_data ~mode ~is_first_visit inv_map next
    | Component {head; rest; next} ->
        let inv_map =
          match mode with
          | Widen when is_first_visit ->
              exec_wto_component ~pp_instr cfg proc_data inv_map head ~is_loop_head:true ~mode:Widen
                ~is_first_visit rest
          | Widen | Narrow ->
              exec_wto_component ~pp_instr cfg proc_data inv_map head ~is_loop_head:false ~mode
                ~is_first_visit rest
          | WidenThenNarrow ->
              do_widen_then_narrow ~pp_instr cfg proc_data inv_map head ~is_first_visit rest
        in
        exec_wto_partition ~pp_instr cfg proc_data ~mode ~is_first_visit inv_map next


  and do_widen_then_narrow ~pp_instr cfg proc_data inv_map head ~is_first_visit rest =
    let inv_map =
      exec_wto_component ~pp_instr cfg proc_data inv_map head ~is_loop_head:true ~mode:Widen
        ~is_first_visit rest
    in
    exec_wto_component ~pp_instr cfg proc_data inv_map head ~is_loop_head:false ~mode:Narrow
      ~is_first_visit rest


  let exec_cfg_internal ~pp_instr cfg proc_data ~do_narrowing ~initial =
    let wto = CFG.wto cfg in
    let exec_cfg ~mode inv_map =
      match wto with
      | Empty ->
          inv_map (* empty cfg *)
      | Node {node= start_node; next} as wto ->
          if Config.write_html then debug_wto wto start_node ;
          let inv_map, _did_not_reach_fix_point =
            exec_node ~pp_instr proc_data start_node ~is_loop_head:false
              ~is_narrowing:(is_narrowing_of mode) initial inv_map
          in
          exec_wto_partition ~pp_instr cfg proc_data ~mode ~is_first_visit:true inv_map next
      | Component _ ->
          L.(die InternalError) "Did not expect the start node to be part of a loop"
    in
    if do_narrowing then exec_cfg ~mode:WidenThenNarrow InvariantMap.empty |> exec_cfg ~mode:Narrow
    else exec_cfg ~mode:Widen InvariantMap.empty


  let exec_cfg ?(do_narrowing = false) = exec_cfg_internal ~pp_instr:pp_sil_instr ~do_narrowing

  let exec_pdesc ?(do_narrowing = false) = make_exec_pdesc ~exec_cfg_internal ~do_narrowing

  let compute_post ?(do_narrowing = false) = make_compute_post ~exec_cfg_internal ~do_narrowing
end

module MakeWTO (T : TransferFunctions.SIL) = MakeWTONode (SimpleNodeTransferFunctions (T))

module MakeDisjunctive
    (T : TransferFunctions.DisjReady)
    (DConfig : TransferFunctions.DisjunctiveConfig) =
struct
  module DisjunctiveTransferFunctions = MakeDisjunctiveTransferFunctions (T) (DConfig)
  include MakeWTONode (DisjunctiveTransferFunctions)

  let get_cfg_metadata () =
    let metadata = DLS.get DisjunctiveMetadata.proc_metadata in
    DisjunctiveMetadata.record_cfg_stats metadata ;
    metadata
end

module type MakeExceptional = functor (T : TransferFunctions) -> S with module TransferFunctions = T

module MakeBackwardRPO (T : TransferFunctions) = MakeRPONode (BackwardNodeTransferFunction (T))
module MakeBackwardWTO (T : TransferFunctions) = MakeWTONode (BackwardNodeTransferFunction (T))

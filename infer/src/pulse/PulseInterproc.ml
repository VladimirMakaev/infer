(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

open! IStd
module F = Format
module L = Logging
open PulseBasicInterface
open PulseDomainInterface
open PulseResult.Let_syntax

(** {2 machinery to apply a pre/post pair corresponding to a function's summary in a function call
    to the current state}

    *Unsafe* Stack, etc. modules used here are safe when used on the callee's summary (because
    values in summaries are all canonical) but not for their corresponding caller values because
    equalities can be added as we explore the summary. *)

module AddressSet = AbstractValue.Set
module AddressMap = AbstractValue.Map
module HeapPath = Specialization.HeapPath

module LazyHeapPath : sig
  type t

  val pp : F.formatter -> t -> unit

  val from_pvar : Pvar.t -> t

  val from_global : Pvar.t -> t

  val unsupported : t

  val push : Access.t -> t -> t

  val force : t -> HeapPath.t option
  (** returns None if the stored path contains unsupported memory accesses *)
end = struct
  type t = Supported of {stack: Access.t list; pvar: Pvar.t} | Unsupported

  let pp fmt = function
    | Unsupported ->
        F.pp_print_string fmt "unsupported"
    | Supported {stack; pvar} ->
        Pvar.pp Pp.text fmt pvar ;
        List.rev stack |> List.iter ~f:(fun access -> F.fprintf fmt " -> %a" Access.pp access)


  let from_pvar pvar = Supported {stack= [Access.Dereference]; pvar}

  (* unlike formals, globals are visited from their address rather than from their value *)
  let from_global pvar = Supported {stack= []; pvar}

  let unsupported = Unsupported

  let push access = function
    | Unsupported ->
        Unsupported
    | Supported {stack; pvar} ->
        Supported {stack= access :: stack; pvar}


  let force = function
    | Unsupported ->
        None
    | Supported {stack; pvar} ->
        (* Note: Specialization.HeapPath.t are reversed *)
        List.rev stack
        |> List.fold_left ~init:(Some (HeapPath.Pvar pvar)) ~f:(fun opt_path access ->
            Option.bind opt_path ~f:(fun path ->
                match access with
                | Access.FieldAccess fieldname ->
                    Some (HeapPath.FieldAccess (fieldname, path))
                | Access.Dereference ->
                    Some (HeapPath.Dereference path)
                | _ ->
                    None ) )
end

type callee_index_to_visit =
  { addr_pre_dest: AbstractValue.t
  ; pre_hist: ValueHistory.t
  ; access_callee: Access.t
  ; addr_hist_caller: AbstractValue.t * ValueHistory.t }

module Unsafe : sig
  (** Opaque because we need to deal with on-the-fly normalization of caller values; secretely a
      [(AbstractValue.t * ValueHistory.t) AddressMap.t]: a map from callee addresses to caller
      addresses and a candidate history (see [hist_map] below: this history may not be accurate in
      general). The caller values stored in the map may need additional normalization as we explore
      more of the summary hence why the type is kept abstract. *)
  type to_caller_subst

  val pp_to_caller_subst : F.formatter -> to_caller_subst -> unit

  val empty_to_caller_subst : to_caller_subst

  val add_to_caller_subst :
    AbstractValue.t -> AbstractValue.t * ValueHistory.t -> to_caller_subst -> to_caller_subst

  val to_caller_subst_fold_constant_astate :
       AbductiveDomain.t
    -> (AbstractValue.t -> AbstractValue.t * ValueHistory.t -> 'a -> 'a)
    -> to_caller_subst
    -> 'a
    -> 'a
  (** [AddressMap.fold] when the abstract state remains constant over the fold; the abstract state
      is used to normalize caller values *)

  val to_caller_subst_fold_astate_result :
       (   AbstractValue.t
        -> AbstractValue.t * ValueHistory.t
        -> AbductiveDomain.t
        -> AbductiveDomain.t AccessResult.t )
    -> to_caller_subst
    -> AbductiveDomain.t
    -> AbductiveDomain.t AccessResult.t
  (** specific but common fold operation where the accumulator is a
      [AbductiveDomain.t AccessResult.t] that we can use for normalizing caller values *)

  val normalize_to_caller_subst :
    AbductiveDomain.t -> to_caller_subst -> (AbstractValue.t * ValueHistory.t) AddressMap.t
  (** eagerly normalize the substitution; returns a normalized map *)

  val raw_map_of_to_caller_subst :
    to_caller_subst -> (AbstractValue.t * ValueHistory.t) AddressMap.t
  (** escape hatch for APIs that want a map but don't need normalization *)

  val to_caller_subst_of_raw_map :
    (AbstractValue.t * ValueHistory.t) AddressMap.t -> to_caller_subst

  (** stuff we carry around when computing the result of applying one pre/post pair *)
  type call_state =
    { astate: AbductiveDomain.t  (** caller's abstract state computed so far *)
    ; subst: to_caller_subst
          (** translation from callee addresses to caller addresses and their caller histories *)
    ; rev_subst: (AbstractValue.t * LazyHeapPath.t) AddressMap.t
          (** the inverse translation from [subst] from caller addresses to callee addresses. We
              also store the path that leads to the caller adresses in the caller heap *)
    ; hist_map: ValueHistory.t CellId.Map.t
          (** The caller history that corresponds to a specific memory cell in the callee. The
              histories in [subst] are unreliable because the same value can appear several times in
              the pre of the summary and correspond to different histories in the caller. However,
              [subst] only remembers one caller history per callee value. The correct thing to do
              instead is this mapping. *)
    ; visited: AddressSet.t
          (** set of callee addresses that have been visited already

              NOTE: this is not always equal to the domain of [rev_subst]: when applying the post we
              visit each subgraph from each formal independently so we reset [visited] between the
              visit of each formal *)
    ; array_indices_to_visit: callee_index_to_visit list  (** delayed visit for array indices *)
    ; first_error: AbstractValue.t option
          (** during summary application, more precisely when we "materialize" the precondition of
              the summary, we may notice that we cannot follow some memory edges from an address
              because it is invalid in the current state. Then we know the summary isn't going to
              make sense for the caller, or lead to an error. In that case we stop exploring the
              precondition from that particular address. If all goes well we should pick up an error
              (or a contradiction) at the end of applying the precondition. We set this field to
              make sure we actually do, so in case something goes wrong we don't just continue with
              a broken (partial) summary application. *)
    ; callee_pre: BaseDomain.t  (** the pre-condition of the callee summary being applied *)
    ; callee_pre_dict_keys: (AbstractValue.t * Attribute.ConstKeys.t) list Lazy.t
          (** the addresses of [callee_pre] with the dictionary keys the callee reads from them, in
              decreasing order of address; computed at most once per summary application *)
    ; callee_post: BaseDomain.t  (** the post-condition of the callee summary being applied *)
    ; call_location: Location.t  (** the source location of the call site *)
    ; callee_proc_name: Procname.t  (** the name of the procedure being called *)
    ; callee_summary: AbductiveDomain.Summary.t  (** the summary of the callee being applied *)
    ; aliases: HeapPath.Set.t HeapPath.Map.t
          (** if an alias was detected between a [addr_callee] and [addr_callee'] with heap path
              accesses [path] nad [path'], then [aliases[addr_callee]] contains [addr_callee'],
              where [rev_subst[addr_caller] = (addr_callee, path)]. *) }

  val to_caller_value_ :
       AbductiveDomain.t
    -> to_caller_subst
    -> AbstractValue.t
    -> (AbstractValue.t * ValueHistory.t) option
  (** query the [to_caller_subst] map and normalizes the caller value *)

  val to_caller_value : call_state -> AbstractValue.t -> (AbstractValue.t * ValueHistory.t) option
  (** apply [to_caller_value_] with the abstract state and substitution found inside the
      [call_state] *)

  val incorporate_new_eqs : Formula.new_eqs -> call_state -> call_state AccessResult.t SatUnsat.t
  (** update the internal abstract state and the maps with new equality information *)
end = struct
  let canon_fst astate pair =
    ( AbductiveDomain.CanonValue.canon_fst' astate pair
      : AbductiveDomain.CanonValue.t * _
      :> AbstractValue.t * _ )


  type to_caller_subst = (AbstractValue.t * ValueHistory.t) AddressMap.t

  let pp_to_caller_subst fmt subst =
    AddressMap.pp ~pp_value:(fun fmt (addr, _) -> AbstractValue.pp fmt addr) fmt subst


  let empty_to_caller_subst = AddressMap.empty

  let add_to_caller_subst = AddressMap.add

  let to_caller_subst_fold_astate_result f subst astate =
    AddressMap.fold
      (fun addr_callee addr_hist_caller astate_result ->
        let* astate = astate_result in
        f addr_callee (canon_fst astate addr_hist_caller) astate )
      subst (Ok astate)


  let to_caller_subst_fold_constant_astate astate f subst init =
    AddressMap.fold
      (fun addr_callee addr_hist_caller acc -> f addr_callee (canon_fst astate addr_hist_caller) acc)
      subst init


  let to_caller_value_ astate subst x =
    AddressMap.find_opt x subst |> Option.map ~f:(fun y -> canon_fst astate y)


  let normalize_to_caller_subst astate subst =
    AddressMap.map (fun addr_hist_caller -> canon_fst astate addr_hist_caller) subst


  let raw_map_of_to_caller_subst = Fn.id

  let to_caller_subst_of_raw_map = Fn.id

  type call_state =
    { astate: AbductiveDomain.t
    ; subst: to_caller_subst
    ; rev_subst: (AbstractValue.t * LazyHeapPath.t) AddressMap.t
    ; hist_map: ValueHistory.t CellId.Map.t
    ; visited: AddressSet.t
    ; array_indices_to_visit: callee_index_to_visit list
    ; first_error: AbstractValue.t option
    ; callee_pre: BaseDomain.t
    ; callee_pre_dict_keys: (AbstractValue.t * Attribute.ConstKeys.t) list Lazy.t
    ; callee_post: BaseDomain.t
    ; call_location: Location.t
    ; callee_proc_name: Procname.t
    ; callee_summary: AbductiveDomain.Summary.t
    ; aliases: HeapPath.Set.t HeapPath.Map.t }

  let to_caller_value call_state x = to_caller_value_ call_state.astate call_state.subst x

  let incorporate_new_eqs new_eqs call_state =
    let open PulseOperationResult.Import in
    let++ astate =
      let open SatUnsat.Import in
      AbductiveDomain.incorporate_new_eqs new_eqs call_state.astate
      >>| AccessResult.of_abductive_result
    in
    (* we need to update [call_state.rev_subst] so it always has canonical values in its domain

       no need to update the *range* of [call_state.susbt] (which are also caller values) similarly
       because values get normalized on the fly when we read from the map, eg in [to_caller_value]

       no need to update the range of [call_state.rev_subst] or the domain of [call_state.subst]
       because we never learn new equalities about callee variables (which have been normalized
       during summary creation) *)
    RevList.to_list new_eqs
    |> List.fold ~init:{call_state with astate} ~f:(fun call_state new_eq ->
        match (new_eq : Formula.new_eq) with
        | EqZero _ ->
            call_state
        | Equal (v_old, v_new) -> (
          match AddressMap.find_opt v_old call_state.rev_subst with
          | None ->
              call_state
          | Some v_callee_old ->
              (* TODO: there could already be a binding for [v_new], we should do something
                    similar to [visit] if so *)
              let rev_subst =
                AddressMap.remove v_old call_state.rev_subst |> AddressMap.add v_new v_callee_old
              in
              {call_state with rev_subst} ) )
end

include Unsafe

let pp_hist_map fmt hist_map =
  let is_first = ref false in
  CellId.Map.iter
    (fun id hist ->
      if not !is_first then F.pp_print_cut fmt () ;
      is_first := false ;
      F.fprintf fmt "%a: @[%a@]" CellId.pp id ValueHistory.pp hist )
    hist_map


let pp_call_state fmt
    ({ astate
     ; subst
     ; rev_subst
     ; hist_map
     ; visited
     ; array_indices_to_visit
     ; first_error
     ; callee_pre= _
     ; callee_pre_dict_keys= _
     ; callee_post= _
     ; call_location= _
     ; callee_proc_name= _
     ; callee_summary= _
     ; aliases }
     [@warning "+missing-record-field-pattern"] ) =
  let pp_value_and_path fmt (value, path) =
    F.fprintf fmt "[value %a from %a]" AbstractValue.pp value LazyHeapPath.pp path
  in
  let pp_aliases fmt aliases = HeapPath.Map.pp ~pp_value:HeapPath.Set.pp fmt aliases in
  F.fprintf fmt
    "@[<v>{ astate=@[%a@];@,\
    \ subst=@[%a@];@,\
    \ rev_subst=@[%a@];@,\
    \ hist_map=@[%a@];@,\
    \ visited=@[%a@]@,\
    \ array_indices_to_visit=@[%a@]@,\
    \ %t@,\
    \ %a@}@]"
    AbductiveDomain.pp astate pp_to_caller_subst subst
    (AddressMap.pp ~pp_value:pp_value_and_path)
    rev_subst pp_hist_map hist_map AddressSet.pp visited
    (Pp.seq (fun _ _ -> ()))
    array_indices_to_visit
    (* only print [first_error] if there is an error *)
    (fun fmt ->
      match first_error with
      | None ->
          ()
      | Some v ->
          F.fprintf fmt " first_error= ERROR ON %a@," AbstractValue.pp v )
    pp_aliases aliases


let pp_call_state = Pp.html_collapsible_block ~name:"Show/hide the call state" HTML pp_call_state

let to_callee_addr call_state x = AddressMap.find_opt x call_state.rev_subst

type contradiction =
  | Aliasing of
      { addr_caller: AbstractValue.t
      ; addr_callee: AbstractValue.t
      ; addr_callee': AbstractValue.t
      ; call_state: call_state }
  | AliasingWithAllAliases of HeapPath.t list list
  | DynamicTypeNeeded of AbstractValue.t HeapPath.Map.t
  | TreeBorrowsNeeded of Specialization.Pulse.t
  | CapturedFormalActualLength of
      { captured_formals: (Pvar.t * Typ.t) list
      ; captured_actuals: ((AbstractValue.t * ValueHistory.t) * Typ.t) list }
  | FormalActualLength of
      {formals: (Pvar.t * Typ.t) list; actuals: ((AbstractValue.t * ValueHistory.t) * Typ.t) list}
  | PathCondition of unsat_info

let pp_aliases fmt aliases =
  let pp fmt group = F.fprintf fmt "[%a]" (Pp.seq ~sep:";" HeapPath.pp) group in
  F.fprintf fmt "[%a]" (Pp.seq ~sep:"; " pp) aliases


let pp_contradiction fmt = function
  | Aliasing {addr_caller; addr_callee; addr_callee'; call_state} ->
      F.fprintf fmt
        "address %a in caller already bound to %a, not %a@\nnote: current call state was %a"
        AbstractValue.pp addr_caller AbstractValue.pp addr_callee' AbstractValue.pp addr_callee
        pp_call_state call_state
  | AliasingWithAllAliases aliases ->
      F.fprintf fmt "aliases: %a" pp_aliases aliases
  | DynamicTypeNeeded heap_paths ->
      F.fprintf fmt "Heap paths %a need to give their dynamic types"
        (HeapPath.Map.pp ~pp_value:AbstractValue.pp)
        heap_paths
  | TreeBorrowsNeeded _ ->
      F.fprintf fmt "Tree Borrows precondition mismatch"
  | CapturedFormalActualLength {captured_formals; captured_actuals} ->
      F.fprintf fmt "captured formals have length %d but captured actuals have length %d"
        (List.length captured_formals) (List.length captured_actuals)
  | FormalActualLength {formals; actuals} ->
      F.fprintf fmt "formals have length %d but actuals have length %d" (List.length formals)
        (List.length actuals)
  | PathCondition unsat_info ->
      F.fprintf fmt "path condition evaluates to false: %a" SatUnsat.pp_unsat_info unsat_info


let log_contradiction = function
  | Aliasing _ | AliasingWithAllAliases _ ->
      Stats.incr_pulse_aliasing_contradictions ()
  | DynamicTypeNeeded _ | TreeBorrowsNeeded _ ->
      ()
  | FormalActualLength _ ->
      Stats.incr_pulse_args_length_contradictions ()
  | CapturedFormalActualLength _ ->
      Stats.incr_pulse_captured_vars_length_contradictions ()
  | PathCondition unsat_info ->
      SatUnsat.log_unsat unsat_info


let is_dynamic_type_needed_contradiction = function
  | DynamicTypeNeeded heap_paths ->
      Some heap_paths
  | Aliasing _
  | AliasingWithAllAliases _
  | TreeBorrowsNeeded _
  | CapturedFormalActualLength _
  | FormalActualLength _
  | PathCondition _ ->
      None


let is_tree_borrows_needed_contradiction = function
  | TreeBorrowsNeeded spec ->
      Some spec
  | _ ->
      None


let tree_borrows_needed spec = TreeBorrowsNeeded spec

exception Contradiction of contradiction

let raise_if_unsat = function
  | Sat x ->
      x
  | Unsat unsat_info ->
      raise_notrace (Contradiction (PathCondition unsat_info))


let fold_globals_of_callee_stack {PathContext.timestamp} call_loc stack call_state ~f =
  (* safe to use [UnsafeStack] because these stacks come from a summary *)
  PulseResult.container_fold ~fold:(IContainer.fold_of_pervasives_map_fold UnsafeStack.fold)
    stack ~init:call_state ~f:(fun call_state (var, vo_callee) ->
      match var with
      | Var.ProgramVar pvar when Pvar.is_global pvar ->
          let call_state, vo_caller =
            let astate, var_value =
              Stack.eval
                (ValueHistory.singleton (VariableAccessed (pvar, call_loc, timestamp)))
                var call_state.astate
            in
            if phys_equal astate call_state.astate then (call_state, var_value)
            else ({call_state with astate}, var_value)
          in
          f pvar ~addr_hist_callee:(ValueOrigin.addr_hist vo_callee)
            ~addr_hist_caller:(ValueOrigin.addr_hist vo_caller) call_state
      | _ ->
          Ok call_state )


let and_aliasing_arith ~addr_callee ~addr_caller0 call_state =
  let from_allocation =
    UnsafeAttributes.find_opt addr_callee call_state.callee_post.BaseDomain.attrs
    |> Option.exists ~f:Attributes.is_address_of_allocated_block
  in
  if from_allocation && AbductiveDomain.is_address_of_local call_state.astate addr_caller0 then
    let reason () =
      F.asprintf "%a cannot be both a caller local address and an address within a C allocation"
        AbstractValue.pp addr_caller0
    in
    raise_notrace (Contradiction (PathCondition {SatUnsat.reason; source= __POS__}))
  else
    match to_caller_value call_state addr_callee with
    | Some (addr_caller', _)
      when AbductiveDomain.cannot_be_equal_by_local_storage call_state.astate addr_caller'
             addr_caller0 ->
        let reason () =
          F.asprintf "%a and %a cannot alias: one is in the storage of a local variable"
            AbstractValue.pp addr_caller' AbstractValue.pp addr_caller0
        in
        raise_notrace (Contradiction (PathCondition {SatUnsat.reason; source= __POS__}))
    | Some (addr_caller', _) when not (AbstractValue.equal addr_caller' addr_caller0) ->
        let path_condition, new_eqs =
          Formula.and_equal_vars addr_caller0 addr_caller'
            call_state.astate.AbductiveDomain.path_condition
          |> raise_if_unsat
        in
        let+ call_state = incorporate_new_eqs new_eqs call_state |> raise_if_unsat in
        {call_state with astate= AbductiveDomain.set_path_condition path_condition call_state.astate}
    | _ ->
        Ok call_state


let and_restricted_arith ~addr_callee ~addr_caller call_state =
  if AbstractValue.is_restricted addr_callee && AbstractValue.is_unrestricted addr_caller then
    (* [addr_callee] is implicitly [≥0] but [addr_caller] isn't, we need to propagate that fact to
       the caller address (no need to do anything in all other cases) *)
    let+ astate =
      PulseArithmetic.prune_nonnegative ~depth:1 addr_caller call_state.astate |> raise_if_unsat
    in
    {call_state with astate}
  else Ok call_state


let add_alias call_state ~current_head ~new_elem =
  let aliases = call_state.aliases in
  let elems =
    HeapPath.Map.find_opt current_head aliases
    |> Option.value ~default:HeapPath.Set.empty
    |> HeapPath.Set.add new_elem
  in
  let aliases = HeapPath.Map.add current_head elems aliases in
  {call_state with aliases}


let visit call_state ~addr_callee cell_id ~addr_hist_caller path =
  let addr_caller = fst addr_hist_caller in
  let check_if_alias =
    match to_callee_addr call_state addr_caller with
    | Some (addr_callee', path') when not (AbstractValue.equal addr_callee addr_callee') ->
        let in_pre v = UnsafeMemory.mem v call_state.callee_pre.BaseDomain.heap in
        let in_post v = UnsafeMemory.mem v call_state.callee_post.BaseDomain.heap in
        (* A value the callee invalidated is not in its heap -- [free] checks its argument with
           [NoAccess] and records an attribute, deliberately, since freeing does not require
           the pointer to be dereferenceable. It is nonetheless a value whose identity the
           caller can observe, and the only reason the aliasing matters.

           Only invalidations that END A LIFETIME count. The others are facts about what a
           pointer's value is, not about something ceasing to exist, and they are attached to
           perfectly live pointers throughout [PulseOperations]; counting them would make
           almost every argument alias-relevant and cost precision at every call. The match is
           exhaustive on purpose: under a wildcard a constructor added to [Invalidation.t] later
           would join whichever side the wildcard is on without anyone deciding that it should. *)
        let invalidated v =
          match
            UnsafeAttributes.find_opt v call_state.callee_post.BaseDomain.attrs
            |> Option.bind ~f:Attributes.get_invalid
          with
          | None ->
              false
          | Some (invalidation, _) -> (
            match (invalidation : Invalidation.t) with
            | CFree ->
                (* the allocation goes back to the allocator, which may reissue the address *)
                true
            | CppDelete ->
                (* the destructor runs and the storage is released *)
                true
            | CppDeleteArray ->
                (* as [CppDelete], for an array *)
                true
            | CppDestructedInPlace ->
                (* an explicit [p->~T()] ends the lifetime, and it evaluates its receiver with
                   [NoAccess] exactly as [free] does, so it is the very shape this test missed *)
                true
            | FClose _ ->
                (* the descriptor goes back to the system, which may hand out the same number *)
                true
            | GoneOutOfScope _ ->
                (* the stack slot is gone and the frame can be reused *)
                true
            | OptionalEmpty ->
                (* the contained object was destroyed, e.g. by [reset] *)
                true
            | StdVector _ ->
                (* the operation reallocated, so the old buffer was freed *)
                true
            | StdString _ ->
                (* as [StdVector], for the character buffer *)
                true
            | StdContainer _ ->
                (* the nodes the value pointed at were erased or freed *)
                true
            | CppMap _ ->
                (* as [StdContainer], for the F14 maps *)
                true
            | ComparedToNullInThisProcedure _ ->
                (* records that the pointer was compared to null; it is still live *)
                false
            | ConstantDereference _ ->
                (* records that the pointer equals a constant; nothing's lifetime ended *)
                false
            | EndIterator ->
                (* a position one past the last element, not the end of any storage *)
                false
            | HandedOverToStream _ ->
                (* ownership moved to a stream, which will close it later; nothing yet has *)
                false
            | OutOfBounds _ ->
                (* derived from a view by leaving its bounds: again where the value points,
                   and both models invalidate a value they create rather than one passed in *)
                false )
        in
        let observable v = in_pre v || in_post v || invalidated v in
        if
          (* [addr_caller] corresponds to several values in the callee, see if that's a problem for
             applying the pre-condition, i.e. if telling the two values apart can change the
             answer. Being addresses in the callee's heap is the original reason -- then they must
             be disjoint -- and being invalidated is the other: a formal that is only freed has no
             heap cell, because [free] checks its argument with [NoAccess], so the heap test alone
             missed the case where the caller passes the same pointer twice and the callee frees
             one of the formals and uses the other. Either condition on either value is enough; a
             value in the pre of one and the post of the other is still two observable values. If
             neither is observable then continue, as it just means that the callee doesn't care
             about the value of these variables, but record that they are equal. *)
          observable addr_callee && observable addr_callee'
        then
          match (LazyHeapPath.force path, LazyHeapPath.force path') with
          | Some path, Some path' ->
              `AliasFound (add_alias ~current_head:path' ~new_elem:path call_state)
          | _ ->
              (* some path elements are not supported yet, then we gave up with alias specialization *)
              raise_notrace
                (Contradiction (Aliasing {addr_caller; addr_callee; addr_callee'; call_state}))
        else
          `NoAliasFound
            (and_aliasing_arith ~addr_callee:addr_callee' ~addr_caller0:addr_caller call_state)
    | _ ->
        `NoAliasFound (Ok call_state)
  in
  match check_if_alias with
  | `NoAliasFound call_state ->
      let* call_state in
      let* call_state = and_aliasing_arith ~addr_callee ~addr_caller0:addr_caller call_state in
      let+ call_state = and_restricted_arith ~addr_callee ~addr_caller call_state in
      let hist_map =
        Option.fold cell_id ~init:call_state.hist_map ~f:(fun hist_map cell_id ->
            CellId.Map.add cell_id (snd addr_hist_caller) hist_map )
      in
      if AddressSet.mem addr_callee call_state.visited then
        (`AlreadyVisited, {call_state with hist_map})
      else
        ( `NotAlreadyVisited
        , { call_state with
            visited= AddressSet.add addr_callee call_state.visited
          ; subst= add_to_caller_subst addr_callee addr_hist_caller call_state.subst
          ; rev_subst= AddressMap.add addr_caller (addr_callee, path) call_state.rev_subst
          ; hist_map } )
  | `AliasFound call_state ->
      Ok (`AlreadyVisited, call_state)


(** HACK: we don't need to update the [rev_subst] of a call state when generating a fresh value for
    the caller because there's no chance that value appears anywhere else in the caller state, hence
    we cannot possibly get clashes about that caller value, which is the only thing [rev_subst] is
    used for. This is why this function is allowed to take only [subst] as argument and not a full
    call state. *)
let subst_find_or_new astate subst addr_callee ~default_hist_caller =
  match to_caller_value_ astate subst addr_callee with
  | None ->
      (* map restricted (≥0) values to restricted values to preserve their semantics *)
      let addr_caller = AbstractValue.mk_fresh_same_kind addr_callee in
      L.d_printfln "new subst %a <-> %a (fresh)" AbstractValue.pp addr_callee AbstractValue.pp
        addr_caller ;
      let addr_hist_fresh = (addr_caller, default_hist_caller) in
      (add_to_caller_subst addr_callee addr_hist_fresh subst, addr_hist_fresh)
  | Some addr_hist_caller ->
      (subst, addr_hist_caller)


let call_state_subst_find_or_new call_state addr_callee ~default_hist_caller =
  let new_subst, addr_hist_caller =
    subst_find_or_new call_state.astate call_state.subst addr_callee ~default_hist_caller
  in
  if phys_equal new_subst call_state.subst then (call_state, addr_hist_caller)
  else ({call_state with subst= new_subst}, addr_hist_caller)


let translate_access_to_caller astate subst (access_callee : Access.t) : _ * Access.t =
  match access_callee with
  | ArrayAccess (typ, val_callee) ->
      let subst, (val_caller, _) =
        subst_find_or_new astate subst val_callee ~default_hist_caller:ValueHistory.epoch
      in
      (subst, ArrayAccess (typ, val_caller))
  | FieldAccess _ | Dereference ->
      (subst, access_callee)


let get_callee_pre_dict_keys (callee_pre : BaseDomain.t) =
  UnsafeAttributes.fold
    (fun addr_pre attrs dict_keys ->
      match Attributes.get_dict_read_const_keys attrs with
      | None ->
          dict_keys
      | Some keys ->
          (addr_pre, keys) :: dict_keys )
    callee_pre.attrs []


(** Called once per materialized pre address, so look up only the few callee addresses that carry
    dictionary keys instead of going through the whole (growing) substitution each time. *)
let check_dict_keys {astate; callee_pre_dict_keys; callee_proc_name; call_location; subst} =
  let keys_to_check =
    List.filter_map (Lazy.force callee_pre_dict_keys) ~f:(fun (addr_pre, keys) ->
        to_caller_value_ astate subst addr_pre
        |> Option.map ~f:(fun addr_hist_caller -> (addr_hist_caller, keys)) )
  in
  PulseResult.list_fold keys_to_check ~init:astate
    ~f:(fun astate ((addr_caller, hist_caller), keys) ->
      PulseResult.container_fold
        ~fold:(IContainer.fold_of_pervasives_map_fold Attribute.ConstKeys.fold) keys ~init:astate
        ~f:(fun astate (key, (timestamp, trace)) ->
          let trace =
            Trace.ViaCall
              { f= Call callee_proc_name
              ; location= call_location
              ; history= hist_caller
              ; in_call= trace }
          in
          PulseOperations.add_dict_read_const_key timestamp trace addr_caller key astate ) )


(* {3 reading the pre from the current state} *)

(** Materialize the (abstract memory) subgraph of [pre] reachable from [addr_pre] in
    [call_state.astate] starting from address [addr_caller]. Report an error if some invalid
    addresses are traversed in the process. *)
let rec materialize_pre_from_address ~addr_pre cell_id ~addr_hist_caller path call_state =
  let* visited_status, call_state =
    visit call_state ~addr_callee:addr_pre cell_id ~addr_hist_caller path
  in
  match visited_status with
  | `AlreadyVisited ->
      Ok call_state
  | `NotAlreadyVisited -> (
      L.d_printfln "visiting from address %a <-> %a" AbstractValue.pp addr_pre AbstractValue.pp
        (fst addr_hist_caller) ;
      match UnsafeMemory.find_opt addr_pre call_state.callee_pre.BaseDomain.heap with
      | None ->
          Ok call_state
      | Some edges_pre -> (
        match
          BaseAddressAttributes.check_valid
            (AbductiveDomain.CanonValue.canon' call_state.astate (fst addr_hist_caller))
            (call_state.astate.post :> BaseDomain.t).attrs
        with
        | Error _ ->
            (* The address is invalid in the current state but the summary has edges starting from
               that address in memory. Don't "dereference" invalid addresses by accessing their
               edges. Instead, stop the exploration of the precondition from that address and carry
               on with the rest of the precondition. We need to explore as much of the precondition
               as we can to discover potential contradictions from the calle's path condition
               (mapped to the caller, and exploring more of the state will make the mapping more
               complete). But, we don't want to explore from the current address because that will
               materialize edges from that address that a) don't make sense because the address is
               invalid, and b) can confuse the solver into thinking the path is infeasible, for
               example if the address is null in the caller (if it is null *and* has edges coming
               out of it then it is a contradiction). We'll report the error later in
               [check_all_valid] after we have made sure that the path is satisfiable. Also there
               could be several addresses in that situation and [check_all_valid] will take care of
               reporting on the first one accessed by the callee (another reason why we don't want
               to report the error straight away). *)
            Ok
              { call_state with
                first_error= Option.first_some call_state.first_error (Some (fst addr_hist_caller))
              }
        | Ok () ->
            let* astate = check_dict_keys call_state in
            PulseResult.container_fold ~fold:UnsafeMemory.Edges.fold ~init:{call_state with astate}
              edges_pre ~f:(fun call_state (access_callee, (addr_pre_dest, pre_hist)) ->
                match (access_callee : Access.t) with
                | ArrayAccess _ ->
                    Ok
                      { call_state with
                        array_indices_to_visit=
                          {addr_pre_dest; pre_hist; access_callee; addr_hist_caller}
                          :: call_state.array_indices_to_visit }
                | FieldAccess _ | Dereference ->
                    (* only array accessess depend on abstract values and need translation *)
                    let access_caller = access_callee in
                    let astate, addr_hist_dest_caller =
                      Memory.eval_edge addr_hist_caller access_caller call_state.astate
                    in
                    let call_state = {call_state with astate} in
                    let path = LazyHeapPath.push access_callee path in
                    materialize_pre_from_address ~addr_pre:addr_pre_dest
                      (ValueHistory.get_cell_id_exn pre_hist)
                      ~addr_hist_caller:addr_hist_dest_caller path call_state ) ) )


let materialize_pre_from_array_index {addr_pre_dest; pre_hist; access_callee; addr_hist_caller} path
    call_state =
  let subst, access_caller =
    translate_access_to_caller call_state.astate call_state.subst access_callee
  in
  let astate, addr_hist_dest_caller =
    Memory.eval_edge addr_hist_caller access_caller call_state.astate
  in
  let call_state = {call_state with astate; subst} in
  (* HACK: we should probably visit the value in the (array) access too, but since it's a value
     normally it shouldn't appear in the heap anyway so there should be nothing to visit. *)
  materialize_pre_from_address ~addr_pre:addr_pre_dest
    (ValueHistory.get_cell_id_exn pre_hist)
    ~addr_hist_caller:addr_hist_dest_caller path call_state


let rec materialize_pre_from_array_indices call_state =
  match call_state.array_indices_to_visit with
  | [] ->
      Ok call_state
  | array_indices_to_visit ->
      let path = LazyHeapPath.unsupported in
      (* materializing array elements can discover more array accesses to visit, for instance in
         multi-dimensional arrays *)
      let* call_state =
        PulseResult.list_fold array_indices_to_visit
          ~init:{call_state with array_indices_to_visit= []}
          ~f:(fun call_state array_index_to_translate ->
            materialize_pre_from_array_index array_index_to_translate path call_state )
      in
      materialize_pre_from_array_indices call_state


let callee_deref_non_c_struct addr typ astate =
  match typ.Typ.desc with
  | Tstruct _ ->
      Some (addr, None)
  | _ ->
      UnsafeMemory.find_edge_opt addr Dereference astate
      |> Option.map ~f:(fun (value, hist) -> (value, ValueHistory.get_cell_id_exn hist))


(** materialize subgraph of [pre] rooted at the address represented by a [formal] parameter that has
    been instantiated with the corresponding [actual] into the current state [call_state.astate] *)
let materialize_pre_from_actual ~formal:(formal, typ) ~actual:(actual, _) call_state =
  let path = LazyHeapPath.from_pvar formal in
  let formal = Var.of_pvar formal in
  let callee_pre = call_state.callee_pre in
  L.d_printfln "Materializing PRE from [%a <- %a]" Var.pp formal AbstractValue.pp (fst actual) ;
  (let open IOption.Let_syntax in
   let* addr_formal_pre =
     UnsafeStack.find_opt formal callee_pre.BaseDomain.stack >>| ValueOrigin.value
   in
   let+ formal_pre, cell_id =
     callee_deref_non_c_struct addr_formal_pre typ callee_pre.BaseDomain.heap
   in
   materialize_pre_from_address ~addr_pre:formal_pre cell_id ~addr_hist_caller:actual path
     call_state )
  |> function Some result -> result | None -> Ok call_state


let materialize_pre_for_captured_vars ~captured_formals ~captured_actuals call_state =
  match
    PulseResult.list_fold2 captured_formals captured_actuals ~init:call_state
      ~f:(fun call_state formal actual -> materialize_pre_from_actual ~formal ~actual call_state )
  with
  | Unequal_lengths ->
      raise_notrace (Contradiction (CapturedFormalActualLength {captured_formals; captured_actuals}))
  | Ok result ->
      result


let materialize_pre_for_parameters ~formals ~actuals call_state =
  (* For each [(formal, actual)] pair, resolve them to addresses in their respective states then
     call [materialize_pre_from] on them.  Give up if calling the function introduces aliasing.
  *)
  match
    PulseResult.list_fold2 formals actuals ~init:call_state ~f:(fun call_state formal actual ->
        materialize_pre_from_actual ~formal ~actual call_state )
  with
  | Unequal_lengths ->
      raise_notrace (Contradiction (FormalActualLength {formals; actuals}))
  | Ok result ->
      result


let materialize_pre_for_globals path call_state =
  fold_globals_of_callee_stack path call_state.call_location call_state.callee_pre.BaseDomain.stack
    call_state ~f:(fun pvar ~addr_hist_callee:(addr_pre, pre_hist) ~addr_hist_caller call_state ->
      let path = LazyHeapPath.from_global pvar in
      materialize_pre_from_address ~addr_pre
        (ValueHistory.get_cell_id_exn pre_hist)
        ~addr_hist_caller path call_state )


let conjoin_callee_arith callee_path_condition call_state =
  L.d_printfln "applying callee path condition: (%a)[%a]" Formula.pp callee_path_condition
    pp_to_caller_subst call_state.subst ;
  let is_converted v =
    AddressAttributes.find_opt `Post v call_state.astate
    |> Option.exists ~f:Attributes.is_converted_integer
  in
  let subst, path_condition, new_eqs =
    Formula.and_callee_formula ~default:ValueHistory.epoch
      ~subst:(raw_map_of_to_caller_subst call_state.subst)
      ~is_converted call_state.astate.path_condition ~callee:callee_path_condition
    |> raise_if_unsat
  in
  let astate = AbductiveDomain.set_path_condition path_condition call_state.astate in
  let call_state = {call_state with astate; subst= to_caller_subst_of_raw_map subst} in
  incorporate_new_eqs new_eqs call_state |> raise_if_unsat


let caller_attrs_of_callee_attrs timestamp caller_history call_state callee_attrs =
  let subst_ref = ref call_state.subst in
  let f_subst v =
    let subst, (v', _hist) =
      subst_find_or_new call_state.astate !subst_ref v ~default_hist_caller:ValueHistory.epoch
    in
    subst_ref := subst ;
    v'
  in
  let attrs =
    Attributes.add_call_and_subst f_subst timestamp call_state.callee_proc_name
      call_state.call_location caller_history callee_attrs
  in
  ({call_state with subst= !subst_ref}, attrs)


let add_attributes pre_or_post {PathContext.timestamp} callee_attributes call_state =
  let add_for_address callee_attrs (addr_caller, caller_history) call_state =
    let call_state, attrs_caller =
      caller_attrs_of_callee_attrs timestamp caller_history call_state callee_attrs
    in
    let astate = call_state.astate in
    let astate =
      match pre_or_post with
      | `Post when Attributes.is_java_resource_released attrs_caller ->
          PulseOperations.java_resource_release ~recursive:true addr_caller astate
      | `Post when Attributes.is_csharp_resource_released attrs_caller ->
          PulseOperations.csharp_resource_release ~recursive:true addr_caller astate
      | `Post
        when Option.exists (Attributes.get_invalid attrs_caller) ~f:(fun (invalidation, _) ->
                 Invalidation.releases_resource invalidation ) ->
          AbductiveDomain.forget_function_applications_equal_to addr_caller astate
      | _ ->
          astate
    in
    let abduce_or_add =
      match pre_or_post with
      | `Pre ->
          AddressAttributes.abduce_all
      | `Post ->
          AddressAttributes.add_all
    in
    let astate = abduce_or_add addr_caller attrs_caller astate in
    let astate =
      match pre_or_post with
      | `Post when Option.is_some (Attributes.get_invalid attrs_caller) ->
          (* the callee ended a lifetime in this storage, so a [CppLifetimeBegun] we are holding
             from an earlier call describes an object that is no longer there. The callee clears
             its own marks when it invalidates; ours have to be cleared here. *)
          AddressAttributes.remove_cpp_lifetime_begun addr_caller astate
      | `Post when Attributes.is_cpp_lifetime_begun attrs_caller ->
          (* The mirror image, and the invalidation above takes precedence over it. The callee
             began a new lifetime in this storage, so an invalidation we are holding from an
             earlier call describes the PREVIOUS occupant and is no longer the most recent fact
             about that storage. A callee renewing a lifetime clears its own invalidation as it
             goes; the caller's has to be cleared here. Without this, destroy-in-callee followed
             by construct-in-callee -- the whole manual_lifetime idiom -- reports a use of the
             new object. *)
          AddressAttributes.begin_cpp_lifetime addr_caller astate
      | _ ->
          astate
    in
    let astate =
      match (pre_or_post, Attributes.get_uninitialized attrs_caller) with
      | `Post, Some typ ->
          (* the callee leaves the cell uninitialized, eg by copying an uninitialized field into it;
             this overrides earlier writes by the caller and the [WrittenTo] attribute *)
          AddressAttributes.uninitialize addr_caller typ astate
      | _ ->
          astate
    in
    if phys_equal astate call_state.astate then call_state else {call_state with astate}
  in
  UnsafeAttributes.fold
    (fun addr_callee callee_attrs call_state ->
      let call_state, addr_hist_caller =
        call_state_subst_find_or_new call_state addr_callee ~default_hist_caller:ValueHistory.epoch
      in
      add_for_address callee_attrs addr_hist_caller call_state )
    callee_attributes call_state


(** like [PulseOperations.degrade_mode_exp] for the reads of the caller, do not require the reads of
    the callee to be initialized in objects that an unknown call may have written to, including
    their fields and array elements but not the objects they point to, unless the caller knows them
    to be uninitialized (e.g. because of a later write) *)
let forget_must_be_initialized_below_unknown_effects call_state =
  let heap = call_state.callee_pre.BaseDomain.heap in
  let rec add_with_fields addr below =
    if AddressSet.mem addr below then below
    else
      let below = AddressSet.add addr below in
      UnsafeMemory.find_opt addr heap
      |> Option.fold ~init:below ~f:(fun below edges ->
          UnsafeMemory.Edges.fold edges ~init:below ~f:(fun below (access, (dest, _)) ->
              match (access : Access.t) with
              | FieldAccess _ | ArrayAccess _ ->
                  add_with_fields dest below
              | Dereference ->
                  below ) )
  in
  let below_unknown_effects =
    UnsafeMemory.fold
      (fun addr_pre _ below ->
        if
          Option.exists (to_caller_value call_state addr_pre) ~f:(fun (addr_caller, _) ->
              AddressAttributes.has_unknown_effect addr_caller call_state.astate )
        then add_with_fields addr_pre below
        else below )
      heap AddressSet.empty
  in
  if AddressSet.is_empty below_unknown_effects then call_state
  else
    let is_uninitialized_in_caller addr_pre =
      Option.exists (to_caller_value call_state addr_pre) ~f:(fun (addr_caller, _) ->
          AddressAttributes.is_uninitialized addr_caller call_state.astate )
    in
    let attrs =
      AddressSet.fold
        (fun addr_pre attrs ->
          if is_uninitialized_in_caller addr_pre then attrs
          else UnsafeAttributes.remove_must_be_initialized addr_pre attrs )
        below_unknown_effects call_state.callee_pre.attrs
    in
    {call_state with callee_pre= {call_state.callee_pre with attrs}}


(** the cells of the caller's constant objects, which the callee cannot change unless it is the
    constructor or the destructor of one of them, or the initializer of a global *)
let constant_object_cells ~actuals {astate; callee_proc_name} =
  if Option.is_some (Procname.get_global_name_of_initializer callee_proc_name) then
    AbstractValue.Set.empty
  else
    let except =
      if Procname.is_constructor callee_proc_name || Procname.is_destructor callee_proc_name then
        List.hd actuals |> Option.map ~f:(fun ((this, _), _) -> this)
      else None
    in
    AbductiveDomain.constant_object_cells ?except astate


(** the value of the caller's cell [addr_caller] at the callee's [access], if the caller has one *)
let caller_edge_opt call_state addr_caller (access : Access.t) =
  let open Option.Monad_infix in
  ( match access with
    | ArrayAccess (typ, index) -> (
        to_caller_value call_state index >>| fun (index, _) : Access.t -> ArrayAccess (typ, index) )
    | FieldAccess _ | Dereference ->
        Some access )
  >>= fun access ->
  UnsafeMemory.find_opt addr_caller (call_state.astate.AbductiveDomain.post :> BaseDomain.t).heap
  >>= UnsafeMemory.Edges.find_opt access
  >>| fun (addr, hist) ->
  ((AbductiveDomain.CanonValue.canon' call_state.astate addr :> AbstractValue.t), hist)


(** The callee cannot have changed the caller's constant objects, but its post can have new values
    in their cells, eg it called an unknown function where it did not know they were constant. Map
    each such value to the one the caller has in that cell, before the callee's path condition and
    post are translated, so that its return value, its arithmetic and the writes through these
    values are about the caller's values. A new callee value is mapped only with everything the
    callee reaches from it, and only when these are all values stored in constant cells or constant
    sub-objects, so that the caller's cells get no edge from it where they have one: another callee
    cell can map to the same caller cell, and the caller's cell would then get the edges of both.
    The sub-objects that can change and the array elements keep the callee's values, as the cells of
    any other object do. *)
let rebind_constant_cells ~actuals call_state =
  let constants = constant_object_cells ~actuals call_state in
  let post_edges addr_callee =
    UnsafeMemory.find_opt addr_callee call_state.callee_post.BaseDomain.heap
    |> Option.value ~default:UnsafeMemory.Edges.empty
  in
  (* the substitution extended with the new callee value [addr_post], found at [access] of the
     caller's constant cell [addr_caller], and with what the callee reaches from it, or [None] if
     one of these is not the caller's value at the same access *)
  let rec bind_value ~depth addr_caller (access : Access.t) addr_post subst =
    let open Option.Monad_infix in
    caller_edge_opt call_state addr_caller access
    >>= fun ((addr_dest, _) as addr_hist_dest) ->
    let is_constant = AbstractValue.Set.mem addr_dest constants in
    let is_value_or_constant =
      match access with
      | Dereference ->
          true
      | FieldAccess _ ->
          is_constant
      | ArrayAccess _ ->
          false
    in
    let edges = post_edges addr_post in
    let is_leaf = UnsafeMemory.Edges.is_empty edges in
    if (not is_value_or_constant) || ((not is_leaf) && not (is_constant && depth < 16)) then None
    else
      let subst = add_to_caller_subst addr_post addr_hist_dest subst in
      UnsafeMemory.Edges.fold edges ~init:(Some subst) ~f:(fun subst_opt (access, (addr, _)) ->
          subst_opt
          >>= fun subst ->
          match caller_edge_opt call_state addr_dest access with
          | None ->
              (* the caller's cell gets this edge from the callee only *)
              Some subst
          | Some (addr_dest_value, _) -> (
            match to_caller_value {call_state with subst} addr with
            | Some (addr_caller_value, _) ->
                Option.some_if (AbstractValue.equal addr_dest_value addr_caller_value) subst
            | None ->
                bind_value ~depth:(depth + 1) addr_dest access addr subst ) )
  in
  let rebind_cell addr_callee addr_caller call_state =
    UnsafeMemory.Edges.fold (post_edges addr_callee) ~init:call_state
      ~f:(fun call_state (access, (addr_post, _)) ->
        if Option.is_some (to_caller_value call_state addr_post) then call_state
        else
          match bind_value ~depth:0 addr_caller access addr_post call_state.subst with
          | Some subst ->
              {call_state with subst}
          | None ->
              call_state )
  in
  let is_modified addr_callee =
    Option.is_none (UnsafeMemory.find_opt addr_callee call_state.callee_pre.BaseDomain.heap)
    || UnsafeAttributes.find_opt addr_callee call_state.callee_post.BaseDomain.attrs
       |> Option.exists ~f:Attributes.is_modified
  in
  if AbstractValue.Set.is_empty constants then call_state
  else
    UnsafeMemory.fold
      (fun addr_callee _edges_post call_state ->
        match to_caller_value call_state addr_callee with
        | Some (addr_caller, _)
          when AbstractValue.Set.mem addr_caller constants && is_modified addr_callee ->
            rebind_cell addr_callee addr_caller call_state
        | _ ->
            call_state )
      call_state.callee_post.BaseDomain.heap call_state


let materialize_pre path ~captured_formals ~captured_actuals ~formals ~actuals call_state =
  PerfEvent.(log (fun logger -> log_begin_event logger ~name:"pulse call pre" ())) ;
  let r =
    (* first make as large a mapping as we can between callee values and caller values... *)
    materialize_pre_for_parameters ~formals ~actuals call_state
    >>= materialize_pre_for_captured_vars ~captured_formals ~captured_actuals
    >>= materialize_pre_for_globals path >>| rebind_constant_cells ~actuals
    >>=
    (* ...then relational arithmetic constraints in the callee's attributes will make sense in
           terms of the caller's values *)
    conjoin_callee_arith (AbductiveDomain.Summary.get_path_condition call_state.callee_summary)
    >>= materialize_pre_from_array_indices >>| forget_must_be_initialized_below_unknown_effects
    >>| fun call_state -> add_attributes `Pre path call_state.callee_pre.attrs call_state
  in
  PerfEvent.(log (fun logger -> log_end_event logger ())) ;
  r


(* {3 applying the post to the current state} *)

(* Don't use visit when applying the post, it's too heavy due to the careful handling of values it
   does when exploring the pre. Instead use [subst_find_or_new] or
   [call_state_subst_find_or_new]. *)
let visit () = `UseSubstFindOrNewInsteadForThePost [@@warning "-unused-value-declaration"]

let is_cell_read_only ~edges_pre_opt ~cell_post:(_, attrs_post) =
  match edges_pre_opt with None -> false | Some _ -> not (Attributes.is_modified attrs_post)


let translate_accesses_pre edges_pre call_state =
  UnsafeMemory.Edges.fold ~init:(call_state.subst, AccessSet.empty) edges_pre
    ~f:(fun (subst, accesses) (access_callee, _) ->
      let subst, access = translate_access_to_caller call_state.astate subst access_callee in
      (subst, AccessSet.add access accesses) )


let delete_edges_in_callee_pre_from_caller ~edges_pre_opt addr_caller call_state =
  match
    UnsafeMemory.find_opt addr_caller (call_state.astate.AbductiveDomain.post :> BaseDomain.t).heap
  with
  | None ->
      (call_state.subst, BaseMemory.Edges.empty)
  | Some old_post_edges -> (
    match edges_pre_opt with
    | None ->
        (call_state.subst, old_post_edges)
    | Some edges_pre ->
        let subst, translated_accesses_pre = translate_accesses_pre edges_pre call_state in
        let post_edges =
          (* abuse of [UnsafeMemory.Edges]; it's fine because [post_edges] is used to *write* to
             the current state. Edges are allowed to contain non-normalized values (though it
             shouldn't even be the case here!) since we'll normalize them on the fly on read. *)
          UnsafeMemory.Edges.filter (UnsafeMemory.Edges.forget_kept old_post_edges)
            ~f:(fun (access_caller, _) ->
              (* delete edge if some edge for the same access exists in the pre *)
              not (AccessSet.mem access_caller translated_accesses_pre) )
        in
        (subst, post_edges) )


(** The constructor being analysed keeps all the edges of the object it builds (see
    {!PulseBaseMemory.is_object_under_construction}), also when it calls, eg, a method on it. When
    the post of the callee lost no edge and has every edge of its pre, its edges are added to the
    ones of the caller as the most recent ones, and the others are unchanged. *)
let keep_edges_of_object_under_construction ~edges_pre_opt ~translated_post_edges addr_caller
    call_state =
  let post_heap = (call_state.astate.AbductiveDomain.post :> BaseDomain.t).heap in
  if not (UnsafeMemory.is_object_under_construction post_heap addr_caller) then None
  else
    match UnsafeMemory.find_opt addr_caller post_heap with
    | None ->
        None
    | Some old_post_edges ->
        let subst, accesses_pre =
          Option.value_map edges_pre_opt ~default:(call_state.subst, AccessSet.empty)
            ~f:(fun edges_pre -> translate_accesses_pre edges_pre call_state )
        in
        if
          UnsafeMemory.Edges.is_lossy translated_post_edges
          || UnsafeMemory.Edges.is_lossy old_post_edges
          || not (AccessSet.for_all (UnsafeMemory.Edges.mem translated_post_edges) accesses_pre)
        then None
        else
          Some
            ( subst
            , UnsafeMemory.Edges.fold translated_post_edges ~init:old_post_edges
                ~f:(fun edges (access, addr_hist) ->
                  UnsafeMemory.Edges.add ~keep_all:true access addr_hist edges ) )


let record_post_cell {PathContext.timestamp} ~edges_pre_opt ~edges_callee_post ~is_constant
    (addr_caller, hist_caller) call_state =
  let edges_callee_post, edges_pre_opt =
    if is_constant then
      (* where [rebind_constant_cells] mapped the callee's value to the one the caller already has
         in its constant cell, the caller keeps its edge and its history *)
      let is_caller_value (access, (addr_callee, _)) =
        match
          (caller_edge_opt call_state addr_caller access, to_caller_value call_state addr_callee)
        with
        | Some (addr_dest, _), Some (addr, _) ->
            AbstractValue.equal addr_dest addr
        | _ ->
            false
      in
      let is_kept edge = not (is_caller_value edge) in
      let is_dropped access =
        UnsafeMemory.Edges.find_opt access edges_callee_post
        |> Option.exists ~f:(fun addr_hist -> is_caller_value (access, addr_hist))
      in
      ( UnsafeMemory.Edges.filter edges_callee_post ~f:is_kept
      , Option.map edges_pre_opt
          ~f:(UnsafeMemory.Edges.filter ~f:(fun (access, _) -> not (is_dropped access))) )
    else (edges_callee_post, edges_pre_opt)
  in
  let subst, translated_post_edges =
    UnsafeMemory.Edges.fold
      ~init:
        ( call_state.subst
        , BaseMemory.Edges.add_loss_from ~from:edges_callee_post BaseMemory.Edges.empty )
      edges_callee_post
      ~f:(fun (subst, translated_edges) (access_callee, (addr_callee, hist_post)) ->
        let subst, (addr_curr, hist_curr) =
          subst_find_or_new call_state.astate subst addr_callee ~default_hist_caller:hist_caller
        in
        let hist_caller =
          let open Option.Monad_infix in
          ValueHistory.get_cell_ids hist_post
          >>= ValueHistory.of_cell_ids_in_map call_state.hist_map
          |> Option.value ~default:hist_curr
        in
        let subst, access = translate_access_to_caller call_state.astate subst access_callee in
        let translated_edges =
          UnsafeMemory.Edges.add access
            ( addr_curr
            , ValueHistory.sequence
                (Call
                   { f= Call call_state.callee_proc_name
                   ; location= call_state.call_location
                   ; in_call= hist_post
                   ; timestamp } )
                hist_caller )
            translated_edges
        in
        (subst, translated_edges) )
  in
  let call_state = {call_state with subst} in
  let subst, edges_post_caller =
    match
      keep_edges_of_object_under_construction ~edges_pre_opt ~translated_post_edges addr_caller
        call_state
    with
    | Some subst_edges ->
        subst_edges
    | None ->
        let subst, post_edges_minus_pre =
          delete_edges_in_callee_pre_from_caller ~edges_pre_opt addr_caller call_state
        in
        (subst, BaseMemory.Edges.union_left_biased translated_post_edges post_edges_minus_pre)
  in
  { call_state with
    subst
  ; astate= AbductiveDomain.set_post_edges addr_caller edges_post_caller call_state.astate }


let rec record_post_for_address path ~constants ~addr_callee ~addr_hist_caller call_state =
  L.d_printf "visiting %a<->%a.. " AbstractValue.pp addr_callee AbstractValue.pp
    (fst addr_hist_caller) ;
  if AddressSet.mem addr_callee call_state.visited then Ok call_state
  else
    let call_state = {call_state with visited= AddressSet.add addr_callee call_state.visited} in
    match
      AbductiveDomain.find_post_cell_opt addr_callee
        (call_state.callee_summary : AbductiveDomain.Summary.t :> AbductiveDomain.t)
    with
    | None ->
        Ok call_state
    | Some ((edges_callee_post, _) as cell_callee_post) ->
        let edges_pre_opt =
          UnsafeMemory.find_opt addr_callee call_state.callee_pre.BaseDomain.heap
        in
        let call_state_after_post =
          if is_cell_read_only ~edges_pre_opt ~cell_post:cell_callee_post then (
            L.d_printfln "cell at %a is read-only, not modifying@\n" AbstractValue.pp addr_callee ;
            call_state )
          else
            let is_constant =
              AbstractValue.Set.mem
                ( AbductiveDomain.CanonValue.canon' call_state.astate (fst addr_hist_caller)
                  :> AbstractValue.t )
                (Lazy.force constants)
            in
            record_post_cell path ~edges_pre_opt addr_hist_caller ~edges_callee_post ~is_constant
              call_state
        in
        UnsafeMemory.Edges.fold ~init:(Ok call_state_after_post) edges_callee_post
          ~f:(fun call_state (_access, (addr_callee_dest, _)) ->
            let* call_state in
            let call_state, addr_hist_curr_dest =
              call_state_subst_find_or_new call_state addr_callee_dest
                ~default_hist_caller:(snd addr_hist_caller)
            in
            record_post_for_address path ~constants ~addr_callee:addr_callee_dest
              ~addr_hist_caller:addr_hist_curr_dest call_state )


let apply_post_from_callee_pre path ~constants call_state =
  UnsafeMemory.fold
    (fun addr_callee _edges_callee_pre call_state ->
      let* call_state in
      match to_caller_value call_state addr_callee with
      | Some addr_hist_caller ->
          record_post_for_address path ~constants ~addr_callee ~addr_hist_caller call_state
      | None ->
          Ok call_state )
    call_state.callee_pre.heap (Ok call_state)


let apply_post_from_callee_post path ~constants call_state =
  UnsafeMemory.fold
    (fun addr_callee _edges_callee call_state_result ->
      if AddressSet.mem addr_callee call_state.visited then call_state_result
      else
        let* call_state = call_state_result in
        let call_state, addr_hist_caller =
          call_state_subst_find_or_new call_state addr_callee
            ~default_hist_caller:ValueHistory.epoch
        in
        record_post_for_address path ~constants ~addr_callee ~addr_hist_caller call_state )
    (AbductiveDomain.Summary.get_post call_state.callee_summary).heap (Ok call_state)


let report_mutual_recursion_cycle
    ({InterproceduralAnalysis.add_errlog; proc_desc; err_log} as analysis_data) cycle
    ~is_call_with_same_values =
  let proc_name = Procdesc.get_proc_name proc_desc in
  PulseMutualRecursion.iter_rotations cycle ~f:(fun cycle ->
      let inner_call, _ = PulseMutualRecursion.get_inner_call cycle in
      let location = PulseMutualRecursion.get_outer_location cycle in
      match Procdesc.load inner_call with
      | None ->
          (* cannot happen but also if the procedure is undefined then we shouldn't report
             anyway *)
          ()
      | Some inner_proc_desc ->
          let is_foreign_procedure = not (Procname.equal inner_call proc_name) in
          let report_analysis_data, err_log =
            if is_foreign_procedure then
              let err_log = Errlog.empty () in
              (InterproceduralAnalysis.for_procedure inner_proc_desc err_log analysis_data, err_log)
            else (analysis_data, err_log)
          in
          L.d_printfln "reporting on procedure %a (foreign=%b) at %a" Procname.pp inner_call
            is_foreign_procedure Location.pp_file_pos location ;
          PulseReport.report report_analysis_data ~is_suppressed:false ~latent:false
            (MutualRecursionCycle {cycle; location; is_call_with_same_values}) ;
          if is_foreign_procedure then add_errlog inner_call err_log )


let record_recursive_calls ({InterproceduralAnalysis.proc_desc} as analysis_data) call_state =
  let is_global_initializer proc_name =
    Option.is_some (Procname.get_global_name_of_initializer proc_name)
  in
  if
    is_global_initializer (Procdesc.get_proc_name proc_desc)
    || is_global_initializer call_state.callee_proc_name
  then (
    (* global initializers run at most once per path so cycles through them, eg between globals
       whose initializers refer to each other, are not infinite recursion *)
    L.d_printfln "Not recording recursive calls involving global initializers in call to %a"
      Procname.pp call_state.callee_proc_name ;
    call_state )
  else if Procname.is_hack_xinit (Procdesc.get_proc_name proc_desc) then (
    L.d_printfln "Not recording recursive calls for Hack xinit caller function %a" Procname.pp
      (Procdesc.get_proc_name proc_desc) ;
    call_state )
  else if Procname.is_hack_xinit call_state.callee_proc_name then (
    (* shouldn't get there normally since we are careful never to record a recursive cycle for xinit
       functions in the first place *)
    L.d_printfln "Not recording recursive calls for Hack xinit callee function %a" Procname.pp
      call_state.callee_proc_name ;
    call_state )
  else
    let callee_recursive_calls =
      PulseMutualRecursion.Set.filter_map
        (fun cycle ->
          match
            PulseMutualRecursion.add_call
              (raw_map_of_to_caller_subst call_state.subst)
              call_state.callee_proc_name call_state.call_location cycle
          with
          | None ->
              None
          | Some cycle ->
              let inner_callee, inner_callee_args = PulseMutualRecursion.get_inner_call cycle in
              if Procname.equal inner_callee (Procdesc.get_proc_name proc_desc) then (
                let is_call_with_same_values =
                  AbductiveDomain.are_same_values_as_pre_formals proc_desc inner_callee_args
                    call_state.astate
                in
                if Config.trace_mutual_recursion_cycle_checker then
                  L.progress
                    "@\n\
                     we found a complete cycle from %a to %a@\n\
                     is_call_with_same_values returned %b"
                    Procname.pp
                    (Procdesc.get_proc_name proc_desc)
                    PulseMutualRecursion.pp cycle is_call_with_same_values ;
                report_mutual_recursion_cycle ~is_call_with_same_values analysis_data cycle ;
                None )
              else Some cycle )
        (AbductiveDomain.Summary.get_recursive_calls call_state.callee_summary)
    in
    let astate = AbductiveDomain.add_recursive_calls callee_recursive_calls call_state.astate in
    {call_state with astate}


let record_skipped_calls call_state =
  let callee_skipped_calls =
    SkippedCalls.map
      (fun trace ->
        Trace.ViaCall
          { f= Call call_state.callee_proc_name
          ; location= call_state.call_location
          ; history= ValueHistory.epoch
          ; in_call= trace } )
      (AbductiveDomain.Summary.get_skipped_calls call_state.callee_summary)
  in
  let astate = AbductiveDomain.add_skipped_calls callee_skipped_calls call_state.astate in
  {call_state with astate}


let record_transitive_info {InterproceduralAnalysis.tenv} call_state =
  if PulseTransitiveAccessChecker.should_skip_call tenv call_state.callee_proc_name then call_state
  else
    let astate =
      AbductiveDomain.transfer_transitive_info_to_caller call_state.callee_proc_name
        call_state.call_location call_state.callee_summary call_state.astate
    in
    {call_state with astate}


let apply_unknown_effects call_state =
  let open IOption.Let_syntax in
  L.d_printfln "Applying unknown effects, call_state before = %a" pp_call_state call_state ;
  let is_modified_by_call addr_caller access =
    match to_callee_addr call_state addr_caller with
    | None ->
        false
    | Some (addr_callee, _) ->
        let edges_callee_pre =
          UnsafeMemory.find_opt addr_callee call_state.callee_pre.heap
          |> Option.value ~default:BaseMemory.Edges.empty
        in
        let edges_callee_post =
          UnsafeMemory.find_opt addr_callee
            (AbductiveDomain.Summary.get_post call_state.callee_summary).heap
          |> Option.value ~default:BaseMemory.Edges.empty
        in
        let pre_value = UnsafeMemory.Edges.find_opt access edges_callee_pre >>| fst in
        let post_value = UnsafeMemory.Edges.find_opt access edges_callee_post >>| fst in
        (* havoc only fields that haven't been havoc'd already during the call *)
        not (Option.equal AbstractValue.equal post_value pre_value)
  in
  let transfer_ownership addr_callee attrs astate =
    (let* _call, _hist = Attributes.get_ownership_transferred attrs in
     let+ addr_caller, _ = to_caller_value call_state (CanonValue.downcast addr_callee) in
     L.d_printfln "transferring the ownership of %a@\n" AbstractValue.pp addr_caller ;
     AbductiveDomain.transfer_ownership addr_caller astate )
    |> Option.value ~default:astate
  in
  let transfer_file_descriptor_ownership addr_callee attrs astate =
    (let* _call, _hist = Attributes.get_file_descriptor_ownership_transferred attrs in
     let+ addr_caller, _ = to_caller_value call_state (CanonValue.downcast addr_callee) in
     PulseOperations.forget_file_descriptors_passed_by_value [(addr_caller, StdTyp.int)] astate )
    |> Option.value ~default:astate
  in
  let overwrite_contents addr_callee attrs astate =
    (let* hist = Attributes.get_contents_overwritten attrs in
     let+ addr_caller, _ = to_caller_value call_state (CanonValue.downcast addr_callee) in
     AbductiveDomain.overwrite_contents hist addr_caller astate ~havoc_filter:(fun addr_caller ->
         not (is_modified_by_call addr_caller Dereference) ) )
    |> Option.value ~default:astate
  in
  let astate =
    BaseAddressAttributes.fold
      (fun addr_callee attrs astate ->
        (let* _, havoc_hist = Attributes.get_unknown_effect attrs in
         let+ addr_caller, _ = to_caller_value call_state (CanonValue.downcast addr_callee) in
         (* NOTE: could be optimized to remember the addresses already visited in case many
            addresses have the [UnknownEffect] attribute and share important parts of the memory
            graph (unlikely) *)
         L.d_printfln "applying unknown effects on %a@\n  @[<2>" AbstractValue.pp addr_caller ;
         let astate =
           AbductiveDomain.apply_unknown_effect havoc_hist addr_caller astate
             ~havoc_filter:(fun addr_caller access _ ->
               (* havoc only fields that haven't been havoc'd already during the call *)
               not (is_modified_by_call addr_caller access) )
         in
         L.d_printfln "@]" ;
         astate )
        |> Option.value ~default:astate
        |> transfer_ownership addr_callee attrs
        |> transfer_file_descriptor_ownership addr_callee attrs
        |> overwrite_contents addr_callee attrs )
      (AbductiveDomain.Summary.get_post call_state.callee_summary).attrs call_state.astate
  in
  {call_state with astate}


let read_return_value {PathContext.timestamp} call_state =
  let return_var = Var.of_pvar (Pvar.get_ret_pvar call_state.callee_proc_name) in
  match
    Stack.find_opt return_var
      (call_state.callee_summary : AbductiveDomain.Summary.t :> AbductiveDomain.t)
  with
  | None ->
      (call_state, None)
  | Some vo_return -> (
    match
      UnsafeMemory.find_edge_opt (ValueOrigin.value vo_return) Dereference
        (AbductiveDomain.Summary.get_post call_state.callee_summary).BaseDomain.heap
    with
    | None ->
        (call_state, None)
    | Some (return_callee, return_callee_hist) ->
        let return_caller, default_return_caller_hist =
          match to_caller_value call_state return_callee with
          | Some return_caller_hist ->
              return_caller_hist
          | None ->
              (AbstractValue.mk_fresh_same_kind return_callee, ValueHistory.epoch)
        in
        L.d_printfln_escaped "Found [return] <-> %a" AbstractValue.pp return_caller ;
        (* need to add the call to the returned history too *)
        let return_caller_hist =
          ValueHistory.sequence
            (Call
               { f= Call call_state.callee_proc_name
               ; location= call_state.call_location
               ; in_call= return_callee_hist
               ; timestamp } )
            (let open Option.Monad_infix in
             ValueHistory.get_cell_ids return_callee_hist
             >>= ValueHistory.of_cell_ids_in_map call_state.hist_map
             |> Option.value ~default:default_return_caller_hist )
        in
        ( call_state
        , Some
            (Formula.get_var_repr call_state.astate.path_condition return_caller, return_caller_hist)
        ) )


let is_std_vector_reserved_in_caller call_state array_callee =
  let heap = call_state.callee_pre.BaseDomain.heap in
  let points_to_array addr =
    UnsafeMemory.find_edge_opt addr Dereference heap
    |> Option.exists ~f:(fun (pointee, _) -> AbstractValue.equal pointee array_callee)
  in
  UnsafeMemory.exists
    (fun vector_callee edges ->
      UnsafeMemory.Edges.exists edges ~f:(fun (_, (field, _)) -> points_to_array field)
      && Option.exists (to_caller_value call_state vector_callee) ~f:(fun (vector_caller, _) ->
          AddressAttributes.is_std_vector_reserved vector_caller call_state.astate ) )
    heap


let invalidates_all_elements call_state array_callee callee_attrs =
  (* [erase] keeps the array, but the caller does not know which of its elements were before the
     erased position *)
  Attributes.get_std_vector_erased callee_attrs |> Option.is_some
  ||
  match Attributes.get_invalid callee_attrs with
  | Some (StdVector (PushBack | EmplaceBack | Resize), _) ->
      (* like the models of these functions, assume that [reserve] made enough space *)
      not (is_std_vector_reserved_in_caller call_state array_callee)
  | Some (StdVector (Assign | Clear | Destructor | Emplace | Insert | Reserve | ShrinkToFit), _) ->
      true
  | Some (StdVector Erase, _) | Some _ | None ->
      (* an erased element, not an array *)
      false


(* The callee only invalidates the elements of a reallocated [std::vector] array that it accessed
   (see [PulseOperations.invalidate_array_elements]), so extend the invalidation to the elements
   known to the caller. Collect them before [apply_unknown_effects] havocs the array, and invalidate
   them after [add_attributes] to keep the callee's own invalidation of the elements it accessed. *)
let add_elements_of_reallocated_array call_state addr_callee callee_attrs elems =
  if invalidates_all_elements call_state addr_callee callee_attrs then
    Option.value_map (to_caller_value call_state addr_callee) ~default:elems
      ~f:(fun (addr_caller, _) ->
        Memory.fold_edges addr_caller call_state.astate ~init:elems
          ~f:(fun elems (access, (elem, _)) ->
            match (access : Access.t) with
            | ArrayAccess _ ->
                let destroyed =
                  match Attributes.get_invalid callee_attrs with
                  | Some (StdVector Destructor, _) ->
                      AbductiveDomain.reachable_addresses_from
                        ~edge_filter:(function
                          | FieldAccess _ | ArrayAccess _ -> true | Dereference -> false )
                        (Seq.return elem) call_state.astate `Post
                  | _ ->
                      AbstractValue.Set.singleton elem
                in
                AbstractValue.Set.fold
                  (fun elem elems -> (addr_caller, elem) :: elems)
                  destroyed elems
            | _ ->
                elems ) )
  else elems


let invalidate_elements_of_reallocated_arrays elems call_state =
  let astate =
    List.fold elems ~init:call_state.astate ~f:(fun astate (addr_caller, elem) ->
        let attrs = AddressAttributes.find_opt `Post addr_caller astate in
        let invalidation =
          match Option.bind attrs ~f:Attributes.get_invalid with
          | Some ((StdVector _, _) as invalidation) ->
              Some invalidation
          | _ ->
              Option.bind attrs ~f:Attributes.get_std_vector_erased
              |> Option.map ~f:(fun trace -> (Invalidation.StdVector Erase, trace))
        in
        Option.value_map invalidation ~default:astate ~f:(fun (cause, trace) ->
            AddressAttributes.add_one elem (Attribute.Invalid (cause, trace)) astate ) )
  in
  {call_state with astate}


(** whether the invalidation of an object releases its storage, and so also the storage of its
    fields and array elements: these are the invalidations that [PulseModelsImport.free_or_delete]
    extends to the interiors of the object it frees. The match is exhaustive so that a new kind of
    invalidation has to be decided on. *)
let releases_interiors (invalidation : Invalidation.t) =
  match invalidation with
  | CFree | CppDelete | CppDeleteArray | FClose _ ->
      true
  | CppDestructedInPlace ->
      (* the storage survives for a new object to be built in it, and a callee beginning that new
         lifetime renews only the object in the caller, not its interiors (see [add_attributes]) *)
      false
  | OptionalEmpty ->
      (* the [std::optional] models renew the storage of the contained object themselves *)
      false
  | StdVector _ | StdString _ | StdContainer _ | CppMap _ ->
      (* the container models, and [add_elements_of_reallocated_array] for [std::vector] *)
      false
  | GoneOutOfScope _ ->
      (* the locals of the callee are not cells of the caller *)
      false
  | ComparedToNullInThisProcedure _
  | ConstantDereference _
  | EndIterator
  | HandedOverToStream _
  | OutOfBounds _ ->
      (* no lifetime ends *)
      false


(* [PulseModelsImport.free_or_delete] invalidates the fields and array elements of the object it
   frees, but only those in the heap of the procedure that frees it. The summary of that procedure
   then invalidates only the object itself, and a pointer the caller holds into it, e.g. [&n->field]
   taken before calling [destroy(n)], stays valid. So extend the invalidation of each freed object
   to its interiors in the caller. Only the interiors that the caller knew before the call matter:
   the caller cannot hold those that the pre of the callee adds to it during the call, e.g. the
   members that a destructor reads. They are found in the state of the caller before the call, and
   invalidated after [add_attributes], with the invalidation of the object in the caller.

   The fields that Pulse's models add to objects keep the state of the model, not storage of the
   object: a model may make one lead to a cell of another object, e.g. the copy of an iterator
   shares the cell of the original, so they are not followed. *)
let is_interior_access (access : Access.t) =
  match access with
  | FieldAccess field ->
      not (Typ.Name.equal (Fieldname.get_class_name field) Fieldname.pulse_model_class)
  | ArrayAccess _ ->
      true
  | Dereference ->
      false


(** the value in [caller_astate], the state of the caller before the call, of [addr_callee] when the
    callee releases it, and so its interiors too, and the caller knew some of these interiors. A
    [delete] whose deallocation function may keep the storage, e.g. a class-specific
    [operator delete] keeping it for a new object built in it, is not known to release them, so only
    the object itself is invalid in the caller then (see [CppDeleteMayKeepStorage]). *)
let freed_object_in_caller ~caller_astate call_state addr_callee callee_attrs =
  match Attributes.get_invalid callee_attrs with
  | Some (invalidation, _)
    when releases_interiors invalidation
         && not (Attributes.is_cpp_delete_may_keep_storage callee_attrs) ->
      let open IOption.Let_syntax in
      let* addr_caller, _ = to_caller_value call_state addr_callee in
      let addr_caller =
        (AbductiveDomain.CanonValue.canon' caller_astate addr_caller :> AbstractValue.t)
      in
      Option.some_if
        (Memory.exists_edge addr_caller caller_astate ~f:(fun (access, _) ->
             is_interior_access access ) )
        addr_caller
  | _ ->
      None


(** add to [visited] and to [interiors] the fields and array elements of [addr] in the caller,
    recursively, that are not in [visited] already; the indices of the elements are not interiors *)
let add_interiors astate addr (visited, interiors) =
  let heap = (astate.AbductiveDomain.post :> BaseDomain.t).heap in
  let rec visit addr acc =
    match UnsafeMemory.find_opt addr heap with
    | None ->
        acc
    | Some edges ->
        UnsafeMemory.Edges.fold edges ~init:acc
          ~f:(fun ((visited, interiors) as acc) (access, (dest, _)) ->
            if is_interior_access access then
              let dest = (AbductiveDomain.CanonValue.canon' astate dest :> AbstractValue.t) in
              if AddressSet.mem dest visited then acc
              else visit dest (AddressSet.add dest visited, dest :: interiors)
            else acc )
  in
  visit addr (visited, interiors)


(** the values among [candidates], other than [excluded], that the caller holds otherwise than as
    the interiors of other objects: the values of variables and the contents of memory cells. The
    search stops once [count] of them, i.e. all of them, are found. *)
let held_values ~candidates ~excluded ~count astate =
  let to_find = ref count in
  let held = ref AddressSet.empty in
  (* whether all the candidates are held once [v] is *)
  let hold v =
    let v = (AbductiveDomain.CanonValue.canon' astate v :> AbstractValue.t) in
    if
      AddressSet.mem v candidates
      && (not (AddressSet.mem v excluded))
      && not (AddressSet.mem v !held)
    then (
      held := AddressSet.add v !held ;
      decr to_find ) ;
    !to_find <= 0
  in
  let post = (astate.AbductiveDomain.post :> BaseDomain.t) in
  ( UnsafeStack.exists (fun _var origin -> hold (ValueOrigin.value origin)) post.stack
  || UnsafeMemory.exists
       (fun _addr edges ->
         UnsafeMemory.Edges.exists edges ~f:(fun (access, (dest, _)) ->
             match (access : Access.t) with
             | Dereference ->
                 hold dest
             | FieldAccess _ | ArrayAccess _ ->
                 false ) )
       post.heap )
  |> ignore ;
  !held


(* An object that the caller reaches from its pre, e.g. through a parameter, stays in its summary.
   Of its interiors, only those that the caller holds are invalidated: an access through the freed
   object itself is reported on the object, and invalidating the other interiors too, e.g. all the
   members that a destructor read, would only make the summaries bigger. The interiors of the other
   freed objects, allocated by the caller or by its callees, are invalidated without looking for
   the cells that hold them. *)
let interiors_of_freed_objects astate freed =
  if List.is_empty freed then []
  else
    let pre_heap = (astate.AbductiveDomain.pre :> BaseDomain.t).heap in
    let in_pre, allocated =
      List.partition_tf freed ~f:(fun addr -> UnsafeMemory.mem addr pre_heap)
    in
    (* each interior is visited once even when it belongs to several freed objects, and the freed
       objects themselves are not interiors *)
    let roots = AddressSet.of_list freed in
    let walk visited addrs =
      List.fold addrs ~init:(visited, []) ~f:(fun (visited, acc) addr ->
          match add_interiors astate addr (visited, []) with
          | visited, [] ->
              (visited, acc)
          | visited, interiors ->
              (visited, (addr, interiors) :: acc) )
    in
    let visited, in_pre_interiors = walk roots in_pre in
    let held =
      if List.is_empty in_pre_interiors then AddressSet.empty
      else
        let count = List.sum (module Int) in_pre_interiors ~f:(fun (_, l) -> List.length l) in
        held_values ~candidates:visited ~excluded:roots ~count astate
    in
    let _, allocated_interiors = walk visited allocated in
    if AddressSet.is_empty held then allocated_interiors
    else
      List.fold in_pre_interiors ~init:allocated_interiors ~f:(fun acc (addr, interiors) ->
          match List.filter interiors ~f:(fun interior -> AddressSet.mem interior held) with
          | [] ->
              acc
          | interiors ->
              (addr, interiors) :: acc )


(** what [apply_post] needs from the attributes of the callee's post before it is applied, in one
    walk: the elements of reallocated arrays and the interiors of freed objects in the caller *)
let collect_before_post ~caller_astate call_state =
  let elems, freed =
    UnsafeAttributes.fold
      (fun addr_callee callee_attrs ((elems, freed) as acc) ->
        let elems' = add_elements_of_reallocated_array call_state addr_callee callee_attrs elems in
        match freed_object_in_caller ~caller_astate call_state addr_callee callee_attrs with
        | Some addr_caller ->
            (elems', addr_caller :: freed)
        | None ->
            if phys_equal elems elems' then acc else (elems', freed) )
      call_state.callee_post.BaseDomain.attrs ([], [])
  in
  (elems, interiors_of_freed_objects caller_astate freed)


(** give the interiors of each freed object the invalidation of the object in the caller, unless
    they have one already *)
let invalidate_interiors_of_freed_objects interiors call_state =
  if List.is_empty interiors then call_state
  else
    let get_invalid addr astate =
      AddressAttributes.find_opt `Post addr astate |> Option.bind ~f:Attributes.get_invalid
    in
    let astate =
      List.fold interiors ~init:call_state.astate ~f:(fun astate (addr_caller, interiors) ->
          match get_invalid addr_caller astate with
          | Some (cause, trace) when releases_interiors cause ->
              List.fold interiors ~init:astate ~f:(fun astate interior ->
                  let interior =
                    (AbductiveDomain.CanonValue.canon' astate interior :> AbstractValue.t)
                  in
                  if Option.is_some (get_invalid interior astate) then astate
                  else
                    AddressAttributes.add_one interior (Attribute.Invalid (cause, trace)) astate
                    |> AddressAttributes.remove_cpp_lifetime_begun interior )
          | _ ->
              astate )
    in
    {call_state with astate}


let apply_post analysis_data path ~caller_astate ~actuals call_state =
  PerfEvent.(log (fun logger -> log_begin_event logger ~name:"pulse call post" ())) ;
  let elems, interiors = collect_before_post ~caller_astate call_state in
  let r =
    let call_state = apply_unknown_effects call_state in
    let constants = lazy (constant_object_cells ~actuals call_state) in
    apply_post_from_callee_pre path ~constants call_state
    >>= apply_post_from_callee_post path ~constants
    >>| add_attributes `Post path (AbductiveDomain.Summary.get_post call_state.callee_summary).attrs
    >>| invalidate_elements_of_reallocated_arrays elems
    >>| invalidate_interiors_of_freed_objects interiors
    >>| record_recursive_calls analysis_data
    >>| record_skipped_calls
    >>| record_transitive_info analysis_data
    >>| read_return_value path
  in
  PerfEvent.(log (fun logger -> log_end_event logger ())) ;
  r


(** the callee cell whose dereference is [addr_pre], when there is exactly one

    The decompiler holds one expression per abstract value, and in the caller every zero of a path
    is one value: a [bool] member that happens to be false shares a null pointer's value and can
    carry its name. The callee's pre does not have that problem, because there the pointer and the
    zero are still different values, so the callee cell says which pointer the check is really on.
    Several cells dereferencing to one value is genuine aliasing and is not resolved by picking one,
    so that case gets no answer. *)
let deref_source_in_callee_pre (pre : BaseDomain.t) addr_pre =
  UnsafeMemory.fold
    (fun src edges found ->
      match UnsafeMemory.Edges.find_opt Dereference edges with
      | Some (dest, _) when AbstractValue.equal dest addr_pre -> (
        match found with `None -> `One src | `One _ | `Several -> `Several )
      | _ ->
          found )
    pre.heap `None
  |> function `One src -> Some src | `None | `Several -> None


(** name the invalid address after the caller cell the callee's check is on, as a direct dereference
    does through its [ValueOrigin]; [find_from_origin] falls back to [find] itself *)
let decompile_invalid_address ~source_actuals call_state astate ~addr_pre ~addr_caller ~hist_caller
    =
  let source_actual =
    let open IOption.Let_syntax in
    let* src_callee = deref_source_in_callee_pre call_state.callee_pre addr_pre in
    let* formal =
      UnsafeStack.fold
        (fun var origin found ->
          match var with
          | Var.ProgramVar pvar when AbstractValue.equal (ValueOrigin.value origin) src_callee ->
              Some pvar
          | _ ->
              found )
        call_state.callee_pre.stack None
    in
    (* This is the incoming value of a formal in PRE, not its possibly reassigned POST value.
       A later assignment to the formal must not rename an earlier required access. *)
    match List.Assoc.find (Lazy.force source_actuals) ~equal:Pvar.equal formal with
    | Some (DecompilerExpr.SourceExpr (expr, _)) ->
        Some (DecompilerExpr.SourceExpr (expr, Some addr_caller))
    | Some (DecompilerExpr.Unknown _) ->
        Some (DecompilerExpr.Unknown (Some addr_caller))
    | None ->
        None
  in
  match source_actual with
  | Some expr ->
      expr
  | None -> (
    match
      let open IOption.Let_syntax in
      let* src_callee = deref_source_in_callee_pre call_state.callee_pre addr_pre in
      let+ src_caller = to_caller_value call_state src_callee in
      ValueOrigin.InMemory {src= src_caller; access= Dereference; dest= (addr_caller, hist_caller)}
    with
    | Some origin ->
        Decompiler.find_from_origin origin astate
    | None ->
        Decompiler.find addr_caller astate )


let check_all_valid path ~source_actuals call_state =
  (* collect all the checks to perform then do each check in timestamp order to make sure we report
     the first issue if any *)
  let pre = call_state.callee_pre in
  let callee_proc_name = call_state.callee_proc_name in
  let call_location = call_state.call_location in
  let addresses_to_check =
    to_caller_subst_fold_constant_astate call_state.astate
      (fun addr_pre addr_hist_caller to_check ->
        let to_check =
          if UnsafeAttributes.is_must_be_awaited addr_pre pre.BaseDomain.attrs then
            (addr_pre, addr_hist_caller, `MustBeAwaited) :: to_check
          else to_check
        in
        let to_check =
          match UnsafeAttributes.get_must_be_valid addr_pre pre.BaseDomain.attrs with
          | None ->
              to_check
          | Some must_be_valid_data ->
              (addr_pre, addr_hist_caller, `MustBeValid must_be_valid_data) :: to_check
        in
        let to_check =
          match UnsafeAttributes.get_must_be_non_null addr_pre pre.BaseDomain.attrs with
          | None ->
              to_check
          | Some must_be_non_null_data ->
              (addr_pre, addr_hist_caller, `MustBeNonNull must_be_non_null_data) :: to_check
        in
        match UnsafeAttributes.get_must_be_initialized addr_pre pre.BaseDomain.attrs with
        | None ->
            to_check
        | Some must_be_init_data ->
            (addr_pre, addr_hist_caller, `MustBeInitialized must_be_init_data) :: to_check )
      call_state.subst []
  in
  let timestamp_of_check = function
    | `MustBeValid (timestamp, _, _)
    | `MustBeNonNull (timestamp, _, _, _)
    | `MustBeInitialized (timestamp, _) ->
        timestamp
    | `MustBeAwaited ->
        Timestamp.t0
  in
  List.sort addresses_to_check ~compare:(fun (_, _, check1) (_, _, check2) ->
      (* smaller timestamp first *)
      Timestamp.compare (timestamp_of_check check1) (timestamp_of_check check2) )
  |> List.fold_result ~init:call_state.astate ~f:(fun astate (addr_pre, addr_hist, check) ->
      let addr_caller, hist_caller = addr_hist in
      let mk_access_trace callee_access_trace =
        Trace.ViaCall
          { in_call= callee_access_trace
          ; f= Call callee_proc_name
          ; location= call_location
          ; history= hist_caller }
      in
      match check with
      | `MustBeAwaited -> (
        match AddressAttributes.get_unawaited_awaitable addr_caller astate with
        | None ->
            Ok astate
        | Some allocation_trace ->
            Error
              (AccessResult.ReportableError
                 { diagnostic=
                     ResourceLeak
                       {resource= Awaitable; allocation_trace; location= call_state.call_location}
                 ; astate } ) )
      | `MustBeValid (_timestamp, callee_access_trace, must_be_valid_reason) ->
          let access_trace = mk_access_trace callee_access_trace in
          (* a file descriptor passed by the caller, e.g. the constant [STDIN_FILENO], must not be
             checked as a pointer, neither here nor in the callers of the caller. A requirement
             the callee recorded as storage-only has to keep saying so too, or the caller that
             destroyed the previous occupant -- the one placement new exists for -- fails it. *)
          let caller_must_be_valid_reason =
            Option.filter must_be_valid_reason ~f:(fun reason ->
                Invalidation.is_file_descriptor_reason reason
                || Invalidation.equal_must_be_valid_reason reason CppStorageOnly )
          in
          AddressAttributes.check_valid path ?must_be_valid_reason:caller_must_be_valid_reason
            access_trace addr_caller astate
          |> Result.map_error ~f:(fun (invalidation, invalidation_trace) ->
              L.d_printfln ~color:Red "ERROR: caller's %a invalid!" AbstractValue.pp addr_caller ;
              AccessResult.ReportableError
                { diagnostic=
                    AccessToInvalidAddress
                      { calling_context= []
                      ; invalid_address=
                          decompile_invalid_address ~source_actuals call_state astate ~addr_pre
                            ~addr_caller ~hist_caller
                      ; invalidation
                      ; invalidation_trace
                      ; access_trace
                      ; may_depend_on_an_unknown_value=
                          call_state.astate.AbductiveDomain.unknown_values
                      ; must_be_valid_reason }
                ; astate } )
      | `MustBeNonNull (_timestamp, callee_access_trace, callee, position) ->
          let access_trace = mk_access_trace callee_access_trace in
          AddressAttributes.check_non_null path access_trace callee position addr_caller astate
          |> Result.map_error ~f:(fun (invalidation, invalidation_trace) ->
              L.d_printfln ~color:Red "ERROR: caller's %a is null!" AbstractValue.pp addr_caller ;
              AccessResult.ReportableError
                { diagnostic=
                    AccessToInvalidAddress
                      { calling_context= []
                      ; invalid_address= Decompiler.find addr_caller astate
                      ; invalidation
                      ; invalidation_trace
                      ; access_trace
                      ; may_depend_on_an_unknown_value=
                          call_state.astate.AbductiveDomain.unknown_values
                      ; must_be_valid_reason=
                          Some (NullArgumentWhereNonNullExpected (callee, Some position)) }
                ; astate } )
      | `MustBeInitialized (_timestamp, callee_access_trace) ->
          let access_trace = mk_access_trace callee_access_trace in
          AddressAttributes.check_initialized path access_trace addr_caller astate
          |> Result.map_error ~f:(fun typ ->
              L.d_printfln ~color:Red "ERROR: caller's %a is uninitialized!" AbstractValue.pp
                addr_caller ;
              AccessResult.ReportableError
                { diagnostic= ReadUninitialized {typ; calling_context= []; trace= access_trace}
                ; astate } ) )


let check_config_usage_at_call location ~pre:{BaseDomain.attrs= pre_attrs} subst astate =
  to_caller_subst_fold_astate_result
    (fun addr_pre addr_hist astate ->
      Option.value_map (UnsafeAttributes.get_used_as_branch_cond addr_pre pre_attrs)
        ~default:(Ok astate) ~f:(fun (pname_using_config, branch_location, trace) ->
          PulseOperations.check_used_as_branch_cond addr_hist ~pname_using_config ~branch_location
            ~location trace astate ) )
    subst astate


let check_all_taint_valid path astate {subst; call_location; callee_proc_name; callee_pre} =
  to_caller_subst_fold_astate_result
    (fun addr_pre ((_, hist_caller) as addr_hist_caller) astate ->
      let sinks = UnsafeAttributes.get_must_not_be_tainted addr_pre callee_pre.attrs in
      let trace_via_call trace =
        Trace.ViaCall
          {in_call= trace; f= Call callee_proc_name; location= call_location; history= hist_caller}
      in
      Attribute.TaintSinkMap.fold
        (fun kind Attribute.TaintSink.{sink; trace} astate_result ->
          let* astate = astate_result in
          let sink_and_trace =
            ({TaintItem.kinds= [kind]; value_tuple= sink}, trace_via_call trace)
          in
          let+ astate =
            PulseTaintOperations.check_flows_wrt_sink path call_location ~sink:sink_and_trace
              ~source:addr_hist_caller astate
          in
          astate )
        sinks (Ok astate) )
    subst astate


(* - read all the pre, assert validity of addresses and materializes *everything* (to throw stuff
   in the *current* pre as appropriate so that callers of the current procedure will also know
   about the deeper reads)

   - for each actual, write the post for that actual

   - if aliasing is introduced at any time then give up *)
let apply_summary analysis_data path ~callee_proc_name call_location ~callee_summary
    ?(source_actuals = lazy []) ~captured_formals ~captured_actuals ~formals ~actuals astate =
  let caller_astate = astate in
  let aux () =
    let callee_pre = AbductiveDomain.Summary.get_pre callee_summary in
    let empty_call_state =
      { astate
      ; subst= empty_to_caller_subst
      ; rev_subst= AddressMap.empty
      ; hist_map= CellId.Map.empty
      ; visited= AddressSet.empty
      ; array_indices_to_visit= []
      ; first_error= None
      ; callee_pre
      ; callee_pre_dict_keys= lazy (get_callee_pre_dict_keys callee_pre)
      ; callee_post= AbductiveDomain.Summary.get_post callee_summary
      ; call_location
      ; callee_proc_name
      ; callee_summary
      ; aliases= HeapPath.Map.empty }
    in
    (* read the precondition *)
    match
      materialize_pre path ~captured_formals ~captured_actuals ~formals ~actuals empty_call_state
    with
    | exception Contradiction contradiction ->
        (* can't make sense of the pre-condition in the current context: give up on that particular
           pre/post pair *)
        let reason () = F.asprintf "Cannot apply precondition: %a" pp_contradiction contradiction in
        log_contradiction contradiction ;
        (Unsat {reason; source= __POS__}, Some contradiction)
    | Ok {aliases} when HeapPath.Map.is_empty aliases |> not ->
        L.d_printfln ~color:Orange "Aliases found: %a@\n"
          (HeapPath.Map.pp ~pp_value:HeapPath.Set.pp)
          aliases ;
        let aliases =
          HeapPath.Map.fold
            (fun path set aliases ->
              let new_alias_group = HeapPath.Set.add path set |> HeapPath.Set.elements in
              new_alias_group :: aliases )
            aliases []
        in
        let contradiction = AliasingWithAllAliases aliases in
        let reason () = F.asprintf "%a" pp_contradiction contradiction in
        (Unsat {reason; source= __POS__}, Some contradiction)
    | result -> (
      try
        let pre_astate, pre_subst =
          match result with
          | Ok call_state | Recoverable (call_state, _) ->
              (call_state.astate, call_state.subst)
          | FatalError (error, _) ->
              (AccessResult.astate_of_error error, empty_to_caller_subst)
        in
        let res =
          let* call_state = result in
          L.d_printfln "Pre applied successfully, call_state after = %a" pp_call_state call_state ;
          let* astate =
            check_all_valid path ~source_actuals call_state |> AccessResult.of_result path
          in
          (* if at that stage [call_state.first_error] is set but we haven't error'd then there is a
             problem; give up because something is wrong, except in over-approximation mode where we
             don't want to lose our precious single state because of this *)
          ( match call_state.first_error with
          | Some v when not path.PathContext.is_non_disj ->
              let reason () =
                F.asprintf
                  "found an error on accessing invalid address %a when applying the precondition \
                   but did not actually report an error. Abort!"
                  AbstractValue.pp v
              in
              (* HACK: abuse [PathCondition], sorry *)
              raise (Contradiction (PathCondition {reason; source= __POS__}))
          | _ ->
              () ) ;
          let* astate =
            check_config_usage_at_call call_location ~pre:call_state.callee_pre call_state.subst
              astate
          in
          (* reset [visited] *)
          let call_state = {call_state with astate; visited= AddressSet.empty} in
          (* apply the postcondition *)
          let* call_state, return_caller =
            apply_post analysis_data path ~caller_astate ~actuals call_state
          in
          let astate =
            if Topl.is_active () then
              (* normalize the substitution so TOPL has accurate information; we could also modify
                 TOPL to keep the normalization lazy/on-the-fly instead *)
              let substitution = normalize_to_caller_subst call_state.astate call_state.subst in
              let callee_is_manifest = PulseArithmetic.is_manifest call_state.callee_summary in
              AbductiveDomain.Topl.large_step ~call_location ~callee_proc_name ~substitution
                ~callee_summary:(AbductiveDomain.Summary.get_topl call_state.callee_summary)
                ~callee_is_manifest call_state.astate
            else call_state.astate
          in
          let astate =
            Option.fold ~init:astate return_caller ~f:(fun astate ret_v ->
                Decompiler.add_call_source (fst ret_v) (Call callee_proc_name) actuals astate )
          in
          let+ astate =
            (* This has to happen after the post has been applied so that we are aware of any
               sanitizers applied to tainted values too, otherwise we'll report false positives if
               the callee both taints and sanitizes a value *)
            check_all_taint_valid path astate call_state
          in
          (astate, return_caller, raw_map_of_to_caller_subst call_state.subst, call_state.hist_map)
        in
        let contradiciton =
          let callee_heap_paths =
            AbductiveDomain.Summary.heap_paths_that_need_dynamic_type_specialization callee_summary
          in
          if HeapPath.Map.is_empty callee_heap_paths then None
          else
            let caller_heap_paths =
              HeapPath.Map.fold
                (fun heap_path addr map ->
                  match to_caller_value_ pre_astate pre_subst addr with
                  | Some (addr_in_caller, _) ->
                      L.d_printfln
                        "dynamic type is required for address %a reachable from heap path %a in \
                         callee (%a in caller)"
                        AbstractValue.pp addr HeapPath.pp heap_path AbstractValue.pp addr_in_caller ;
                      HeapPath.Map.add heap_path addr_in_caller map
                  | None ->
                      L.d_printfln
                        "dynamic type is required for address %a reachable from heap path %a in \
                         callee (not found in caller)"
                        AbstractValue.pp addr HeapPath.pp heap_path ;
                      map )
                callee_heap_paths HeapPath.Map.empty
            in
            Some (DynamicTypeNeeded caller_heap_paths)
        in
        (Sat res, contradiciton)
      with Contradiction contradiction ->
        let reason () =
          F.asprintf "Cannot apply post-condition: %a" pp_contradiction contradiction
        in
        log_contradiction contradiction ;
        (Unsat {reason; source= __POS__}, Some contradiction) )
  in
  let pp_formals = Pp.seq ~sep:"," (fun f (var, _) -> Var.pp f (Var.of_pvar var)) in
  let pp_summary =
    Pp.html_collapsible_block ~name:"Show/hide the summary" HTML AbductiveDomain.Summary.pp
  in
  L.with_indent ~collapsible:true "Applying pre/post for %a(%a):" Procname.pp callee_proc_name
    pp_formals formals ~f:(fun () ->
      L.d_printfln "%a" pp_summary callee_summary ;
      aux () )


let merge_contradictions contradiction1 contradiction2 =
  match (contradiction1, contradiction2) with
  | None, contradiction
  | contradiction, None
  | (Some (Aliasing _ | AliasingWithAllAliases _) as contradiction), _
  | _, (Some (Aliasing _ | AliasingWithAllAliases _) as contradiction) ->
      contradiction
  | Some (DynamicTypeNeeded heapmap1), Some (DynamicTypeNeeded heapmap2) ->
      let heapmap =
        HeapPath.Map.fold
          (fun path addr map ->
            (* we may end up in a strange situation where [path] is bound in both
               [heapmap1] and [heapmap2], but since [path] is a heap path in the
               precondition space, we do not expect the binding to matter *)
            HeapPath.Map.add path addr map )
          heapmap2 heapmap1
      in
      Some (DynamicTypeNeeded heapmap)
  | Some (DynamicTypeNeeded heapmap), _ | _, Some (DynamicTypeNeeded heapmap) ->
      Some (DynamicTypeNeeded heapmap)
  | contradiction, _ ->
      contradiction

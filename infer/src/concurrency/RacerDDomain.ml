(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

open! IStd
module AccessExpression = HilExp.AccessExpression
module F = Format
module L = Logging
module MF = MarkupFormatter

let rec accexp_of_hilexp hil_exp =
  match (hil_exp : HilExp.t) with
  | AccessExpression access_expr ->
      Some access_expr
  | Cast (_, e) | Exception e ->
      accexp_of_hilexp e
  | _ ->
      None


let accexp_of_first_hilexp actuals = List.hd actuals |> Option.bind ~f:accexp_of_hilexp

let apply_to_first_actual actuals astate ~f =
  accexp_of_first_hilexp actuals |> Option.value_map ~default:astate ~f


let without_cpp_library_storage exp =
  let base, accesses = AccessExpression.to_accesses exp in
  List.fold accesses ~init:(Some base) ~f:(fun exp_opt (access : _ MemoryAccess.t) ->
      match access with
      | FieldAccess field when Fieldname.is_cpp_library_storage field ->
          exp_opt
      | _ ->
          Option.bind exp_opt ~f:(fun exp -> AccessExpression.add_access exp access) )
  |> Option.value ~default:exp


let pp_exp fmt exp =
  match Language.get_language () with
  | Clang ->
      AccessExpression.pp fmt (without_cpp_library_storage exp)
  | Java ->
      AccessPath.pp fmt (AccessExpression.to_access_path exp)
  | CIL ->
      AccessPath.pp fmt (AccessExpression.to_access_path exp)
  | Erlang ->
      L.die InternalError "Erlang not supported"
  | Hack ->
      L.die InternalError "Hack not supported"
  | Python ->
      L.die InternalError "Python not supported"
  | Rust ->
      L.die InternalError "Rust not supported"
  | Swift ->
      L.die InternalError "Swift not supported"


(* [through_deref] is whether the expression reaches its base through a dereference, which
   decides whether a thread-local base shields the access: each thread has its own copy of the
   variable itself, but what a thread-local POINTER points at is ordinary shared memory. *)
let rec should_keep_exp ?(through_deref = false) formals (exp : AccessExpression.t) =
  match exp with
  | FieldOffset (prefix, fld) ->
      (not (String.is_substring ~substring:"$SwitchMap" (Fieldname.get_field_name fld)))
      && should_keep_exp ~through_deref formals prefix
  | ArrayOffset (prefix, _, _) | AddressOf prefix ->
      should_keep_exp ~through_deref formals prefix
  | Dereference prefix ->
      should_keep_exp ~through_deref:true formals prefix
  | Base (LogicalVar _, _) ->
      false
  | Base (((ProgramVar pvar as var), _) as base) ->
      Var.appears_in_source_code var
      && (not (Pvar.is_static_local pvar))
      && ((not (Pvar.is_thread_local pvar)) || through_deref)
      && (Pvar.is_global pvar || FormalMap.is_formal base formals)


module Access = struct
  type t =
    | Read of {exp: AccessExpression.t}
    | Write of {exp: AccessExpression.t}
    | ContainerRead of {exp: AccessExpression.t; pname: Procname.t}
    | ContainerWrite of {exp: AccessExpression.t; pname: Procname.t}
    | InterfaceCall of {exp: AccessExpression.t; pname: Procname.t}
  [@@deriving compare]

  let make_field_access exp ~is_write = if is_write then Write {exp} else Read {exp}

  let make_container_access exp pname ~is_write =
    if is_write then ContainerWrite {exp; pname} else ContainerRead {exp; pname}


  let make_unannotated_call_access exp pname = InterfaceCall {exp; pname}

  let is_write = function
    | InterfaceCall _ | Read _ | ContainerRead _ ->
        false
    | ContainerWrite _ | Write _ ->
        true


  let is_container_write = function
    | InterfaceCall _ | Read _ | Write _ | ContainerRead _ ->
        false
    | ContainerWrite _ ->
        true


  let get_access_exp = function
    | Read {exp} | Write {exp} | ContainerWrite {exp} | ContainerRead {exp} | InterfaceCall {exp} ->
        exp


  let should_keep formals access = get_access_exp access |> should_keep_exp formals

  let map ~f access =
    match access with
    | Read {exp} ->
        let exp' = f exp in
        if phys_equal exp exp' then access else Read {exp= exp'}
    | Write {exp} ->
        let exp' = f exp in
        if phys_equal exp exp' then access else Write {exp= exp'}
    | ContainerWrite ({exp} as record) ->
        let exp' = f exp in
        if phys_equal exp exp' then access else ContainerWrite {record with exp= exp'}
    | ContainerRead ({exp} as record) ->
        let exp' = f exp in
        if phys_equal exp exp' then access else ContainerRead {record with exp= exp'}
    | InterfaceCall ({exp} as record) ->
        let exp' = f exp in
        if phys_equal exp exp' then access else InterfaceCall {record with exp= exp'}


  let pp fmt = function
    | Read {exp} ->
        F.fprintf fmt "Read of %a" AccessExpression.pp exp
    | Write {exp} ->
        F.fprintf fmt "Write to %a" AccessExpression.pp exp
    | ContainerRead {exp; pname} ->
        F.fprintf fmt "Read of container %a via %a" AccessExpression.pp exp Procname.pp pname
    | ContainerWrite {exp; pname} ->
        F.fprintf fmt "Write to container %a via %a" AccessExpression.pp exp Procname.pp pname
    | InterfaceCall {exp; pname} ->
        F.fprintf fmt "Call to un-annotated interface method %a.%a" AccessExpression.pp exp
          Procname.pp pname


  let mono_lang_pp = MF.wrap_monospaced pp_exp

  let describe fmt = function
    | Read {exp} | Write {exp} ->
        F.fprintf fmt "access to %a" mono_lang_pp exp
    | ContainerRead {exp; pname} ->
        F.fprintf fmt "Read of container %a via call to %s" mono_lang_pp exp
          (MF.monospaced_to_string (Procname.get_method pname))
    | ContainerWrite {exp; pname} ->
        F.fprintf fmt "Write to container %a via call to %s" mono_lang_pp exp
          (MF.monospaced_to_string (Procname.get_method pname))
    | InterfaceCall {pname} ->
        F.fprintf fmt "Call to un-annotated interface method %a" Procname.pp pname
end

module CallPrinter = struct
  type t = CallSite.t

  let pp fmt cs = F.fprintf fmt "call to %a" Procname.pp (CallSite.pname cs)
end

module LockDomain = struct
  open AbstractDomain.Types

  (** The effect on the number [n] of locks held on entry, as the function
      [n -> max(0, n - released) + held]: [released] of the locks held on entry have been released,
      and [held] locks acquired since are still held. Unlike a count of the locks held, this
      composes across calls, so that a callee that releases a lock it has not acquired, such as the
      destructor of a RAII guard, releases a lock of its caller. *)
  module Counts = struct
    type t = {released: int; held: int} [@@deriving compare]

    (* a lock is considered held if it may be held *)
    let leq ~lhs ~rhs = lhs.released >= rhs.released && lhs.held <= rhs.held

    let join lhs rhs = {released= Int.min lhs.released rhs.released; held= Int.max lhs.held rhs.held}

    let widen ~prev ~next ~num_iters:_ = join prev next

    let pp fmt {released; held} =
      if Int.equal released 0 then F.pp_print_int fmt held
      else F.fprintf fmt "%d (releases %d)" held released
  end

  (* [Bottom] after a call that never returns *)
  include AbstractDomain.BottomLifted (Counts)

  let compare = compare_bottom_lifted Counts.compare

  (** arbitrary threshold for max locks we expect to be held simultaneously *)
  let max = 5

  let cap n = Int.min max n

  let initial = NonBottom {Counts.released= 0; held= 0}

  let acquire_lock = map ~f:(fun (counts : Counts.t) -> {counts with held= cap (counts.held + 1)})

  let release_lock =
    map ~f:(fun {Counts.released; held} ->
        if held > 0 then {Counts.released; held= held - 1}
        else {Counts.released= cap (released + 1); held} )


  let release_acquired_lock =
    map ~f:(fun (counts : Counts.t) ->
        if counts.held > 0 then {counts with held= counts.held - 1} else counts )


  let integrate_summary ~caller_astate ~callee_astate =
    match (caller_astate, callee_astate) with
    | NonBottom (caller : Counts.t), NonBottom (callee : Counts.t) ->
        if caller.held >= callee.released then
          NonBottom
            { Counts.released= caller.released
            ; held= cap (caller.held - callee.released + callee.held) }
        else
          NonBottom
            { Counts.released= cap (caller.released + callee.released - caller.held)
            ; held= callee.held }
    | _ ->
        (* a callee that never returns without its summary saying so, e.g. a destructor, has no
           effect *)
        caller_astate


  let is_locked = function NonBottom {Counts.held} -> held > 0 | Bottom -> false

  let held_count = function NonBottom {Counts.held} -> held | Bottom -> 0

  let has_released = function NonBottom {Counts.released} -> released > 0 | Bottom -> false

  let is_guard_pair ~constructor ~destructor ~acquired ~released ~caller_visible =
    match (constructor, destructor, acquired, released, caller_visible) with
    | ( NonBottom {Counts.released= 0; held= acquired_count}
      , NonBottom {Counts.released= released_count; held= 0}
      , Some acquired
      , Some released
      , Some visible ) ->
        acquired_count > 0
        && Int.equal acquired_count released_count
        && AccessExpression.equal acquired released
        && AccessExpression.equal acquired visible
    | _ ->
        false


  let releases_more ~before ~after =
    let released = function NonBottom {Counts.released} -> released | Bottom -> 0 in
    released after > released before


  (* [released] only matters when no lock is held, so normalise the state recorded at an access to
     keep the number of distinct accesses low *)
  let for_access astate =
    if is_locked astate then NonBottom {Counts.released= 0; held= 1} else astate
end

module LockIdentity = struct
  type t = {address: AbstractAddress.t} [@@deriving compare, equal]

  let pp fmt {address} = AbstractAddress.pp fmt address

  let describe fmt {address} = MF.wrap_monospaced AbstractAddress.describe_lock fmt address

  let make formals exp =
    AbstractAddress.make formals exp
    |> Option.map ~f:(fun address -> {address= AbstractAddress.resolve_reference address})


  let subst subst {address} =
    AbstractAddress.apply_subst subst address |> Option.map ~f:(fun address -> {address})


  let is_stable ~is_assigned_formal tenv {address} =
    AbstractAddress.is_stable ~is_assigned_formal tenv address


  (** whether the lock is named through a formal that the procedure may assign, so that the name may
      not denote what the formal pointed to on entry *)
  let is_through_assigned_formal ~is_assigned_formal {address} =
    AbstractAddress.get_formal_index address |> Option.exists ~f:is_assigned_formal


  (** holding [lock1] in one thread and [lock2] in another excludes neither: the two locks must be
      distinct objects. Shared holds are not told apart from exclusive ones. *)
  let do_not_exclude tenv lock1 lock2 =
    AbstractAddress.must_be_distinct tenv lock1.address lock2.address


  (** whether [do_not_exclude] may hold of this lock and another one, possibly once renamed into a
      caller *)
  let may_not_exclude tenv {address} = AbstractAddress.may_be_distinct tenv address
end

(** The identities of the locks that may be held, as a multiset, and how many held locks have no
    identity, or [Unknown] when there are too many identities to track. It over-approximates: every
    lock that may be held is one of [held] or counted in [anonymous]. [LockDomain] says whether a
    lock is held and the identities only refine it, but its counts cannot tell which holds ended (a
    count may even drop to zero while a lock is still held), so only a release known to end a hold
    removes an identity. A count that reaches [max_count] means at least that many, and is never
    decremented. *)
module LockIds = struct
  module M = PrettyPrintable.MakePPMap (LockIdentity)

  type known = {held: int M.t; anonymous: int}

  type t = Known of known | Unknown

  let max_count = 5

  (** beyond this many distinct identities, the locks held are [Unknown] *)
  let max_identities = 4

  let empty = Known {held= M.empty; anonymous= 0}

  let unknown = Unknown

  let is_empty = function
    | Known {held; anonymous} ->
        M.is_empty held && Int.equal anonymous 0
    | Unknown ->
        false


  let is_unknown = function Unknown -> true | Known _ -> false

  let known held anonymous =
    if M.cardinal held > max_identities then Unknown else Known {held; anonymous}


  let leq ~lhs ~rhs =
    phys_equal lhs rhs
    ||
    match (lhs, rhs) with
    | _, Unknown ->
        true
    | Unknown, Known _ ->
        false
    | Known lhs, Known rhs ->
        lhs.anonymous <= rhs.anonymous
        && M.for_all
             (fun lock n -> M.find_opt lock rhs.held |> Option.exists ~f:(fun n' -> n <= n'))
             lhs.held


  let join lhs rhs =
    if phys_equal lhs rhs || is_empty rhs then lhs
    else if is_empty lhs then rhs
    else
      match (lhs, rhs) with
      | Unknown, _ | _, Unknown ->
          Unknown
      | Known lhs, Known rhs ->
          known
            (M.union (fun _ n n' -> Some (Int.max n n')) lhs.held rhs.held)
            (Int.max lhs.anonymous rhs.anonymous)


  let widen ~prev ~next ~num_iters:_ = join prev next

  let pp fmt = function
    | Known {held; anonymous} ->
        F.fprintf fmt "{%a}" (M.pp ~pp_value:F.pp_print_int) held ;
        if anonymous > 0 then F.fprintf fmt " + %d anonymous" anonymous
    | Unknown ->
        F.pp_print_string fmt "unknown"


  let saturate n = Int.min max_count n

  let add_anonymous n ids =
    match ids with
    | Known {held; anonymous} when n > 0 ->
        Known {held; anonymous= saturate (anonymous + n)}
    | _ ->
        ids


  let add ?(n = 1) lock_opt ids =
    match (lock_opt, ids) with
    | None, _ ->
        add_anonymous n ids
    | Some _, Unknown ->
        Unknown
    | Some lock, Known {held; anonymous} ->
        let held =
          M.update lock (fun count -> Some (saturate (Option.value count ~default:0 + n))) held
        in
        known held anonymous


  let union ids1 ids2 =
    if is_empty ids2 then ids1
    else if is_empty ids1 then ids2
    else
      match ids2 with
      | Unknown ->
          Unknown
      | Known {held; anonymous} ->
          M.fold (fun lock n acc -> add ~n (Some lock) acc) held (add_anonymous anonymous ids1)


  (** a hold of [lock] ended *)
  let remove lock ids =
    match ids with
    | Known {held; anonymous} -> (
      match M.find_opt lock held with
      | Some n when n >= max_count ->
          ids
      | Some 1 ->
          Known {held= M.remove lock held; anonymous}
      | Some n ->
          Known {held= M.add lock (n - 1) held; anonymous}
      | None ->
          ids )
    | Unknown ->
        ids


  (** a hold of a lock that has no identity ended *)
  let remove_anonymous ids =
    match ids with
    | Known {held; anonymous} when anonymous > 0 && anonymous < max_count ->
        Known {held; anonymous= anonymous - 1}
    | _ ->
        ids


  let map_identities ids ~f =
    match ids with
    | Unknown ->
        Unknown
    | Known {held; anonymous} ->
        M.fold (fun lock n acc -> add ~n (f lock) acc) held (Known {held= M.empty; anonymous})


  let subst subst ids = map_identities ids ~f:(LockIdentity.subst subst)

  (** forget the identities named through a formal that may have been assigned, which may not denote
      what the formal pointed to on entry *)
  let forget_through_assigned_formals ~is_assigned_formal ids =
    match ids with
    | Known {held}
      when M.exists
             (fun lock _ -> LockIdentity.is_through_assigned_formal ~is_assigned_formal lock)
             held ->
        map_identities ids ~f:(fun lock ->
            Option.some_if
              (not (LockIdentity.is_through_assigned_formal ~is_assigned_formal lock))
              lock )
    | _ ->
        ids


  (** count as anonymous the locks that [LockDomain] says are held but that have no identity *)
  let normalize locks ids =
    match ids with
    | Known {held; anonymous} ->
        let count = M.fold (fun _ n acc -> acc + n) held anonymous in
        add_anonymous (LockDomain.held_count locks - count) ids
    | Unknown ->
        ids


  (** whether [do_not_exclude] may hold of these locks and others, possibly once renamed into a
      caller *)
  let may_not_exclude tenv = function
    | Known {held; anonymous= 0} ->
        (not (M.is_empty held))
        && M.for_all (fun lock _ -> LockIdentity.may_not_exclude tenv lock) held
    | Known _ | Unknown ->
        false


  (** two accesses holding these locks are not excluded by them: no lock is anonymous and no lock of
      one may exclude a lock of the other *)
  let do_not_exclude tenv ids1 ids2 =
    match (ids1, ids2) with
    | Known {held= held1; anonymous= 0}, Known {held= held2; anonymous= 0} ->
        (not (M.is_empty held1))
        && (not (M.is_empty held2))
        && M.for_all
             (fun lock1 _ ->
               M.for_all (fun lock2 _ -> LockIdentity.do_not_exclude tenv lock1 lock2) held2 )
             held1
    | _ ->
        false


  let describe fmt = function
    | Known {held} ->
        let locks = M.bindings held |> List.map ~f:fst in
        F.fprintf fmt "%s %a"
          (if List.length locks > 1 then "locks" else "lock")
          (Pp.seq ~sep:", " LockIdentity.describe)
          locks
    | Unknown ->
        F.pp_print_string fmt "unknown locks"
end

module ThreadsDomain = struct
  type t = NoThread | AnyThreadButSelf | AnyThread
  [@@deriving compare, equal, show {with_path= false}]

  let bottom = NoThread

  (* NoThread < AnyThreadButSelf < Any *)
  let leq ~lhs ~rhs =
    phys_equal lhs rhs
    ||
    match (lhs, rhs) with
    | NoThread, _ ->
        true
    | _, NoThread ->
        false
    | _, AnyThread ->
        true
    | AnyThread, _ ->
        false
    | _ ->
        equal lhs rhs


  let join astate1 astate2 =
    if phys_equal astate1 astate2 then astate1
    else
      match (astate1, astate2) with
      | NoThread, astate | astate, NoThread ->
          astate
      | AnyThread, _ | _, AnyThread ->
          AnyThread
      | AnyThreadButSelf, AnyThreadButSelf ->
          AnyThreadButSelf


  let widen ~prev ~next ~num_iters:_ = join prev next

  (* at least one access is known to occur on a background thread *)
  let can_conflict astate1 astate2 =
    match join astate1 astate2 with AnyThread -> true | NoThread | AnyThreadButSelf -> false


  let is_any_but_self = function AnyThreadButSelf -> true | _ -> false

  let is_any = function AnyThread -> true | _ -> false

  let update_for_lock_use = function AnyThreadButSelf -> AnyThreadButSelf | _ -> AnyThread

  let integrate_summary ~caller_astate ~callee_astate ~callee_uses_lock =
    (* if we know the callee runs on the main thread, assume the caller does too. otherwise, keep
       the caller's thread context unless a lock operation was observed in the callee. A callee's
       AnyThread annotation alone does not establish concurrency in its caller. *)
    match callee_astate with
    | AnyThreadButSelf ->
        callee_astate
    | _ when callee_uses_lock ->
        update_for_lock_use caller_astate
    | _ ->
        caller_astate
end

module OwnershipAbstractValue = struct
  type t = OwnedIf of IInt.Set.t | Unowned [@@deriving compare]

  let owned = OwnedIf IInt.Set.empty

  let is_owned = function OwnedIf set -> IInt.Set.is_empty set | Unowned -> false

  let unowned = Unowned

  let make_owned_if formal_index = OwnedIf (IInt.Set.singleton formal_index)

  let leq ~lhs ~rhs =
    phys_equal lhs rhs
    ||
    match (lhs, rhs) with
    | _, Unowned ->
        true (* Unowned is top *)
    | Unowned, _ ->
        false
    | OwnedIf s1, OwnedIf s2 ->
        IInt.Set.subset s1 s2


  let join astate1 astate2 =
    if phys_equal astate1 astate2 then astate1
    else
      match (astate1, astate2) with
      | _, Unowned | Unowned, _ ->
          Unowned
      | OwnedIf s1, OwnedIf s2 ->
          OwnedIf (IInt.Set.union s1 s2)


  let widen ~prev ~next ~num_iters:_ = join prev next

  let pp fmt = function
    | Unowned ->
        F.pp_print_string fmt "Unowned"
    | OwnedIf s ->
        if IInt.Set.is_empty s then F.pp_print_string fmt "Owned"
        else
          F.fprintf fmt "OwnedIf%a"
            (PrettyPrintable.pp_collection ~pp_item:Int.pp)
            (IInt.Set.elements s)
end

module AccessSnapshot = struct
  module AccessSnapshotElem = struct
    type t =
      { access: Access.t
      ; thread: ThreadsDomain.t
      ; lock: LockDomain.t
      ; ownership_precondition: OwnershipAbstractValue.t }
    [@@deriving compare]

    let pp fmt {access; thread; lock; ownership_precondition} =
      F.fprintf fmt "Access: %a Thread: %a Lock: %a Pre: %a" Access.pp access ThreadsDomain.pp
        thread LockDomain.pp lock OwnershipAbstractValue.pp ownership_precondition


    let describe fmt {access} = Access.describe fmt access
  end

  include ExplicitTrace.MakeTraceElemModuloLocation (AccessSnapshotElem) (CallPrinter)

  let is_write {elem= {access}} = Access.is_write access

  let is_container_write {elem= {access}} = Access.is_container_write access

  let filter formals t =
    if
      (not (OwnershipAbstractValue.is_owned t.elem.ownership_precondition))
      && Access.should_keep formals t.elem.access
    then Some t
    else None


  (** the access is owned exactly when the caller's actuals for the given formals are owned, so
      whether it races is a property of the call site and not of this procedure: it is resolved when
      a caller is analysed. [except] is the receiver's index where there is one — an access
      conditioned on the receiver is the ordinary "field of a shared object" case that RacerD exists
      to report, and must not be deferred. *)
  let is_conditionally_owned_excluding ~receiver_index {elem= {ownership_precondition}} =
    match (ownership_precondition : OwnershipAbstractValue.t) with
    | OwnedIf set ->
        (not (IInt.Set.is_empty set))
        && Option.exists receiver_index ~f:(fun i -> not (IInt.Set.mem i set))
    | Unowned ->
        false


  let make_if_not_owned formals access lock thread ownership_precondition loc =
    let lock = LockDomain.for_access lock in
    make {access; lock; thread; ownership_precondition} loc |> filter formals


  let make_unannotated_call_access formals exp pname lock ownership loc =
    let access = Access.make_unannotated_call_access exp pname in
    make_if_not_owned formals access lock ownership loc


  let make_access formals acc_exp ~is_write loc lock thread ownership_precondition =
    let access = Access.make_field_access acc_exp ~is_write in
    make_if_not_owned formals access lock thread ownership_precondition loc


  let make_container_access formals acc_exp ~is_write callee loc lock thread ownership_precondition
      =
    let access = Access.make_container_access acc_exp callee ~is_write in
    make_if_not_owned formals access lock thread ownership_precondition loc


  let subst_actuals_into_formals callee_formals actuals_array (t : t) =
    let exp = Access.get_access_exp t.elem.access in
    match FormalMap.get_formal_index (AccessExpression.get_base exp) callee_formals with
    | None ->
        (* non-param base variable, leave unchanged *)
        Some t
    | Some formal_index when formal_index >= Array.length actuals_array ->
        (* vararg param which is missing, throw away *)
        None
    | Some formal_index -> (
      match actuals_array.(formal_index) with
      | None ->
          (* no useful argument can be substituted, throw away *)
          None
      | Some actual ->
          AccessExpression.append ~onto:actual exp
          |> Option.map ~f:(fun new_exp ->
              map t ~f:(fun elem ->
                  {elem with access= Access.map ~f:(fun _ -> new_exp) elem.access} ) ) )


  let update_callee_access ~callee_uses_lock threads locks actuals_ownership (snapshot : t) =
    let update_ownership_precondition actual_index (acc : OwnershipAbstractValue.t) =
      if actual_index >= Array.length actuals_ownership then
        (* vararg methods can result into missing actuals so simply ignore *)
        acc
      else OwnershipAbstractValue.join acc actuals_ownership.(actual_index)
    in
    (* update precondition with caller ownership info *)
    let ownership_precondition =
      match snapshot.elem.ownership_precondition with
      | OwnedIf indexes ->
          IInt.Set.fold update_ownership_precondition indexes OwnershipAbstractValue.owned
      | Unowned ->
          snapshot.elem.ownership_precondition
    in
    let thread =
      ThreadsDomain.integrate_summary ~callee_astate:snapshot.elem.thread ~caller_astate:threads
        ~callee_uses_lock
    in
    let lock =
      LockDomain.integrate_summary ~caller_astate:locks ~callee_astate:snapshot.elem.lock
      |> LockDomain.for_access
    in
    map snapshot ~f:(fun elem -> {elem with lock; thread; ownership_precondition})


  let integrate_summary ~caller_formals ~callee_formals ~callee_uses_lock callsite threads locks
      actuals_array actuals_ownership snapshot =
    subst_actuals_into_formals callee_formals actuals_array snapshot
    |> Option.map ~f:(update_callee_access ~callee_uses_lock threads locks actuals_ownership)
    |> Option.map ~f:(fun snapshot -> with_callsite snapshot callsite)
    |> Option.bind ~f:(filter caller_formals)


  let with_locks_held_on_entry n snapshot =
    if n <= 0 then snapshot
    else
      let caller_astate = Fn.apply_n_times ~n LockDomain.acquire_lock LockDomain.initial in
      let lock =
        LockDomain.integrate_summary ~caller_astate ~callee_astate:snapshot.elem.lock
        |> LockDomain.for_access
      in
      map snapshot ~f:(fun elem -> {elem with lock})


  let is_unprotected {elem= {thread; lock; ownership_precondition}} =
    (not (ThreadsDomain.is_any_but_self thread))
    && (not (LockDomain.is_locked lock))
    && not (OwnershipAbstractValue.is_owned ownership_precondition)


  let is_protected_by_lock_only {elem= {thread; lock; ownership_precondition}} =
    (not (ThreadsDomain.is_any_but_self thread))
    && LockDomain.is_locked lock
    && not (OwnershipAbstractValue.is_owned ownership_precondition)
end

module AccessDomain = struct
  include AbstractDomain.FiniteSet (AccessSnapshot)

  let add_opt snapshot_opt astate =
    Option.fold snapshot_opt ~init:astate ~f:(fun acc s -> add s acc)
end

(** The identities of the locks held at the accesses that hold a lock, keyed like [AccessDomain] by
    the access modulo its location and trace, so that recording them changes neither which accesses
    are kept nor their traces. The identities recorded for one key are joined. A locked access with
    no entry has unknown identities. *)
module AccessIds = struct
  include AbstractDomain.Map (AccessSnapshot.AccessSnapshotElem) (LockIds)

  let find (snapshot : AccessSnapshot.t) astate =
    match find_opt snapshot.elem astate with
    | Some ids ->
        ids
    | None ->
        if LockDomain.is_locked snapshot.elem.lock then LockIds.unknown else LockIds.empty


  (* only reads and writes are reported from lock identities *)
  let may_race ({elem= {access}} : AccessSnapshot.t) =
    match access with
    | Read _ | Write _ | ContainerRead _ | ContainerWrite _ ->
        true
    | InterfaceCall _ ->
        false


  (* where no lock is counted, the identities of locks that may still be held are recorded too: a
     lock the caller holds on entry can make such an access locked *)
  let add_opt tenv snapshot_opt ids astate =
    match (snapshot_opt : AccessSnapshot.t option) with
    | Some snapshot
      when may_race snapshot
           && (LockDomain.is_locked snapshot.elem.lock || not (LockIds.is_empty ids)) ->
        let ids = LockIds.normalize snapshot.elem.lock ids in
        (* identities that can never make a report are not worth keeping, but an explicit
           [Unknown] is: the joins of this map would otherwise keep those of other paths *)
        let ids = if LockIds.may_not_exclude tenv ids then ids else LockIds.unknown in
        update snapshot.elem
          (fun previous -> Some (Option.value_map previous ~default:ids ~f:(LockIds.join ids)))
          astate
    | _ ->
        astate


  (** in a summary no more joins happen, so [Unknown] need not be explicit where a lock is counted
  *)
  let to_summary astate =
    filter
      (fun (elem : AccessSnapshot.AccessSnapshotElem.t) ids ->
        not (LockIds.is_unknown ids && LockDomain.is_locked elem.lock) )
      astate
end

(** A scoped guard constructed in a local variable: the identities of the locks it manages, and
    whether it owns one hold of each of them in [LockIds], which it gives back when it unlocks or is
    destroyed. A hold is owned from the moment it may have been taken, eg by a try-lock, so giving
    it back is right whether it was taken or not. *)
module GuardEntry = struct
  type t = {locks: LockIdentity.t option list; owns: bool} [@@deriving equal]

  let pp fmt {locks; owns} =
    F.fprintf fmt "[%a]%s"
      (Pp.seq ~sep:", " (Pp.option LockIdentity.pp))
      locks
      (if owns then " owned" else "")
end

module GuardFlat = AbstractDomain.Flat (GuardEntry)
module GuardMap = AbstractDomain.SafeInvertedMap (Var) (GuardFlat)

(** the guards whose state is the same on every path, [Bottom] after a call that never returns *)
module GuardIds = AbstractDomain.BottomLifted (GuardMap)

module OwnershipDomain = struct
  include AbstractDomain.Map (AccessExpression) (OwnershipAbstractValue)

  (* return the first non-Unowned ownership value found when checking progressively shorter
     prefixes of [access_exp] *)
  let rec get_owned (access_exp : AccessExpression.t) astate =
    match find_opt access_exp astate with
    | Some (OwnershipAbstractValue.OwnedIf _ as v) ->
        v
    | _ -> (
      match access_exp with
      | Base _ ->
          OwnershipAbstractValue.Unowned
      | AddressOf prefix | Dereference prefix | FieldOffset (prefix, _) | ArrayOffset (prefix, _, _)
        ->
          get_owned prefix astate )


  let rec ownership_of_expr ownership (expr : HilExp.t) =
    match expr with
    | AccessExpression access_expr ->
        get_owned access_expr ownership
    | Constant _ ->
        OwnershipAbstractValue.owned
    | Exception e (* treat exceptions as transparent wrt ownership *) | Cast (_, e) ->
        ownership_of_expr ownership e
    | _ ->
        OwnershipAbstractValue.unowned


  let propagate_assignment lhs_access_exp rhs_exp ownership =
    if AccessExpression.get_base lhs_access_exp |> fst |> Var.is_global then
      (* do not assign ownership to access expressions rooted at globals *)
      ownership
    else
      let rhs_ownership_value = ownership_of_expr ownership rhs_exp in
      add lhs_access_exp rhs_ownership_value ownership


  let propagate_return ret_access_exp return_ownership actuals ownership =
    let get_ownership formal_index init =
      List.nth actuals formal_index
      (* simply skip formal if we cannot find its actual, as opposed to assuming non-ownership *)
      |> Option.fold ~init ~f:(fun acc expr ->
          OwnershipAbstractValue.join acc (ownership_of_expr ownership expr) )
    in
    let ret_ownership_wrt_actuals =
      match return_ownership with
      | OwnershipAbstractValue.Unowned ->
          return_ownership
      | OwnershipAbstractValue.OwnedIf formal_indexes ->
          IInt.Set.fold get_ownership formal_indexes OwnershipAbstractValue.owned
    in
    add ret_access_exp ret_ownership_wrt_actuals ownership
end

module Attribute = struct
  type t =
    | Nothing
    | Functional
    | OnMainThread
    | LockHeld
    | LockHeldIfZero
    | GuardLockHeld
    | Synchronized
  [@@deriving equal]

  let pp fmt t =
    ( match t with
      | Nothing ->
          "Nothing"
      | Functional ->
          "Functional"
      | OnMainThread ->
          "OnMainThread"
      | LockHeld ->
          "LockHeld"
      | LockHeldIfZero ->
          "LockHeldIfZero"
      | GuardLockHeld ->
          "GuardLockHeld"
      | Synchronized ->
          "Synchronized" )
    |> F.pp_print_string fmt


  let top = Nothing

  let is_top = function Nothing -> true | _ -> false

  let join t t' = if equal t t' then t else Nothing

  let leq ~lhs ~rhs = equal (join lhs rhs) rhs

  let widen ~prev ~next ~num_iters:_ = join prev next
end

module AttributeMapDomain = struct
  include AbstractDomain.SafeInvertedMap (AccessExpression) (Attribute)

  let get acc_exp t = find_opt acc_exp t |> Option.value ~default:Attribute.top

  let is_functional t access_expression =
    match find_opt access_expression t with Some Functional -> true | _ -> false


  let is_synchronized t access_expression =
    match find_opt access_expression t with Some Synchronized -> true | _ -> false


  (* The lock of a [LockHeld] value is not counted as held before the value is tested, so the count
     stays right whichever lock a release of a counted lock releases: the value only becomes stale
     when a lock that is not counted is released. The lock of a [GuardLockHeld] value may be counted
     already, e.g. the lock of a [std::unique_lock] queried with [owns_lock()]. *)
  let forget_lock_held ~before ~after t =
    let keep_lock_held = not (LockDomain.releases_more ~before ~after) in
    filter
      (fun _ (attribute : Attribute.t) ->
        match attribute with
        | GuardLockHeld ->
            false
        | LockHeld | LockHeldIfZero ->
            keep_lock_held
        | Nothing | Functional | OnMainThread | Synchronized ->
            true )
      t


  let rec attribute_of_expr attribute_map (e : HilExp.t) =
    match e with
    | AccessExpression access_expr ->
        get access_expr attribute_map
    | Constant _ ->
        Attribute.Functional
    | Exception expr (* treat exceptions as transparent wrt attributes *) | Cast (_, expr) ->
        attribute_of_expr attribute_map expr
    | UnaryOperator (_, expr, _) ->
        attribute_of_expr attribute_map expr
    | BinaryOperator (_, expr1, expr2) ->
        let attribute1 = attribute_of_expr attribute_map expr1 in
        let attribute2 = attribute_of_expr attribute_map expr2 in
        Attribute.join attribute1 attribute2
    | Closure _ | Sizeof _ ->
        Attribute.top


  let propagate_assignment lhs_access_expression rhs_exp attribute_map =
    let rhs_attribute = attribute_of_expr attribute_map rhs_exp in
    add lhs_access_expression rhs_attribute attribute_map
end

module NeverReturns = AbstractDomain.BooleanAnd

(** Whether the procedure acquires or releases any lock at all. A helper that touches no lock cannot
    have disturbed the lock its callers hold, which is what lets it pass their credit down a chain;
    one that does touch a lock may have given that very lock back around the call, and the counts in
    [LockDomain] cannot tell the two apart. *)
module TouchesLocks = AbstractDomain.BooleanOr

(** Positive evidence of a recognized lock operation, as opposed to a call that may touch a lock. It
    survives balanced acquisition/release pairs and is propagated through callees. *)
module UsesLocks = AbstractDomain.BooleanOr

type t =
  { threads: ThreadsDomain.t
  ; locks: LockDomain.t
  ; never_returns: NeverReturns.t
  ; accesses: AccessDomain.t
  ; ownership: OwnershipDomain.t
  ; attribute_map: AttributeMapDomain.t
  ; return_alias: ReturnAliasDomain.t
  ; touches_locks: TouchesLocks.t
  ; uses_locks: UsesLocks.t
  ; lock_ids: LockIds.t
  ; access_ids: AccessIds.t
  ; guard_ids: GuardIds.t }
[@@deriving abstract_domain]

let initial =
  let threads = ThreadsDomain.bottom in
  let locks = LockDomain.initial in
  let never_returns = false in
  let accesses = AccessDomain.empty in
  let ownership = OwnershipDomain.empty in
  let attribute_map = AttributeMapDomain.empty in
  let return_alias = ReturnAliasDomain.bottom in
  let touches_locks = false in
  let uses_locks = false in
  let lock_ids = LockIds.empty in
  let access_ids = AccessIds.empty in
  let guard_ids = AbstractDomain.Types.NonBottom GuardMap.empty in
  { threads
  ; locks
  ; never_returns
  ; accesses
  ; ownership
  ; attribute_map
  ; return_alias
  ; touches_locks
  ; uses_locks
  ; lock_ids
  ; access_ids
  ; guard_ids }


type summary =
  { threads: ThreadsDomain.t
  ; locks: LockDomain.t
  ; never_returns: NeverReturns.t
  ; accesses: AccessDomain.t
  ; return_ownership: OwnershipAbstractValue.t
  ; return_attribute: Attribute.t
  ; return_alias: AccessExpression.t option
  ; attributes: AttributeMapDomain.t
  ; touches_locks: TouchesLocks.t
  ; uses_locks: UsesLocks.t
  ; lock_ids: LockIds.t
  ; access_ids: AccessIds.t }

let empty_summary =
  { threads= ThreadsDomain.bottom
  ; locks= LockDomain.initial
  ; never_returns= false
  ; accesses= AccessDomain.bottom
  ; return_ownership= OwnershipAbstractValue.unowned
  ; return_attribute= Attribute.top
  ; return_alias= None
  ; attributes= AttributeMapDomain.top
  ; touches_locks= false
  ; uses_locks= false
  ; lock_ids= LockIds.empty
  ; access_ids= AccessIds.empty }


let pp_summary fmt
    { threads
    ; locks
    ; never_returns
    ; accesses
    ; return_ownership
    ; return_attribute
    ; return_alias
    ; attributes
    ; touches_locks
    ; uses_locks
    ; lock_ids
    ; access_ids } =
  F.fprintf fmt
    "@\n\
     Threads: %a, Locks: %a, NeverReturns: %a @\n\
     Accesses %a @\n\
     Ownership: %a @\n\
     Return Attribute: %a @\n\
     Return Alias: %a @\n\
     Attributes: %a @\n\
     TouchesLocks: %a, UsesLocks: %a @\n\
     LockIds: %a, AccessLockIds: %a @\n"
    ThreadsDomain.pp threads LockDomain.pp locks NeverReturns.pp never_returns AccessDomain.pp
    accesses OwnershipAbstractValue.pp return_ownership Attribute.pp return_attribute
    (Pp.option AccessExpression.pp) return_alias AttributeMapDomain.pp attributes TouchesLocks.pp
    touches_locks UsesLocks.pp uses_locks LockIds.pp lock_ids AccessIds.pp access_ids


let pp fmt
    { threads
    ; locks
    ; never_returns
    ; accesses
    ; ownership
    ; attribute_map
    ; return_alias
    ; touches_locks
    ; uses_locks
    ; lock_ids
    ; access_ids
    ; guard_ids } =
  F.fprintf fmt
    "Threads: %a, Locks: %a, NeverReturns: %a @\n\
     Accesses %a @\n\
     Ownership: %a @\n\
     Attributes: %a @\n\
     Return Alias: %a @\n\
     TouchesLocks: %a, UsesLocks: %a @\n\
     LockIds: %a, AccessLockIds: %a, Guards: %a @\n"
    ThreadsDomain.pp threads LockDomain.pp locks NeverReturns.pp never_returns AccessDomain.pp
    accesses OwnershipDomain.pp ownership AttributeMapDomain.pp attribute_map ReturnAliasDomain.pp
    return_alias TouchesLocks.pp touches_locks UsesLocks.pp uses_locks LockIds.pp lock_ids
    AccessIds.pp access_ids GuardIds.pp guard_ids


let add_unannotated_call_access formals pname actuals loc (astate : t) =
  apply_to_first_actual actuals astate ~f:(fun receiver ->
      let ownership = OwnershipDomain.get_owned receiver astate.ownership in
      let access_opt =
        AccessSnapshot.make_unannotated_call_access formals receiver pname astate.locks
          astate.threads ownership loc
      in
      (* lock identities are not recorded at such an access, which they never report *)
      {astate with accesses= AccessDomain.add_opt access_opt astate.accesses} )


let astate_to_summary proc_desc formals
    { threads
    ; locks
    ; never_returns
    ; accesses
    ; ownership
    ; attribute_map
    ; return_alias
    ; touches_locks
    ; uses_locks
    ; lock_ids
    ; access_ids } =
  let proc_name = Procdesc.get_proc_name proc_desc in
  let return_var_exp =
    AccessExpression.base
      (Var.of_pvar (Pvar.get_ret_pvar proc_name), Procdesc.get_ret_type proc_desc)
  in
  let return_ownership = OwnershipDomain.get_owned return_var_exp ownership in
  let return_attribute = AttributeMapDomain.get return_var_exp attribute_map in
  let locks =
    (* if method is [synchronized] released the lock once. *)
    if Procdesc.is_java_synchronized proc_desc || Procdesc.is_csharp_synchronized proc_desc then
      LockDomain.release_lock locks
    else locks
  in
  let lock_ids, access_ids =
    (* lock identities only refine the reports on C++ and Objective-C *)
    if Procname.is_java proc_name || Procname.is_csharp proc_name then
      (LockIds.empty, AccessIds.empty)
    else (LockIds.normalize locks lock_ids, AccessIds.to_summary access_ids)
  in
  let attributes =
    (* store only the [Synchronized] attribute for class initializers/constructors *)
    if Procname.is_java_class_initializer proc_name || Procname.is_constructor proc_name then
      AttributeMapDomain.filter
        (fun exp attribute ->
          match attribute with Synchronized -> should_keep_exp formals exp | _ -> false )
        attribute_map
    else AttributeMapDomain.top
  in
  let return_alias =
    (* the paths read to compute the value of [exp], or its address if [address] *)
    let rec read_paths ~address (exp : AccessExpression.t) =
      match exp with
      | Base _ ->
          []
      | FieldOffset (prefix, _) | ArrayOffset (prefix, _, _) ->
          let paths = read_paths ~address:true prefix in
          if address then paths else exp :: paths
      | Dereference prefix ->
          read_paths ~address:false prefix
      | AddressOf prefix ->
          read_paths ~address:true prefix
    in
    (* a caller resolving the returned value to the alias reads these paths again, holding only the
       caller's locks *)
    let is_read_under_lock alias =
      let paths = read_paths ~address:false alias in
      AccessDomain.exists
        (fun ({elem= {access; lock}} : AccessSnapshot.t) ->
          LockDomain.is_locked lock
          && List.mem paths (Access.get_access_exp access) ~equal:AccessExpression.equal )
        accesses
    in
    ReturnAliasDomain.to_summary proc_desc return_alias
    |> Option.filter ~f:(fun alias -> not (is_read_under_lock alias))
  in
  if Procname.is_destructor proc_name then
    (* destructors seldom run concurrently with other methods, so only keep the effect on locks, e.g.
       a RAII guard releasing its lock. [touches_locks] has to survive with it: a hand-written RAII
       type whose destructor unlocks is exactly the case where the effect is real and the procedure
       that scoped it must not be treated as lock-free. Positive lock-use evidence must also survive
       so that the caller retains the concurrent context established by that operation. *)
    {empty_summary with locks; touches_locks; uses_locks; lock_ids}
  else
    { threads
    ; locks
    ; never_returns
    ; accesses
    ; return_ownership
    ; return_attribute
    ; return_alias
    ; attributes
    ; touches_locks
    ; uses_locks
    ; lock_ids
    ; access_ids }


(* the identities of the locks that may be held, to record at accesses, if any *)
let held_lock_ids (astate : t) =
  if LockDomain.is_locked astate.locks then Some (LockIds.normalize astate.locks astate.lock_ids)
  else if LockIds.is_empty astate.lock_ids then None
  else Some astate.lock_ids


let add_access tenv formals loc ~is_write (astate : t) exp =
  let lock_ids = held_lock_ids astate in
  let access_ids = ref astate.access_ids in
  let rec add_field_accesses prefix_path acc = function
    | [] ->
        acc
    | access :: access_list ->
        let prefix_path' = Option.value_exn (AccessExpression.add_access prefix_path access) in
        if
          (not (MemoryAccess.is_field_or_array_access access))
          || RacerDModels.is_safe_access access prefix_path tenv
          || RacerDModels.is_continuation_state_access access prefix_path tenv
          || RacerDModels.is_kotlin_captured_local_cell_access access prefix_path tenv
        then add_field_accesses prefix_path' acc access_list
        else
          let is_write = is_write && List.is_empty access_list in
          let pre = OwnershipDomain.get_owned prefix_path astate.ownership in
          let snapshot_opt =
            AccessSnapshot.make_access formals prefix_path' ~is_write loc astate.locks
              astate.threads pre
          in
          Option.iter lock_ids ~f:(fun ids ->
              access_ids := AccessIds.add_opt tenv snapshot_opt ids !access_ids ) ;
          let access_acc' = AccessDomain.add_opt snapshot_opt acc in
          add_field_accesses prefix_path' access_acc' access_list
  in
  let accesses =
    List.fold (HilExp.get_access_exprs exp) ~init:astate.accesses ~f:(fun acc access_expr ->
        let base, accesses = AccessExpression.to_accesses access_expr in
        add_field_accesses base acc accesses )
  in
  {astate with accesses; access_ids= !access_ids}


let add_container_access tenv formals ~is_write ret_base callee_pname actuals loc (astate : t) =
  match accexp_of_first_hilexp actuals with
  | None ->
      L.internal_error "Call to %a is marked as a container access, but has no receiver@\n"
        Procname.pp callee_pname ;
      astate
  | Some receiver_expr
    when AttributeMapDomain.is_synchronized astate.attribute_map receiver_expr
         || RacerDModels.is_synchronized_container callee_pname receiver_expr tenv ->
      astate
  | Some receiver_expr ->
      let ownership_pre = OwnershipDomain.get_owned receiver_expr astate.ownership in
      let callee_access_opt =
        AccessSnapshot.make_container_access formals receiver_expr ~is_write callee_pname loc
          astate.locks astate.threads ownership_pre
      in
      let ownership =
        OwnershipDomain.add (AccessExpression.base ret_base) ownership_pre astate.ownership
      in
      let accesses = AccessDomain.add_opt callee_access_opt astate.accesses in
      let access_ids =
        Option.value_map (held_lock_ids astate) ~default:astate.access_ids ~f:(fun ids ->
            AccessIds.add_opt tenv callee_access_opt ids astate.access_ids )
      in
      {astate with accesses; access_ids; ownership}


let add_reads_of_hilexps tenv formals exps loc astate =
  List.fold exps ~init:astate ~f:(add_access tenv formals loc ~is_write:false)


let add_callee_accesses tenv ~caller_formals ~callee_formals ~callee_accesses ~callee_access_ids
    ~callee_guard_evidence ~callee_critical_helper ~rename_lock_ids callee_pname actuals loc
    (caller_astate : t) =
  let callsite = CallSite.make callee_pname loc in
  (* precompute arrays for actuals and ownership for fast random access *)
  let actuals_array = Array.of_list_map actuals ~f:accexp_of_hilexp in
  let actuals_ownership =
    Array.of_list_map actuals ~f:(OwnershipDomain.ownership_of_expr caller_astate.ownership)
  in
  (* the locks the caller may hold at the call, even those its counts no longer show *)
  let caller_ids = lazy (LockIds.normalize caller_astate.locks caller_astate.lock_ids) in
  let access_ids = ref caller_astate.access_ids in
  let process (snapshot : AccessSnapshot.t) acc =
    let callee_uses_lock =
      callee_guard_evidence
      || callee_critical_helper
         && LockDomain.is_locked snapshot.elem.lock
         && ThreadsDomain.is_any snapshot.elem.thread
    in
    let snapshot_opt =
      AccessSnapshot.integrate_summary ~caller_formals ~callee_formals ~callee_uses_lock callsite
        caller_astate.threads caller_astate.locks actuals_array actuals_ownership snapshot
    in
    ( if Option.is_some snapshot_opt then
        (* the locks the caller holds at the call, and those the callee holds at the access
         renamed into the caller *)
        let callee_ids = rename_lock_ids (AccessIds.find snapshot callee_access_ids) in
        let ids = LockIds.union (Lazy.force caller_ids) callee_ids in
        if not (LockIds.is_empty ids) then
          access_ids := AccessIds.add_opt tenv snapshot_opt ids !access_ids ) ;
    AccessDomain.add_opt snapshot_opt acc
  in
  let accesses = AccessDomain.fold process callee_accesses caller_astate.accesses in
  {caller_astate with accesses; access_ids= !access_ids}


let branch_never_returns () =
  (* Since this branch never returns but the successor node is the exit node as per [preanal.ml],
     we want to avoid changing the post at the exit node. Here we set all components to the appropriate
     identity element, except from those about not returning. *)
  { threads= ThreadsDomain.bottom
  ; locks= LockDomain.bottom
  ; never_returns= true
  ; accesses= AccessDomain.bottom
  ; ownership= OwnershipDomain.empty
  ; attribute_map=
      (* this is incorrect, as there is no identity element for an inverted set *)
      AttributeMapDomain.empty
  ; return_alias= ReturnAliasDomain.bottom
  ; touches_locks= false
  ; uses_locks= false
  ; lock_ids= LockIds.empty
  ; access_ids= AccessIds.empty
  ; guard_ids= GuardIds.bottom }


let map_guards (astate : t) ~f =
  match astate.guard_ids with
  | NonBottom guards ->
      {astate with guard_ids= NonBottom (f guards)}
  | Bottom ->
      astate


let forget_lock_ids (astate : t) = {astate with lock_ids= LockIds.unknown}

let integrate_summary tenv formals ~is_assigned_formal ~is_precise ~callee_proc_attrs
    ~callee_guard_evidence ~callee_critical_helper summary ret_access_exp callee_pname actuals loc
    astate =
  let {threads; locks; never_returns; return_ownership; return_attribute} = summary in
  if never_returns then branch_never_returns ()
  else
    let callee_formals = FormalMap.make callee_proc_attrs in
    let lock_subst = lazy (AbstractAddress.make_subst formals actuals) in
    let rename_lock_ids ids =
      if not is_precise then
        (* another procedure than the one summarized may run, eg an override: any lock may be held
           at its accesses and on its return *)
        LockIds.unknown
      else if LockIds.is_empty ids then ids
      else
        LockIds.subst (Lazy.force lock_subst) ids
        |> LockIds.forget_through_assigned_formals ~is_assigned_formal
    in
    let astate =
      add_callee_accesses tenv ~caller_formals:formals ~callee_formals
        ~callee_accesses:summary.accesses ~callee_access_ids:summary.access_ids
        ~callee_guard_evidence ~callee_critical_helper ~rename_lock_ids callee_pname actuals loc
        astate
    in
    let locks = LockDomain.integrate_summary ~caller_astate:astate.locks ~callee_astate:locks in
    (* the locks the callee releases are not known by name, so the caller's are all kept *)
    let lock_ids = LockIds.union astate.lock_ids (rename_lock_ids summary.lock_ids) in
    (* no treatment of [never_returns] as the callee's is [false] *)
    let ownership =
      OwnershipDomain.propagate_return ret_access_exp return_ownership actuals astate.ownership
    in
    let attribute_map =
      if LockDomain.has_released summary.locks then
        AttributeMapDomain.forget_lock_held ~before:astate.locks ~after:locks astate.attribute_map
      else astate.attribute_map
    in
    let attribute_map = AttributeMapDomain.add ret_access_exp return_attribute attribute_map in
    let threads =
      ThreadsDomain.integrate_summary ~caller_astate:astate.threads ~callee_astate:threads
        ~callee_uses_lock:(callee_guard_evidence || callee_critical_helper)
    in
    (* A lock touched inside the callee is still a lock this procedure touched: the chain credit
       asks whether the caller held its own callers' lock for the whole of its body, and
       delegating the unlock to a helper does not make the body innocent. Without this join a
       procedure whose only lock effect is a call to [void release() { mu_.unlock(); }] looks like
       a pure forwarder. *)
    let touches_locks = TouchesLocks.join astate.touches_locks summary.touches_locks in
    let uses_locks = UsesLocks.join astate.uses_locks summary.uses_locks in
    { astate with
      locks
    ; never_returns
    ; threads
    ; ownership
    ; attribute_map
    ; touches_locks
    ; uses_locks
    ; lock_ids }


let mark_touches_locks (astate : t) = {astate with touches_locks= true}

let acquire_lock_count (astate : t) =
  { astate with
    locks= LockDomain.acquire_lock astate.locks
  ; threads= ThreadsDomain.update_for_lock_use astate.threads
  ; uses_locks= true }


let release_lock_count ~only_acquired (astate : t) =
  let locks =
    if only_acquired then LockDomain.release_acquired_lock astate.locks
    else LockDomain.release_lock astate.locks
  in
  let attribute_map =
    AttributeMapDomain.forget_lock_held ~before:astate.locks ~after:locks astate.attribute_map
  in
  { astate with
    locks
  ; threads= ThreadsDomain.update_for_lock_use astate.threads
  ; attribute_map
  ; uses_locks= true }


let add_lock_ids locks ids = List.fold locks ~init:ids ~f:(fun ids lock -> LockIds.add lock ids)

let remove_lock_ids locks ids =
  List.fold locks ~init:ids ~f:(fun ids -> function
    | Some lock ->
        LockIds.remove lock ids
    | None ->
        LockIds.remove_anonymous ids )


let acquire_lock lock_opt astate =
  let astate = acquire_lock_count astate in
  {astate with lock_ids= LockIds.add lock_opt astate.lock_ids}


let release_lock ~only_acquired released astate =
  let astate = release_lock_count ~only_acquired astate in
  {astate with lock_ids= remove_lock_ids (List.map released ~f:Option.some) astate.lock_ids}


let may_acquire_locks locks (astate : t) = {astate with lock_ids= add_lock_ids locks astate.lock_ids}

let get_guard (astate : t) guard =
  match (guard, astate.guard_ids) with
  | Some var, NonBottom guards ->
      GuardMap.find_opt var guards |> Option.bind ~f:GuardFlat.get
  | _ ->
      None


let set_guard guard entry astate =
  match guard with
  | Some var ->
      map_guards astate ~f:(fun guards ->
          match entry with
          | Some entry ->
              GuardMap.add var (GuardFlat.v entry) guards
          | None ->
              GuardMap.remove var guards )
  | None ->
      astate


let forget_guards exps (astate : t) =
  match astate.guard_ids with
  | NonBottom guards when not (GuardMap.is_empty guards) ->
      let vars =
        List.concat_map exps ~f:HilExp.get_access_exprs
        |> List.map ~f:(fun exp -> fst (AccessExpression.get_base exp))
      in
      if List.exists vars ~f:(fun var -> GuardMap.mem var guards) then
        { astate with
          guard_ids=
            NonBottom (List.fold vars ~init:guards ~f:(fun guards var -> GuardMap.remove var guards))
        }
      else astate
  | _ ->
      astate


(* A constructor with a tag, [std::defer_lock], [std::try_to_lock] or [std::adopt_lock], is not
   counted as an acquisition, but it may take or own its locks: the guard owns a hold of each from
   its construction on, given back when it unlocks or is destroyed. *)
let construct_guard guard locks ~acquire_now (astate : t) =
  let astate =
    if acquire_now then
      List.fold locks ~init:astate ~f:(fun astate lock -> acquire_lock lock astate)
    else {astate with lock_ids= add_lock_ids locks astate.lock_ids}
  in
  set_guard guard (Some {GuardEntry.locks; owns= true}) astate


(* the guard may take its locks, unless it owns them already, or a lock with no identity if it is
   not known *)
let take_guard_locks guard (astate : t) =
  match get_guard astate guard with
  | Some {locks; owns= false} ->
      set_guard guard
        (Some {locks; owns= true})
        {astate with lock_ids= add_lock_ids locks astate.lock_ids}
  | Some {owns= true} ->
      astate
  | None ->
      {astate with lock_ids= LockIds.add None astate.lock_ids}


let give_back_guard_locks guard (astate : t) =
  match get_guard astate guard with
  | Some {locks; owns= true} ->
      set_guard guard
        (Some {locks; owns= false})
        {astate with lock_ids= remove_lock_ids locks astate.lock_ids}
  | Some {owns= false} | None ->
      astate


let lock_guard guard astate = acquire_lock_count astate |> take_guard_locks guard

let try_lock_guard guard astate = take_guard_locks guard astate

let unlock_guard ~only_acquired guard astate =
  release_lock_count ~only_acquired astate |> give_back_guard_locks guard


let destroy_guard ~only_acquired ~count guard astate =
  Fn.apply_n_times ~n:count (release_lock_count ~only_acquired) astate
  |> give_back_guard_locks guard |> set_guard guard None


let transfer_guard ~guard ~from astate =
  let astate = acquire_lock_count astate in
  match get_guard astate from with
  | Some ({locks; owns= true} as entry) ->
      (* the moved-from guard is destroyed too, and its destructor is counted as a release, so it
         keeps a hold to give back *)
      set_guard guard (Some entry) {astate with lock_ids= add_lock_ids locks astate.lock_ids}
  | Some entry ->
      set_guard guard (Some entry) astate
  | None ->
      set_guard guard None astate


let assume_lock_held ~held (astate : t) =
  let locks =
    if held then LockDomain.acquire_lock astate.locks
    else LockDomain.release_acquired_lock astate.locks
  in
  (* the identities of the locks a try-lock may take were added at the call *)
  {astate with locks}


let add_lock_attribute attribute ret_access_exp (astate : t) =
  { astate with
    attribute_map= AttributeMapDomain.add ret_access_exp attribute astate.attribute_map
  ; threads= ThreadsDomain.update_for_lock_use astate.threads
  ; uses_locks= true }


let lock_if_true ~guard =
  add_lock_attribute (if guard then Attribute.GuardLockHeld else Attribute.LockHeld)


let lock_if_zero = add_lock_attribute Attribute.LockHeldIfZero

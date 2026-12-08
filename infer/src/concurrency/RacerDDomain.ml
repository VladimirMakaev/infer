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
end

module AccessDomain = struct
  include AbstractDomain.FiniteSet (AccessSnapshot)

  let add_opt snapshot_opt astate =
    Option.fold snapshot_opt ~init:astate ~f:(fun acc s -> add s acc)
end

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

(** Whether the procedure, or a callee, tested whether a guard holds its lock ([owns_lock()],
    [operator bool], a guard's [try_lock()]). [LockDomain] counts a successful test as an
    acquisition, so where the guard's lock was counted already it is counted twice and outlives the
    guard: a lock such a procedure seems to hold may be gone. *)
module TestsLockOwnership = AbstractDomain.BooleanOr

(** What a new credit grant needs to know, beyond the lock count. [LockDomain] counts locks, joins
    by the maximum and does not say which lock is held, so a lock taken on one branch only, a guard
    moved before it locked anything, or a lock of another object all look like "a lock is held".
    This tracks the locks held on EVERY path, as the access paths they were acquired through, and
    for each guard the lock paths it was constructed on. Only an acquisition adds a path: a test of
    whether a lock is held adds none, so nothing is counted twice, and the end of a guard's scope
    takes its paths away. A release it cannot attribute, and a callee or an unknown call that may
    touch a lock, forget every path. At each call it records, per callee, the lock FIELDS of the
    receiver held at every call so far; [other_locks] says whether a lock that is not a field of
    [this] was ever acquired here or in a callee. *)
module GrantEvidence = struct
  module Path = struct
    type t = AccessExpression.t [@@deriving compare]

    let pp = AccessExpression.pp
  end

  module Paths = PrettyPrintable.MakePPSet (Path)
  module PathMap = PrettyPrintable.MakePPMap (Path)

  type held = Unreachable | Held of Paths.t

  type call = {held_fields: Fieldname.Set.t; on_this: bool}

  type indirect =
    { function_values: Procname.Set.t
    ; member_pointer_classes: Typ.Name.Set.t
    ; member_pointer_unknown: bool }

  type t =
    { held: held
    ; guards: Paths.t PathMap.t
    ; call_locks: call Procname.Map.t
    ; lock_fields: Fieldname.Set.t
    ; other_locks: bool
    ; indirect: indirect }

  let empty_indirect =
    { function_values= Procname.Set.empty
    ; member_pointer_classes= Typ.Name.Set.empty
    ; member_pointer_unknown= false }


  let initial =
    { held= Held Paths.empty
    ; guards= PathMap.empty
    ; call_locks= Procname.Map.empty
    ; lock_fields= Fieldname.Set.empty
    ; other_locks= false
    ; indirect= empty_indirect }


  let bottom = {initial with held= Unreachable}

  (* a branch that does not return: what it already did stays recorded, nothing is held after it *)
  let unreachable t = {t with held= Unreachable; guards= PathMap.empty}

  let leq_call_locks ~lhs ~rhs =
    Procname.Map.for_all
      (fun callee lhs_call ->
        Option.exists (Procname.Map.find_opt callee rhs) ~f:(fun rhs_call ->
            Fieldname.Set.subset rhs_call.held_fields lhs_call.held_fields
            && ((not rhs_call.on_this) || lhs_call.on_this) ) )
      lhs


  let join_call =
    Procname.Map.union (fun _ lhs rhs ->
        Some
          { held_fields= Fieldname.Set.inter lhs.held_fields rhs.held_fields
          ; on_this= lhs.on_this && rhs.on_this } )


  let leq_indirect ~lhs ~rhs =
    Procname.Set.subset lhs.function_values rhs.function_values
    && Typ.Name.Set.subset lhs.member_pointer_classes rhs.member_pointer_classes
    && ((not lhs.member_pointer_unknown) || rhs.member_pointer_unknown)


  let join_indirect lhs rhs =
    { function_values= Procname.Set.union lhs.function_values rhs.function_values
    ; member_pointer_classes=
        Typ.Name.Set.union lhs.member_pointer_classes rhs.member_pointer_classes
    ; member_pointer_unknown= lhs.member_pointer_unknown || rhs.member_pointer_unknown }


  let leq ~lhs ~rhs =
    leq_call_locks ~lhs:lhs.call_locks ~rhs:rhs.call_locks
    && Fieldname.Set.subset lhs.lock_fields rhs.lock_fields
    && ((not lhs.other_locks) || rhs.other_locks)
    && leq_indirect ~lhs:lhs.indirect ~rhs:rhs.indirect
    &&
    match (lhs.held, rhs.held) with
    | Unreachable, _ ->
        true
    | _, Unreachable ->
        false
    | Held lhs_held, Held rhs_held ->
        Paths.subset rhs_held lhs_held
        && PathMap.for_all
             (fun guard paths ->
               Option.exists (PathMap.find_opt guard lhs.guards) ~f:(Paths.equal paths) )
             rhs.guards


  let join lhs rhs =
    let call_locks = join_call lhs.call_locks rhs.call_locks in
    let lock_fields = Fieldname.Set.union lhs.lock_fields rhs.lock_fields in
    let other_locks = lhs.other_locks || rhs.other_locks in
    let indirect = join_indirect lhs.indirect rhs.indirect in
    match (lhs.held, rhs.held) with
    | Unreachable, _ ->
        {rhs with call_locks; lock_fields; other_locks; indirect}
    | _, Unreachable ->
        {lhs with call_locks; lock_fields; other_locks; indirect}
    | Held lhs_held, Held rhs_held ->
        { held= Held (Paths.inter lhs_held rhs_held)
        ; guards=
            PathMap.merge
              (fun _ lhs_paths rhs_paths ->
                match (lhs_paths, rhs_paths) with
                | Some lhs_paths, Some rhs_paths when Paths.equal lhs_paths rhs_paths ->
                    Some lhs_paths
                | _ ->
                    None )
              lhs.guards rhs.guards
        ; call_locks
        ; lock_fields
        ; other_locks
        ; indirect }


  let widen ~prev ~next ~num_iters:_ = join prev next

  let pp_call fmt {held_fields; on_this} =
    F.fprintf fmt "%a%s" Fieldname.Set.pp held_fields (if on_this then " on this" else "")


  let pp_indirect fmt {function_values; member_pointer_classes; member_pointer_unknown} =
    F.fprintf fmt "function values %a, member pointer calls on %a%s" Procname.Set.pp function_values
      Typ.Name.Set.pp member_pointer_classes
      (if member_pointer_unknown then " and an unknown class" else "")


  let pp fmt {held; call_locks; lock_fields; other_locks; indirect} =
    F.fprintf fmt "held %a, call locks %a, lock fields %a%s, %a"
      (fun fmt -> function
        | Unreachable -> F.pp_print_string fmt "unreachable" | Held p -> Paths.pp fmt p )
      held
      (Procname.Map.pp ~pp_value:pp_call)
      call_locks Fieldname.Set.pp lock_fields
      (if other_locks then ", other locks" else "")
      pp_indirect indirect


  (* the lock path an argument names: [mu] and [&mu] alike *)
  let path_of (exp : HilExp.t) =
    match HilExp.get_access_exprs exp with [AddressOf path] | [path] -> Some path | _ -> None


  let strip_dereference (path : AccessExpression.t) =
    match path with Dereference inner | AddressOf inner -> inner | _ -> path


  (* the field [f] when [path] is [receiver->f]: a mutex embedded in the receiver, which no store can
     make another mutex -- unlike [*(receiver->f)], whose pointer may be reassigned *)
  let field_on ~(receiver : AccessExpression.t) (path : AccessExpression.t) =
    match path with
    | FieldOffset (inner, field)
      when AccessExpression.equal (strip_dereference inner) (strip_dereference receiver) ->
        Some field
    | _ ->
        None


  let is_this (path : AccessExpression.t) =
    match strip_dereference path with
    | Base (var, _) ->
        Option.exists (Var.get_pvar var) ~f:Pvar.is_this
    | _ ->
        false


  (* the field [f] when [path] is [this->f] or [*(this->f)] *)
  let this_field (path : AccessExpression.t) =
    match strip_dereference path with
    | FieldOffset (inner, field) when is_this inner ->
        Some field
    | _ ->
        None


  (* a lock may be acquired at each of [exps]: note the fields of [this] among them, and whether any
     is not one or cannot be named -- including a lock function with no lock argument *)
  let note_acquired exps t =
    let paths = List.filter_map exps ~f:path_of in
    let t =
      if List.is_empty exps || List.length paths < List.length exps then {t with other_locks= true}
      else t
    in
    let t =
      List.fold paths ~init:t ~f:(fun t path ->
          match this_field path with
          | Some field ->
              {t with lock_fields= Fieldname.Set.add field t.lock_fields}
          | None ->
              {t with other_locks= true} )
    in
    (t, paths)


  let map_held t ~f =
    match t.held with Unreachable -> t | Held held -> {t with held= Held (f held)}


  let forget_all t = map_held t ~f:(fun _ -> Paths.empty)

  let acquire exps t =
    let t, paths = note_acquired exps t in
    map_held t ~f:(fun held -> List.fold paths ~init:held ~f:(Fn.flip Paths.add))


  (* a lock acquired only when a test succeeds: it counts for the identity of the locks the class
     uses, but is never held *)
  let acquire_conditionally exps t = fst (note_acquired exps t)

  (* Any release forgets every held lock: the released lock may be one of them under another name
     ([alias.unlock()] releasing [object.mu_]). *)
  let release t = forget_all t

  let guard_paths guard t =
    Option.bind (path_of guard) ~f:(fun key -> PathMap.find_opt key t.guards)


  let construct_guard ~guard ~locks ~acquire_now t =
    let paths = List.filter_map locks ~f:path_of in
    let t =
      match path_of guard with
      | Some key when Int.equal (List.length paths) (List.length locks) ->
          {t with guards= PathMap.add key (Paths.of_list paths) t.guards}
      | Some key ->
          {t with guards= PathMap.remove key t.guards}
      | None ->
          t
    in
    if acquire_now then acquire locks t else fst (note_acquired locks t)


  let lock_guard ~guard t =
    match guard_paths guard t with
    | Some paths ->
        acquire (Paths.elements paths |> List.map ~f:(fun path -> HilExp.AccessExpression path)) t
    | None ->
        {t with other_locks= true}


  let lock_guard_conditionally ~guard t =
    match guard_paths guard t with
    | Some paths ->
        acquire_conditionally
          (Paths.elements paths |> List.map ~f:(fun path -> HilExp.AccessExpression path))
          t
    | None ->
        {t with other_locks= true}


  let destroy_guard ~guard t =
    let t = release t in
    match path_of guard with Some key -> {t with guards= PathMap.remove key t.guards} | None -> t


  let transfer ~guard ~from t =
    let moved = guard_paths from t in
    let without key t = {t with guards= PathMap.remove key t.guards} in
    let t = match path_of from with Some key -> without key t | None -> t in
    match (path_of guard, moved) with
    | Some key, Some paths ->
        {t with guards= PathMap.add key paths t.guards}
    | Some key, None ->
        without key t
    | None, _ ->
        t


  (* [exps] reach code this analysis does not follow (a call, a store): a guard named in them may be
     made to hold another mutex, so it is no longer known which one it holds *)
  let escape exps t =
    let vars =
      List.concat_map exps ~f:HilExp.get_access_exprs
      |> List.map ~f:(fun exp -> fst (AccessExpression.get_base exp))
    in
    if List.is_empty vars then t
    else
      { t with
        guards=
          PathMap.filter
            (fun key _ -> not (List.mem vars (fst (AccessExpression.get_base key)) ~equal:Var.equal))
            t.guards }


  let rec has_prefix ~prefix (path : AccessExpression.t) =
    AccessExpression.equal path prefix
    ||
    match path with
    | FieldOffset (inner, _) | ArrayOffset (inner, _, _) | AddressOf inner | Dereference inner ->
        has_prefix ~prefix inner
    | Base _ ->
        false


  (* a store to [lhs] may change what any path through it denotes *)
  let assign ~lhs ~rhs t =
    let t = map_held t ~f:(Paths.filter (fun path -> not (has_prefix ~prefix:lhs path))) in
    let guards =
      PathMap.filter
        (fun key paths ->
          (not (has_prefix ~prefix:lhs key))
          && not (Paths.exists (fun path -> has_prefix ~prefix:lhs path) paths) )
        t.guards
    in
    escape [rhs] {t with guards}


  let rec function_values_of acc (exp : HilExp.t) =
    match exp with
    | Constant (Const.Cfun pname) -> (
      match (pname : Procname.t) with
      | ObjC_Cpp {kind= CPPMethod _} ->
          Procname.Set.add pname acc
      | _ ->
          acc )
    | Constant _ | AccessExpression _ | Sizeof (_, None) ->
        acc
    | UnaryOperator (_, exp, _) | Exception exp | Cast (_, exp) | Sizeof (_, Some exp) ->
        function_values_of acc exp
    | BinaryOperator (_, lhs, rhs) ->
        function_values_of (function_values_of acc lhs) rhs
    | Closure (_, captured) ->
        List.fold captured ~init:acc ~f:(fun acc (_, exp) -> function_values_of acc exp)


  (* methods taken as values in [exps]: they may be called without a recorded call *)
  let note_function_values exps t =
    let function_values = List.fold exps ~init:t.indirect.function_values ~f:function_values_of in
    if phys_equal function_values t.indirect.function_values then t
    else {t with indirect= {t.indirect with function_values}}


  (* a call through a pointer to member, on an object of class [obj_class] when known *)
  let note_member_pointer_call ~obj_class t =
    let indirect =
      match obj_class with
      | Some name ->
          { t.indirect with
            member_pointer_classes= Typ.Name.Set.add name t.indirect.member_pointer_classes }
      | None ->
          {t.indirect with member_pointer_unknown= true}
    in
    {t with indirect}


  let record_call ~callee ~receiver t =
    match t.held with
    | Unreachable ->
        t
    | Held held ->
        let held_fields =
          match receiver with
          | None ->
              Fieldname.Set.empty
          | Some receiver ->
              Paths.fold
                (fun path fields ->
                  Option.value_map (field_on ~receiver path) ~default:fields ~f:(fun field ->
                      Fieldname.Set.add field fields ) )
                held Fieldname.Set.empty
        in
        let call = {held_fields; on_this= Option.exists receiver ~f:is_this} in
        (* every call to [callee] in this procedure, so the intersection *)
        {t with call_locks= join_call (Procname.Map.singleton callee call) t.call_locks}


  type summary =
    { call_locks: call Procname.Map.t
    ; lock_fields: Fieldname.Set.t
    ; other_locks: bool
    ; indirect: indirect }

  let empty_summary =
    { call_locks= Procname.Map.empty
    ; lock_fields= Fieldname.Set.empty
    ; other_locks= false
    ; indirect= empty_indirect }


  let to_summary ({call_locks; lock_fields; other_locks; indirect} : t) =
    {call_locks; lock_fields; other_locks; indirect}


  let pp_summary fmt ({call_locks; lock_fields; other_locks; indirect} : summary) =
    F.fprintf fmt "call locks %a, lock fields %a%s, %a"
      (Procname.Map.pp ~pp_value:pp_call)
      call_locks Fieldname.Set.pp lock_fields
      (if other_locks then ", other locks" else "")
      pp_indirect indirect
end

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
  ; tests_lock_ownership: TestsLockOwnership.t
  ; grants: GrantEvidence.t }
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
  let tests_lock_ownership = false in
  let grants = GrantEvidence.initial in
  { threads
  ; locks
  ; never_returns
  ; accesses
  ; ownership
  ; attribute_map
  ; return_alias
  ; touches_locks
  ; uses_locks
  ; tests_lock_ownership
  ; grants }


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
  ; tests_lock_ownership: TestsLockOwnership.t
  ; grant_summary: GrantEvidence.summary }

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
  ; tests_lock_ownership= false
  ; grant_summary= GrantEvidence.empty_summary }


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
    ; tests_lock_ownership
    ; grant_summary } =
  F.fprintf fmt
    "@\n\
     Threads: %a, Locks: %a, NeverReturns: %a @\n\
     Accesses %a @\n\
     Ownership: %a @\n\
     Return Attribute: %a @\n\
     Return Alias: %a @\n\
     Attributes: %a @\n\
     TouchesLocks: %a, UsesLocks: %a, TestsLockOwnership: %a @\n\
     Grants: %a @\n"
    ThreadsDomain.pp threads LockDomain.pp locks NeverReturns.pp never_returns AccessDomain.pp
    accesses OwnershipAbstractValue.pp return_ownership Attribute.pp return_attribute
    (Pp.option AccessExpression.pp) return_alias AttributeMapDomain.pp attributes TouchesLocks.pp
    touches_locks UsesLocks.pp uses_locks TestsLockOwnership.pp tests_lock_ownership
    GrantEvidence.pp_summary grant_summary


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
    ; tests_lock_ownership
    ; grants } =
  F.fprintf fmt
    "Threads: %a, Locks: %a, NeverReturns: %a @\n\
     Accesses %a @\n\
     Ownership: %a @\n\
     Attributes: %a @\n\
     Return Alias: %a @\n\
     TouchesLocks: %a, UsesLocks: %a, TestsLockOwnership: %a @\n\
     Grants: %a @\n"
    ThreadsDomain.pp threads LockDomain.pp locks NeverReturns.pp never_returns AccessDomain.pp
    accesses OwnershipDomain.pp ownership AttributeMapDomain.pp attribute_map ReturnAliasDomain.pp
    return_alias TouchesLocks.pp touches_locks UsesLocks.pp uses_locks TestsLockOwnership.pp
    tests_lock_ownership GrantEvidence.pp grants


let add_unannotated_call_access formals pname actuals loc (astate : t) =
  apply_to_first_actual actuals astate ~f:(fun receiver ->
      let ownership = OwnershipDomain.get_owned receiver astate.ownership in
      let access_opt =
        AccessSnapshot.make_unannotated_call_access formals receiver pname astate.locks
          astate.threads ownership loc
      in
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
    ; tests_lock_ownership
    ; grants } =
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
    { empty_summary with
      locks
    ; touches_locks
    ; uses_locks
    ; tests_lock_ownership
    ; grant_summary= GrantEvidence.to_summary grants }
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
    ; tests_lock_ownership
    ; grant_summary= GrantEvidence.to_summary grants }


let add_access tenv formals loc ~is_write (astate : t) exp =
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
          let access_acc' = AccessDomain.add_opt snapshot_opt acc in
          add_field_accesses prefix_path' access_acc' access_list
  in
  let accesses =
    List.fold (HilExp.get_access_exprs exp) ~init:astate.accesses ~f:(fun acc access_expr ->
        let base, accesses = AccessExpression.to_accesses access_expr in
        add_field_accesses base acc accesses )
  in
  {astate with accesses}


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
      {astate with accesses; ownership}


let add_reads_of_hilexps tenv formals exps loc astate =
  List.fold exps ~init:astate ~f:(add_access tenv formals loc ~is_write:false)


let add_callee_accesses ~caller_formals ~callee_formals ~callee_accesses ~callee_guard_evidence
    ~callee_critical_helper callee_pname actuals loc (caller_astate : t) =
  let callsite = CallSite.make callee_pname loc in
  (* precompute arrays for actuals and ownership for fast random access *)
  let actuals_array = Array.of_list_map actuals ~f:accexp_of_hilexp in
  let actuals_ownership =
    Array.of_list_map actuals ~f:(OwnershipDomain.ownership_of_expr caller_astate.ownership)
  in
  let process (snapshot : AccessSnapshot.t) acc =
    let callee_uses_lock =
      callee_guard_evidence
      || callee_critical_helper
         && LockDomain.is_locked snapshot.elem.lock
         && ThreadsDomain.is_any snapshot.elem.thread
    in
    AccessSnapshot.integrate_summary ~caller_formals ~callee_formals ~callee_uses_lock callsite
      caller_astate.threads caller_astate.locks actuals_array actuals_ownership snapshot
    |> fun snapshot_opt -> AccessDomain.add_opt snapshot_opt acc
  in
  let accesses = AccessDomain.fold process callee_accesses caller_astate.accesses in
  {caller_astate with accesses}


let branch_never_returns (astate : t) =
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
  ; tests_lock_ownership= false
  ; grants= GrantEvidence.unreachable astate.grants }


let integrate_summary formals ~callee_proc_attrs ~callee_guard_evidence ~callee_critical_helper
    summary ret_access_exp callee_pname actuals loc astate =
  let {threads; locks; never_returns; return_ownership; return_attribute} = summary in
  if never_returns then branch_never_returns astate
  else
    let callee_formals = FormalMap.make callee_proc_attrs in
    let astate =
      add_callee_accesses ~caller_formals:formals ~callee_formals ~callee_accesses:summary.accesses
        ~callee_guard_evidence ~callee_critical_helper callee_pname actuals loc astate
    in
    let locks = LockDomain.integrate_summary ~caller_astate:astate.locks ~callee_astate:locks in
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
    let tests_lock_ownership =
      TestsLockOwnership.join astate.tests_lock_ownership summary.tests_lock_ownership
    in
    let grants =
      { astate.grants with
        other_locks= astate.grants.other_locks || summary.grant_summary.other_locks }
    in
    { astate with
      locks
    ; never_returns
    ; threads
    ; ownership
    ; attribute_map
    ; touches_locks
    ; uses_locks
    ; tests_lock_ownership
    ; grants }


let mark_touches_locks (astate : t) = {astate with touches_locks= true}

let mark_tests_lock_ownership (astate : t) = {astate with tests_lock_ownership= true}

let acquire_lock (astate : t) =
  { astate with
    locks= LockDomain.acquire_lock astate.locks
  ; threads= ThreadsDomain.update_for_lock_use astate.threads
  ; uses_locks= true }


let release_lock ~only_acquired (astate : t) =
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


let add_lock_attribute attribute ret_access_exp (astate : t) =
  { astate with
    attribute_map= AttributeMapDomain.add ret_access_exp attribute astate.attribute_map
  ; threads= ThreadsDomain.update_for_lock_use astate.threads
  ; uses_locks= true }


let lock_if_true ~guard =
  add_lock_attribute (if guard then Attribute.GuardLockHeld else Attribute.LockHeld)


let lock_if_zero = add_lock_attribute Attribute.LockHeldIfZero

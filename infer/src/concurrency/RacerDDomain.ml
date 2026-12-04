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

(** Locks this procedure really holds, as opposed to the lock count. A successful [owns_lock()]
    query only observes a guard, but the count takes it as an acquisition: when the guard's lock is
    counted already, it is counted twice, and the second count outlives the guard. libc++'s timed
    condition-variable waits query the guard they are given, so a guard that was waited on leaves a
    lock counted after its scope.

    [real] over-approximates, on every path, the locks acquired since entry that are still held: it
    follows every acquisition the count makes except a query of a guard that provably holds its
    counted lock, and it drops a lock only when such a guard releases it. A guard keeps that proof
    only while nothing but queries and const members touch it. The join takes the maximum, so a
    [real] of zero means that no path holds a lock. *)
module Observations = struct
  open AbstractDomain.Types
  module Guards = PrettyPrintable.MakePPSet (AccessExpression)
  module Results = PrettyPrintable.MakePPMap (AccessExpression)

  (** A set of guards, without repeats and the latest first: guards come and go in scope order, so
      the latest acquired is the first released. A balanced tree would copy a path of nodes at each
      of those steps, in every state the analysis keeps; here an acquisition costs one cell and a
      release in scope order none. *)
  module Counted = struct
    type t = AccessExpression.t list [@@deriving compare, equal]

    let empty = []

    let is_empty = List.is_empty

    let mem key counted = List.mem counted key ~equal:AccessExpression.equal

    (** [key] must not be in [counted] *)
    let add key counted = key :: counted

    let remove key counted =
      match counted with
      | latest :: earlier when AccessExpression.equal latest key ->
          earlier
      | _ ->
          if mem key counted then
            List.filter counted ~f:(fun guard -> not (AccessExpression.equal guard key))
          else counted


    let subset lhs rhs = phys_equal lhs rhs || List.for_all lhs ~f:(fun guard -> mem guard rhs)

    let inter lhs rhs =
      if subset lhs rhs then lhs else List.filter lhs ~f:(fun guard -> mem guard rhs)


    let pp fmt counted = F.fprintf fmt "{%a}" (Pp.seq ~sep:", " AccessExpression.pp) counted
  end

  module Facts = struct
    type t =
      { counted: Counted.t  (** guards that provably hold the lock they counted, on every path *)
      ; results: AccessExpression.t Results.t  (** the guard that a query result is about *)
      ; queried: Guards.t  (** formal guards that a successful query observed, on some path *)
      ; touched: Guards.t  (** formal guards that something other than a query may have changed *)
      ; real: int  (** locks really held, at most, on any path *)
      ; real_other: int
            (** the same, leaving out locks represented only by queries of formal guards *)
      ; doubled: bool  (** a lock was counted twice on some path *) }
    [@@deriving compare, equal]

    let join lhs rhs =
      if phys_equal lhs rhs then lhs
      else
        let results =
          if Results.is_empty lhs.results || Results.is_empty rhs.results then Results.empty
          else
            Results.merge
              (fun _ l r ->
                match (l, r) with
                | Some l, Some r when AccessExpression.equal l r ->
                    Some l
                | _ ->
                    None )
              lhs.results rhs.results
        in
        { counted=
            ( if phys_equal lhs.counted rhs.counted then lhs.counted
              else Counted.inter lhs.counted rhs.counted )
        ; results
        ; queried=
            ( if phys_equal lhs.queried rhs.queried then lhs.queried
              else Guards.union lhs.queried rhs.queried )
        ; touched=
            ( if phys_equal lhs.touched rhs.touched then lhs.touched
              else Guards.union lhs.touched rhs.touched )
        ; real= Int.max lhs.real rhs.real
        ; real_other= Int.max lhs.real_other rhs.real_other
        ; doubled= lhs.doubled || rhs.doubled }


    let leq ~lhs ~rhs =
      phys_equal lhs rhs
      || lhs.real <= rhs.real && lhs.real_other <= rhs.real_other
         && ((not lhs.doubled) || rhs.doubled)
         && Counted.subset rhs.counted lhs.counted
         && Guards.subset lhs.queried rhs.queried
         && Guards.subset lhs.touched rhs.touched
         && Results.for_all
              (fun result guard ->
                Option.exists
                  (Results.find_opt result lhs.results)
                  ~f:(AccessExpression.equal guard) )
              rhs.results


    let widen ~prev ~next ~num_iters:_ = join prev next

    let pp fmt {counted; queried; touched; real; real_other; doubled} =
      F.fprintf fmt "counted=%a queried=%a touched=%a real=%d real_other=%d%s" Counted.pp counted
        Guards.pp queried Guards.pp touched real real_other
        (if doubled then " doubled" else "")
  end

  include AbstractDomain.BottomLifted (Facts)

  (* most transfers change nothing here, so keep the value as it is when the facts are unchanged *)
  let map ~f = function
    | Bottom ->
        Bottom
    | NonBottom facts as astate ->
        let facts' = f facts in
        if phys_equal facts' facts then astate else NonBottom facts'


  let initial =
    NonBottom
      { Facts.counted= Counted.empty
      ; results= Results.empty
      ; queried= Guards.empty
      ; touched= Guards.empty
      ; real= 0
      ; real_other= 0
      ; doubled= false }


  (** One more lock than the lock count's cap: [real] overflows for good, so a lock still held can
      never be counted down to zero. Bounded, so that loops converge. *)
  let overflow = 6

  let bound n = if n > 5 then overflow else n

  let guard_key (exp : HilExp.t) =
    match HilExp.get_access_exprs exp with [AddressOf guard] | [guard] -> Some guard | _ -> None


  let is_formal formals (guard : AccessExpression.t) =
    match guard with Base base -> FormalMap.is_formal base formals | _ -> false


  (* once [real] overflowed, no path through here holds none and no proof is ever asked for again *)
  let drop_proofs_if_overflowed (facts : Facts.t) =
    if facts.real >= overflow && not (Counted.is_empty facts.counted) then
      {facts with counted= Counted.empty}
    else facts


  let add_count count n = if count >= overflow then overflow else bound (count + n)

  let subtract_count count n = if count >= overflow then overflow else Int.max 0 (count - n)

  let add_real (facts : Facts.t) ~real ~real_other =
    let real = add_count facts.real real and real_other = add_count facts.real_other real_other in
    if Int.equal real facts.real && Int.equal real_other facts.real_other then facts
    else drop_proofs_if_overflowed {facts with real; real_other}


  (* the facts with these fields, the same value when none changed: guards are counted and released
     at every lock of a guard, and the states the analysis keeps hold each record made *)
  let with_counts (facts : Facts.t) ~real ~real_other ~counted ~touched =
    if
      Int.equal real facts.real
      && Int.equal real_other facts.real_other
      && phys_equal counted facts.counted && phys_equal touched facts.touched
    then facts
    else {facts with real; real_other; counted; touched}


  (** a lock may be held that the lock count never saw, e.g. one an undefined function took: from
      here on no path is known to hold none *)
  let uncounted =
    map ~f:(fun (facts : Facts.t) ->
        drop_proofs_if_overflowed {facts with real= overflow; real_other= overflow} )


  let acquire n astate =
    match astate with
    | NonBottom facts ->
        let facts' = add_real facts ~real:n ~real_other:n in
        if phys_equal facts' facts then astate else NonBottom facts'
    | Bottom ->
        astate


  (** the guard no longer provably holds its lock *)
  let forget formals key (facts : Facts.t) =
    let counted = Counted.remove key facts.counted in
    let touched = if is_formal formals key then Guards.add key facts.touched else facts.touched in
    if phys_equal counted facts.counted && phys_equal touched facts.touched then facts
    else {facts with counted; touched}


  (** a guard acquires [n] locks, which it then provably holds if [proof guard]: only a guard whose
      address nothing outside the lock model can reach keeps a proof. The proof is asked for only
      while the count of locks really held has not overflowed. *)
  let count_guard formals guard ~acquired ~proof astate =
    match astate with
    | Bottom ->
        astate
    | NonBottom (facts : Facts.t) ->
        let real = add_count facts.real acquired
        and real_other = add_count facts.real_other acquired in
        let facts' =
          match guard_key guard with
          | Some key ->
              (* the guard is forgotten, then counted anew if it keeps its proof *)
              let counted =
                if real >= overflow then Counted.empty
                else
                  let counted = Counted.remove key facts.counted in
                  if proof guard then Counted.add key counted else counted
              in
              let touched =
                if is_formal formals key then Guards.add key facts.touched else facts.touched
              in
              with_counts facts ~real ~real_other ~counted ~touched
          | None ->
              let counted = if real >= overflow then Counted.empty else facts.counted in
              with_counts facts ~real ~real_other ~counted ~touched:facts.touched
        in
        if phys_equal facts' facts then astate else NonBottom facts'


  let forget_guard formals guard astate =
    match astate with
    | NonBottom facts -> (
      match guard_key guard with
      | Some key ->
          let facts' = forget formals key facts in
          if phys_equal facts' facts then astate else NonBottom facts'
      | None ->
          astate )
    | Bottom ->
        astate


  (* once [real] overflowed, a query decides nothing on this path: its result is not followed, and
     a later test of it counts as frontier's does *)
  let query_result ~result guard astate =
    match astate with
    | NonBottom (facts : Facts.t) when facts.real < overflow -> (
      match guard_key guard with
      | Some key ->
          NonBottom {facts with results= Results.add result key facts.results}
      | None ->
          astate )
    | _ ->
        astate


  (* every assignment comes here, and almost none while a query result is followed: then nothing is
     allocated *)
  let assign ~lhs (rhs : HilExp.t) astate =
    match astate with
    | NonBottom (facts : Facts.t) when not (Results.is_empty facts.results) ->
        let key =
          match rhs with AccessExpression rhs -> Results.find_opt rhs facts.results | _ -> None
        in
        let results = Results.update lhs (fun _ -> key) facts.results in
        if phys_equal results facts.results then astate else NonBottom {facts with results}
    | _ ->
        astate


  (** a successful lock test, through its result: the count acquires a lock. The result is used up,
      so it is forgotten. *)
  let succeeded formals result astate =
    match astate with
    | Bottom ->
        astate
    | NonBottom (facts : Facts.t) ->
        let facts' =
          match Results.find_opt result facts.results with
          | Some key when Counted.mem key facts.counted ->
              (* the guard's lock is counted already *)
              {facts with results= Results.remove result facts.results; doubled= true}
          | Some key when is_formal formals key ->
              add_real
                { facts with
                  results= Results.remove result facts.results
                ; queried= Guards.add key facts.queried }
                ~real:1 ~real_other:0
          | Some _ ->
              add_real
                {facts with results= Results.remove result facts.results}
                ~real:1 ~real_other:1
          | None ->
              add_real facts ~real:1 ~real_other:1
        in
        if phys_equal facts' facts then astate else NonBottom facts'


  (** a guard releases its locks: fewer are held only if the guard provably held them *)
  let release_guard formals guard ~released ~destroyed astate =
    match (astate, guard_key guard) with
    | NonBottom (facts : Facts.t), Some key ->
        let held = Counted.mem key facts.counted in
        let real = if held then subtract_count facts.real released else facts.real
        and real_other = if held then subtract_count facts.real_other released else facts.real_other
        and touched =
          if is_formal formals key then Guards.add key facts.touched else facts.touched
        in
        (* a result about a destroyed guard is harmless: the guard is no longer counted, so a test of
           the result counts as frontier's does; results are used up when tested *)
        ignore destroyed ;
        let facts' =
          with_counts facts ~real ~real_other ~counted:(Counted.remove key facts.counted) ~touched
        in
        if phys_equal facts' facts then astate else NonBottom facts'
    | _ ->
        astate


  (** a callee that nothing is known about may do anything with the guards passed to it *)
  let rec forget_actuals formals (facts : Facts.t) = function
    | [] ->
        facts
    | actual :: actuals ->
        let facts =
          match guard_key actual with Some key -> forget formals key facts | None -> facts
        in
        forget_actuals formals facts actuals


  (* a formal guard handed on is touched whatever is known so far: it may be queried later *)
  let unknown_callee formals actuals astate =
    match astate with
    | NonBottom facts ->
        let facts' = forget_actuals formals facts actuals in
        if phys_equal facts' facts then astate else NonBottom facts'
    | Bottom ->
        astate


  let holds_none = function
    | NonBottom {Facts.real; doubled} ->
        doubled && Int.equal real 0
    | Bottom ->
        false


  (** a lock was counted twice on some path *)
  let doubled = function NonBottom {Facts.doubled} -> doubled | Bottom -> false

  (** what callers need: the formal guards that were queried and otherwise left alone, and the real
      locks held on return when the count says otherwise *)
  let export formals ~exportable ~held = function
    | NonBottom {Facts.queried; touched; real; real_other; doubled} ->
        let observed =
          Guards.fold
            (fun (guard : AccessExpression.t) acc ->
              match guard with
              | Base base when not (Guards.mem guard touched) ->
                  Option.value_map (FormalMap.get_formal_index base formals) ~default:acc
                    ~f:(fun index -> if exportable index then index :: acc else acc )
              | _ ->
                  acc )
            queried []
        in
        if List.is_empty observed && not (doubled && real < held) then None
        else Some (observed, real, real_other, doubled)
    | Bottom ->
        None


  (** A call. A guard passed to it keeps its proof only if the callee provably leaves it alone: it
      is the receiver of a const member, or the callee's export names it as only queried. The
      callee's queries of a guard whose lock the caller counted count that lock twice. *)
  let integrate_callee formals actuals ~callee_held ~preserves_receiver export astate =
    match astate with
    | Bottom ->
        astate
    | NonBottom (facts : Facts.t) ->
        let facts' =
          if
            Option.is_none export && Counted.is_empty facts.counted && Guards.is_empty facts.queried
          then add_real facts ~real:callee_held ~real_other:callee_held
          else
            let observed, (real, real_other, doubled) =
              match export with
              | Some (observed, real, real_other, doubled) ->
                  (observed, (real, real_other, doubled))
              | None ->
                  ([], (callee_held, callee_held, false))
            in
            let facts, observed_counted, observed_uncounted =
              List.foldi actuals ~init:(facts, true, true)
                ~f:(fun index ((facts : Facts.t), observed_counted, observed_uncounted) actual ->
                  match guard_key actual with
                  | Some key when List.mem observed index ~equal:Int.equal ->
                      if Counted.mem key facts.counted then
                        ({facts with doubled= true}, observed_counted, observed_uncounted)
                      else
                        let queried =
                          if is_formal formals key then Guards.add key facts.queried
                          else facts.queried
                        in
                        ({facts with queried}, false, observed_uncounted && is_formal formals key)
                  | Some _ when Int.equal index 0 && preserves_receiver ->
                      (facts, observed_counted, observed_uncounted)
                  | Some key when Counted.mem key facts.counted || is_formal formals key ->
                      (forget formals key facts, observed_counted, observed_uncounted)
                  | _ ->
                      (facts, observed_counted, observed_uncounted) )
            in
            let real_delta = if observed_counted then real_other else real in
            let other_delta = if observed_counted || observed_uncounted then real_other else real in
            add_real
              {facts with doubled= facts.doubled || doubled}
              ~real:real_delta ~real_other:other_delta
        in
        if phys_equal facts' facts then astate else NonBottom facts'
end

(** The callees this procedure calls while the lock count is positive only because of stale queries.
    Such a call site does not hold the lock that a protected callee's credit needs. *)
module UnheldCalls = AbstractDomain.FiniteSet (CallSite)

(** The calls made while the lock count is positive after a lock was counted twice, each with
    whether no lock was really held on every visit to it. A loop revisits a call with what later
    iterations hold, so a first pass that holds nothing only because it has not seen them yet does
    not decide. *)
module CallVisits = AbstractDomain.Map (CallSite) (AbstractDomain.BooleanAnd)

(** what callers need of a procedure's queries: the formals whose queries its lock count holds on
    return, and the calls it made holding only stale counts *)
type observer_summary =
  { queried: (int list * int * int * bool) option
        (** formals a successful query observed, real locks held on return, the same leaving out
            locks represented only by queries of formals, and whether a lock was counted twice *)
  ; unheld_calls: UnheldCalls.t }
[@@deriving compare, equal]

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
  ; observations: Observations.t
  ; call_visits: CallVisits.t }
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
  { threads
  ; locks
  ; never_returns
  ; accesses
  ; ownership
  ; attribute_map
  ; return_alias
  ; touches_locks
  ; uses_locks
  ; observations= Observations.initial
  ; call_visits= CallVisits.empty }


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
  ; observer: observer_summary option }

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
  ; observer= None }


let pp_observer_summary fmt = function
  | None ->
      ()
  | Some {queried; unheld_calls} ->
      F.fprintf fmt "Queried: %a, UnheldCalls: %a @\n"
        (Pp.option (fun fmt (formals, real, real_other, doubled) ->
             F.fprintf fmt "formals=%a real=%d real_other=%d%s" (Pp.seq ~sep:"," Int.pp) formals
               real real_other
               (if doubled then " doubled" else "") ) )
        queried UnheldCalls.pp unheld_calls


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
    ; observer } =
  F.fprintf fmt
    "@\n\
     Threads: %a, Locks: %a, NeverReturns: %a @\n\
     Accesses %a @\n\
     Ownership: %a @\n\
     Return Attribute: %a @\n\
     Return Alias: %a @\n\
     Attributes: %a @\n\
     TouchesLocks: %a, UsesLocks: %a @\n\
     %a"
    ThreadsDomain.pp threads LockDomain.pp locks NeverReturns.pp never_returns AccessDomain.pp
    accesses OwnershipAbstractValue.pp return_ownership Attribute.pp return_attribute
    (Pp.option AccessExpression.pp) return_alias AttributeMapDomain.pp attributes TouchesLocks.pp
    touches_locks UsesLocks.pp uses_locks pp_observer_summary observer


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
    ; observations
    ; call_visits } =
  F.fprintf fmt
    "Threads: %a, Locks: %a, NeverReturns: %a @\n\
     Accesses %a @\n\
     Ownership: %a @\n\
     Attributes: %a @\n\
     Return Alias: %a @\n\
     TouchesLocks: %a, UsesLocks: %a @\n\
     Observations: %a, UnheldCalls: %a @\n"
    ThreadsDomain.pp threads LockDomain.pp locks NeverReturns.pp never_returns AccessDomain.pp
    accesses OwnershipDomain.pp ownership AttributeMapDomain.pp attribute_map ReturnAliasDomain.pp
    return_alias TouchesLocks.pp touches_locks UsesLocks.pp uses_locks Observations.pp observations
    CallVisits.pp call_visits


let add_unannotated_call_access formals pname actuals loc (astate : t) =
  apply_to_first_actual actuals astate ~f:(fun receiver ->
      let ownership = OwnershipDomain.get_owned receiver astate.ownership in
      let access_opt =
        AccessSnapshot.make_unannotated_call_access formals receiver pname astate.locks
          astate.threads ownership loc
      in
      {astate with accesses= AccessDomain.add_opt access_opt astate.accesses} )


let astate_to_summary ?(exportable = fun _ -> true) proc_desc formals
    { threads
    ; locks
    ; never_returns
    ; accesses
    ; ownership
    ; attribute_map
    ; return_alias
    ; touches_locks
    ; uses_locks
    ; observations
    ; call_visits } =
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
  let observer =
    let queried =
      Observations.export formals ~exportable ~held:(LockDomain.held_count locks) observations
    in
    let unheld_calls =
      CallVisits.fold
        (fun site unheld acc -> if unheld then UnheldCalls.add site acc else acc)
        call_visits UnheldCalls.empty
    in
    if Option.is_none queried && UnheldCalls.is_empty unheld_calls then None
    else Some {queried; unheld_calls}
  in
  if Procname.is_destructor proc_name then
    (* destructors seldom run concurrently with other methods, so only keep the effect on locks, e.g.
       a RAII guard releasing its lock. [touches_locks] has to survive with it: a hand-written RAII
       type whose destructor unlocks is exactly the case where the effect is real and the procedure
       that scoped it must not be treated as lock-free. Positive lock-use evidence must also survive
       so that the caller retains the concurrent context established by that operation. *)
    {empty_summary with locks; touches_locks; uses_locks}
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
    ; observer }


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
  ; observations= Observations.bottom
  ; call_visits= CallVisits.empty }


let integrate_summary formals ~callee_proc_attrs ~callee_guard_evidence ~callee_critical_helper
    summary ret_access_exp callee_pname actuals loc astate =
  let {threads; locks; never_returns; return_ownership; return_attribute} = summary in
  if never_returns then branch_never_returns ()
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
    let observations =
      Observations.integrate_callee formals actuals
        ~callee_held:(LockDomain.held_count summary.locks)
        ~preserves_receiver:callee_proc_attrs.ProcAttributes.is_cpp_const_member_fun
        (Option.bind summary.observer ~f:(fun ({queried} : observer_summary) -> queried))
        astate.observations
    in
    { astate with
      locks
    ; never_returns
    ; threads
    ; ownership
    ; attribute_map
    ; touches_locks
    ; uses_locks
    ; observations }


let mark_touches_locks (astate : t) = {astate with touches_locks= true}

let with_observations (astate : t) observations =
  if phys_equal observations astate.observations then astate else {astate with observations}


let observe_acquire n (astate : t) =
  with_observations astate (Observations.acquire n astate.observations)


let observe_uncounted (astate : t) =
  with_observations astate (Observations.uncounted astate.observations)


let observe_guard_forget formals guard (astate : t) =
  with_observations astate (Observations.forget_guard formals guard astate.observations)


let observe_unknown_callee formals actuals (astate : t) =
  with_observations astate (Observations.unknown_callee formals actuals astate.observations)


let observe_assign ~lhs rhs (astate : t) =
  with_observations astate (Observations.assign ~lhs rhs astate.observations)


let record_call callee loc (astate : t) =
  if LockDomain.is_locked astate.locks && Observations.doubled astate.observations then
    let site = CallSite.make callee loc in
    let unheld =
      Observations.holds_none astate.observations
      && Option.value (CallVisits.find_opt site astate.call_visits) ~default:true
    in
    {astate with call_visits= CallVisits.add site unheld astate.call_visits}
  else astate


(* The lock steps below take the observations to store with them: a guard's step changes the lock
   count and the observations at once, and one record is then made instead of two. *)

let acquire_lock_observed ~observations (astate : t) =
  { astate with
    locks= LockDomain.acquire_lock astate.locks
  ; threads= ThreadsDomain.update_for_lock_use astate.threads
  ; uses_locks= true
  ; observations }


let acquire_lock (astate : t) = acquire_lock_observed ~observations:astate.observations astate

let release_lock_observed ~only_acquired ~observations (astate : t) =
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
  ; uses_locks= true
  ; observations }


let release_lock ~only_acquired (astate : t) =
  release_lock_observed ~only_acquired ~observations:astate.observations astate


let add_lock_attribute_observed attribute ret_access_exp ~observations (astate : t) =
  { astate with
    attribute_map= AttributeMapDomain.add ret_access_exp attribute astate.attribute_map
  ; threads= ThreadsDomain.update_for_lock_use astate.threads
  ; uses_locks= true
  ; observations }


let add_lock_attribute attribute ret_access_exp (astate : t) =
  add_lock_attribute_observed attribute ret_access_exp ~observations:astate.observations astate


let lock_if_true ~guard =
  add_lock_attribute (if guard then Attribute.GuardLockHeld else Attribute.LockHeld)


let lock_if_zero = add_lock_attribute Attribute.LockHeldIfZero

let guard_acquire ?forget formals guard ~acquired ~proof (astate : t) =
  let observations = Observations.count_guard formals guard ~acquired ~proof astate.observations in
  let observations =
    match forget with
    | Some from ->
        Observations.forget_guard formals from observations
    | None ->
        observations
  in
  if Int.equal acquired 1 then acquire_lock_observed ~observations astate
  else with_observations (Fn.apply_n_times ~n:acquired acquire_lock astate) observations


let guard_release ~only_acquired formals guard ~released ~destroyed (astate : t) =
  let observations =
    Observations.release_guard formals guard ~released ~destroyed astate.observations
  in
  if Int.equal released 1 then release_lock_observed ~only_acquired ~observations astate
  else
    with_observations
      (Fn.apply_n_times ~n:released (release_lock ~only_acquired) astate)
      observations


let guard_query ~result guard (astate : t) =
  add_lock_attribute_observed Attribute.GuardLockHeld result
    ~observations:(Observations.query_result ~result guard astate.observations)
    astate


let lock_on_success formals result (astate : t) =
  { astate with
    locks= LockDomain.acquire_lock astate.locks
  ; observations= Observations.succeeded formals result astate.observations }

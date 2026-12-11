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


  (** [is_released access]: [access] is to a field of the caller's formal that another thread may
      reach, so the caller's ownership of that formal no longer covers it *)
  let integrate_summary ~caller_formals ~callee_formals ~callee_uses_lock ?is_released callsite
      threads locks actuals_array actuals_ownership snapshot =
    subst_actuals_into_formals callee_formals actuals_array snapshot
    |> Option.map ~f:(fun snapshot ->
        let snapshot =
          update_callee_access ~callee_uses_lock threads locks actuals_ownership snapshot
        in
        match is_released with
        | Some is_released when is_released snapshot.elem.access ->
            map snapshot ~f:(fun elem ->
                {elem with ownership_precondition= OwnershipAbstractValue.Unowned} )
        | _ ->
            snapshot )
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

(** What a value holds of one of the procedure's formals: the formal itself, an object of class
    [cls] whose field [field] keeps it, a lambda object of class [cls] built from it as the argument
    [index] of its constructor, or, when [in_thread], a [java.lang.Thread] built to run such a
    value. A constructor keeps an argument only when it stores it into a field of the new object;
    this is how a lambda or method reference capturing [this], or an inner class instance, holds
    [this]. The field of a lambda is read from the code of its constructor only once the lambda is
    handed off. *)
module HoldFact = struct
  type via =
    | Is
    | Keeps of {cls: Typ.Name.t; field: Fieldname.t}
    | Captures of {cls: Typ.Name.t; index: int}
  [@@deriving compare, equal]

  type t = {formal: int; via: via; in_thread: bool} [@@deriving compare, equal]

  let pp_via fmt = function
    | Is ->
        F.pp_print_string fmt "itself"
    | Keeps {cls; field} ->
        F.fprintf fmt "%a.%a" Typ.Name.pp cls Fieldname.pp field
    | Captures {cls; index} ->
        F.fprintf fmt "%a(argument %d)" Typ.Name.pp cls index


  let pp fmt {formal; via; in_thread} =
    F.fprintf fmt "formal %d %a%s" formal pp_via via (if in_thread then " in a thread" else "")
end

module HoldFacts = AbstractDomain.FiniteSet (HoldFact)

(** what each local value may hold of the formals *)
module Holds = AbstractDomain.Map (AccessExpression) (HoldFacts)

(** [(i, f)]: the constructor stores its formal [i] into the field [f] of the new object on every
    path *)
module Retained = AbstractDomain.InvertedSet (struct
  type t = int * Fieldname.t [@@deriving compare]

  let pp fmt (index, field) = F.fprintf fmt "formal %d in %a" index Fieldname.pp field
end)

(** The fields of an object that another thread may read and write once the object reaches it: every
    field, or those that the code given to that thread touches. *)
module Reach = struct
  type t = Every | Touched of {reads: Fieldname.Set.t; writes: Fieldname.Set.t}

  let nothing = Touched {reads= Fieldname.Set.empty; writes= Fieldname.Set.empty}

  let leq ~lhs ~rhs =
    match (lhs, rhs) with
    | _, Every ->
        true
    | Every, Touched _ ->
        false
    | Touched lhs, Touched rhs ->
        Fieldname.Set.subset lhs.reads rhs.reads && Fieldname.Set.subset lhs.writes rhs.writes


  let join reach1 reach2 =
    match (reach1, reach2) with
    | Every, _ | _, Every ->
        Every
    | Touched reach1, Touched reach2 ->
        Touched
          { reads= Fieldname.Set.union reach1.reads reach2.reads
          ; writes= Fieldname.Set.union reach1.writes reach2.writes }


  let widen ~prev ~next ~num_iters:_ = join prev next

  let pp fmt = function
    | Every ->
        F.pp_print_string fmt "every field"
    | Touched {reads; writes} ->
        F.fprintf fmt "reads %a, writes %a" Fieldname.Set.pp reads Fieldname.Set.pp writes


  let add ~is_write field = function
    | Every ->
        Every
    | Touched {reads; writes} when is_write ->
        Touched {reads; writes= Fieldname.Set.add field writes}
    | Touched {reads; writes} ->
        Touched {reads= Fieldname.Set.add field reads; writes}


  (** whether an access to [field] conflicts with what the other thread may do *)
  let conflicts ~is_write field = function
    | Every ->
        true
    | Touched {reads; writes} ->
        Fieldname.Set.mem field writes || (is_write && Fieldname.Set.mem field reads)
end

module FormalIndex = struct
  type t = int [@@deriving compare]

  let pp = F.pp_print_int
end

(** for each formal, by index, the fields that other threads may reach *)
module Released = AbstractDomain.Map (FormalIndex) (Reach)

module NodeId = struct
  type t = Procdesc.Node.id [@@deriving compare, equal]

  let pp = Procdesc.Node.pp_id
end

module NodeIds = AbstractDomain.FiniteSet (NodeId)

(** A hand-off that the procedure can still wait for, through the handle that the dispatch at the
    node returned or started; one that happened only if the boolean that the [offer] at the node
    returned is true; or one that the procedure cannot wait for. *)
module HandOff = struct
  type t = Joinable of NodeId.t | Offered of NodeId.t | Unjoinable [@@deriving compare]

  let pp fmt = function
    | Joinable node ->
        F.fprintf fmt "joinable from %a" NodeId.pp node
    | Offered node ->
        F.fprintf fmt "offered at %a" NodeId.pp node
    | Unjoinable ->
        F.pp_print_string fmt "unjoinable"
end

(** what each hand-off not waited for yet released of the formals *)
module HandOffs = AbstractDomain.Map (HandOff) (Released)

(** what a local holds: the handle or result of the dispatch at a node, or a formal *)
module Handle = struct
  type t = Dispatch of NodeId.t | Formal of int [@@deriving compare, equal]

  let pp fmt = function
    | Dispatch node ->
        F.fprintf fmt "dispatch at %a" NodeId.pp node
    | Formal index ->
        F.fprintf fmt "formal %d" index
end

module HandleSet = AbstractDomain.FiniteSet (Handle)

(** the handles that each local holds on every path to here; a local bound on only some paths is not
    bound *)
module Handles = AbstractDomain.InvertedMap (AccessExpression) (HandleSet)

module Classes = AbstractDomain.FiniteSet (Typ.Name)

(** how a thread, executor or queue was built: the nodes that built it and their classes *)
module Proof = struct
  type t = {sites: NodeIds.t; classes: Classes.t} [@@deriving abstract_domain]

  let pp fmt {sites; classes} = F.fprintf fmt "%a by %a" Classes.pp classes NodeIds.pp sites
end

(** how each local, or tracked field of [this], was built, on every path to here *)
module Allocated = AbstractDomain.InvertedMap (AccessExpression) (Proof)

module FormalIndices = AbstractDomain.FiniteSet (FormalIndex)

(** The formals, threads or tasks, that the procedure has waited for on every path to here; bottom
    on a path that throws, as a caller continues only after a normal return. *)
module CompletedSet = AbstractDomain.InvertedSet (FormalIndex)

module Completed = AbstractDomain.BottomLifted (CompletedSet)

(** What an exception thrown by the calls of the current node undoes for the handler that catches
    it: the hand-offs that those calls ended on their normal return, or that a callee's join ended
    and that still run when it throws, and the formals that they completed. *)
module Resumed = struct
  type t = {hand_offs: HandOffs.t; incomplete: FormalIndices.t} [@@deriving abstract_domain]

  let empty = {hand_offs= HandOffs.empty; incomplete= FormalIndices.empty}

  let is_empty {hand_offs; incomplete} =
    HandOffs.is_empty hand_offs && FormalIndices.is_empty incomplete


  let pp fmt {hand_offs; incomplete} =
    F.fprintf fmt "hand-offs %a, incomplete %a" HandOffs.pp hand_offs FormalIndices.pp incomplete
end

(** The state of hand-offs to other threads, empty unless the procedure is in Java. [released] is
    what all the hand-offs in [hand_offs] release together. *)
module HandOffState = struct
  module Fields = struct
    type t =
      { holds: Holds.t
      ; retained: Retained.t
      ; hand_offs: HandOffs.t
      ; released: Released.t
      ; handles: Handles.t
      ; joined: Released.t
      ; allocated: Allocated.t
      ; completed: Completed.t
      ; on_exception: Resumed.t
      ; needs_handlers: AbstractDomain.BooleanOr.t }
    [@@deriving abstract_domain]
  end

  include Fields

  let leq ~lhs ~rhs = phys_equal lhs rhs || leq ~lhs ~rhs

  let same_fields s1 s2 =
    phys_equal s1.holds s2.holds
    && phys_equal s1.retained s2.retained
    && phys_equal s1.hand_offs s2.hand_offs
    && phys_equal s1.released s2.released
    && phys_equal s1.handles s2.handles && phys_equal s1.joined s2.joined
    && phys_equal s1.allocated s2.allocated
    && phys_equal s1.completed s2.completed
    && phys_equal s1.on_exception s2.on_exception
    && Bool.equal s1.needs_handlers s2.needs_handlers


  (* a result made of the parts of an argument is that argument, so that later joins and checks
     of the fixpoint can stop at physical equality *)
  let either lhs rhs result =
    if same_fields result lhs then lhs else if same_fields result rhs then rhs else result


  let join lhs rhs = if phys_equal lhs rhs then lhs else either lhs rhs (join lhs rhs)

  let widen ~prev ~next ~num_iters =
    if phys_equal prev next then prev else either prev next (widen ~prev ~next ~num_iters)


  let initial =
    { holds= Holds.empty
    ; retained= Retained.empty
    ; hand_offs= HandOffs.empty
    ; released= Released.empty
    ; handles= Handles.empty
    ; joined= Released.empty
    ; allocated= Allocated.empty
    ; completed= NonBottom CompletedSet.empty
    ; on_exception= Resumed.empty
    ; needs_handlers= false }


  let pp fmt
      { holds
      ; retained
      ; hand_offs
      ; released= _
      ; handles
      ; joined
      ; allocated
      ; completed
      ; on_exception
      ; needs_handlers } =
    F.fprintf fmt
      "Holds: %a, Retained: %a, HandOffs: %a, Handles: %a, Joined: %a, Allocated: %a, Completed: \
       %a, OnException: %a, NeedsHandlers: %b"
      Holds.pp holds Retained.pp retained HandOffs.pp hand_offs Handles.pp handles Released.pp
      joined Allocated.pp allocated Completed.pp completed Resumed.pp on_exception needs_handlers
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
  ; hand_off_state: HandOffState.t }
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
  let hand_off_state = HandOffState.initial in
  { threads
  ; locks
  ; never_returns
  ; accesses
  ; ownership
  ; attribute_map
  ; return_alias
  ; touches_locks
  ; uses_locks
  ; hand_off_state }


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
  ; retains: (int * Fieldname.t) list
  ; returns: HoldFact.t list
  ; released: (int * Reach.t) list
  ; released_if_thrown: (int * Reach.t) list
  ; returns_hand_off: (int * Reach.t) list
  ; returns_classes: Typ.Name.t list
  ; completes: int list }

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
  ; retains= []
  ; returns= []
  ; released= []
  ; released_if_thrown= []
  ; returns_hand_off= []
  ; returns_classes= []
  ; completes= [] }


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
    ; retains
    ; returns
    ; released
    ; released_if_thrown
    ; returns_hand_off
    ; returns_classes
    ; completes } =
  let pp_retained fmt (index, field) = F.fprintf fmt "formal %d in %a" index Fieldname.pp field in
  let pp_released fmt (index, reach) = F.fprintf fmt "formal %d: %a" index Reach.pp reach in
  F.fprintf fmt
    "@\n\
     Threads: %a, Locks: %a, NeverReturns: %a @\n\
     Accesses %a @\n\
     Ownership: %a @\n\
     Return Attribute: %a @\n\
     Return Alias: %a @\n\
     Attributes: %a @\n\
     TouchesLocks: %a, UsesLocks: %a @\n\
     Retains: %a, Returns: %a, Released: %a, If thrown: %a @\n\
     Returns hand-off: %a, Returns classes: %a, Completes: %a @\n"
    ThreadsDomain.pp threads LockDomain.pp locks NeverReturns.pp never_returns AccessDomain.pp
    accesses OwnershipAbstractValue.pp return_ownership Attribute.pp return_attribute
    (Pp.option AccessExpression.pp) return_alias AttributeMapDomain.pp attributes TouchesLocks.pp
    touches_locks UsesLocks.pp uses_locks (Pp.seq pp_retained) retains (Pp.seq HoldFact.pp) returns
    (Pp.seq pp_released) released (Pp.seq pp_released) released_if_thrown (Pp.seq pp_released)
    returns_hand_off (Pp.seq Typ.Name.pp) returns_classes (Pp.seq F.pp_print_int) completes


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
    ; hand_off_state } =
  F.fprintf fmt
    "Threads: %a, Locks: %a, NeverReturns: %a @\n\
     Accesses %a @\n\
     Ownership: %a @\n\
     Attributes: %a @\n\
     Return Alias: %a @\n\
     TouchesLocks: %a, UsesLocks: %a @\n\
     %a @\n"
    ThreadsDomain.pp threads LockDomain.pp locks NeverReturns.pp never_returns AccessDomain.pp
    accesses OwnershipDomain.pp ownership AttributeMapDomain.pp attribute_map ReturnAliasDomain.pp
    return_alias TouchesLocks.pp touches_locks UsesLocks.pp uses_locks HandOffState.pp
    hand_off_state


(** per formal, what the hand-offs not waited for yet released to other threads *)
let released_formals hand_offs =
  HandOffs.fold (fun _ released acc -> Released.join released acc) hand_offs Released.empty


(* A local is known by its variable alone: the Java frontend may load a temporary with another type
   than the one it was stored with. *)
let local_key (access_exp : AccessExpression.t) =
  match access_exp with
  | Base (var, _) ->
      Some (AccessExpression.base (var, StdTyp.void))
  | _ ->
      None


let add_released key released hand_offs =
  if Released.is_empty released then hand_offs
  else
    HandOffs.update key
      (function None -> Some released | Some prev -> Some (Released.join prev released))
      hand_offs


let with_hand_offs (state : HandOffState.t) hand_offs =
  if phys_equal hand_offs state.hand_offs then state
  else {state with hand_offs; released= released_formals hand_offs}


let remove_formals formals (completed : Completed.t) : Completed.t =
  match completed with
  | NonBottom completed when not (FormalIndices.is_empty formals) ->
      NonBottom
        (CompletedSet.filter (fun formal -> not (FormalIndices.mem formal formals)) completed)
  | _ ->
      completed


(* what an exception from the calls of a node undoes, in the handler that catches it *)
let resume {Resumed.hand_offs; incomplete} (state : HandOffState.t) =
  let state = with_hand_offs state (HandOffs.join hand_offs state.hand_offs) in
  {state with completed= remove_formals incomplete state.completed}


let rec first_field : _ MemoryAccess.t list -> Fieldname.t option = function
  | FieldAccess field :: _ ->
      Some field
  | (Dereference | TakeAddress) :: accesses ->
      first_field accesses
  | ArrayAccess _ :: _ | [] ->
      None


(** whether [access_exp] goes through a field of a formal that a thread given the formal may also
    access, in a way that conflicts with this access *)
let is_released formals (astate : t) ~is_write (access_exp : AccessExpression.t) =
  let released = astate.hand_off_state.released in
  (not (Released.is_empty released))
  &&
  let _, accesses = AccessExpression.to_accesses access_exp in
  match
    (FormalMap.get_formal_index (AccessExpression.get_base access_exp) formals, first_field accesses)
  with
  | Some index, Some field ->
      Released.find_opt index released |> Option.exists ~f:(Reach.conflicts ~is_write field)
  | _ ->
      false


let add_unannotated_call_access formals pname actuals loc (astate : t) =
  apply_to_first_actual actuals astate ~f:(fun receiver ->
      let ownership = OwnershipDomain.get_owned receiver astate.ownership in
      let access_opt =
        AccessSnapshot.make_unannotated_call_access formals receiver pname astate.locks
          astate.threads ownership loc
      in
      {astate with accesses= AccessDomain.add_opt access_opt astate.accesses} )


let astate_to_summary ?(initial = HandOffState.initial) proc_desc formals
    { threads
    ; locks
    ; never_returns
    ; accesses
    ; ownership
    ; attribute_map
    ; return_alias
    ; touches_locks
    ; uses_locks
    ; hand_off_state= {holds; retained; hand_offs; handles; joined; allocated; completed} } =
  let proc_name = Procdesc.get_proc_name proc_desc in
  let return_var_exp =
    AccessExpression.base
      (Var.of_pvar (Pvar.get_ret_pvar proc_name), Procdesc.get_ret_type proc_desc)
  in
  let retains =
    if Procname.is_constructor proc_name && not (phys_equal retained initial.HandOffState.retained)
    then Retained.elements retained
    else []
  in
  let returns =
    if phys_equal holds initial.HandOffState.holds then []
    else
      (* the return variable may be assigned with another type than the declared one, e.g. from a
       temporary of the Java frontend *)
      let return_var = fst (AccessExpression.get_base return_var_exp) in
      Holds.fold
        (fun access_exp facts returns ->
          match (access_exp : AccessExpression.t) with
          | Base (var, _) when Var.equal var return_var ->
              HoldFacts.union facts returns
          | _ ->
              returns )
        holds HoldFacts.empty
      |> HoldFacts.elements
  in
  let return_key =
    AccessExpression.base (fst (AccessExpression.get_base return_var_exp), StdTyp.void)
  in
  (* the hand-off whose handle is returned on every path *)
  let returned =
    match
      if phys_equal handles initial.HandOffState.handles then None
      else Option.map (Handles.find_opt return_key handles) ~f:HandleSet.is_singleton_or_more
    with
    | Some (Singleton (Dispatch node)) ->
        HandOffs.find_opt (Joinable node) hand_offs
        |> Option.map ~f:(fun released -> (released, HandOffs.remove (Joinable node) hand_offs))
    | _ ->
        None
  in
  let returns_hand_off, hand_offs =
    match returned with
    | Some (released, hand_offs) ->
        (Released.bindings released, hand_offs)
    | None ->
        ([], hand_offs)
  in
  let released = Released.bindings (released_formals hand_offs) in
  let released_if_thrown = Released.bindings joined in
  let returns_classes =
    Allocated.find_opt return_key allocated
    |> Option.value_map ~default:[] ~f:(fun {Proof.classes} -> Classes.elements classes)
  in
  let completes =
    match completed with Bottom -> [] | NonBottom completed -> CompletedSet.elements completed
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
    ; retains
    ; returns
    ; released
    ; released_if_thrown
    ; returns_hand_off
    ; returns_classes
    ; completes }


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
          let pre =
            if is_released formals astate ~is_write prefix_path' then OwnershipAbstractValue.Unowned
            else OwnershipDomain.get_owned prefix_path astate.ownership
          in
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
      let ownership_pre =
        if is_released formals astate ~is_write receiver_expr then OwnershipAbstractValue.Unowned
        else OwnershipDomain.get_owned receiver_expr astate.ownership
      in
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
  let is_released =
    if Released.is_empty caller_astate.hand_off_state.released then None
    else
      Some
        (fun access ->
          is_released caller_formals caller_astate ~is_write:(Access.is_write access)
            (Access.get_access_exp access) )
  in
  let process (snapshot : AccessSnapshot.t) acc =
    let callee_uses_lock =
      callee_guard_evidence
      || callee_critical_helper
         && LockDomain.is_locked snapshot.elem.lock
         && ThreadsDomain.is_any snapshot.elem.thread
    in
    AccessSnapshot.integrate_summary ~caller_formals ~callee_formals ~callee_uses_lock ?is_released
      callsite caller_astate.threads caller_astate.locks actuals_array actuals_ownership snapshot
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
  ; hand_off_state=
      { HandOffState.initial with
        retained=
          (* no identity element for an inverted set either *)
          Retained.empty
      ; completed= Bottom } }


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
    {astate with locks; never_returns; threads; ownership; attribute_map; touches_locks; uses_locks}


let mark_touches_locks (astate : t) = {astate with touches_locks= true}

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

let rec facts_of holds (exp : HilExp.t) =
  match exp with
  | AccessExpression access_exp ->
      local_key access_exp
      |> Option.bind ~f:(fun key -> Holds.find_opt key holds)
      |> Option.value ~default:HoldFacts.empty
  | Cast (_, exp) | Exception exp ->
      facts_of holds exp
  | _ ->
      HoldFacts.empty


(* The key of a value whose construction the analysis follows: a local, or a field of [this] that
   [tracked_field] admits. *)
let allocation_key ~tracked_field (access_exp : AccessExpression.t) =
  match access_exp with
  | FieldOffset ((Base (var, _) | Dereference (Base (var, _))), field)
    when Var.is_this var && tracked_field field ->
      Some (AccessExpression.field_offset (AccessExpression.base (var, StdTyp.void)) field)
  | _ ->
      local_key access_exp


let update_state (astate : t) ~f =
  let state = f astate.hand_off_state in
  if phys_equal state astate.hand_off_state then astate else {astate with hand_off_state= state}


let has_hand_offs (astate : t) = not (HandOffs.is_empty astate.hand_off_state.hand_offs)

let holds_handle (astate : t) access_exp =
  local_key access_exp
  |> Option.exists ~f:(fun key -> Handles.mem key astate.hand_off_state.handles)


(* A local becomes the handles that the assigned value is, on every path, and the overwritten value's
   are dropped. With [~full], a local also takes what the value holds of the formals, and a local or a
   tracked field of [this] takes the proof of how the value was built. *)
let assign ~full ~tracked_field lhs_access_exp (rhs_exp : HilExp.t) (astate : t) =
  update_state astate ~f:(fun (state : HandOffState.t) ->
      let rhs_key =
        match rhs_exp with AccessExpression rhs_access_exp -> local_key rhs_access_exp | _ -> None
      in
      match local_key lhs_access_exp with
      | Some lhs_key when Option.exists rhs_key ~f:(AccessExpression.equal lhs_key) ->
          state
      | lhs_key -> (
          let state =
            match lhs_key with
            | None ->
                state
            | Some lhs_key ->
                let handles =
                  match
                    Option.bind rhs_key ~f:(fun rhs_key -> Handles.find_opt rhs_key state.handles)
                  with
                  | Some handles ->
                      Handles.add lhs_key handles state.handles
                  | None when Handles.mem lhs_key state.handles ->
                      Handles.remove lhs_key state.handles
                  | None ->
                      state.handles
                in
                let holds =
                  if not full then state.holds
                  else
                    let facts = facts_of state.holds rhs_exp in
                    if not (HoldFacts.is_empty facts) then Holds.add lhs_key facts state.holds
                    else if Holds.mem lhs_key state.holds then Holds.remove lhs_key state.holds
                    else state.holds
                in
                if phys_equal handles state.handles && phys_equal holds state.holds then state
                else {state with handles; holds}
          in
          if not full then state
          else
            match allocation_key ~tracked_field lhs_access_exp with
            | None ->
                state
            | Some lhs_key ->
                let proof =
                  match rhs_exp with
                  | AccessExpression rhs_access_exp ->
                      allocation_key ~tracked_field rhs_access_exp
                      |> Option.bind ~f:(fun rhs_key -> Allocated.find_opt rhs_key state.allocated)
                  | _ ->
                      None
                in
                let allocated =
                  match proof with
                  | Some proof ->
                      Allocated.add lhs_key proof state.allocated
                  | None when Allocated.mem lhs_key state.allocated ->
                      Allocated.remove lhs_key state.allocated
                  | None ->
                      state.allocated
                in
                if phys_equal allocated state.allocated then state else {state with allocated} ) )


let add_holds access_exp facts (astate : t) =
  match local_key access_exp with
  | Some key when not (HoldFacts.is_empty facts) ->
      update_state astate ~f:(fun state ->
          let holds =
            Holds.update key
              (function None -> Some facts | Some prev -> Some (HoldFacts.union prev facts))
              state.holds
          in
          {state with holds} )
  | _ ->
      astate


let retain index field (astate : t) =
  update_state astate ~f:(fun state ->
      let retained = Retained.add (index, field) state.retained in
      if phys_equal retained state.retained then state else {state with retained} )


let hand_off_unjoinable released (astate : t) =
  if Released.is_empty released then astate
  else
    update_state astate ~f:(fun state ->
        with_hand_offs state (add_released Unjoinable released state.hand_offs) )


(* A hand-off keyed by the dispatch at [node], whose [handle] the local is: an earlier hand-off of
   the same dispatch, from an earlier iteration, can no longer be told apart. *)
let hand_off_keyed (key : HandOff.t) ~node ~handle released (astate : t) =
  if Released.is_empty released then astate
  else
    update_state astate ~f:(fun state ->
        let hand_offs =
          match HandOffs.find_opt key state.hand_offs with
          | Some earlier ->
              add_released Unjoinable earlier (HandOffs.remove key state.hand_offs)
          | None ->
              state.hand_offs
        in
        let state = with_hand_offs state (add_released key released hand_offs) in
        match local_key handle with
        | Some handle ->
            { state with
              handles= Handles.add handle (HandleSet.singleton (Dispatch node)) state.handles }
        | None ->
            state )


let hand_off_joinable ~node ~handle released astate =
  hand_off_keyed (Joinable node) ~node ~handle released astate


let hand_off_offered ~node ~result released astate =
  hand_off_keyed (Offered node) ~node ~handle:result released astate


(* the handle that [access_exp] is on every path *)
let handle_of (astate : t) access_exp =
  local_key access_exp
  |> Option.bind ~f:(fun key -> Handles.find_opt key astate.hand_off_state.handles)
  |> Option.bind ~f:(fun handles ->
      match HandleSet.is_singleton_or_more handles with
      | Singleton handle ->
          Some handle
      | _ ->
          None )


let complete handle (astate : t) =
  let state = astate.hand_off_state in
  match handle_of astate handle with
  | Some (Dispatch node) -> (
    match HandOffs.find_opt (Joinable node) state.hand_offs with
    | Some released ->
        let state = with_hand_offs state (HandOffs.remove (Joinable node) state.hand_offs) in
        let state = {state with joined= Released.join released state.joined} in
        ( {Resumed.empty with hand_offs= HandOffs.singleton (Joinable node) released}
        , {astate with hand_off_state= state} )
    | None ->
        (Resumed.empty, astate) )
  | Some (Formal index) -> (
    match state.completed with
    | NonBottom completed ->
        let completed = AbstractDomain.Types.NonBottom (CompletedSet.add index completed) in
        ( {Resumed.empty with incomplete= FormalIndices.singleton index}
        , {astate with hand_off_state= {state with completed}} )
    | Bottom ->
        (Resumed.empty, astate) )
  | None ->
      (Resumed.empty, astate)


let add_joined released (astate : t) =
  if Released.is_empty released then astate
  else
    update_state astate ~f:(fun state -> {state with joined= Released.join released state.joined})


let add_on_exception resumed (astate : t) =
  if Resumed.is_empty resumed then astate
  else
    update_state astate ~f:(fun state ->
        {state with on_exception= Resumed.join resumed state.on_exception; needs_handlers= true} )


let enter_node ~handler (astate : t) =
  let state = astate.hand_off_state in
  if Resumed.is_empty state.on_exception then astate
  else
    let state = if handler then resume state.on_exception state else state in
    {astate with hand_off_state= {state with on_exception= Resumed.empty}}


let needs_handlers (astate : t) = astate.hand_off_state.needs_handlers

let resolve_offer result ~accepted (astate : t) =
  match if has_hand_offs astate then handle_of astate result else None with
  | Some (Dispatch node) -> (
      let state = astate.hand_off_state in
      let offered = HandOff.Offered node in
      match HandOffs.find_opt offered state.hand_offs with
      | Some released ->
          let hand_offs = HandOffs.remove offered state.hand_offs in
          let hand_offs =
            if accepted then add_released Unjoinable released hand_offs else hand_offs
          in
          {astate with hand_off_state= with_hand_offs state hand_offs}
      | None ->
          astate )
  | _ ->
      astate


let throws (astate : t) =
  update_state astate ~f:(fun state ->
      match state.completed with Bottom -> state | NonBottom _ -> {state with completed= Bottom} )


let allocate ~tracked_field ~node access_exp cls (astate : t) =
  match allocation_key ~tracked_field access_exp with
  | Some key ->
      update_state astate ~f:(fun state ->
          let proof = {Proof.sites= NodeIds.singleton node; classes= Classes.singleton cls} in
          {state with allocated= Allocated.add key proof state.allocated} )
  | None ->
      astate


let allocated_classes ~tracked_field (astate : t) (exp : HilExp.t) =
  match exp with
  | AccessExpression access_exp ->
      allocation_key ~tracked_field access_exp
      |> Option.bind ~f:(fun key -> Allocated.find_opt key astate.hand_off_state.allocated)
      |> Option.map ~f:(fun {Proof.classes} -> Classes.elements classes)
  | _ ->
      None


(* What the value was built as is no longer known, through any local or field built by the same
   nodes. *)
let forget_allocation ~tracked_field (exp : HilExp.t) (astate : t) =
  let state = astate.hand_off_state in
  match exp with
  | AccessExpression access_exp when not (Allocated.is_empty state.allocated) -> (
    match
      allocation_key ~tracked_field access_exp
      |> Option.bind ~f:(fun key -> Allocated.find_opt key state.allocated)
    with
    | Some {Proof.sites} ->
        let allocated =
          Allocated.filter
            (fun _ (proof : Proof.t) -> NodeIds.is_empty (NodeIds.inter sites proof.sites))
            state.allocated
        in
        {astate with hand_off_state= {state with allocated}}
    | None ->
        astate )
  | _ ->
      astate

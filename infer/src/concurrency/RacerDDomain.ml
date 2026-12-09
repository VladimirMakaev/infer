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


(** The pointer a closure of the given lambda holds to the object the lambda captured as [this]. The
    frontend gives that captured variable the name of the call operator's receiver, the closure, so
    in the lambda's body an access through the captured object is rooted at the receiver; at a call
    it is put on this field of the closure argument instead (see [subst_actuals_into_formals]). *)
let captured_this_field_name = "__infer_racerd_lambda_this"

let captured_this_field lambda_class = Fieldname.make lambda_class captured_this_field_name

let is_lambda_class class_name =
  match QualifiedCppName.extract_last (Typ.Name.unqualified_name class_name) with
  | Some (name, _) ->
      Procname.is_lambda_name name
  | None ->
      false


(** Only the field made by [captured_this_field]: a source field of the same spelling, e.g. an
    Objective-C ivar, is not declared by a lambda. *)
let is_captured_this_field field =
  String.equal (Fieldname.get_field_name field) captured_this_field_name
  && is_lambda_class (Fieldname.get_class_name field)


let rec has_captured_this (exp : AccessExpression.t) =
  match exp with
  | FieldOffset (prefix, field) ->
      is_captured_this_field field || has_captured_this prefix
  | ArrayOffset (prefix, _, _) | AddressOf prefix | Dereference prefix ->
      has_captured_this prefix
  | Base _ ->
      false


(** The access as it was before captured objects were followed: each read of the captured pointer
    from a closure is replaced by the pointer to that closure, which [this] was in the lambda. *)
let without_captured_this exp =
  let base, accesses = AccessExpression.to_accesses exp in
  List.fold accesses ~init:(Some base) ~f:(fun exp_opt (access : _ MemoryAccess.t) ->
      Option.bind exp_opt ~f:(fun (exp : AccessExpression.t) ->
          match (access, exp) with
          | FieldAccess field, Dereference closure_pointer when is_captured_this_field field ->
              Some closure_pointer
          | FieldAccess field, closure when is_captured_this_field field ->
              AccessExpression.address_of closure
          | _ ->
              AccessExpression.add_access exp access ) )


(** Without the fields the source does not name: the storage of the C++ library, and the pointer to
    the object a closure captured, which reads as a field of the closure itself. *)
let without_cpp_library_storage exp =
  let base, accesses = AccessExpression.to_accesses exp in
  List.fold accesses ~init:(Some base, false)
    ~f:(fun (exp_opt, after_captured_this) (access : _ MemoryAccess.t) ->
      match access with
      | FieldAccess field when Fieldname.is_cpp_library_storage field ->
          (exp_opt, false)
      | FieldAccess field when is_captured_this_field field ->
          (exp_opt, true)
      | Dereference when after_captured_this ->
          (exp_opt, false)
      | _ ->
          (Option.bind exp_opt ~f:(fun exp -> AccessExpression.add_access exp access), false) )
  |> fst |> Option.value ~default:exp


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
      ; ownership_precondition: OwnershipAbstractValue.t
      ; resolved_capture: bool }
    [@@deriving compare]

    let pp fmt {access; thread; lock; ownership_precondition; resolved_capture} =
      F.fprintf fmt "Access: %a Thread: %a Lock: %a Pre: %a%s" Access.pp access ThreadsDomain.pp
        thread LockDomain.pp lock OwnershipAbstractValue.pp ownership_precondition
        (if resolved_capture then " ResolvedCapture" else "")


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
    make {access; lock; thread; ownership_precondition; resolved_capture= false} loc
    |> filter formals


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


  (** [captured_this] is the field of [captured_this_field] when the callee is a lambda capturing
      [this] by reference. Its receiver is then the closure, while [this] in its body is the
      captured object, so an access rooted at [this] goes on that field of the closure argument
      rather than on the closure itself. Apart from that field, the access is the one the closure
      argument would have given: the same root, ownership, locks and trace. *)
  let subst_actuals_into_formals ~captured_this callee_formals actuals_array (t : t) =
    let exp = Access.get_access_exp t.elem.access in
    let base = AccessExpression.get_base exp in
    let through_captured_this =
      Option.filter captured_this ~f:(fun _ ->
          Option.exists (Var.get_pvar (fst base)) ~f:Pvar.is_this )
    in
    match FormalMap.get_formal_index base callee_formals with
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
          let onto =
            match through_captured_this with
            | Some field ->
                AccessExpression.add_access actual MemoryAccess.Dereference
                |> Option.bind ~f:(fun closure ->
                    AccessExpression.add_access closure (MemoryAccess.FieldAccess field) )
            | None ->
                Some actual
          in
          Option.bind onto ~f:(fun onto -> AccessExpression.append ~onto exp)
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


  let integrate_summary ~caller_formals ~callee_formals ~captured_this ~resolve_captured_this
      ~callee_uses_lock callsite threads locks actuals_array actuals_ownership snapshot =
    subst_actuals_into_formals ~captured_this callee_formals actuals_array snapshot
    |> Option.map ~f:(update_callee_access ~callee_uses_lock threads locks actuals_ownership)
    |> Option.bind ~f:(fun snapshot -> with_callsite snapshot callsite |> resolve_captured_this)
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


  let is_resolved_capture {elem= {resolved_capture}} = resolved_capture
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

(** The object a closure in a local captured as [this] by reference, where every path to here
    created or copied that closure in this procedure and nothing could have replaced it since: no
    write to the local, and its address passed nowhere but to the lambda's own call operator. *)
module ClosureOrigins = struct
  module Origin = struct
    type t = Captured of {lambda: Typ.Name.t; this: Pvar.t; typ: Typ.t} | Unknown

    let equal t1 t2 =
      match (t1, t2) with
      | Captured c1, Captured c2 ->
          Typ.Name.equal c1.lambda c2.lambda && Pvar.equal c1.this c2.this
      | Unknown, Unknown ->
          true
      | _ ->
          false


    let top = Unknown

    let is_top = function Unknown -> true | Captured _ -> false

    let join t1 t2 = if equal t1 t2 then t1 else Unknown

    let leq ~lhs ~rhs = equal (join lhs rhs) rhs

    let widen ~prev ~next ~num_iters:_ = join prev next

    let pp fmt = function
      | Captured {lambda; this} ->
          F.fprintf fmt "%a captured %a" Typ.Name.pp lambda (Pvar.pp Pp.text) this
      | Unknown ->
          F.pp_print_string fmt "Unknown"
  end

  module Key = struct
    type t = Pvar.t [@@deriving compare]

    let pp = Pvar.pp Pp.text
  end

  include AbstractDomain.SafeInvertedMap (Key) (Origin)

  let find_captured closure t =
    match find_opt closure t with
    | Some (Origin.Captured {lambda; this; typ}) ->
        Some (lambda, this, typ)
    | Some Unknown | None ->
        None
end

(** The formals pointing to a closure whose closure nothing could have replaced since the procedure
    began, on every path to here: the formal was not written, its pointer was copied nowhere and
    passed to no call but as the receiver of the lambda's own call operator. *)
module IntactClosures = AbstractDomain.InvertedSet (ClosureOrigins.Key)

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
  ; closure_origins: ClosureOrigins.t
  ; intact_closures: IntactClosures.t
  ; return_alias: ReturnAliasDomain.t
  ; touches_locks: TouchesLocks.t
  ; uses_locks: UsesLocks.t }
[@@deriving abstract_domain]

let initial =
  let threads = ThreadsDomain.bottom in
  let locks = LockDomain.initial in
  let never_returns = false in
  let accesses = AccessDomain.empty in
  let ownership = OwnershipDomain.empty in
  let attribute_map = AttributeMapDomain.empty in
  let closure_origins = ClosureOrigins.empty in
  let intact_closures = IntactClosures.top in
  let return_alias = ReturnAliasDomain.bottom in
  let touches_locks = false in
  let uses_locks = false in
  { threads
  ; locks
  ; never_returns
  ; accesses
  ; ownership
  ; attribute_map
  ; closure_origins
  ; intact_closures
  ; return_alias
  ; touches_locks
  ; uses_locks }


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
  ; uses_locks: UsesLocks.t }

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
  ; uses_locks= false }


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
    ; uses_locks } =
  F.fprintf fmt
    "@\n\
     Threads: %a, Locks: %a, NeverReturns: %a @\n\
     Accesses %a @\n\
     Ownership: %a @\n\
     Return Attribute: %a @\n\
     Return Alias: %a @\n\
     Attributes: %a @\n\
     TouchesLocks: %a, UsesLocks: %a @\n"
    ThreadsDomain.pp threads LockDomain.pp locks NeverReturns.pp never_returns AccessDomain.pp
    accesses OwnershipAbstractValue.pp return_ownership Attribute.pp return_attribute
    (Pp.option AccessExpression.pp) return_alias AttributeMapDomain.pp attributes TouchesLocks.pp
    touches_locks UsesLocks.pp uses_locks


let pp fmt
    { threads
    ; locks
    ; never_returns
    ; accesses
    ; ownership
    ; attribute_map
    ; closure_origins
    ; intact_closures
    ; return_alias
    ; touches_locks
    ; uses_locks } =
  F.fprintf fmt
    "Threads: %a, Locks: %a, NeverReturns: %a @\n\
     Accesses %a @\n\
     Ownership: %a @\n\
     Attributes: %a @\n\
     Closure origins: %a @\n\
     Intact closures: %a @\n\
     Return Alias: %a @\n\
     TouchesLocks: %a, UsesLocks: %a @\n"
    ThreadsDomain.pp threads LockDomain.pp locks NeverReturns.pp never_returns AccessDomain.pp
    accesses OwnershipDomain.pp ownership AttributeMapDomain.pp attribute_map ClosureOrigins.pp
    closure_origins IntactClosures.pp intact_closures ReturnAliasDomain.pp return_alias
    TouchesLocks.pp touches_locks UsesLocks.pp uses_locks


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
    ; closure_origins= _
    ; intact_closures= _
    ; return_alias
    ; touches_locks
    ; uses_locks } =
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
    ; uses_locks }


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


(** The locals whose address the expression takes, e.g. to pass a reference or a pointer. *)
let addressed_locals (exp : HilExp.t) =
  HilExp.get_access_exprs exp
  |> List.filter_map ~f:(fun (access_exp : AccessExpression.t) ->
      match access_exp with
      | AddressOf (Base (ProgramVar pvar, _)) when Pvar.is_local pvar ->
          Some pvar
      | _ ->
          None )


let forget_closures closures astate =
  match closures with
  | [] ->
      astate
  | _ ->
      { astate with
        closure_origins=
          List.fold closures ~init:astate.closure_origins ~f:(fun origins closure ->
              ClosureOrigins.remove closure origins ) }


(** The formals of [intact_closures] whose closure something may replace once given the expression:
    those whose pointer it copies or whose closure's address it takes, and with [any_use] every one
    it names. *)
let exposed_closures ~any_use intact (exp : HilExp.t) =
  HilExp.get_access_exprs exp
  |> List.filter_map ~f:(fun (access_exp : AccessExpression.t) ->
      match AccessExpression.get_base access_exp with
      | ProgramVar formal, _ when IntactClosures.mem formal intact -> (
        match access_exp with
        | Base _ | AddressOf _ ->
            Some formal
        | FieldOffset _ | ArrayOffset _ | Dereference _ ->
            Option.some_if any_use formal )
      | _ ->
          None )


let forget_intact_closures formals astate =
  match formals with
  | [] ->
      astate
  | _ ->
      { astate with
        intact_closures=
          List.fold formals ~init:astate.intact_closures ~f:(fun intact formal ->
              IntactClosures.remove formal intact ) }


let intact_closures_on_entry proc_desc =
  let proc_name = Procdesc.get_proc_name proc_desc in
  Procdesc.get_formals proc_desc
  |> List.fold ~init:IntactClosures.empty ~f:(fun intact (name, (typ : Typ.t), _) ->
      let formal = Pvar.mk name proc_name in
      match typ.desc with
      | Tptr ({desc= Tstruct class_name}, _)
        when is_lambda_class class_name
             (* a lambda's body cannot name its own closure *)
             && not (Procname.is_cpp_lambda proc_name && Pvar.is_this formal) ->
          IntactClosures.add formal intact
      | _ ->
          intact )


(** The object [rhs] captures as [this] by reference, when it is a closure of a lambda. *)
let created_closure_origin (rhs : HilExp.t) =
  match rhs with
  | Closure (lambda_pname, environment) when Procname.is_cpp_lambda lambda_pname ->
      Option.both
        (Procname.get_class_type_name lambda_pname)
        (List.find_map environment
           ~f:(fun (((captured : Var.t), (captured_typ : Typ.t)), (value : HilExp.t)) ->
             match (captured, value) with
             | ProgramVar captured, AccessExpression (AddressOf (Base (ProgramVar this, _)))
               when Pvar.is_this captured && Pvar.equal captured this -> (
               (* captured by reference: the frontend's value is [&this], typed as a pointer to it *)
               match captured_typ.Typ.desc with
               | Tptr (typ, _) ->
                   Some (this, typ)
               | _ ->
                   None )
             | _ ->
                 None ) )
      |> Option.map ~f:(fun (lambda, (this, typ)) ->
          ClosureOrigins.Origin.Captured {lambda; this; typ} )
  | _ ->
      None


(** A local assigned a closure created here, or a copy of a local holding one, holds what that
    closure captured. Any other write to a local forgets what it held, and so does taking the
    address of a local: something may then replace the closure in it. A formal pointing to a closure
    stops being intact when it is written through or its pointer copied. *)
let assign_closure_origin (lhs : AccessExpression.t) (rhs : HilExp.t) (astate : t) =
  let astate =
    if IntactClosures.is_empty astate.intact_closures then astate
    else
      let written =
        match AccessExpression.get_base lhs with
        | ProgramVar written, _ ->
            [written]
        | LogicalVar _, _ ->
            []
      in
      forget_intact_closures
        (written @ exposed_closures ~any_use:false astate.intact_closures rhs)
        astate
  in
  let astate =
    if ClosureOrigins.is_top astate.closure_origins then astate
    else forget_closures (addressed_locals rhs) astate
  in
  match lhs with
  | Base (ProgramVar closure, _) when Pvar.is_local closure -> (
      let rec strip_casts (exp : HilExp.t) =
        match exp with Cast (_, exp) | Exception exp -> strip_casts exp | _ -> exp
      in
      let origin =
        match strip_casts rhs with
        | AccessExpression (Base (ProgramVar source, _)) ->
            ClosureOrigins.find_opt source astate.closure_origins
        | rhs ->
            created_closure_origin rhs
      in
      match origin with
      | Some origin ->
          {astate with closure_origins= ClosureOrigins.add closure origin astate.closure_origins}
      | None ->
          forget_closures [closure] astate )
  | lhs -> (
    match AccessExpression.get_base lhs with
    | ProgramVar written, _ ->
        forget_closures [written] astate
    | LogicalVar _, _ ->
        astate )


(** After a call: a local whose address the callee received, or a formal whose closure it can reach,
    may hold another closure now, except the receiver of a lambda's call operator, which cannot
    replace its own closure. *)
let call_closure_origins ?callee_pname actuals astate =
  let locals = not (ClosureOrigins.is_top astate.closure_origins) in
  let formals = not (IntactClosures.is_empty astate.intact_closures) in
  if not (locals || formals) then astate
  else
    let lambda_call = Option.exists callee_pname ~f:Procname.is_cpp_lambda in
    List.foldi actuals ~init:astate ~f:(fun index astate actual ->
        if Int.equal index 0 && lambda_call then astate
        else
          let astate =
            if locals then forget_closures (addressed_locals actual) astate else astate
          in
          if formals then
            forget_intact_closures
              (exposed_closures ~any_use:true astate.intact_closures actual)
              astate
          else astate )


(** Put an access made through the [this] captured by a closure in a local of [closure_origins] on
    the variable that closure captured, with this procedure's ownership of the object: the access is
    then exactly as if made here, and is marked as resolved so. *)
let resolve_lambda_captured_this closure_origins ownership (snapshot : AccessSnapshot.t) =
  let rec resolve (exp : AccessExpression.t) =
    match exp with
    | FieldOffset (Base (ProgramVar closure, _), field) when is_captured_this_field field ->
        ClosureOrigins.find_captured closure closure_origins
        |> Option.bind ~f:(fun (lambda, var, typ) ->
            Option.some_if
              (Typ.Name.equal lambda (Fieldname.get_class_name field))
              (AccessExpression.base (Var.of_pvar var, typ)) )
    | FieldOffset (prefix, field) ->
        resolve prefix |> Option.map ~f:(fun prefix -> AccessExpression.field_offset prefix field)
    | ArrayOffset (prefix, typ, index) ->
        resolve prefix
        |> Option.bind ~f:(fun prefix ->
            AccessExpression.add_access prefix (MemoryAccess.ArrayAccess (typ, index)) )
    | Dereference prefix ->
        resolve prefix
        |> Option.bind ~f:(fun prefix ->
            AccessExpression.add_access prefix MemoryAccess.Dereference )
    | AddressOf prefix ->
        resolve prefix
        |> Option.bind ~f:(fun prefix ->
            AccessExpression.add_access prefix MemoryAccess.TakeAddress )
    | Base _ ->
        None
  in
  if ClosureOrigins.is_top closure_origins then snapshot
  else
    match resolve (Access.get_access_exp snapshot.elem.access) with
    | None ->
        snapshot
    | Some exp ->
        (* the prefix [add_access] and [add_container_access] take the precondition from *)
        let owner =
          match snapshot.elem.access with
          | Read _ | Write _ ->
              AccessExpression.truncate exp |> Option.value_map ~default:exp ~f:fst
          | ContainerRead _ | ContainerWrite _ | InterfaceCall _ ->
              exp
        in
        let ownership_precondition = OwnershipDomain.get_owned owner ownership in
        AccessSnapshot.map snapshot ~f:(fun elem ->
            { elem with
              access= Access.map ~f:(fun _ -> exp) elem.access
            ; ownership_precondition
            ; resolved_capture= true } )


(** The variables more than one actual names: what one of them reaches may be replaced through
    another during the call. *)
let shared_actual_vars actuals =
  List.concat_map actuals ~f:(fun actual ->
      HilExp.get_access_exprs actual
      |> List.map ~f:(fun access_exp -> fst (AccessExpression.get_base access_exp))
      |> List.dedup_and_sort ~compare:Var.compare )
  |> List.find_all_dups ~compare:Var.compare


(** An access through the [this] a closure captured stays on the captured object only if, when the
    access was made, the closure still held what it held when the call began, and the caller knows
    what that was: a closure in a local, for [resolve_lambda_captured_this], or the closure an
    intact formal points to, for the callers; in both cases one no other actual of the call names.
    Anywhere else the access goes back on the closure, as before captured objects were followed. *)
let keep_captured_this_if_intact ~caller_formals intact shared (snapshot : AccessSnapshot.t) =
  let exp = Access.get_access_exp snapshot.elem.access in
  if not (has_captured_this exp) then Some snapshot
  else
    let known_closure var rest =
      (not (List.mem (Lazy.force shared) var ~equal:Var.equal))
      && List.for_all rest ~f:(fun (access : _ MemoryAccess.t) ->
          match access with FieldAccess field -> not (is_captured_this_field field) | _ -> true )
    in
    let kept =
      match AccessExpression.to_accesses exp with
      | Base (((ProgramVar closure as var), _) as base), MemoryAccess.FieldAccess field :: rest
        when is_captured_this_field field ->
          Pvar.is_local closure
          && (not (FormalMap.is_formal base caller_formals))
          && known_closure var rest
      | Base ((ProgramVar formal as var), _), MemoryAccess.Dereference :: FieldAccess field :: rest
        when is_captured_this_field field ->
          IntactClosures.mem formal intact && known_closure var rest
      | _ ->
          false
    in
    if kept then Some snapshot
    else
      without_captured_this exp
      |> Option.map ~f:(fun exp ->
          AccessSnapshot.map snapshot ~f:(fun elem ->
              {elem with access= Access.map ~f:(fun _ -> exp) elem.access} ) )


let add_callee_accesses ~caller_formals ~callee_formals ~callee_accesses ~callee_guard_evidence
    ~callee_critical_helper ~captured_this callee_pname actuals loc (caller_astate : t) =
  let callsite = CallSite.make callee_pname loc in
  let resolve_captured_this =
    let shared = lazy (shared_actual_vars actuals) in
    fun snapshot ->
      keep_captured_this_if_intact ~caller_formals caller_astate.intact_closures shared snapshot
      |> Option.map
           ~f:(resolve_lambda_captured_this caller_astate.closure_origins caller_astate.ownership)
  in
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
    AccessSnapshot.integrate_summary ~caller_formals ~callee_formals ~captured_this
      ~resolve_captured_this ~callee_uses_lock callsite caller_astate.threads caller_astate.locks
      actuals_array actuals_ownership snapshot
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
  ; closure_origins= ClosureOrigins.empty
  ; intact_closures= IntactClosures.top
  ; return_alias= ReturnAliasDomain.bottom
  ; touches_locks= false
  ; uses_locks= false }


let integrate_summary formals ~callee_proc_attrs ~callee_guard_evidence ~callee_critical_helper
    summary ret_access_exp callee_pname actuals loc astate =
  let {threads; locks; never_returns; return_ownership; return_attribute} = summary in
  if never_returns then branch_never_returns ()
  else
    let callee_formals = FormalMap.make callee_proc_attrs in
    let captured_this =
      let {ProcAttributes.proc_name; captured} = callee_proc_attrs in
      Procname.get_class_type_name proc_name
      |> Option.filter ~f:(fun _ ->
          Procname.is_cpp_lambda proc_name
          && List.exists captured ~f:(fun {CapturedVar.pvar; capture_mode} ->
              Pvar.is_this pvar && CapturedVar.is_captured_by_ref capture_mode ) )
      |> Option.map ~f:captured_this_field
    in
    let astate =
      add_callee_accesses ~caller_formals:formals ~callee_formals ~callee_accesses:summary.accesses
        ~callee_guard_evidence ~callee_critical_helper ~captured_this callee_pname actuals loc
        astate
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

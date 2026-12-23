(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)
open! IStd
module F = Format
module L = Logging
module MF = MarkupFormatter

let describe_pname = MF.wrap_monospaced Procname.pp

module ThreadDomain = struct
  type t = UnknownThread | UIThread | BGThread | AnyThread | NamedThread of string
  [@@deriving compare, equal, show {with_path= false}]

  let bottom = UnknownThread

  let is_bottom = function UnknownThread -> true | _ -> false

  let join lhs rhs =
    match (lhs, rhs) with
    | UnknownThread, other | other, UnknownThread ->
        other
    | UIThread, UIThread | BGThread, BGThread ->
        lhs
    | NamedThread l, NamedThread r when String.equal l r ->
        lhs
    | _, _ ->
        AnyThread


  (* type is just an int, so use [join] to define [leq] *)
  let leq ~lhs ~rhs = equal (join lhs rhs) rhs

  let widen ~prev ~next ~num_iters:_ = join prev next

  (** Can two thread statuses occur in parallel? [UIThread, UIThread] and [NamedThread] of the same
      name are forbidden. In addition, this is monotonic wrt the lattice (increasing either argument
      cannot transition from true to false). *)
  let can_run_in_parallel st1 st2 =
    match (st1, st2) with
    | UIThread, UIThread ->
        false
    | NamedThread l, NamedThread r ->
        not (String.equal l r)
    | _, _ ->
        true


  let is_uithread = function UIThread -> true | _ -> false

  (* If we know that either the caller is a UI/BG thread or both, keep it that way.
     Otherwise, we have no info on caller, so use callee's info. *)
  let integrate_summary ~caller ~callee = if is_bottom caller then callee else caller

  (** given the current thread state [caller_thread] and the thread state under which a critical
      pair occurred, [pair_thread], decide whether to throw away the pair (returning [None]) because
      it cannot occur within a call from the current state, or adapt its thread state appropriately.
  *)
  let apply_caller_thread ~caller ~callee =
    match (caller, callee) with
    | UnknownThread, _ ->
        (* callee pair knows more than us *)
        Some callee
    | AnyThread, UnknownThread ->
        (* callee pair knows nothing and caller has abstracted away info *)
        Some AnyThread
    | AnyThread, _ ->
        (* callee pair is UI / BG / Any and caller has abstracted away info so use callee's knowledge *)
        Some callee
    (* annotations or assertions are incorrectly used in code, or callee is path-sensitive on
       thread-identity, just drop the callee pair *)
    | UIThread, BGThread
    | BGThread, UIThread
    | UIThread, NamedThread _
    | BGThread, NamedThread _
    | NamedThread _, UIThread
    | NamedThread _, BGThread ->
        None
    | NamedThread l, NamedThread r when not (String.equal l r) ->
        None
    | _, _ ->
        (* caller is UI or BG and callee does not disagree, so use that *)
        Some caller
end

module Lock = struct
  include AbstractAddress

  let pp_locks fmt lock = F.fprintf fmt " locks %a" describe lock

  let make_java_synchronized formals procname =
    match procname with
    | Procname.Java java_pname when Procname.Java.is_static java_pname ->
        (* this is crafted so as to match synchronized(CLASSNAME.class) constructs *)
        let typename_str = Procname.Java.get_class_type_name java_pname |> Typ.Name.name in
        let hilexp = HilExp.(Constant (Cclass (Ident.string_to_name typename_str))) in
        make formals hilexp
    | Procname.Java _ ->
        FormalMap.get_formal_base 0 formals
        |> Option.bind ~f:(fun base ->
            let hilexp = HilExp.(AccessExpression (AccessExpression.base base)) in
            make formals hilexp )
    | _ ->
        L.die InternalError "Non-Java methods cannot be synchronized.@\n"


  let compare_wrt_reporting t1 t2 =
    let mk_str t = root_class t |> Option.value_map ~default:"" ~f:Typ.Name.to_string in
    (* use string comparison on types as a stable order to decide whether to report a deadlock *)
    String.compare (mk_str t1) (mk_str t2)


  let apply_subst_to_list subst l =
    let rec apply_subst_to_list_inner l =
      match l with
      | [] ->
          ([], false)
      | lock :: locks -> (
          let locks', modified = apply_subst_to_list_inner locks in
          match apply_subst subst lock with
          | None ->
              (locks', true)
          | Some lock' when (not modified) && phys_equal lock lock' ->
              (l, false)
          | Some lock' ->
              (lock' :: locks', true) )
    in
    apply_subst_to_list_inner l |> fst


  (* a wrapper around a wrapper is unusual; stop rather than follow a cycle *)
  let wrapped_lock_depth_limit = 2

  (* Only an inline mutex has the same identity as its owning capability. A reference or
     pointer can name a mutex shared by several wrappers and must retain its original path. *)
  let rec owned_mutex_field tenv ~depth name =
    if depth > wrapped_lock_depth_limit then None
    else
      Tenv.lookup tenv name
      |> Option.bind ~f:(fun ({fields; annots} : Struct.t) ->
          if not (Annotations.ia_ends_with annots Annotations.capability) then None
          else
            let rec struct_type (typ : Typ.t) =
              match typ.desc with
              | Tptr (typ, _) ->
                  struct_type typ
              | Tstruct _ ->
                  true
              | _ ->
                  false
            in
            match List.filter fields ~f:(fun ({typ} : Struct.field) -> struct_type typ) with
            | [{name= field; typ= {desc= Tstruct wrapped}}]
              when Option.is_some (ConcurrencyModels.lock_type_recursion wrapped)
                   || Option.is_some (owned_mutex_field tenv ~depth:(depth + 1) wrapped) ->
                Some field
            | _ ->
                None )


  let rec normalise_exp tenv (exp : HilExp.t) =
    let rec normalise_access (access : HilExp.AccessExpression.t) =
      match access with
      | AddressOf prefix -> (
          let prefix' = normalise_access prefix in
          if phys_equal prefix prefix' then access
          else
            match (prefix' : HilExp.AccessExpression.t) with
            | Dereference pointer ->
                pointer
            | _ ->
                HilExp.AccessExpression.add_access prefix' MemoryAccess.TakeAddress
                |> Option.value ~default:access )
      | FieldOffset (prefix, field)
        when HilExp.AccessExpression.get_typ prefix tenv
             |> Option.bind ~f:Typ.name
             |> Option.bind ~f:(owned_mutex_field tenv ~depth:0)
             |> Option.exists ~f:(Fieldname.equal field) ->
          normalise_access prefix
      | _ ->
          access
    in
    match exp with
    | AccessExpression access ->
        let access' = normalise_access access in
        if phys_equal access access' then exp else HilExp.AccessExpression access'
    | Cast (typ, inner) ->
        let inner' = normalise_exp tenv inner in
        if phys_equal inner inner' then exp else HilExp.Cast (typ, inner')
    | _ ->
        exp


  let make_normalised tenv formals exp =
    make formals (normalise_exp tenv exp) |> Option.map ~f:resolve_reference


  let make_normalised_subst tenv ?guard_lock formals actuals =
    make_subst ?guard_lock formals (List.map actuals ~f:(normalise_exp tenv))


  (* Keep the underlying mutex path for the existing cross-thread alias predicate and recursive
     pthread initializers. Collapsing it there would hide aliases between a wrapper's methods
     and its owner, and lose initialization evidence recorded on the inline mutex field. *)
  let for_aliasing tenv lock =
    let rec expand ~depth lock =
      if depth > wrapped_lock_depth_limit then lock
      else
        get_typ tenv lock
        |> Option.bind ~f:(fun (typ : Typ.t) ->
            match typ.desc with
            | Tptr (typ, _) ->
                Typ.name typ
            | Tstruct name ->
                Some name
            | _ ->
                None )
        |> Option.bind ~f:(owned_mutex_field tenv ~depth:0)
        |> Option.bind ~f:(address_of_field tenv lock)
        |> Option.value_map ~default:lock ~f:(expand ~depth:(depth + 1))
    in
    expand ~depth:0 lock


  let equal_across_threads tenv lhs rhs =
    AbstractAddress.equal_across_threads tenv (for_aliasing tenv lhs) (for_aliasing tenv rhs)


  let may_alias_across_threads tenv lhs rhs =
    AbstractAddress.may_alias_across_threads tenv (for_aliasing tenv lhs) (for_aliasing tenv rhs)


  let may_alias_across_threads_direction tenv lhs rhs =
    AbstractAddress.may_alias_across_threads_direction tenv (for_aliasing tenv lhs)
      (for_aliasing tenv rhs)


  let normalise_across_threads tenv lock =
    AbstractAddress.normalise_across_threads tenv (for_aliasing tenv lock)


  let get_path_classes tenv lock = AbstractAddress.get_path_classes tenv (for_aliasing tenv lock)

  let is_recursive tenv ~procname lock =
    let lock = for_aliasing tenv lock in
    (* We default to recursive if the type can't be found or looks malformed.
       This reduces self-deadlock FPs. *)
    let rec strip_pointers (typ : Typ.t) =
      match typ.desc with Tptr (typ, _) -> strip_pointers typ | _ -> typ
    in
    (* eg the lock [&g] on a global [std::mutex g] has type [std::mutex&*] *)
    let typ =
      get_typ tenv lock
      |> Option.map ~f:(fun typ ->
          let typ = strip_pointers typ in
          AbstractAddress.get_pointee_typ typ |> Option.value_map ~default:typ ~f:strip_pointers )
    in
    (* A class marked as a capability is a lock in its own right but has no lock model of its
       own: it behaves like the mutex it wraps, so it inherits that mutex's recursion. Without
       this it would fall back to "no model, assume recursive" and every self deadlock on such a
       wrapper would be silenced -- which is exactly what happens once a scoped guard names the
       wrapper rather than the mutex inside it. *)
    let rec wrapped_lock_recursion ~depth name =
      if depth > wrapped_lock_depth_limit then None
      else
        Tenv.lookup tenv name
        |> Option.bind ~f:(fun ({fields; annots} : Struct.t) ->
            if not (Annotations.ia_ends_with annots Annotations.capability) then None
            else
              match
                List.filter_map fields ~f:(fun ({typ; _} : Struct.field) ->
                    match (strip_pointers typ).desc with Tstruct name -> Some name | _ -> None )
              with
              | [wrapped] ->
                  IOption.if_none_evalopt (ConcurrencyModels.lock_type_recursion wrapped)
                    ~f:(fun () -> wrapped_lock_recursion ~depth:(depth + 1) wrapped )
              | _ ->
                  (* no single mutex to inherit from *)
                  None )
    in
    (* two acquisitions may take distinct locks, eg elements of an array with lock striping *)
    may_denote_distinct_objects lock
    ||
    match typ with
    | Some {Typ.desc= Tstruct name} ->
        ( match wrapped_lock_recursion ~depth:0 name with
          | Some recursive ->
              recursive
          | None ->
              ConcurrencyModels.is_recursive_lock_type name )
        || RecursiveMutexInit.is_recursive tenv ~caller:procname name lock
    | Some typ ->
        (* weird type passed as a lock, return default *)
        L.debug Analysis Verbose "Asked if non-struct type %a is a recursive lock type.@\n"
          (Typ.pp_full Pp.text) typ ;
        true
    | None ->
        (* could not find type definition, return default *)
        L.debug Analysis Verbose "Could not resolve type for lock %a.@\n" pp lock ;
        true
end

module AccessExpressionOrConst = struct
  type t = AE of HilExp.AccessExpression.t | Const of Const.t [@@deriving equal]

  let pp fmt = function
    | AE exp ->
        HilExp.AccessExpression.pp fmt exp
    | Const c ->
        Const.pp Pp.text fmt c
end

module AccessExpressionDomain = struct
  open AbstractDomain.Types

  type t = AccessExpressionOrConst.t top_lifted [@@deriving equal]

  let pp fmt = function
    | Top ->
        F.pp_print_string fmt "AccExpTop"
    | NonTop lock ->
        AccessExpressionOrConst.pp fmt lock


  let top = Top

  let is_top = function Top -> true | NonTop _ -> false

  let join lhs rhs = if equal lhs rhs then lhs else top

  let leq ~lhs ~rhs = equal (join lhs rhs) rhs

  let widen ~prev ~next ~num_iters:_ = join prev next
end

module VarDomain = struct
  include AbstractDomain.SafeInvertedMap (Var) (AccessExpressionDomain)

  let exit_scope init deadvars =
    List.fold deadvars ~init ~f:(fun acc deadvar ->
        filter
          (fun _key acc_exp_opt ->
            match acc_exp_opt with
            | Top ->
                (* should never happen in a safe inverted map *)
                false
            | NonTop (Const _) ->
                true
            | NonTop (AE acc_exp) ->
                let var, _ = HilExp.AccessExpression.get_base acc_exp in
                not (Var.equal var deadvar) )
          acc
        |> remove deadvar )


  let get var astate =
    match find_opt var astate with None | Some Top -> None | Some (NonTop x) -> Some x


  let set var acc_exp astate = add var (NonTop acc_exp) astate
end

module FieldAliases = struct
  module Value = AbstractDomain.Flat (HilExp.AccessExpression)
  include AbstractDomain.SafeInvertedMap (HilExp.AccessExpression) (Value)

  let rec has_prefix ~prefix exp =
    HilExp.AccessExpression.equal prefix exp
    || HilExp.AccessExpression.truncate exp
       |> Option.exists ~f:(fun (exp, _) -> has_prefix ~prefix exp)


  let rec mentions_field ~f (exp : HilExp.AccessExpression.t) =
    match exp with
    | Base _ ->
        false
    | FieldOffset (prefix, field) ->
        f field || mentions_field ~f prefix
    | ArrayOffset (prefix, _, _) | AddressOf prefix | Dereference prefix ->
        mentions_field ~f prefix


  let get exp astate = find_opt exp astate |> Option.bind ~f:Value.get

  let forget ~f astate =
    filter (fun exp value -> not (f exp || Value.get value |> Option.exists ~f)) astate


  let forget_fields ~f astate = forget ~f:(mentions_field ~f) astate

  let assign lhs rhs_opt astate =
    let is_overwritten exp =
      has_prefix ~prefix:lhs exp
      ||
      (* the store may be through another pointer to the same object, eg a copy of [this] *)
      match (lhs : HilExp.AccessExpression.t) with
      | FieldOffset (_, field) ->
          mentions_field ~f:(Fieldname.equal field) exp
      | _ ->
          false
    in
    let astate = forget ~f:is_overwritten astate in
    match rhs_opt with
    | Some rhs when not (is_overwritten rhs) ->
        add lhs (Value.v rhs) astate
    | _ ->
        astate
end

module Event = struct
  type t =
    | Ipc of {callee: Procname.t; thread: ThreadDomain.t}
    | LockAcquire of
        { locks: Lock.t list
        ; thread: ThreadDomain.t
              (* callsite and call_context indicate that this lock was acquired
               * through an interprocedrual call, otherwise they are None/[] *)
        ; callsite: CallSite.t option
        ; call_context: Errlog.loc_trace [@ignore] }
    | MayBlock of {callee: Procname.t; thread: ThreadDomain.t}
    | MonitorWait of {lock: Lock.t; thread: ThreadDomain.t}
    | MustNotOccurUnderLock of {callee: Procname.t; thread: ThreadDomain.t}
    | RegexOp of {callee: Procname.t; thread: ThreadDomain.t}
    | StrictModeCall of {callee: Procname.t; thread: ThreadDomain.t}
  [@@deriving compare]

  let pp fmt = function
    | Ipc {callee; thread} ->
        F.fprintf fmt "Ipc(%a, %a)" Procname.pp callee ThreadDomain.pp thread
    | LockAcquire {locks; thread; callsite= None} ->
        F.fprintf fmt "LockAcquire(%a, %a)"
          (PrettyPrintable.pp_collection ~pp_item:Lock.pp)
          locks ThreadDomain.pp thread
    | LockAcquire {callsite= Some callsite; locks; thread} ->
        F.fprintf fmt "Interprocedural LockAcquire(%a, %a) at %a"
          (PrettyPrintable.pp_collection ~pp_item:Lock.pp)
          locks ThreadDomain.pp thread CallSite.pp callsite
    | MayBlock {callee; thread} ->
        F.fprintf fmt "MayBlock(%a, %a)" Procname.pp callee ThreadDomain.pp thread
    | MonitorWait {lock; thread} ->
        F.fprintf fmt "MonitorWait(%a, %a)" Lock.pp lock ThreadDomain.pp thread
    | MustNotOccurUnderLock {callee; thread} ->
        F.fprintf fmt "MustNotOccurUnderLock(%a, %a)" Procname.pp callee ThreadDomain.pp thread
    | RegexOp {callee; thread} ->
        F.fprintf fmt "RegexOp(%a, %a)" Procname.pp callee ThreadDomain.pp thread
    | StrictModeCall {callee; thread} ->
        F.fprintf fmt "StrictModeCall(%a, %a)" Procname.pp callee ThreadDomain.pp thread


  let describe fmt elem =
    match elem with
    | LockAcquire {locks; callsite= None} ->
        Pp.comma_seq Lock.pp_locks fmt locks
    | LockAcquire {locks; callsite= Some callsite} ->
        F.fprintf fmt "%a locked at %a" (Pp.comma_seq Lock.pp_locks) locks CallSite.pp callsite
    | Ipc {callee}
    | MayBlock {callee}
    | MustNotOccurUnderLock {callee}
    | RegexOp {callee}
    | StrictModeCall {callee} ->
        F.fprintf fmt "calls %a" describe_pname callee
    | MonitorWait {lock} ->
        F.fprintf fmt "calls `wait` on %a" Lock.describe lock


  let get_thread = function
    | Ipc {thread}
    | LockAcquire {thread}
    | MayBlock {thread}
    | MonitorWait {thread}
    | MustNotOccurUnderLock {thread}
    | RegexOp {thread}
    | StrictModeCall {thread} ->
        thread


  let with_thread event thread =
    if ThreadDomain.equal thread (get_thread event) then event
    else
      match event with
      | Ipc ipc ->
          Ipc {ipc with thread}
      | LockAcquire lock_acquire ->
          LockAcquire {lock_acquire with thread}
      | MayBlock may_block ->
          MayBlock {may_block with thread}
      | MonitorWait monitor_wait ->
          MonitorWait {monitor_wait with thread}
      | MustNotOccurUnderLock not_under_lock ->
          MustNotOccurUnderLock {not_under_lock with thread}
      | RegexOp regex_op ->
          RegexOp {regex_op with thread}
      | StrictModeCall strict_mode_call ->
          StrictModeCall {strict_mode_call with thread}


  let apply_caller_thread caller_thread event =
    match ThreadDomain.apply_caller_thread ~caller:caller_thread ~callee:(get_thread event) with
    | None ->
        None
    | Some thread ->
        Some (with_thread event thread)


  let make_acquire locks thread = LockAcquire {locks; thread; call_context= []; callsite= None}

  let make_interprocedural_acquire callsite locks thread call_context =
    let callsite = Some callsite in
    LockAcquire {callsite; locks; thread; call_context}


  let make_arbitrary_code_exec callee thread = MustNotOccurUnderLock {callee; thread}

  let make_blocking_call callee thread = MayBlock {callee; thread}

  let make_ipc callee thread = Ipc {callee; thread}

  let make_object_wait lock thread = MonitorWait {lock; thread}

  let make_regex_op callee thread = RegexOp {callee; thread}

  let make_strict_mode_call callee thread = StrictModeCall {callee; thread}

  let get_acquired_locks = function LockAcquire {locks} -> locks | _ -> []

  let apply_subst subst event =
    match event with
    | Ipc _ | MayBlock _ | MustNotOccurUnderLock _ | RegexOp _ | StrictModeCall _ ->
        Some event
    | MonitorWait {lock; thread} -> (
      match Lock.apply_subst subst lock with
      | None ->
          None
      | Some lock' when phys_equal lock lock' ->
          Some event
      | Some lock ->
          Some (MonitorWait {lock; thread}) )
    | LockAcquire ({locks} as lock_acquire) -> (
      match Lock.apply_subst_to_list subst locks with
      | [] ->
          None
      | locks' when phys_equal locks locks' ->
          Some event
      | locks ->
          Some (LockAcquire {lock_acquire with locks}) )


  let is_blocking_call = function
    | LockAcquire _ | MustNotOccurUnderLock _ ->
        (* lock taking is not a method call (though it may block) and [MustNotOccurUnderLock] calls not necessarily blocking *)
        false
    | Ipc _ | MayBlock _ | MonitorWait _ | RegexOp _ | StrictModeCall _ ->
        true
end

(** A lock acquisition with source location and procname in which it occurs. If the lock was
    acquired by a callee that returned with it held, these are the call site and the caller. The
    location & procname are *ignored* for comparisons, and are only for reporting. *)
module AcquisitionElem = struct
  type t = {lock: Lock.t; loc: Location.t [@ignore]; procname: Procname.t [@ignore]}
  [@@deriving compare]

  let pp fmt {lock; loc; procname} =
    F.fprintf fmt "<@[lock=%a;@;loc=%a;@;procname=%a@]>" Lock.pp lock Location.pp loc Procname.pp
      procname


  let describe fmt {lock} = Lock.pp_locks fmt lock

  let make ~procname ~loc lock = {lock; loc; procname}

  let make_dummy lock = {lock; loc= Location.dummy; procname= Procname.from_string_c_fun ""}

  let apply_subst subst acquisition =
    match Lock.apply_subst subst acquisition.lock with
    | None ->
        None
    | Some lock when phys_equal acquisition.lock lock ->
        Some acquisition
    | Some lock ->
        Some {acquisition with lock}
end

module Acquisition = struct
  include
    ExplicitTrace.MakeTraceElemModuloLocation (AcquisitionElem) (ExplicitTrace.DefaultCallPrinter)

  let make_dummy lock = make (AcquisitionElem.make_dummy lock) Location.dummy

  let make ~procname ~loc lock = make (AcquisitionElem.make ~procname ~loc lock) loc

  let compare lhs rhs = AcquisitionElem.compare lhs.elem rhs.elem

  let apply_subst subst interproc_acquisition =
    match AcquisitionElem.apply_subst subst interproc_acquisition.elem with
    | None ->
        None
    | Some elem' ->
        Some (map ~f:(fun _elem -> elem') interproc_acquisition)


  (** the location in [elem.procname], then the locations further down the call chain *)
  let get_locs ({loc; trace} : t) = List.map trace ~f:CallSite.loc @ [loc]

  let compare_loc a1 a2 = [%compare: Location.t list] (get_locs a1) (get_locs a2)

  let make_trace_step = make_loc_trace

  let with_callsite_at_proc ~procname acq callsite =
    with_callsite acq callsite
    |> map ~f:(fun (elem : AcquisitionElem.t) -> {elem with procname; loc= CallSite.loc callsite})
end

(** Set of acquisitions; due to order over acquisitions, each lock appears at most once. *)
module Acquisitions = struct
  include PrettyPrintable.MakePPSet (Acquisition)

  (* use the fact that location/procname are ignored in comparisons *)
  let lock_is_held lock acquisitions = mem (Acquisition.make_dummy lock) acquisitions

  let lock_is_held_in_other_thread tenv lock acquisitions =
    exists (fun acq -> Lock.may_alias_across_threads tenv lock acq.elem.lock) acquisitions


  (* the field, or global, a lock is named by: two locks with the same key are the same lock of
     possibly different objects *)
  module GateKey = struct
    type t =
      | Field of Fieldname.t
      | Global of (Mangled.t * Typ.template_spec_info * SourceFile.t option)
    [@@deriving compare]

    let of_lock lock =
      match Lock.get_last_field_or_global lock with
      | Some (First field) ->
          Some (Field field)
      | Some (Second global) ->
          Some (Global (Lock.global_key global))
      | None ->
          None


    let equal k k' = Int.equal 0 (compare k k')
  end

  (* Do the two sides hold a lock that may be one and the same gate: the same field of the same
     class, or the same global, which [may_alias_across_threads] could not show to be one object?
     Not showing they are one object is not showing they are two, and a gate both traces take
     serialises them, so their lock orders never meet. *)
  let may_share_an_unidentified_gate tenv acqs1 acqs2 =
    exists
      (fun (acq1 : Acquisition.t) ->
        match GateKey.of_lock acq1.elem.lock with
        | None ->
            false
        | Some key1 ->
            exists
              (fun (acq2 : Acquisition.t) ->
                GateKey.of_lock acq2.elem.lock |> Option.exists ~f:(GateKey.equal key1)
                && not (Lock.may_alias_across_threads tenv acq1.elem.lock acq2.elem.lock) )
              acqs2 )
      acqs1


  (* [lock_is_held_in_other_thread], returning how the two root objects were identified *)
  let find_held_in_other_thread tenv lock acquisitions =
    fold
      (fun acq acc ->
        match acc with
        | Some _ ->
            acc
        | None ->
            Lock.may_alias_across_threads_direction tenv lock acq.elem.lock )
      acquisitions None


  let no_locks_common_across_threads tenv acqs1 acqs2 =
    for_all (fun acq1 -> not (lock_is_held_in_other_thread tenv acq1.elem.lock acqs2)) acqs1


  let apply_subst subst acqs =
    fold
      (fun acq acc ->
        match Acquisition.apply_subst subst acq with None -> acc | Some acq' -> add acq' acc )
      acqs empty
end

module LockState : sig
  include AbstractDomain.WithTop

  (** The holds a procedure took back after giving up a hold of its caller itself. Analysis state
      only: they are the caller's holds, so a summary leaves them out. *)
  module Retaken : AbstractDomain.WithTop

  val acquire : procname:Procname.t -> loc:Location.t -> Lock.t -> t * Retaken.t -> t * Retaken.t

  val integrate_summary :
       procname:Procname.t
    -> callsite:CallSite.t
    -> subst:AbstractAddress.subst
    -> other:t
    -> t * Retaken.t
    -> t * Retaken.t

  val release : ?proven:bool -> Lock.t -> t * Retaken.t -> t * Retaken.t
  (** [proven]: the release surely gives up a hold of the caller's, so a later acquisition may take
      it back *)

  val restore : Lock.t -> t * Retaken.t -> (t * Retaken.t) option

  val without_retaken : t -> Retaken.t -> t
  (** what the procedure leaves its caller: the holds it took back are the caller's own *)

  val get_acquisitions : t -> Acquisitions.t

  val forget_held : t -> t

  val get_single_held_lock : t -> Lock.t option

  val get_single_unlocked_lock : t -> Lock.t option

  val get_single_may_unlocked_lock : t -> Lock.t option
  (** like [get_single_unlocked_lock], but for a lock released on SOME path rather than on every
      one; only for deciding whether a class's destructor is the releasing half of a scoped guard *)

  val get_unlocked : t -> Lock.t list
end = struct
  (* abstraction limit for lock counts *)
  let max_lock_depth_allowed = 5

  module LockCount = AbstractDomain.DownwardIntDomain (struct
    let max = max_lock_depth_allowed
  end)

  module UnlockCount = AbstractDomain.CountDomain (struct
    let max = max_lock_depth_allowed
  end)

  module HeldMap = AbstractDomain.InvertedMap (Lock) (LockCount)
  module UnlockedMap = AbstractDomain.InvertedMap (Lock) (UnlockCount)

  (* [UnlockedMap] joins by intersection, so it holds the locks released on EVERY path, which is
     what a release must mean. This set joins by union and so holds those released on SOME path.
     It exists for the one question that wants a may-release answer rather than a must-release
     one: whether a class's destructor is the releasing half of a scoped guard. A destructor that
     releases under a flag, as [~Locked() { if (mLocked) mLock.unlock(); }] does in a common
     Mutexed<T> guard, releases nothing according to [unlocked] and would leave every user of the class
     unbalanced. *)
  module MayUnlockedSet = AbstractDomain.FiniteSet (Lock)

  (* [held] has the locks currently held.
   * [unlocked] The lock function has unlocked (without locking them)
   * [acquisitions] has the currently held locks, so as to avoid a linear fold in [get_acquisitions].
     This should also increase sharing across returned values from [get_acquisitions]. *)
  type t =
    { held: HeldMap.t
    ; unlocked: UnlockedMap.t
    ; may_unlocked: MayUnlockedSet.t
    ; acquisitions: Acquisitions.t }

  let get_acquisitions {acquisitions} = acquisitions

  let forget_held lock_state = {lock_state with held= HeldMap.top; acquisitions= Acquisitions.empty}

  let get_single_held_lock {held; unlocked} =
    match HeldMap.bindings held with
    | [(lock, count)] when UnlockedMap.is_empty unlocked && Int.equal (count :> int) 1 ->
        Some lock
    | _ ->
        None


  let get_single_unlocked_lock {held; unlocked} =
    match UnlockedMap.bindings unlocked with
    | [(lock, count)] when HeldMap.is_empty held && Int.equal (count :> int) 1 ->
        Some lock
    | _ ->
        None


  let get_single_may_unlocked_lock {held; may_unlocked} =
    match MayUnlockedSet.elements may_unlocked with
    | [lock] when HeldMap.is_empty held ->
        Some lock
    | _ ->
        None


  let get_unlocked {unlocked} = UnlockedMap.bindings unlocked |> List.map ~f:fst

  let pp fmt {held; unlocked; may_unlocked; acquisitions} =
    F.fprintf fmt "{@[map= %a;@;unlocked= %a;@;may_unlocked= %a;@;acquisitions= %a@]}" HeldMap.pp
      held UnlockedMap.pp unlocked MayUnlockedSet.pp may_unlocked Acquisitions.pp acquisitions


  let join lhs rhs =
    let held = HeldMap.join lhs.held rhs.held in
    let unlocked = UnlockedMap.join lhs.unlocked rhs.unlocked in
    let may_unlocked = MayUnlockedSet.join lhs.may_unlocked rhs.may_unlocked in
    let acquisitions = Acquisitions.inter lhs.acquisitions rhs.acquisitions in
    {held; unlocked; may_unlocked; acquisitions}


  let widen ~prev ~next ~num_iters =
    let held = HeldMap.widen ~prev:prev.held ~next:next.held ~num_iters in
    let unlocked = UnlockedMap.widen ~prev:prev.unlocked ~next:next.unlocked ~num_iters in
    let may_unlocked =
      MayUnlockedSet.widen ~prev:prev.may_unlocked ~next:next.may_unlocked ~num_iters
    in
    let acquisitions = Acquisitions.inter prev.acquisitions next.acquisitions in
    {held; unlocked; may_unlocked; acquisitions}


  let leq ~lhs ~rhs =
    HeldMap.leq ~lhs:lhs.held ~rhs:rhs.held
    && MayUnlockedSet.leq ~lhs:lhs.may_unlocked ~rhs:rhs.may_unlocked


  let top =
    { held= HeldMap.top
    ; unlocked= UnlockedMap.top
    ; may_unlocked= MayUnlockedSet.empty
    ; acquisitions= Acquisitions.empty }


  let is_top {held} = HeldMap.is_top held

  (* A procedure that gives up a hold of its caller and later takes the lock again hands the caller
     its hold back: the caller holds the lock once after the call, as before it. Counting that
     acquisition as a hold of the procedure's own as well would make its summary acquire the lock,
     and its callers then pair that acquisition with their own hold of it. The hold is still a
     hold for the rest of the procedure, which does hold the lock again; only what the procedure
     leaves held, and what [CriticalPair.is_balanced] reads, leave it out.

     Taking a release back needs proof that the hold it gave up was the caller's, and not one the
     procedure took itself on some path. [restorable] has the locks whose every release in
     [unlocked] gave up a caller's hold for sure (see [release]). [retaken] counts, per lock, the
     holds in [held] that took such a release back. Once a release can be taken back, an
     acquisition of any other kind, or one the analysis cannot name, may be a hold of the
     procedure's own of the same mutex, so it drops both and the procedure keeps the base
     accounting from there on. A hold taken back is given up with the base accounting as well: the
     caller is not told of a release. Both join by intersection: an acquisition that takes back a
     release on one path only acquires the lock on the other one. *)
  module Retaken = struct
    module Restorable = AbstractDomain.InvertedSet (Lock)

    type t = {restorable: Restorable.t; retaken: HeldMap.t}

    let top = {restorable= Restorable.top; retaken= HeldMap.top}

    let is_top {restorable; retaken} = Restorable.is_top restorable && HeldMap.is_top retaken

    let leq ~lhs ~rhs =
      Restorable.leq ~lhs:lhs.restorable ~rhs:rhs.restorable
      && HeldMap.leq ~lhs:lhs.retaken ~rhs:rhs.retaken


    let join lhs rhs =
      if phys_equal lhs rhs then lhs
      else
        { restorable= Restorable.join lhs.restorable rhs.restorable
        ; retaken= HeldMap.join lhs.retaken rhs.retaken }


    let widen ~prev ~next ~num_iters:_ = join prev next

    let pp fmt {restorable; retaken} =
      F.fprintf fmt "{@[restorable= %a;@;retaken= %a@]}" Restorable.pp restorable HeldMap.pp retaken
  end

  let count_of lock map =
    HeldMap.find_opt lock map
    |> Option.value_map ~default:0 ~f:(fun (c : LockCount.t) -> (c :> int))


  let take acquisition lock {held; acquisitions; unlocked; may_unlocked} =
    let should_add_acquisition = ref false in
    let held =
      HeldMap.update lock
        (function
          | None ->
              (* lock was not already held, so add it to [acquisitions] *)
              should_add_acquisition := true ;
              Some LockCount.(increment top)
          | Some count ->
              Some (LockCount.increment count) )
        held
    in
    let unlocked =
      UnlockedMap.update lock
        (function
          | None ->
              None
          | Some count ->
              let new_count = UnlockCount.decrement count in
              if UnlockCount.is_bottom new_count then None else Some new_count )
        unlocked
    in
    let acquisitions =
      if !should_add_acquisition then Acquisitions.add acquisition acquisitions else acquisitions
    in
    {held; unlocked; may_unlocked; acquisitions}


  let acquire' acquisition lock ((lock_state, (retaken : Retaken.t)) as state) =
    let takes_back =
      UnlockedMap.mem lock lock_state.unlocked && Retaken.Restorable.mem lock retaken.restorable
    in
    let lock_state = take acquisition lock lock_state in
    if takes_back then
      let restorable =
        if UnlockedMap.mem lock lock_state.unlocked then retaken.restorable
        else Retaken.Restorable.remove lock retaken.restorable
      in
      let retaken =
        HeldMap.update lock
          (function
            | None ->
                Some LockCount.(increment top)
            | Some count ->
                Some (LockCount.increment count) )
          retaken.retaken
      in
      (lock_state, {Retaken.restorable; retaken})
    else if Retaken.is_top retaken then (lock_state, snd state)
    else (lock_state, Retaken.top)


  let acquire ~procname ~loc lock =
    let maybe_added_acquisition = Acquisition.make ~procname ~loc lock in
    acquire' maybe_added_acquisition lock


  let give_up lock {held; unlocked; may_unlocked; acquisitions} =
    let unbalanced_unlock = ref true in
    let should_remove_acquisition = ref false in
    let held =
      HeldMap.update lock
        (function
          | None ->
              None
          | Some count ->
              unbalanced_unlock := false ;
              let new_count = LockCount.decrement count in
              if LockCount.is_top new_count then (
                should_remove_acquisition := true ;
                None )
              else Some new_count )
        held
    in
    let unlocked =
      if !unbalanced_unlock then
        UnlockedMap.update lock
          (function
            | None ->
                Some UnlockCount.(increment bottom)
            | Some count ->
                Some (UnlockCount.increment count) )
          unlocked
      else unlocked
    in
    let acquisitions =
      if !should_remove_acquisition then
        let acquisition = Acquisition.make_dummy lock in
        Acquisitions.remove acquisition acquisitions
      else acquisitions
    in
    let may_unlocked =
      if !unbalanced_unlock then MayUnlockedSet.add lock may_unlocked else may_unlocked
    in
    {held; unlocked; may_unlocked; acquisitions}


  (* Every release keeps the base accounting. While the procedure holds the lock, the holds it has
     are the ones it took back, so a release gives one of them up, and the caller is told of no
     release. Otherwise the release gives up a caller's hold, which a later acquisition may take
     back only if [proven] says that it surely did and the count of releases did not saturate. *)
  let release ?(proven = false) lock ((lock_state, (retaken : Retaken.t)) as state) =
    let held = count_of lock lock_state.held in
    let was_released = UnlockedMap.mem lock lock_state.unlocked in
    let lock_state = give_up lock lock_state in
    if held > 0 then
      if HeldMap.mem lock retaken.retaken then
        ( lock_state
        , { retaken with
            retaken=
              HeldMap.update lock
                (Option.bind ~f:(fun count ->
                     let count = LockCount.decrement count in
                     Option.some_if (not (LockCount.is_top count)) count ) )
                retaken.retaken } )
      else (lock_state, snd state)
    else
      let saturated =
        UnlockedMap.find_opt lock lock_state.unlocked |> Option.exists ~f:UnlockCount.is_top
      in
      let restorable =
        if
          proven && (not saturated)
          && ((not was_released) || Retaken.Restorable.mem lock retaken.restorable)
        then Retaken.Restorable.add lock retaken.restorable
        else Retaken.Restorable.remove lock retaken.restorable
      in
      (lock_state, {retaken with restorable})


  let restore lock (({unlocked} as lock_state), (retaken : Retaken.t)) =
    UnlockedMap.find_opt lock unlocked
    |> Option.map ~f:(fun count ->
        let count = UnlockCount.decrement count in
        if UnlockCount.is_bottom count then
          ( {lock_state with unlocked= UnlockedMap.remove lock unlocked}
          , {retaken with Retaken.restorable= Retaken.Restorable.remove lock retaken.restorable} )
        else ({lock_state with unlocked= UnlockedMap.add lock count unlocked}, retaken) )


  let without_retaken lock_state (retaken : Retaken.t) =
    HeldMap.fold
      (fun lock (taken_back : LockCount.t) ({held; acquisitions} as lock_state) ->
        let rec drop n count = if n <= 0 then count else drop (n - 1) (LockCount.decrement count) in
        match HeldMap.find_opt lock held with
        | None ->
            lock_state
        | Some count ->
            let count = drop (taken_back :> int) count in
            if LockCount.is_top count then
              { lock_state with
                held= HeldMap.remove lock held
              ; acquisitions= Acquisitions.remove (Acquisition.make_dummy lock) acquisitions }
            else {lock_state with held= HeldMap.add lock count held} )
      retaken.retaken lock_state


  let integrate_summary ~procname ~callsite ~subst ~other state =
    (* Release all locks that were unlocked by summary *)
    let rec unlocked_folder lock other_count state =
      if UnlockCount.is_bottom other_count then state
      else unlocked_folder lock (UnlockCount.decrement other_count) (release lock state)
    in
    (* callee locks that cannot be expressed in the caller, eg locks of local objects, are ignored
       here and below: their paths are relative to the callee's formals *)
    let state =
      UnlockedMap.fold
        (fun lock other_count state ->
          Lock.apply_subst subst lock
          |> Option.value_map ~default:state ~f:(fun lock -> unlocked_folder lock other_count state) )
        other.unlocked state
    in
    (* acquire all locks that are held in the summary, adding the callsite to the acquisitions *)
    let rec held_folder (acquisition : Acquisition.t) other_count state =
      if LockCount.is_top other_count then state
      else
        let state = acquire' acquisition acquisition.elem.lock state in
        held_folder acquisition (LockCount.decrement other_count) state
    in
    (* a destructor that only delegates to [__infer_inner_destructor_~C] must inherit its
       may-release set, or the class is still not recognised as a guard *)
    let state =
      let lock_state, retaken = state in
      ( { lock_state with
          may_unlocked=
            MayUnlockedSet.fold
              (fun lock may_unlocked ->
                Lock.apply_subst subst lock
                |> Option.value_map ~default:may_unlocked ~f:(fun lock ->
                    MayUnlockedSet.add lock may_unlocked ) )
              other.may_unlocked lock_state.may_unlocked }
      , retaken )
    in
    HeldMap.fold
      (fun lock other_count state ->
        Acquisitions.find (Acquisition.make_dummy lock) other.acquisitions
        |> Acquisition.apply_subst subst
        |> Option.value_map ~default:state ~f:(fun acquisition ->
            let acquisition = Acquisition.with_callsite_at_proc ~procname acquisition callsite in
            held_folder acquisition other_count state ) )
      other.held state
end

module CriticalPairElement = struct
  type t = {acquisitions: Acquisitions.t; event: Event.t; released: Lock.t list}
  [@@deriving compare]

  let pp fmt {acquisitions; event; released} =
    F.fprintf fmt "{@[acquisitions= %a;@;event= %a" Acquisitions.pp acquisitions Event.pp event ;
    if not (List.is_empty released) then
      F.fprintf fmt ";@;released= %a" (Pp.semicolon_seq Lock.pp) released ;
    F.fprintf fmt "@]}"


  let describe = pp

  let get_thread {event} = Event.get_thread event

  let apply_subst subst elem =
    (* locks of objects the caller cannot name, often fresh or thread-local ones, are only kept
       when a callee leaves them held *)
    let without_opaque = Lock.without_opaque subst in
    let event_subst =
      match elem.event with LockAcquire {callsite= Some _} -> subst | _ -> without_opaque
    in
    match Event.apply_subst event_subst elem.event with
    | None ->
        None
    | Some event ->
        let acquisitions = Acquisitions.apply_subst without_opaque elem.acquisitions in
        let released = Lock.apply_subst_to_list without_opaque elem.released in
        Some {acquisitions; event; released}


  let is_blocking_call elt = Event.is_blocking_call elt.event
end

module CriticalPair = struct
  include
    ExplicitTrace.MakeTraceElemModuloLocation
      (CriticalPairElement)
      (ExplicitTrace.DefaultCallPrinter)

  let make ~loc ~released acquisitions event = make {acquisitions; event; released} loc

  let get_thread {elem} = CriticalPairElement.get_thread elem

  (* Each side of a deadlock identifies the root object of one trace's lock with the root object of
     the other's. [d_lhs] comes from matching a lock the right-hand trace acquires with one the
     left-hand trace holds, [d_rhs] the other way round. If one of them says that the left-hand
     object is reached from the right-hand one through fields and the other says the opposite, the
     two traces can only run on the same pair of objects when the object graph has a cycle between
     them, as for a parent holding its child and that child pointing back at the parent. The same
     objects are then the first AND the second of their class on the composed path, which is what
     [reaches_object] already refuses to match within one path.

     Such a cycle is ordinary, though: an owner holding its part and the part pointing back at its
     owner deadlock exactly like this, and that is a real deadlock rather than two unrelated pairs
     of objects. So a cyclic identification alone says nothing, and is only a reason not to report
     when the two traces also hold a lock that may be one gate they share -- see
     [Acquisitions.may_share_an_unidentified_gate]. *)
  let identification_is_cyclic (d_lhs : Lock.alias_direction) (d_rhs : Lock.alias_direction) =
    match (d_lhs, d_rhs) with
    | SecondUnderFirst, SecondUnderFirst | FirstUnderSecond, FirstUnderSecond ->
        true
    | _, _ ->
        false


  let may_deadlock tenv ~(lhs : t) ~lhs_lock ~(rhs : t) =
    if ThreadDomain.can_run_in_parallel (get_thread lhs) (get_thread rhs) then
      Event.get_acquired_locks rhs.elem.event
      |> List.find ~f:(fun rhs_lock ->
          (not (Lock.equal_across_threads tenv lhs_lock rhs_lock))
          &&
          match
            ( Acquisitions.find_held_in_other_thread tenv rhs_lock lhs.elem.acquisitions
            , Acquisitions.find_held_in_other_thread tenv lhs_lock rhs.elem.acquisitions )
          with
          | Some d_lhs, Some d_rhs ->
              (not
                 ( identification_is_cyclic d_lhs d_rhs
                 && Acquisitions.may_share_an_unidentified_gate tenv lhs.elem.acquisitions
                      rhs.elem.acquisitions ) )
              && Acquisitions.no_locks_common_across_threads tenv lhs.elem.acquisitions
                   rhs.elem.acquisitions
          | _, _ ->
              false )
    else None


  (* If any locks in critical pair are still held at the end of a funciton, it means lock is unbalanced and the critical pair assumptions don't hold *)
  let is_balanced (lock_state : LockState.t) ({elem= {acquisitions; event}} : t) =
    let still_held_locks = LockState.get_acquisitions lock_state in
    let unbalanced_lock_in_event =
      List.exists
        ~f:(fun lock -> Acquisitions.lock_is_held lock still_held_locks)
        (Event.get_acquired_locks event)
    in
    let balanced_lock_in_acquisitions = Acquisitions.disjoint still_held_locks acquisitions in
    (not unbalanced_lock_in_event) && balanced_lock_in_acquisitions


  let apply_subst subst pair =
    match CriticalPairElement.apply_subst subst pair.elem with
    | None ->
        None
    | Some elem' ->
        Some (map ~f:(fun _elem -> elem') pair)


  (** if given [Some (tenv, procname)], where [procname] is the procedure analysed, transform a pair
      so as to remove reentrant locks that are already in [held_locks] *)
  let filter_out_reentrant_relocks tenv_opt held_locks pair =
    match (tenv_opt, pair.elem.event) with
    | Some (tenv, procname), LockAcquire {locks; thread} -> (
        let filtered_locks =
          IList.filter_changed locks ~f:(fun lock ->
              (not (Acquisitions.lock_is_held lock held_locks))
              || not (Lock.is_recursive tenv ~procname lock) )
        in
        match filtered_locks with
        | [] ->
            None
        | _ when phys_equal filtered_locks locks ->
            Some pair
        | locks ->
            Some (map pair ~f:(fun elem -> {elem with event= Event.make_acquire locks thread})) )
    | _, _ ->
        Some pair


  let apply_caller_thread caller_thread callee_pair =
    match Event.apply_caller_thread caller_thread callee_pair.elem.event with
    | None ->
        None
    | Some event when phys_equal event callee_pair.elem.event ->
        Some callee_pair
    | Some event ->
        Some (map ~f:(fun (elem : CriticalPairElement.t) -> {elem with event}) callee_pair)


  let is_blocking_call pair = CriticalPairElement.is_blocking_call pair.elem

  let integrate_summary_opt ~subst ~tenv ~procname ~ignore_blocking_calls lock_state call_site
      (caller_thread : ThreadDomain.t) (callee_pair : t) =
    if ignore_blocking_calls && is_blocking_call callee_pair then None
    else
      apply_subst subst callee_pair
      |> Option.bind ~f:(fun callee_pair ->
          (* the callee's release of a hold the caller took back proves nothing, see
             [LockState.release] *)
          let lock_state, _ =
            List.fold callee_pair.elem.released ~init:lock_state ~f:(fun acc lock ->
                LockState.release lock acc )
          in
          let existing_acquisitions = LockState.get_acquisitions lock_state in
          (* the substitution can make a lock held in the callee equal to the acquired one *)
          filter_out_reentrant_relocks
            (Some (tenv, procname))
            (Acquisitions.union existing_acquisitions callee_pair.elem.acquisitions)
            callee_pair
          |> Option.bind ~f:(apply_caller_thread caller_thread)
          |> Option.map ~f:(fun callee_pair ->
              let f (elem : CriticalPairElement.t) =
                { elem with
                  acquisitions= Acquisitions.union existing_acquisitions elem.acquisitions
                ; released= LockState.get_unlocked lock_state }
              in
              map ~f callee_pair ) )
      |> Option.map ~f:(fun callee_pair -> with_callsite callee_pair call_site)


  let get_earliest_lock_or_call_locs ~procname ({elem= {acquisitions}} as t) =
    Acquisitions.fold
      (fun (acq : Acquisition.t) acc ->
        let acq_locs = Acquisition.get_locs acq in
        if
          Procname.equal procname acq.elem.procname
          && Int.is_negative ([%compare: Location.t list] acq_locs acc)
        then acq_locs
        else acc )
      acquisitions
      [get_loc t]


  let make_trace ?(header = "") ?(include_acquisitions = true) top_pname
      ({elem= {acquisitions; event}; trace; loc} as pair) =
    let acquisitions_map =
      if include_acquisitions then
        Acquisitions.fold
          (fun ({elem= {procname}} as acq : Acquisition.t) acc ->
            Procname.Map.update procname
              (function None -> Some [acq] | Some acqs -> Some (acq :: acqs))
              acc )
          acquisitions Procname.Map.empty
      else Procname.Map.empty
    in
    let header_step =
      let description = F.asprintf "%s%a" header describe_pname top_pname in
      let loc = get_loc pair in
      Errlog.make_trace_element 0 loc description []
    in
    (* construct the trace segment starting at [call_site] and ending at next call *)
    let make_call_stack_step fake_first_call call_site =
      let procname = CallSite.pname call_site in
      let trace =
        Procname.Map.find_opt procname acquisitions_map
        |> Option.value ~default:[]
        (* many acquisitions can be on same line (eg, std::lock) so use stable sort
           to produce a deterministic trace *)
        |> List.stable_sort ~compare:Acquisition.compare_loc
        |> List.map ~f:Acquisition.make_trace_step
        |> List.concat
      in
      if CallSite.equal call_site fake_first_call then trace
      else
        let descr = F.asprintf "%a" ExplicitTrace.DefaultCallPrinter.pp call_site in
        let call_step = Errlog.make_trace_element 0 (CallSite.loc call_site) descr [] in
        call_step :: trace
    in
    (* construct a call stack trace with the lock acquisitions interleaved *)
    let call_stack =
      (* fake outermost call so as to include acquisitions in the top level caller *)
      let fake_first_call = CallSite.make top_pname Location.dummy in
      List.map (fake_first_call :: trace) ~f:(make_call_stack_step fake_first_call)
    in
    let endpoint_steps =
      match event with
      | LockAcquire {callsite= Some _; call_context} as event ->
          let endpoint_descr = F.asprintf "%a" Event.describe event in
          Errlog.make_trace_element 0 loc endpoint_descr [] :: call_context
      | _ ->
          let endpoint_descr = F.asprintf "%a" Event.describe event in
          [Errlog.make_trace_element 0 loc endpoint_descr []]
    in
    List.concat (([header_step] :: call_stack) @ [endpoint_steps])


  let is_uithread t = ThreadDomain.is_uithread (get_thread t)

  let can_run_in_parallel t1 t2 = ThreadDomain.can_run_in_parallel (get_thread t1) (get_thread t2)
end

module CriticalPairs = CriticalPair.FiniteSet
module NullLocs = AbstractDomain.InvertedSet (HilExp.AccessExpression)
module LazilyInitialized = AbstractDomain.FiniteSet (HilExp.AccessExpression)

(** A critical pair qualified by the set of locations known to be [null] at pair creation time. A
    blocking call pair will be dropped from the summary if any of these locations are lazily
    initialised. *)
module NullLocsCriticalPair = struct
  type t = {null_locs: NullLocs.t; pair: CriticalPair.t} [@@deriving compare]

  let pp fmt {null_locs; pair} =
    F.fprintf fmt "@[null_checks= %a; pair= %a@]" NullLocs.pp null_locs CriticalPair.pp pair
end

module NullLocsCriticalPairs = struct
  include AbstractDomain.FiniteSet (NullLocsCriticalPair)

  let with_callsite astate ~tenv ~procname ~subst ~ignore_blocking_calls lock_state null_locs
      call_site thread =
    CriticalPairs.fold
      (fun pair acc ->
        CriticalPair.integrate_summary_opt ~subst ~tenv ~procname ~ignore_blocking_calls lock_state
          call_site thread pair
        |> Option.value_map ~default:acc ~f:(fun pair -> add {null_locs; pair} acc) )
      astate empty


  let to_critical_pairs still_held_lock lazily_initialized set =
    fold
      (fun {null_locs; pair} acc ->
        if
          (not (CriticalPair.is_balanced still_held_lock pair))
          || CriticalPair.is_blocking_call pair
             &&
             (* drop a blocking call if it's qualified by a [null] location that was lazily
                   initialised at some point in this function *)
             NullLocs.exists
               (fun acc_exp -> LazilyInitialized.mem acc_exp lazily_initialized)
               null_locs
        then acc
        else CriticalPairs.add pair acc )
      set CriticalPairs.empty
end

module FlatLocks = AbstractDomain.Flat (struct
  type t = Lock.t list [@@deriving equal]

  let pp = Pp.comma_seq Lock.pp
end)

module GuardToLockMap = struct
  include AbstractDomain.InvertedMap (HilExp) (FlatLocks)

  let remove_guard astate guard = remove guard astate

  let add_guard astate ~guard ~locks = add guard (FlatLocks.v locks) astate
end

module Attribute = struct
  type t =
    | Nothing
    | ThreadGuard
    | FutureDoneGuard of HilExp.AccessExpression.t
    | FutureDoneState of bool
    | Runnable of Procname.t
    | LazyCoroutine of Procname.t * HilExp.t list
    | WorkScheduler of StarvationModels.scheduler_thread_constraint
    | Looper of StarvationModels.scheduler_thread_constraint
  [@@deriving equal]

  let top = Nothing

  let is_top = function Nothing -> true | _ -> false

  let pp fmt t =
    let pp_constr fmt c =
      StarvationModels.(
        match c with ForUIThread -> "UI" | ForNonUIThread -> "BG" | ForUnknownThread -> "Unknown" )
      |> F.pp_print_string fmt
    in
    match t with
    | Nothing ->
        F.pp_print_string fmt "Nothing"
    | ThreadGuard ->
        F.pp_print_string fmt "ThreadGuard"
    | FutureDoneGuard exp ->
        F.fprintf fmt "FutureDoneGuard(%a)" HilExp.AccessExpression.pp exp
    | FutureDoneState state ->
        F.fprintf fmt "FutureDoneState(%b)" state
    | LazyCoroutine (coroproc, _) ->
        F.fprintf fmt "LazyCoroutine(%a)" Procname.pp coroproc
    | Runnable runproc ->
        F.fprintf fmt "Runnable(%a)" Procname.pp runproc
    | WorkScheduler c ->
        F.fprintf fmt "WorkScheduler(%a)" pp_constr c
    | Looper c ->
        F.fprintf fmt "Looper(%a)" pp_constr c


  let join lhs rhs = if equal lhs rhs then lhs else Nothing

  let leq ~lhs ~rhs = equal (join lhs rhs) rhs

  let widen ~prev ~next ~num_iters:_ = join prev next
end

module AttributeDomain = struct
  include AbstractDomain.SafeInvertedMap (HilExp.AccessExpression) (Attribute)

  let is_thread_guard acc_exp t =
    find_opt acc_exp t |> Option.exists ~f:(function Attribute.ThreadGuard -> true | _ -> false)


  let is_future_done_guard acc_exp t =
    find_opt acc_exp t
    |> Option.exists ~f:(function Attribute.FutureDoneGuard _ -> true | _ -> false)


  let exit_scope vars t =
    let pred key _value =
      HilExp.AccessExpression.get_base key
      |> fst
      |> fun v -> Var.is_this v || not (List.exists vars ~f:(Var.equal v))
    in
    filter pred t
end

module ScheduledWorkItem = struct
  type t = {procname: Procname.t; loc: Location.t; thread: ThreadDomain.t} [@@deriving compare]

  let pp fmt {procname; loc; thread} =
    F.fprintf fmt "{@[procname= %a;@;loc= %a;@;thread= %a@]}" Procname.pp procname Location.pp loc
      ThreadDomain.pp thread
end

module ScheduledWorkDomain = AbstractDomain.FiniteSet (ScheduledWorkItem)
module IgnoreBlockingCalls = AbstractDomain.BooleanOr

type t =
  { ignore_blocking_calls: IgnoreBlockingCalls.t
  ; guard_map: GuardToLockMap.t
  ; reverse_guard_map: GuardToLockMap.t
  ; lock_state: LockState.t
  ; retaken: LockState.Retaken.t
  ; critical_pairs: NullLocsCriticalPairs.t
  ; attributes: AttributeDomain.t
  ; thread: ThreadDomain.t
  ; scheduled_work: ScheduledWorkDomain.t
  ; var_state: VarDomain.t
  ; field_aliases: FieldAliases.t
  ; null_locs: NullLocs.t
  ; lazily_initalized: LazilyInitialized.t
  ; return_alias: ReturnAliasDomain.t }
[@@deriving abstract_domain]

let initial =
  { ignore_blocking_calls= false
  ; guard_map= GuardToLockMap.empty
  ; reverse_guard_map= GuardToLockMap.empty
  ; lock_state= LockState.top
  ; retaken= LockState.Retaken.top
  ; critical_pairs= NullLocsCriticalPairs.empty
  ; attributes= AttributeDomain.empty
  ; thread= ThreadDomain.bottom
  ; scheduled_work= ScheduledWorkDomain.bottom
  ; var_state= VarDomain.top
  ; field_aliases= FieldAliases.top
  ; null_locs= NullLocs.empty
  ; lazily_initalized= LazilyInitialized.empty
  ; return_alias= ReturnAliasDomain.bottom }


let pp fmt astate =
  F.fprintf fmt
    "{@[guard_map= %a;@;\
     lock_state= %a;@;\
     retaken= %a;@;\
     critical_pairs= %a;@;\
     attributes= %a;@;\
     thread= %a;@;\
     scheduled_work= %a;@;\
     var_state= %a;@;\
     field_aliases= %a;@;\
     null_locs= %a\n\
     lazily_initialized= %a\n\
     return_alias= %a\n\
    \     @]}"
    GuardToLockMap.pp astate.guard_map LockState.pp astate.lock_state LockState.Retaken.pp
    astate.retaken NullLocsCriticalPairs.pp astate.critical_pairs AttributeDomain.pp
    astate.attributes ThreadDomain.pp astate.thread ScheduledWorkDomain.pp astate.scheduled_work
    VarDomain.pp astate.var_state FieldAliases.pp astate.field_aliases NullLocs.pp astate.null_locs
    LazilyInitialized.pp astate.lazily_initalized ReturnAliasDomain.pp astate.return_alias


let add_critical_pair ~tenv_opt lock_state null_locs event ~loc acc =
  let acquisitions = LockState.get_acquisitions lock_state in
  let released = LockState.get_unlocked lock_state in
  let critical_pair = CriticalPair.make ~loc ~released acquisitions event in
  CriticalPair.filter_out_reentrant_relocks tenv_opt acquisitions critical_pair
  |> Option.value_map ~default:acc ~f:(fun pair -> NullLocsCriticalPairs.add {null_locs; pair} acc)


let interproc_acquire ~tenv ~procname ~callsite ~subst ~release_held_locks summary_lock_state astate
    =
  let new_acquisitions = LockState.get_acquisitions summary_lock_state in
  let critical_pairs =
    Acquisitions.fold
      (fun acquisition acc ->
        Lock.apply_subst subst acquisition.elem.lock
        |> Option.value_map ~default:acc ~f:(fun lock ->
            let loc = CallSite.loc callsite in
            let event =
              Event.make_interprocedural_acquire callsite [lock] astate.thread
                (Acquisition.make_loc_trace acquisition)
            in
            add_critical_pair
              ~tenv_opt:(Some (tenv, procname))
              astate.lock_state astate.null_locs event ~loc acc ) )
      new_acquisitions astate.critical_pairs
  in
  (* the callee leaves a lock held that the caller does not count as held: no hold of the caller
     can be told apart from it as taken back *)
  let uncounted_hold =
    Acquisitions.exists
      (fun acquisition ->
        release_held_locks || Option.is_none (Lock.apply_subst subst acquisition.elem.lock) )
      new_acquisitions
  in
  let summary_lock_state =
    if release_held_locks then LockState.forget_held summary_lock_state else summary_lock_state
  in
  let lock_state, retaken =
    LockState.integrate_summary ~procname ~callsite ~subst ~other:summary_lock_state
      (astate.lock_state, astate.retaken)
  in
  let retaken = if uncounted_hold then LockState.Retaken.top else retaken in
  {astate with critical_pairs; lock_state; retaken}


let acquire ~tenv ({lock_state; retaken; critical_pairs; null_locs} as astate) ~procname ~loc locks
    =
  let lock_state, retaken =
    List.fold locks ~init:(lock_state, retaken) ~f:(fun acc lock ->
        LockState.acquire ~procname ~loc lock acc )
  in
  { astate with
    critical_pairs=
      (let event = Event.make_acquire locks astate.thread in
       add_critical_pair
         ~tenv_opt:(Some (tenv, procname))
         astate.lock_state null_locs event ~loc critical_pairs )
  ; lock_state
  ; retaken }


let acquire_or_restore ~tenv astate ~procname ~loc lock =
  let astate' = acquire ~tenv astate ~procname ~loc [lock] in
  LockState.restore lock (astate.lock_state, astate.retaken)
  |> Option.value_map ~default:astate' ~f:(fun (lock_state, retaken) ->
      (* cancelling a release it cannot take back still acquires the mutex *)
      let retaken = if LockState.Retaken.is_top astate'.retaken then astate'.retaken else retaken in
      {astate' with lock_state; retaken} )


let make_call_with_event new_event ~loc astate =
  if astate.ignore_blocking_calls then astate
  else
    { astate with
      critical_pairs=
        add_critical_pair ~tenv_opt:None astate.lock_state astate.null_locs new_event ~loc
          astate.critical_pairs }


let blocking_call ~callee ~loc astate =
  let new_event = Event.make_blocking_call callee astate.thread in
  make_call_with_event new_event ~loc astate


let ipc ~callee ~loc astate =
  let new_event = Event.make_ipc callee astate.thread in
  make_call_with_event new_event ~loc astate


let wait_on_monitor ~loc formals actuals astate =
  match actuals with
  | exp :: _ ->
      Lock.make formals exp
      |> Option.value_map ~default:astate ~f:(fun lock ->
          let new_event = Event.make_object_wait lock astate.thread in
          make_call_with_event new_event ~loc astate )
  | _ ->
      astate


let future_get ~callee ~loc actuals astate =
  match actuals with
  | HilExp.AccessExpression exp :: _
    when AttributeDomain.find_opt exp astate.attributes
         |> Option.exists ~f:(function Attribute.FutureDoneState x -> x | _ -> false) ->
      astate
  | HilExp.AccessExpression _ :: _ ->
      let new_event = Event.make_blocking_call callee astate.thread in
      make_call_with_event new_event ~loc astate
  | _ ->
      astate


let regex_op ~callee ~loc astate =
  let new_event = Event.make_regex_op callee astate.thread in
  make_call_with_event new_event ~loc astate


let strict_mode_call ~callee ~loc astate =
  let new_event = Event.make_strict_mode_call callee astate.thread in
  make_call_with_event new_event ~loc astate


let arbitrary_code_execution ~callee ~loc astate =
  let new_event = Event.make_arbitrary_code_exec callee astate.thread in
  make_call_with_event new_event ~loc astate


let release ?proven ({lock_state; retaken} as astate) locks =
  let lock_state, retaken =
    List.fold locks ~init:(lock_state, retaken) ~f:(fun acc l -> LockState.release ?proven l acc)
  in
  {astate with lock_state; retaken}


let unnamed_acquisition astate =
  if LockState.Retaken.is_top astate.retaken then astate
  else {astate with retaken= LockState.Retaken.top}


let add_guard ~acquire_now ~procname ~loc tenv astate guard locks =
  let astate = {astate with guard_map= GuardToLockMap.add_guard ~guard ~locks astate.guard_map} in
  if acquire_now then acquire ~tenv astate ~procname ~loc locks else astate


let remove_guard astate guard =
  GuardToLockMap.find_opt guard astate.guard_map
  |> Option.value_map ~default:astate ~f:(fun locks_opt ->
      let locks = FlatLocks.get locks_opt |> Option.value ~default:[] in
      let astate = release astate locks in
      {astate with guard_map= GuardToLockMap.remove_guard astate.guard_map guard} )


(* a moved-from guard owns nothing, so the entry moves rather than being copied; the locks
   themselves stay held, the object holding them is simply another one *)
let transfer_guard astate ~guard ~from =
  GuardToLockMap.find_opt from astate.guard_map
  |> Option.value_map ~default:astate ~f:(fun locks ->
      { astate with
        guard_map=
          GuardToLockMap.remove_guard astate.guard_map from |> GuardToLockMap.add guard locks } )


(* a reverse lock releases its caller's lock when built and takes it back when destroyed, the
   mirror of a scoped guard; the locks stay recorded so the destructor knows what to reacquire *)
let add_reverse_guard astate guard locks =
  let astate = release astate locks in
  {astate with reverse_guard_map= GuardToLockMap.add_guard ~guard ~locks astate.reverse_guard_map}


let is_reverse_guard astate guard = GuardToLockMap.mem guard astate.reverse_guard_map

let remove_reverse_guard ~tenv ~procname ~loc astate guard =
  GuardToLockMap.find_opt guard astate.reverse_guard_map
  |> Option.value_map ~default:astate ~f:(fun locks_opt ->
      let locks = FlatLocks.get locks_opt |> Option.value ~default:[] in
      (* a reverse lock hands the lock back to whoever held it on entry. If this procedure gave it
         up without ever holding it - the lock belongs to a caller, reached through a formal - then
         taking it back cancels that release instead of acquiring here. Recording an acquisition
         would make the procedure look like it leaves the lock held, and [CriticalPair.is_balanced]
         would then drop every critical pair that mentions it *)
      let astate =
        List.fold locks ~init:astate ~f:(fun astate lock ->
            acquire_or_restore ~tenv astate ~procname ~loc lock )
      in
      {astate with reverse_guard_map= GuardToLockMap.remove_guard astate.reverse_guard_map guard} )


let is_guard astate guard = GuardToLockMap.mem guard astate.guard_map

let get_guard_lock astate guard =
  GuardToLockMap.find_opt guard astate.guard_map
  |> Option.bind ~f:FlatLocks.get
  |> Option.bind ~f:(function [lock] -> Some lock | _ -> None)


let unlock_guard astate guard =
  GuardToLockMap.find_opt guard astate.guard_map
  |> Option.value_map ~default:astate ~f:(fun locks_opt ->
      FlatLocks.get locks_opt |> Option.value ~default:[] |> release astate )


let lock_guard ~procname ~loc tenv astate guard =
  match GuardToLockMap.find_opt guard astate.guard_map |> Option.bind ~f:FlatLocks.get with
  | Some locks ->
      acquire ~tenv astate ~procname ~loc locks
  | None ->
      unnamed_acquisition astate


let schedule_work loc thread_constraint astate procname =
  let thread : ThreadDomain.t =
    match (thread_constraint : StarvationModels.scheduler_thread_constraint) with
    | ForUIThread ->
        UIThread
    | ForNonUIThread ->
        BGThread
    | ForUnknownThread ->
        UnknownThread
  in
  let work_item = ScheduledWorkItem.{procname; loc; thread} in
  {astate with scheduled_work= ScheduledWorkDomain.add work_item astate.scheduled_work}


type summary =
  { is_lazy_coroutine: bool
  ; critical_pairs: CriticalPairs.t
  ; thread: ThreadDomain.t
  ; scheduled_work: ScheduledWorkDomain.t
  ; lock_state: LockState.t
  ; attributes: AttributeDomain.t
  ; return_attribute: Attribute.t
  ; return_alias: HilExp.AccessExpression.t option }

let empty_summary : summary =
  { is_lazy_coroutine= false
  ; critical_pairs= CriticalPairs.bottom
  ; thread= ThreadDomain.bottom
  ; scheduled_work= ScheduledWorkDomain.bottom
  ; lock_state= LockState.top
  ; attributes= AttributeDomain.top
  ; return_attribute= Attribute.top
  ; return_alias= None }


let pp_summary fmt (summary : summary) =
  F.fprintf fmt
    "{@[<v>is_lazy_coroutine= %b; thread= %a; return_attributes= %a; return_alias= %a;@;\
     critical_pairs=%a;@;\
     scheduled_work= %a;@;\
     lock_state= %a;@;\
     attributes= %a@]}"
    summary.is_lazy_coroutine ThreadDomain.pp summary.thread Attribute.pp summary.return_attribute
    (Pp.option HilExp.AccessExpression.pp)
    summary.return_alias CriticalPairs.pp summary.critical_pairs ScheduledWorkDomain.pp
    summary.scheduled_work LockState.pp summary.lock_state AttributeDomain.pp summary.attributes


let is_heap_loc formals acc_exp =
  match HilExp.AccessExpression.get_base acc_exp with
  | (ProgramVar pvar, _) as base when Pvar.is_global pvar || FormalMap.is_formal base formals ->
      true
  | _ ->
      false


let set_non_null formals acc_exp astate =
  if is_heap_loc formals acc_exp && NullLocs.mem acc_exp astate.null_locs then
    { astate with
      null_locs= NullLocs.remove acc_exp astate.null_locs
    ; lazily_initalized= LazilyInitialized.add acc_exp astate.lazily_initalized }
  else astate


let integrate_summary ?(release_held_locks = false) ~tenv ~procname ~lhs ~subst formals callsite
    (astate : t) (summary : summary) =
  let critical_pairs' =
    NullLocsCriticalPairs.with_callsite summary.critical_pairs ~tenv ~procname ~subst
      (astate.lock_state, astate.retaken)
      astate.null_locs callsite astate.thread ~ignore_blocking_calls:astate.ignore_blocking_calls
  in
  (* apply summary held locks *)
  let astate =
    interproc_acquire ~procname ~callsite ~subst ~tenv ~release_held_locks summary.lock_state astate
  in
  let astate =
    { astate with
      critical_pairs= NullLocsCriticalPairs.join astate.critical_pairs critical_pairs'
    ; thread= ThreadDomain.integrate_summary ~caller:astate.thread ~callee:summary.thread
    ; attributes= AttributeDomain.add lhs summary.return_attribute astate.attributes }
  in
  (* optimistically assume non-null return values, for lazy-init detection purposes *)
  set_non_null formals lhs astate


let bind_return_alias ~callee ~lhs actuals (summary : summary) (astate : t) =
  match (summary.return_alias, summary.return_attribute) with
  | Some alias, Nothing ->
      (* resolving [lhs] to the alias would hide any other return attribute attached to [lhs] *)
      ReturnAliasDomain.subst ~callee actuals alias
      |> Option.value_map ~default:astate ~f:(fun access_expr ->
          let ret_var, _ = HilExp.AccessExpression.get_base lhs in
          let var_state =
            VarDomain.set ret_var (AccessExpressionOrConst.AE access_expr) astate.var_state
          in
          {astate with var_state} )
  | _ ->
      astate


let assign_return formals ~lhs ~rhs (astate : t) =
  {astate with return_alias= ReturnAliasDomain.assign formals ~lhs ~rhs astate.return_alias}


let summary_of_astate : Procdesc.t -> t -> summary =
 fun proc_desc astate ->
  let proc_name = Procdesc.get_proc_name proc_desc in
  let attributes =
    let var_predicate =
      match proc_name with
      | Procname.Java jname when Procname.Java.is_class_initializer jname ->
          (* only keep static attributes for the class initializer *)
          fun v -> Var.is_global v
      | Procname.Java jname when Procname.Java.is_constructor jname ->
          (* only keep static attributes or ones that have [this] as their root *)
          fun v -> Var.is_this v || Var.is_global v
      | _ ->
          (* non-constructor/class initializer or non-java, don't keep any attributes *)
          Fn.const false
    in
    AttributeDomain.filter
      (fun exp _ -> HilExp.AccessExpression.get_base exp |> fst |> var_predicate)
      astate.attributes
  in
  let return_attribute =
    let return_var_exp =
      HilExp.AccessExpression.base
        (Var.of_pvar (Pvar.get_ret_pvar proc_name), Procdesc.get_ret_type proc_desc)
    in
    AttributeDomain.find_opt return_var_exp astate.attributes
    |> Option.value ~default:Attribute.Nothing
  in
  (* Interprocedural handling of guards is not implemented, so we remove guarded locks from
     summary *)
  let astate_without_guard =
    GuardToLockMap.fold (fun guard _locks acc -> unlock_guard acc guard) astate.guard_map astate
  in
  (* The frontend translates a coroutine as one procedure -- promise, return object, then the
     BODY -- so a lazy task's critical pairs are its body's, and they do not happen where the
     task is created. Record that here so callers can tell the two apart; the pairs themselves
     stay in the summary, because the body's own ordering is still checked and whoever awaits
     the task still needs them. *)
  let is_lazy_coroutine =
    (* a C++ function returning a struct gets an added return parameter and a [void] return
       type, so the task type is the last formal's pointee, not [get_ret_type] *)
    let effective_ret_typ =
      let attributes = Procdesc.get_attributes proc_desc in
      if attributes.ProcAttributes.has_added_return_param then
        List.last attributes.ProcAttributes.formals
        |> Option.value_map ~default:(Procdesc.get_ret_type proc_desc) ~f:(fun (_, typ, _) -> typ)
      else Procdesc.get_ret_type proc_desc
    in
    StarvationModels.is_lazy_coroutine_task_type effective_ret_typ
    && Procdesc.fold_instrs proc_desc ~init:false ~f:(fun found _node (instr : Sil.instr) ->
        found
        ||
        match instr with
        | Call (_, Const (Cfun callee), _, _, _) ->
            Procname.equal callee BuiltinDecl.__builtin_cxx_co_return
            || Procname.equal callee BuiltinDecl.__builtin_cxx_co_await
        | _ ->
            false )
  in
  { is_lazy_coroutine
  ; critical_pairs=
      NullLocsCriticalPairs.to_critical_pairs
        (LockState.without_retaken astate.lock_state astate.retaken)
        astate.lazily_initalized astate.critical_pairs
  ; thread= astate.thread
  ; scheduled_work= astate.scheduled_work
  ; lock_state=
      LockState.without_retaken astate_without_guard.lock_state astate_without_guard.retaken
  ; attributes
  ; return_attribute
  ; return_alias= ReturnAliasDomain.to_summary proc_desc astate.return_alias }


let remove_dead_vars (astate : t) deadvars =
  let deadvars =
    (* The liveness analysis will kill any variable (such as [this]) immediately after its
       last use. This is bad for attributes that need to live until the end of the method,
       so we restrict to SSA variables. *)
    List.rev_filter deadvars ~f:(fun (v : Var.t) ->
        match v with LogicalVar _ -> true | ProgramVar pvar -> Pvar.is_ssa_frontend_tmp pvar )
  in
  let var_state = VarDomain.exit_scope astate.var_state deadvars in
  let attributes = AttributeDomain.exit_scope deadvars astate.attributes in
  {astate with var_state; attributes}


let set_ignore_blocking_calls_flag astate = {astate with ignore_blocking_calls= true}

let fold_critical_pairs_of_summary f (summary : summary) acc =
  CriticalPairs.fold f summary.critical_pairs acc


let null_check formals exp astate =
  match HilExp.get_access_exprs exp with
  | [acc_exp] when is_heap_loc formals acc_exp ->
      {astate with null_locs= NullLocs.add acc_exp astate.null_locs}
  | _ ->
      astate

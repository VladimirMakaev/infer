(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

open! IStd
module AccessExpression = HilExp.AccessExpression
module F = Format

val apply_to_first_actual : HilExp.t list -> 'a -> f:(HilExp.access_expression -> 'a) -> 'a

val pp_exp : F.formatter -> AccessExpression.t -> unit
(** language sensitive pretty-printer *)

module Access : sig
  type t =
    | Read of {exp: AccessExpression.t}  (** Field or array read *)
    | Write of {exp: AccessExpression.t}  (** Field or array write *)
    | ContainerRead of {exp: AccessExpression.t; pname: Procname.t}  (** Read of container object *)
    | ContainerWrite of {exp: AccessExpression.t; pname: Procname.t}
        (** Write to container object *)
    | InterfaceCall of {exp: AccessExpression.t; pname: Procname.t}
        (** Call to method of interface not annotated with [@ThreadSafe] *)

  val pp : F.formatter -> t -> unit

  val get_access_exp : t -> AccessExpression.t
end

(** Overapproximation of the effect on the locks held on entry: how many of them have been released,
    and how many locks acquired since are still held *)
module LockDomain : sig
  include AbstractDomain.S

  val initial : t
  (** no lock acquired or released *)

  val acquire_lock : t -> t
  (** record acquisition of a lock *)

  val release_lock : t -> t
  (** record release of a lock, which is one held on entry if none has been acquired since *)

  val release_acquired_lock : t -> t
  (** record release of a lock acquired since entry, if any *)

  val is_locked : t -> bool
  (** whether a lock acquired since entry is held *)

  val has_released : t -> bool
  (** whether a lock held on entry has been released *)

  val is_guard_pair :
       constructor:t
    -> destructor:t
    -> acquired:AccessExpression.t option
    -> released:AccessExpression.t option
    -> caller_visible:AccessExpression.t option
    -> bool
  (** require complementary counts and three present, identical lock access expressions *)
end

(** A lock named by its address, as starvation names locks *)
module LockIdentity : sig
  type t

  val make : FormalMap.t -> HilExp.t -> t option
  (** [None] when the lock has no address that can be named, eg a local *)

  val is_stable : is_assigned_formal:(int -> bool) -> Tenv.t -> t -> bool
  (** whether the name denotes the same lock wherever it is evaluated in the procedure (see
      [AbstractAddress.is_stable]), so that releasing the lock by this name ends a hold of it *)

  val is_through_assigned_formal : is_assigned_formal:(int -> bool) -> t -> bool
  (** whether the lock is named through a formal that the procedure may assign, so that the name may
      not denote what the formal pointed to on entry *)
end

(** The identities of the locks that may be held, which over-approximate them: every lock that may
    be held either has one of these identities or is counted as anonymous, or there are too many to
    track. They only refine what [LockDomain] says about whether a lock is held, which they never
    change, and only a release known to end a hold of a lock removes its identity: a count of
    [LockDomain] that drops to zero does not. *)
module LockIds : sig
  include AbstractDomain.S

  val empty : t

  val unknown : t
  (** any lock may be held *)

  val max_count : int
  (** a lock held this many times is held at least as many times and stays held *)

  val max_identities : int
  (** beyond this many identities, the locks held are [unknown] *)

  val add_anonymous : int -> t -> t

  val add : ?n:int -> LockIdentity.t option -> t -> t
  (** the lock, or an anonymous one *)

  val remove : LockIdentity.t -> t -> t
  (** a hold of the lock ended *)

  val union : t -> t -> t

  val normalize : LockDomain.t -> t -> t
  (** with at least as many locks as are held *)

  val may_not_exclude : Tenv.t -> t -> bool
  (** whether [do_not_exclude] may hold of these locks and others, possibly once renamed into a
      caller *)

  val do_not_exclude : Tenv.t -> t -> t -> bool
  (** whether two accesses that hold these locks may still run at the same time: both sets have no
      anonymous lock, and any two locks of the two must be distinct objects (see
      [AbstractAddress.must_be_distinct]) *)

  val describe : F.formatter -> t -> unit
end

(** Abstraction of threads that may run in parallel with the current thread. NoThread <
    AnyThreadExceptSelf < AnyThread *)
module ThreadsDomain : sig
  type t =
    | NoThread
        (** No threads can run in parallel with the current thread (concretization: empty set). We
            assume this by default unless we see evidence to the contrary (annotations, use of
            locks, etc.) *)
    | AnyThreadButSelf
        (** Current thread can run in parallel with other threads, but not with a copy of itself.
            (concretization : [{ t | t \in TIDs && t != t_cur }]) *)
    | AnyThread
        (** Current thread can run in parallel with any thread, including itself (concretization:
            set of all TIDs ) *)

  val can_conflict : t -> t -> bool
  (** return true if two accesses with these thread values can run concurrently *)

  val is_any : t -> bool

  val update_for_lock_use : t -> t
  (** a lock establishes a concurrent context, while preserving known thread confinement *)
end

module OwnershipAbstractValue : sig
  type t = private
    | OwnedIf of IInt.Set.t
        (** Owned if the formals at the given indexes are owned in the caller; unconditionally owned
            if the set of formals is empty = bottom of the lattice *)
    | Unowned  (** Unowned value; top of the lattice *)

  val owned : t

  val make_owned_if : int -> t
end

(** snapshot of the relevant state at the time of a heap access: concurrent thread(s), lock(s) held,
    ownership precondition *)
module AccessSnapshot : sig
  module AccessSnapshotElem : sig
    type t =
      { access: Access.t
      ; thread: ThreadsDomain.t
      ; lock: LockDomain.t
      ; ownership_precondition: OwnershipAbstractValue.t }
  end

  include ExplicitTrace.TraceElem with type elem_t = AccessSnapshotElem.t

  val is_write : t -> bool
  (** is it a write OR a container write *)

  val is_container_write : t -> bool

  val get_loc : t -> Location.t

  val with_locks_held_on_entry : int -> t -> t
  (** the access as seen when the procedure it was recorded in starts with the given number of locks
      held *)

  val is_conditionally_owned_excluding : receiver_index:int option -> t -> bool
  (** the access is owned if the caller's actuals for the given formals are owned, and the receiver
      is not one of them: whether it races is then a property of the call site, resolved when a
      caller is analysed *)

  val is_unprotected : t -> bool
  (** return true if not protected by lock, thread, or ownership *)

  val is_protected_by_lock_only : t -> bool
  (** return true if protected by lock, but not by thread or ownership *)
end

module AccessDomain : AbstractDomain.FiniteSetS with type elt = AccessSnapshot.t

(** the identities of the locks held at each read or write of an [AccessDomain.t] that holds one *)
module AccessIds : sig
  include AbstractDomain.S

  val find : AccessSnapshot.t -> t -> LockIds.t
  (** empty if the access holds no lock, and unknown if its locks were not recorded, which is also
      how locks that can never make a report are recorded *)
end

(** the scoped guards in local variables of the procedure, the locks they manage and whether they
    own a hold of them in the [LockIds] of the state, on every path *)
module GuardIds : AbstractDomain.S

module OwnershipDomain : sig
  type t

  val empty : t

  val add : AccessExpression.t -> OwnershipAbstractValue.t -> t -> t

  val propagate_assignment : AccessExpression.t -> HilExp.t -> t -> t
end

module Attribute : sig
  type t =
    | Nothing
    | Functional  (** holds a value returned from a callee marked [@Functional] *)
    | OnMainThread  (** boolean is true if the current procedure is running on the main thread *)
    | LockHeld  (** boolean is true if a lock, not counted as held until then, is currently held *)
    | LockHeldIfZero  (** value is zero if a lock is currently held *)
    | GuardLockHeld  (** boolean is true if the lock of a guard is currently held *)
    | Synchronized  (** the object is a synchronized data structure *)
end

module AttributeMapDomain : sig
  include
    AbstractDomain.InvertedMapS with type key = AccessExpression.t and type value = Attribute.t

  val get : AccessExpression.t -> t -> Attribute.t
  (** find the [Attribute.t] associated with a given access expression or return [Attribute.bottom]
  *)

  val is_functional : t -> AccessExpression.t -> bool

  val propagate_assignment : AccessExpression.t -> HilExp.t -> t -> t
  (** propagate attributes from the leaves to the root of an RHS Hil expression *)
end

module NeverReturns : AbstractDomain.S with type t = bool

(** whether the procedure acquires or releases any lock at all *)
module TouchesLocks : AbstractDomain.S with type t = bool

(** whether analysis observed a recognized lock operation, independently of unknown calls *)
module UsesLocks : AbstractDomain.S with type t = bool

type t =
  { threads: ThreadsDomain.t  (** current thread: main, background, or unknown *)
  ; locks: LockDomain.t  (** effect on the locks held *)
  ; never_returns: NeverReturns.t
        (** boolean which is true if a [noreturn] call is always reached *)
  ; accesses: AccessDomain.t
        (** read and writes accesses performed without ownership permissions *)
  ; ownership: OwnershipDomain.t  (** map of access paths to ownership predicates *)
  ; attribute_map: AttributeMapDomain.t
        (** map of access paths to attributes such as owned, functional, ... *)
  ; return_alias: ReturnAliasDomain.t  (** what the procedure returns, if it is an access path *)
  ; touches_locks: TouchesLocks.t
  ; uses_locks: UsesLocks.t
  ; lock_ids: LockIds.t  (** the identities of the locks held *)
  ; access_ids: AccessIds.t  (** the identities of the locks held at [accesses] *)
  ; guard_ids: GuardIds.t }

include AbstractDomain.S with type t := t

val initial : t

val add_unannotated_call_access : FormalMap.t -> Procname.t -> HilExp.t list -> Location.t -> t -> t

(** same as astate, but without [attribute_map] (since these involve locals) and with the addition
    of the ownership/attributes associated with the return value as well as the set of formals which
    may escape *)
type summary =
  { threads: ThreadsDomain.t
  ; locks: LockDomain.t
  ; never_returns: NeverReturns.t
  ; accesses: AccessDomain.t
  ; return_ownership: OwnershipAbstractValue.t
  ; return_attribute: Attribute.t
  ; return_alias: AccessExpression.t option
        (** access expression over the formals or globals whose value is returned *)
  ; attributes: AttributeMapDomain.t
  ; touches_locks: TouchesLocks.t
  ; uses_locks: UsesLocks.t
  ; lock_ids: LockIds.t  (** the identities of the locks that may be held on exit *)
  ; access_ids: AccessIds.t }

val empty_summary : summary

val pp_summary : F.formatter -> summary -> unit

val astate_to_summary : Procdesc.t -> FormalMap.t -> t -> summary

val add_access : Tenv.t -> FormalMap.t -> Location.t -> is_write:bool -> t -> HilExp.t -> t

val add_container_access :
     Tenv.t
  -> FormalMap.t
  -> is_write:bool
  -> AccessPath.base
  -> Procname.t
  -> HilExp.t list
  -> Location.t
  -> t
  -> t

val add_reads_of_hilexps : Tenv.t -> FormalMap.t -> HilExp.t list -> Location.t -> t -> t

val integrate_summary :
     Tenv.t
  -> FormalMap.t
  -> is_assigned_formal:(int -> bool)
  -> is_precise:bool
  -> callee_proc_attrs:ProcAttributes.t
  -> callee_guard_evidence:bool
  -> callee_critical_helper:bool
  -> summary
  -> HilExp.access_expression
  -> Procname.t
  -> HilExp.t list
  -> Location.t
  -> t
  -> t
(** the lock identities of the callee are renamed into the caller, except those named through a
    formal of the caller that [is_assigned_formal]; unless [is_precise], eg at a virtual call, the
    callee may not be the procedure summarized and any lock may be held at its accesses and after
    the call *)

val mark_touches_locks : t -> t
(** record that this procedure acquires or releases a lock, so it may not pass its callers' lock
    credit down a chain *)

val acquire_lock : LockIdentity.t option -> t -> t
(** record the acquisition of a lock, anonymous if [None] *)

val release_lock : only_acquired:bool -> LockIdentity.t list -> t -> t
(** with [~only_acquired:true], only release a lock acquired since entry (see
    [LockDomain.release_acquired_lock]); the identities given are those of the locks known to be
    released, and no other identity is removed *)

val may_acquire_locks : LockIdentity.t option list -> t -> t
(** a try-lock may acquire these locks, anonymous for [None], which counts nothing *)

val construct_guard : Var.t option -> LockIdentity.t option list -> acquire_now:bool -> t -> t
(** a scoped guard of these locks is constructed, in the given local variable if known; without
    [acquire_now], ie with a tag such as [std::try_to_lock], it is counted as no acquisition but may
    hold its locks *)

val lock_guard : Var.t option -> t -> t

val try_lock_guard : Var.t option -> t -> t
(** the guard may lock, which counts nothing *)

val unlock_guard : only_acquired:bool -> Var.t option -> t -> t

val destroy_guard : only_acquired:bool -> count:int -> Var.t option -> t -> t
(** the destruction of a guard counted as [count] releases *)

val transfer_guard : guard:Var.t option -> from:Var.t option -> t -> t
(** the guard is constructed by moving [from] into it, counted as an acquisition *)

val forget_guards : HilExp.t list -> t -> t
(** the guards these expressions use may have changed in a way that is not known *)

val forget_lock_ids : t -> t
(** after a call whose effect on locks is not known: any lock may be held *)

val assume_lock_held : held:bool -> t -> t
(** on a branch where a lock is known to be held, or not *)

val lock_if_true : guard:bool -> HilExp.access_expression -> t -> t

val lock_if_zero : HilExp.access_expression -> t -> t

val branch_never_returns : unit -> t

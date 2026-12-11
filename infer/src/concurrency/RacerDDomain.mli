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
  [@@deriving compare]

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

  val acquire_lock_id : Fieldname.t option -> t -> t
  (** [acquire_lock], recording the coroutine mutex, as the field of the receiver holding it, if
      known *)

  val release_lock_id : Fieldname.t option -> t -> t

  val release_acquired_lock_id : Fieldname.t option -> t -> t

  type role =
    | Plain  (** every state of the analysis, and every access not below *)
    | Resumed
        (** an access of a Kotlin state machine whose resumption arms are cut, which the cut graph
            sees under an identified mutex where the full graph sees it unprotected *)
    | Shadowed  (** the unprotected access of the full graph that a [Resumed] one stands for *)

  val ids : t -> Fieldname.t list
  (** the coroutine mutexes held on every path *)

  val role : t -> role

  val with_role : role -> t -> t

  val add_ids : Fieldname.t list -> t -> t
  (** for a locked state, also list these mutexes as held on every path *)

  val held_identified : t -> Fieldname.t list option
  (** the mutexes held, if every lock held is an identified one *)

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
      ; ownership_precondition: OwnershipAbstractValue.t
      ; is_atomic: bool  (** a whole global loaded or stored by an atomic builtin *) }
  end

  include ExplicitTrace.TraceElem with type elem_t = AccessSnapshotElem.t

  val is_write : t -> bool
  (** is it a write OR a container write *)

  val is_container_write : t -> bool

  val is_atomic : t -> bool
  (** a whole global loaded or stored by an atomic builtin *)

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
end

module AccessDomain : AbstractDomain.FiniteSetS with type elt = AccessSnapshot.t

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

(** the coroutine mutexes, by the field of the receiver holding each, that the procedure may unlock
    where it does not hold them; top when it may so unlock a mutex it does not name *)
module UnheldUnlocks : sig
  include AbstractDomain.WithTop

  val empty : t

  val is_empty : t -> bool

  val mem : Fieldname.t -> t -> bool
  (** also true of top *)

  val add : Fieldname.t -> t -> t
end

type t =
  { threads: ThreadsDomain.t  (** current thread: main, background, or unknown *)
  ; locks: LockDomain.t  (** effect on the locks held *)
  ; never_returns: NeverReturns.t
        (** boolean which is true if a [noreturn] call is always reached *)
  ; accesses: AccessDomain.t
        (** read and writes accesses performed without ownership permissions *)
  ; global_accesses: AccessDomain.t
        (** reads and writes of whole global variables, kept apart from [accesses] so that they are
            only reported and never change the evidence drawn from the other accesses *)
  ; ownership: OwnershipDomain.t  (** map of access paths to ownership predicates *)
  ; attribute_map: AttributeMapDomain.t
        (** map of access paths to attributes such as owned, functional, ... *)
  ; return_alias: ReturnAliasDomain.t  (** what the procedure returns, if it is an access path *)
  ; touches_locks: TouchesLocks.t
  ; uses_locks: UsesLocks.t
  ; unheld_unlocks: UnheldUnlocks.t }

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
  ; global_accesses: AccessDomain.t
  ; return_ownership: OwnershipAbstractValue.t
  ; return_attribute: Attribute.t
  ; return_alias: AccessExpression.t option
        (** access expression over the formals or globals whose value is returned *)
  ; attributes: AttributeMapDomain.t
  ; touches_locks: TouchesLocks.t
  ; uses_locks: UsesLocks.t
  ; unheld_unlocks: UnheldUnlocks.t }

val empty_summary : summary

val pp_summary : F.formatter -> summary -> unit

val astate_to_summary : Procdesc.t -> FormalMap.t -> t -> summary

val add_access :
     ?record_whole_global:(is_write:bool -> Pvar.t -> bool)
  -> Tenv.t
  -> FormalMap.t
  -> Location.t
  -> is_write:bool
  -> t
  -> HilExp.t
  -> t
(** [record_whole_global] says whether an access to a whole global is recorded (default: all) *)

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

val add_reads_of_hilexps :
     ?record_whole_global:(is_write:bool -> Pvar.t -> bool)
  -> Tenv.t
  -> FormalMap.t
  -> HilExp.t list
  -> Location.t
  -> t
  -> t

val integrate_summary :
     FormalMap.t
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

val mark_touches_locks : t -> t
(** record that this procedure acquires or releases a lock, so it may not pass its callers' lock
    credit down a chain *)

val acquire_lock : t -> t

val acquire_lock_id : Fieldname.t option -> t -> t

val release_lock_id : ?coroutine_mutex:bool -> only_acquired:bool -> Fieldname.t option -> t -> t
(** also records an identified mutex that is not held in [unheld_unlocks], and, for a coroutine
    mutex that is not identified while every lock held is, that any may be *)

val release_lock : only_acquired:bool -> t -> t
(** with [~only_acquired:true], only release a lock acquired since entry (see
    [LockDomain.release_acquired_lock]) *)

val lock_if_true : guard:bool -> HilExp.access_expression -> t -> t

val lock_if_zero : HilExp.access_expression -> t -> t

val branch_never_returns : unit -> t

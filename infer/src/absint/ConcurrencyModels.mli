(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

open! IStd

(** effect of call plus Hil expressions being un/locked, if known *)
type lock_effect =
  | Lock of HilExp.t list  (** simultaneously acquire a list of locks *)
  | Unlock of HilExp.t list  (** simultaneously release a list of locks *)
  | LockedIfTrue of HilExp.t list  (** simultaneously attempt to acquire a list of locks *)
  | LockedIfZero of HilExp.t list
      (** simultaneously attempt to acquire a list of locks, returning zero on success *)
  | GuardConstruct of {guard: HilExp.t; locks: HilExp.t list; acquire_now: bool}
      (** mutex guard construction, acquiring all [locks] at once if [acquire_now] - clang only *)
  | GuardLock of HilExp.t  (** lock underlying mutex via guard - clang only *)
  | GuardLockedIfTrue of HilExp.t  (** lock underlying mutex if true via guard - clang only *)
  | GuardUnlock of HilExp.t  (** unlock underlying mutex via guard - clang only *)
  | GuardDestroy of HilExp.t  (** destroy guard and unlock underlying mutex - clang only *)
  | GuardTransfer of {guard: HilExp.t; from: HilExp.t}
      (** [guard] takes over the mutex of [from], which keeps none - clang only *)
  | NoEffect  (** function call has no lock-relevant effect *)

type thread = BackgroundThread | MainThread | MainThreadIfTrue | UnknownThread

val get_lock_effect : Procname.t -> HilExp.t list -> lock_effect
(** describe how this procedure behaves with respect to locking *)

val get_scoped_capability_lock_effect : Tenv.t -> Procname.t -> HilExp.t list -> lock_effect
(** the effect that the constructor or destructor of a [scoped_lockable] class declares through its
    thread-safety attribute, believed even when the function is defined because the class exists to
    hold that capability for an instance's lifetime. A defined constructor without calls or atomic
    operations is an assertion and has no acquisition effect when capture certifies that body.
    Unmarked bodies keep the conservative local-bookkeeping rule. Also returns the contracts of
    no-argument [lock] and [unlock] methods, for a tracked guard with an empty lock-state summary.
    Other ordinary annotated methods keep their body semantics. *)

val get_unmodelled_mutex_guard : Tenv.t -> Procname.t -> HilExp.t list -> lock_effect option
(** For a call to a guard method of a [folly::LockedPtr] whose [Synchronized] mutex has no lock
    model, which [get_lock_effect] does not treat as a guard: the effect of the built-in guard, when
    a constructor of that [folly::LockedPtr] class keeps a lock on every path that returns (see
    [constructor_retains_lock]). [None] otherwise, including when the mutex's lock is not defined.
*)

val constructor_retains_lock : Procname.t -> bool
(** Whether the procedure holds more locks on every path that returns than on entry, following the
    bodies of the callees it actually calls; a successful try-lock counts on the branch where it
    succeeded, and a callee without a body leaves the locks alone. *)

val is_guard_type : Tenv.t -> Typ.name -> bool
(** A built-in scope guard or a class annotated [scoped_lockable]. Uses the same built-in list and
    unmodelled-mutex exclusion as guard construction. This says nothing about an instance's state.
*)

val get_thread_assert_effect : Procname.t -> thread
(** In Java, certain methods can be used to assert execution on a specific kind of thread, or return
    a boolean equivalent to such a fact. *)

val get_current_class_and_annotated_superclasses :
  (Annot.Item.t -> bool) -> Tenv.t -> Procname.t -> (Typ.name * Typ.name list) option

val is_recursive_lock_type : Typ.name -> bool

val lock_type_recursion : Typ.name -> bool option
(** [Some recursive] when there is a lock model for this type, [None] when there is none, so that a
    caller can tell "modelled as non-recursive" from "no model, assume recursive" *)

(** Type documenting why a method is considered as annotated with a certain annotation *)
type annotation_trail =
  | DirectlyAnnotated  (** the method is directly annotated as such *)
  | Override of Procname.t  (** it overrides a method annotated in a super class *)
  | SuperClass of Typ.name  (** the method's class or a super class of that is annotated as such *)
[@@deriving compare]

val find_override_or_superclass_annotated :
  (Annot.Item.t -> bool) -> Tenv.t -> Procname.t -> annotation_trail option
(** check if a method's transitive annotations satisfy the given predicate *)

val annotated_as_worker_thread : Tenv.t -> Procname.t -> bool

val annotated_as_named_thread : Procname.t -> string option

val runs_on_ui_thread : Tenv.t -> Procname.t -> bool
(** is method not transitively annotated [@WorkerThread] and is modeled or annotated [@UIThread] or
    equivalent? *)

val is_android_lifecycle_method : Tenv.t -> Procname.t -> bool
(** is method a known Android UI thread callback (eg [Activity.onCreate]) *)

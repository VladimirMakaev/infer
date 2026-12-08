(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

open! IStd
open PulseModelsImport
open PulseBasicInterface
open PulseDomainInterface

val matchers : matcher list

val acquired_state :
     PathContext.t
  -> Location.t
  -> typ:Typ.t
  -> AbstractValue.t * ValueHistory.t
  -> AbductiveDomain.t
  -> (AbductiveDomain.t * [`Acquired | `NotAcquired | `Unknown of AbstractValue.t]) AccessResult.t
(** whether the lock object or lockable of type [typ] at this address is held by this thread, which
    locked it itself, in this procedure or in one of its callees: by a [std::unique_lock] or
    [std::shared_lock] given the mutex, by its [lock()] or a successful [try_lock()] after
    [defer_lock], by a successful [try_to_lock] or timed constructor, by the lockable's own [lock()]
    (or [lock_shared()]) or a successful [try_lock()], by a [lock_guard] or a [scoped_lock], or by
    [std::lock]; [adopt_lock] carries the mutex's proof to the lock, also after the mutex was taken
    out of another lock with [release()]. A [std::mutex] cannot be locked twice by one thread, nor
    can a [std::shared_mutex] in any mode, so then no caller of the procedure holds it. A
    [std::recursive_mutex] can be, but waiting on it releases one level only, so a caller's hold
    survives the wait; the same holds for any other lockable. This follows the mutex when a lock is
    moved or swapped.

    [`Acquired] also for an object that this procedure created, of a class whose state no model
    follows (neither a standard lock object nor a standard mutex), when nothing marked it: its state
    comes from code that no model sees, e.g. the constructor of a lock wrapper.

    [`NotAcquired] for a mutex that this thread released from a hold that a caller may have had (an
    adopted lock unlocked, then locked again, in one procedure), or a lock that was released,
    destroyed or reconstructed. [`Unknown mark] when the mark is not a constant: the lock or mutex
    comes from the caller (possibly locked or unlocked here since), or from an unknown call or an
    unmatched constructor; [mark] is 1 exactly when it is held and proven. *)

val after_lockable_method_call :
     Tenv.t
  -> PathContext.t
  -> Location.t
  -> Procname.t option
  -> (AbstractValue.t * ValueHistory.t) FuncArg.t list
  -> ret:Ident.t * Typ.t
  -> AbductiveDomain.t
  -> (ExecutionDomain.t AccessResult.t list -> ExecutionDomain.t AccessResult.t list) option
(** [after_lockable_method_call tenv path location callee args ~ret astate]: for a call in [astate]
    with no model that is [lock()], [unlock()] or [try_lock()] (or a timed variant) of a C++ class
    that declares [lock()] and [unlock()], e.g. a user-defined mutex, what to do to the results of
    the call: its body, or the unknown call that stands for it, does the locking, which is recorded
    in the object's mark as the models of the standard mutexes record theirs, from the constant mark
    that it had before the call. [unlock()] leaves a mark that is not a constant as it is instead of
    splitting on it: the object may be a lock wrapper that its constructor locked, which no model
    sees. *)

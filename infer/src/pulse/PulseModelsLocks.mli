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

val is_acquired_here : AbstractValue.t -> AbductiveDomain.t -> bool
(** whether the mutex of the lock object at this address was locked, in this procedure or in one of
    its callees, by [std::unique_lock(mutex)], which locks the mutex itself. A [std::mutex] cannot
    be locked twice by one thread, so then no caller of the procedure holds it. This follows the
    mutex when a lock is moved or swapped. Unknown (false) for a mutex that was adopted, deferred,
    tried or released, that came from the caller, or after the lock is destroyed or its storage
    reconstructed. *)

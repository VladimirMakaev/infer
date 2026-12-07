(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

open! IStd
open PulseModelsImport

val is_effect_free_lock_operation : Procname.t -> bool
(** a lock operation modelled as having no effect on the memory Pulse tracks: a [std::lock_guard] or
    [std::scoped_lock] constructor or destructor over standard mutexes, or [std::shared_mutex]'s
    [lock], [unlock], [lock_shared] and [unlock_shared], when the callee has no body *)

val matchers : matcher list

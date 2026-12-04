(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

open! IStd

val apply :
     has_usable_effects:(Procname.t -> bool)
  -> Specialization.Pulse.t
  -> Location.t
  -> PulseAbductiveDomain.t
  -> PulseAbductiveDomain.t
(** [has_usable_effects] tells whether calls to a function pointed to by a specialized value have
    effects the caller can rely on *)

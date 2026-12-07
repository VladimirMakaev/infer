(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

open! IStd
open PulseBasicInterface
open PulseDomainInterface
open PulseModelsImport

val matchers : matcher list

val forget_size_validity :
     PathContext.t
  -> Location.t
  -> Procname.t
  -> ValueOrigin.t FuncArg.t list
  -> AbductiveDomain.t
  -> AbductiveDomain.t
(** for a call that no model handles: the model's size of each container that the call receives by
    non-const pointer or reference, when it is a member function of the container or a function of
    namespace [std], may no longer be the container's size *)

val untrust_reached_by_skipped_code :
     Tenv.t
  -> PathContext.t
  -> Location.t
  -> Procname.t
  -> ValueOrigin.t FuncArg.t list
  -> AbductiveDomain.t
  -> AbductiveDomain.t
(** before a modelled call of a member of a [std] class template whose comparator, hasher or
    elements can run code the program wrote, which the model skips: the containers that code may
    reach from the arguments, the object itself excepted, stop having an exact size, here and in the
    callers *)

val keep_constructor_state :
     Tenv.t
  -> PathContext.t
  -> Location.t
  -> Procname.t
  -> ValueOrigin.t FuncArg.t list
  -> AbductiveDomain.t
  -> AbductiveDomain.t
(** after a call that no model handles to a constructor of a [std] container taking a comparator, a
    hasher or an element whose code the program wrote: keep a copy of that argument reachable from
    the container *)

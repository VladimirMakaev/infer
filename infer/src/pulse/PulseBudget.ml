(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

open! IStd
open PulseDomainInterface

(** the addresses with edges plus the addresses with attributes *)
let size_of (base : BaseDomain.t) =
  UnsafeMemory.cardinal base.BaseDomain.heap
  + UnsafeAttributes.fold (fun _ _ n -> n + 1) base.BaseDomain.attrs 0


(* counting the maps takes time linear in their size, too much to spend at every instruction, so the
   state is counted on one instruction in 16 (see {!Timer.charge_sampled}) *)
let charge_state (astate : AbductiveDomain.t) =
  if Timer.is_charging () then
    Timer.charge_sampled Timer.PulseStateAddress (fun () ->
        size_of (astate.AbductiveDomain.post :> BaseDomain.t)
        + size_of (astate.AbductiveDomain.pre :> BaseDomain.t) )


let charge_callee_post callee_post =
  if Timer.is_charging () then Timer.charge Timer.PulseCalleePostAddress (size_of callee_post)

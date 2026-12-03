(*
 * Copyright (c) Meta Platforms, Inc. and affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

open! IStd
open PulseBasicInterface

val proves_nonnull : exp:Exp.t -> cell:AbstractValue.t -> PulseAbductiveDomain.t -> bool
(** All currently selected cells, including overlapping symbolic writes, must prove non-null. *)

val with_proof_stats : (unit -> 'a) -> 'a
(** Count each analysis invocation with a direct proof once, preserving nested caller scopes. *)

val refine :
     typ:Typ.t
  -> volatile_access:bool
  -> exp:Exp.t
  -> ValueOrigin.t
  -> PulseAbductiveDomain.t
  -> (PulseAbductiveDomain.t * ValueOrigin.t) PulseAccessResult.t SatUnsat.t
(** Derive non-null from the current array cells, preserving the memory value's identity. *)

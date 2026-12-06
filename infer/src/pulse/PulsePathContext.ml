(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

open! IStd
module F = Format
open PulseBasicInterface

type t =
  { timestamp: Timestamp.t
  ; is_non_disj: bool
  ; branched_on_optimizer_value: bool
  ; unchecked_reference_bindings: bool }
[@@deriving compare, equal]

(** path contexts is metadata that do not contribute to the semantics *)
let leq ~lhs:_ ~rhs:_ = true

(** see [leq] *)
let equal_fast _ _ = true

let join
    { timestamp= ts1
    ; is_non_disj= nd1
    ; branched_on_optimizer_value= branched1
    ; unchecked_reference_bindings= unchecked1 }
    { timestamp= ts2
    ; is_non_disj= nd2
    ; branched_on_optimizer_value= branched2
    ; unchecked_reference_bindings= unchecked2 } =
  { timestamp= Timestamp.max ts1 ts2
  ; is_non_disj= nd1 || nd2
  ; branched_on_optimizer_value= branched1 || branched2
  ; unchecked_reference_bindings= unchecked1 || unchecked2 }


let is_normal _ = true

let is_exceptional _ = true

let is_executable _ = true

let is_fatal_exit _ = false

let exceptional_to_normal x = x

let is_active_loop _ = None

let pp fmt
    ({timestamp; is_non_disj; branched_on_optimizer_value; unchecked_reference_bindings}
     [@warning "+missing-record-field-pattern"] ) =
  F.fprintf fmt "timestamp= %a%s" Timestamp.pp timestamp
    (if is_non_disj then " NON-DISJUNCTIVE EXECUTION" else "") ;
  if branched_on_optimizer_value then F.pp_print_string fmt " branched on an optimizer value" ;
  if unchecked_reference_bindings then F.pp_print_string fmt " unchecked reference bindings"


let initial =
  { timestamp= Timestamp.t0
  ; is_non_disj= false
  ; branched_on_optimizer_value= false
  ; unchecked_reference_bindings= false }


let post_exec_instr path = {path with timestamp= Timestamp.incr path.timestamp}

let set_is_non_disj path = {path with is_non_disj= true}

let set_branched_on_optimizer_value path =
  if path.branched_on_optimizer_value then path else {path with branched_on_optimizer_value= true}


let set_unchecked_reference_bindings unchecked_reference_bindings path =
  if Bool.equal unchecked_reference_bindings path.unchecked_reference_bindings then path
  else {path with unchecked_reference_bindings}

(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

open! IStd
module F = Format
open PulseBasicInterface

type t = {timestamp: Timestamp.t; is_non_disj: bool; is_witness_path: bool}
[@@deriving compare, equal]

(** path contexts is metadata that do not contribute to the semantics *)
let leq ~lhs:_ ~rhs:_ = true

(** see [leq] *)
let equal_fast _ _ = true

let join {timestamp= ts1; is_non_disj= nd1; is_witness_path= w1}
    {timestamp= ts2; is_non_disj= nd2; is_witness_path= w2} =
  {timestamp= Timestamp.max ts1 ts2; is_non_disj= nd1 || nd2; is_witness_path= w1 && w2}


let is_normal _ = true

let is_exceptional _ = true

let is_executable _ = true

let is_fatal_exit _ = false

let witnesses _ = Var.Set.empty

let is_witness_path {is_witness_path} = is_witness_path

let mark_witness_path path = {path with is_witness_path= true}

let exceptional_to_normal x = x

let is_active_loop _ = None

let pp fmt ({timestamp; is_non_disj; is_witness_path} [@warning "+missing-record-field-pattern"]) =
  F.fprintf fmt "timestamp= %a%s%s" Timestamp.pp timestamp
    (if is_non_disj then " NON-DISJUNCTIVE EXECUTION" else "")
    (if is_witness_path then " WITNESS PATH" else "")


let initial = {timestamp= Timestamp.t0; is_non_disj= false; is_witness_path= false}

let post_exec_instr path = {path with timestamp= Timestamp.incr path.timestamp}

let set_is_non_disj path = {path with is_non_disj= true}

(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

open! IStd
module F = Format
open PulseBasicInterface

type t = {timestamp: Timestamp.t; is_non_disj: bool; loop_exit_seed: bool}
[@@deriving compare, equal]

(** path contexts is metadata that do not contribute to the semantics *)
let leq ~lhs:_ ~rhs:_ = true

(** see [leq] *)
let equal_fast _ _ = true

let join {timestamp= ts1; is_non_disj= nd1; loop_exit_seed= s1}
    {timestamp= ts2; is_non_disj= nd2; loop_exit_seed= s2} =
  {timestamp= Timestamp.max ts1 ts2; is_non_disj= nd1 || nd2; loop_exit_seed= s1 || s2}


let is_normal _ = true

let is_exceptional _ = true

let is_executable _ = true

let is_fatal_exit _ = false

let exceptional_to_normal x = x

let is_active_loop _ = None

let pp fmt ({timestamp; is_non_disj; loop_exit_seed} [@warning "+missing-record-field-pattern"]) =
  F.fprintf fmt "timestamp= %a%s%s" Timestamp.pp timestamp
    (if is_non_disj then " NON-DISJUNCTIVE EXECUTION" else "")
    (if loop_exit_seed then " LOOP EXIT SEED" else "")


let initial = {timestamp= Timestamp.t0; is_non_disj= false; loop_exit_seed= false}

let post_exec_instr path = {path with timestamp= Timestamp.incr path.timestamp}

let set_is_non_disj path = {path with is_non_disj= true}

let set_loop_exit_seed path = {path with loop_exit_seed= true}

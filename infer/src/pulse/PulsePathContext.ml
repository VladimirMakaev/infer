(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

open! IStd
module F = Format
open PulseBasicInterface

type t = {timestamp: Timestamp.t; is_non_disj: bool; tests: int option} [@@deriving compare, equal]

(** path contexts is metadata that do not contribute to the semantics *)
let leq ~lhs:_ ~rhs:_ = true

(** see [leq] *)
let equal_fast _ _ = true

let join {timestamp= ts1; is_non_disj= nd1; tests= t1} {timestamp= ts2; is_non_disj= nd2; tests= t2}
    =
  let tests = if [%equal: int option] t1 t2 then t1 else None in
  {timestamp= Timestamp.max ts1 ts2; is_non_disj= nd1 || nd2; tests}


let is_normal _ = true

let is_exceptional _ = true

let is_executable _ = true

let is_fatal_exit _ = false

let exceptional_to_normal x = x

let is_active_loop _ = None

let pp fmt ({timestamp; is_non_disj; tests= _} [@warning "+missing-record-field-pattern"]) =
  F.fprintf fmt "timestamp= %a%s" Timestamp.pp timestamp
    (if is_non_disj then " NON-DISJUNCTIVE EXECUTION" else "")


let initial = {timestamp= Timestamp.t0; is_non_disj= false; tests= Some 0}

let post_exec_instr path = {path with timestamp= Timestamp.incr path.timestamp}

let set_is_non_disj path = {path with is_non_disj= true}

let record_test path node =
  (* FNV-1a over the prune nodes, in 63 bits: distinct sequences of branches collide only by
     accident *)
  let digest d =
    let mixed = d lxor (node : Procdesc.Node.id :> int) in
    mixed * 0x100000001b3
  in
  {path with tests= Option.map path.tests ~f:digest}

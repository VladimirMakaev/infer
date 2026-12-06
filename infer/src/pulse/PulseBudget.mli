(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

open! IStd
open PulseDomainInterface

(** The work Pulse charges to the budget of a procedure (see {!Timer}) beyond instructions and
    pre/post pairs: the size of the state each instruction is executed on, and the size of each
    callee post applied. A procedure whose states are large spends more time per instruction, and
    these terms make the budget follow that time. *)

val charge_state : AbductiveDomain.t -> unit
(** charge executing one instruction on a disjunct with this state; the state is counted on one
    instruction in 16 and charged 16 times *)

val charge_callee_post : BaseDomain.t -> unit
(** charge applying a callee summary with this post *)

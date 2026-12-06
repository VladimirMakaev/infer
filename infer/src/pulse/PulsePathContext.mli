(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

open! IStd
open PulseBasicInterface

type t = private
  { timestamp: Timestamp.t  (** step number in an intra-procedural analysis *)
  ; is_non_disj: bool
        (** whether we are currently executing the abstract state inside the non-disjunctive
            (=over-approximate) part of the state *)
  ; branched_on_optimizer_value: bool
        (** whether this path took a branch that may depend on a value clang left to the optimizer,
            see [Pulse] *)
  ; unchecked_reference_bindings: bool
        (** set while a call is applied whose reference bindings are not to be checked, see [Pulse]
        *) }
[@@deriving compare, equal]

include AbstractDomain.Disjunct with type t := t

val join : t -> t -> t

val initial : t

val post_exec_instr : t -> t
(** call this after each step of the symbolic execution to update the path information *)

val set_is_non_disj : t -> t

val set_branched_on_optimizer_value : t -> t

val set_unchecked_reference_bindings : bool -> t -> t

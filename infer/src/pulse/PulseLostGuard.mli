(*
 * Copyright (c) Meta Platforms, Inc. and affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

open! IStd
module F = Format
module AbstractValue = PulseAbstractValue
module Timestamp = PulseTimestamp
module ValueHistory = PulseValueHistory

(** Null outputs that callers cannot have tested.

    A procedure that tests a pointer it got from a call with no body or model, and returns or writes
    null when the test fails, has a summary in which that null looks unconditional: callers have no
    way of influencing the test, so summary simplification drops it. A summary therefore lists which
    of its outputs are such nulls ([export]), a caller records them for each call that gives them
    ([witness]), and a null dereference in that caller stays latent only when the dereferenced
    pointer has the history of one of them. *)

module OutputPath : sig
  type step = Field of Fieldname.t | Deref [@@deriving compare, equal]

  (** a path from a variable of the post stack (a formal, the return value) *)
  type t = {root: Var.t; steps: step list} [@@deriving compare, equal]

  val pp : F.formatter -> t -> unit
end

type qualifier =
  | Self
      (** the disjunct dropped a null test of a fresh opaque pointer of its own, or the output came
          from such an output of a callee *)
  | IfFresh of AbstractValue.t list
      (** the disjunct tested these values of the pre against null: the output is untested in a
          caller that passes fresh opaque pointers, not tested by the caller itself, for all of them
      *)
[@@deriving compare, equal]

type export = {path: OutputPath.t; qualifier: qualifier} [@@deriving compare, equal]

type t [@@deriving compare, equal]

val empty : t

val is_empty : t -> bool

val pp : F.formatter -> t -> unit

val add_witness : location:Location.t -> timestamp:Timestamp.t -> in_call:ValueHistory.t -> t -> t
(** the call at [location] and [timestamp] gave a null output whose history in the callee is
    [in_call], and the current procedure cannot have tested it *)

val is_witnessed : t -> ValueHistory.t -> bool
(** whether a value of this history in the current procedure is one of the recorded outputs *)

val set_exports : exports:export list -> null_paths:OutputPath.t list -> t -> t

val get_exports : t -> export list

val get_null_paths : t -> OutputPath.t list

val keep_exports_null_on_some_paths_only : others:OutputPath.t list list -> t -> t
(** keep the exports that are not null in one of [others], the null outputs of the other disjuncts
    of the summary that continue normally; forget everything else *)

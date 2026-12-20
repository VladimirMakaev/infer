(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

open! IStd
module F = Format

type t = private int [@@deriving compare, equal, yojson_of]

val t0 : t

val pp : F.formatter -> t -> unit

val incr : t -> t

val max : t -> t -> t

(** A trace of timestamps: a way of recording evolution of a timestamp over the course of analysis.
    In particular, this can permit lightweight comparison of histories across interprocedural calls.
*)
type trace = private t list [@@deriving compare, equal, yojson_of]

val trace0 : t -> trace

val pp_trace : F.formatter -> trace -> unit

val add_to_trace : trace -> t -> trace

val add_to_trace_capped : max_length:int -> trace -> t -> trace
(** as [add_to_trace], keeping only the [max_length] most recent timestamps, i.e. those of the
    outermost calls *)

val trace_head : trace -> t
(** the most recent timestamp of the trace *)

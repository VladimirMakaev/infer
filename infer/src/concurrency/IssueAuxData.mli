(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

open! IStd

type t = Location.t list

val encode : t -> string
(** The form kept in the issue logs. Its bytes depend on which of the locations happen to share
    values in memory, which depends on how the summaries they come from were computed and loaded, so
    it must not be written to a report as it is: see [canonicalize]. *)

val decode : string -> t

val canonicalize : string -> string
(** [canonicalize (encode locs)] is the form written to reports: the same locations encoded without
    sharing, so that the bytes depend only on the locations. Only for [encode]'s output. *)

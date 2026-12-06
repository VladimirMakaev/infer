(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

open! IStd

(** implementations of infer commands *)

val debug : unit -> unit

val explore : unit -> unit

val help : unit -> unit

val report : unit -> unit

val summaries_to_merge : unit -> string list
(** the results directories given with --merge-summaries, as the absolute paths both the format
    check and the merge read *)

val report_diff : unit -> unit

val sem_diff : unit -> unit

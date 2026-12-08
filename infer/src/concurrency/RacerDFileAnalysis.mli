(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

open! IStd

val analyze : RacerDDomain.summary InterproceduralAnalysis.file_t -> IssueLog.t

val build_caller_index : unit -> unit
(** write the callee-to-callers table the protected-helper credit reads; once per run, before the
    analysis workers start *)

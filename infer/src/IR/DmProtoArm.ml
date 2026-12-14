(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

open! IStd

(* PROTOTYPE ONLY (design measurement, never part of a commit for review): DM_PROTO_ARM selects
   which part of the defaulted-members design runs, so that one build measures every arm. *)
let arm = lazy (Option.value (Sys.getenv "DM_PROTO_ARM") ~default:"narrow")

let is a = String.equal (Lazy.force arm) a

let translate () = is "full" || is "trans" || is "narrow"

let gates () = is "full" || is "flag" || is "narrow"

let narrow () = is "narrow"

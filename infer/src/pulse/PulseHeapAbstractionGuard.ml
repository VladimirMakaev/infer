(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

open! IStd

exception Decline

(** Heap-abstraction loss: Pulse forgets heap edges once a node has more than [pulse_recency_limit]
    of them. An auxiliary loop continuation must stop before that happens: it runs under
    [with_tracking], and a step that would forget an edge raises [Decline] instead.

    Ondemand saves the caller's keys, initializes fresh callee keys and restores the caller on
    return, so a callee analysed meanwhile is never tracked. *)
let tracking = AnalysisGlobalState.make_dls ~init:(fun () -> false)

let is_tracking () = DLS.get tracking

let before_loss () = if DLS.get tracking then raise_notrace Decline

let with_tracking ~f =
  let saved = DLS.get tracking in
  Exn.protect
    ~finally:(fun () -> DLS.set tracking saved)
    ~f:(fun () ->
      DLS.set tracking true ;
      f () )

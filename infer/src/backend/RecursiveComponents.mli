(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

open! IStd

(** The strongly connected components of the call graph recorded at capture time, so that on-demand
    analysis can compute the procedures of each recursion cycle in an order that does not depend on
    which of them is analysed first. *)

val members : Procname.t -> Procname.t list option
(** the procedures of the component of the given procedure, itself included, when it has more than
    one, in the order to compute them: by number of formals, then by procedure name, as on-demand
    analysis picks where a cycle starts *)

val force : unit -> unit
(** compute the components now, e.g. before forking analysis workers so that they share them *)

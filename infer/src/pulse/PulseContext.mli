(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

open! IStd

val proc_desc : unit -> Procdesc.t option

val is_address_taken : Pvar.t -> bool
(** whether the procedure being analyzed lets the address of the variable go anywhere: stores it,
    passes it to a call or captures it; true when no procedure is being analyzed *)

val tenv : unit -> Tenv.t option [@@warning "-unused-value-declaration"]

val tenv_exn : unit -> Tenv.t

val set_tenv_global_for_testing : Tenv.t -> unit [@@warning "-unused-value-declaration"]

val integer_widths : unit -> IntegerWidths.t option

(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

open! IStd

val proc_desc : unit -> Procdesc.t option

val creates_initializer_lists : unit -> bool
(** whether the procedure being analysed makes a braced list (calls [__infer_initializer_list]) *)

val type_of_pointer_exp : Exp.t -> Typ.t option
(** the static type of a pointer expression of the procedure being analysed, where the frontend
    records it: the type of a cast, or of the load or call that binds an identifier *)

val tenv : unit -> Tenv.t option [@@warning "-unused-value-declaration"]

val tenv_exn : unit -> Tenv.t

val set_tenv_global_for_testing : Tenv.t -> unit [@@warning "-unused-value-declaration"]

val integer_widths : unit -> IntegerWidths.t option

(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

open! IStd

(** Byte layout of C objects, for the records whose capture carries {!Struct.standard_layout}, on
    LP64 targets only. *)

type t = {size: int; align: int}

val of_typ : IntegerWidths.t -> Tenv.t -> Typ.t -> t option

val fields_of :
  IntegerWidths.t -> Tenv.t -> Typ.Name.t -> ((Struct.field * int * int) list * t) option
(** the fields of a C record with their byte offsets and sizes, and the record's own layout *)

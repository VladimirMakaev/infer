(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

open! IStd

(** Byte layout of C objects, for the records whose capture carries {!Struct.standard_layout}: the
    capture marks them only on x86-64 and AArch64 targets other than Windows. *)

type t = {size: int; align: int}

type field = {field: Struct.field; offset: int; size: int}

type cache

val create : IntegerWidths.t -> Tenv.t -> cache option
(** [None] unless the target is LP64. Layouts are computed once per cache. *)

val of_typ : cache -> Typ.t -> t option

val fields_of : cache -> Typ.Name.t -> (field list * t) option
(** the fields of a C record with their byte offsets and sizes, and the record's own layout *)

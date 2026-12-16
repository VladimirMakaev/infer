(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

open! IStd

val members : Struct.t -> Struct.field list
(** the fields of a record, without the internal ones *)

val max_cells_copied : int

val max_subobjects : int

val is_copy_modelled : Tenv.t -> Typ.Name.t -> bool
(** whether the copy of the union can be modelled cell by cell ([PulseOperations.union_copies]):
    every record it contains records its bit-fields ([Struct.has_bit_fields_marked]), it contains no
    array, and it has at most [max_cells_copied] scalar cells in at most [max_subobjects] subobjects
*)

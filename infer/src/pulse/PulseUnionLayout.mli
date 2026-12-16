(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

open! IStd

val max_cells_copied : int

val max_subobjects : int

val is_copy_modelled : Tenv.t -> Typ.Name.t -> bool
(** whether the copy of the union can be modelled cell by cell ([PulseOperations.union_copies]):
    every record it contains, base classes included, records its bit-fields
    ([Struct.has_bit_fields_marked]), it contains no array, and it has at most [max_cells_copied]
    scalar cells in at most [max_subobjects] members and records, a record counting each time it is
    reached *)

val unions_in_class : Tenv.t -> Typ.Name.t -> (Fieldname.t list * Typ.Name.t) list
(** the unions whose copy can be modelled that an object of the class holds by value, through its
    fields and base classes, with the fields that lead to them; none if the class is too deep, has
    too many records and fields, counted each time they are reached, or too many such unions to look
    at. Unions in arrays are not included. *)

(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

open! IStd

let members ({fields} : Struct.t) =
  List.filter fields ~f:(fun ({name} : Struct.field) -> not (Fieldname.is_internal name))


let max_cells_copied = 4

let max_subobjects = 16

exception Not_modelled

let is_copy_modelled tenv union_name =
  let check ((cells, objects) as budget) =
    if cells > max_cells_copied || objects > max_subobjects then raise_notrace Not_modelled ;
    budget
  in
  let rec record budget name =
    match Tenv.lookup tenv name with
    | Some struct_ when Struct.has_bit_fields_marked struct_ ->
        List.fold (members struct_) ~init:budget ~f:member
    | _ ->
        raise_notrace Not_modelled
  and member (cells, objects) (field : Struct.field) =
    let budget = check (cells, objects + 1) in
    if Struct.is_bit_field field then budget else object_ budget field.typ
  and object_ ((cells, objects) as budget) (typ : Typ.t) =
    match typ.desc with
    | Tint _ | Tfloat _ | Tptr _ ->
        check (cells + 1, objects)
    | Tstruct name ->
        record budget name
    | Tarray _ | Tvoid | Tfun _ | TVar _ ->
        raise_notrace Not_modelled
  in
  match record (0, 0) union_name with _ -> true | exception Not_modelled -> false

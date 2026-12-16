(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

open! IStd

let max_cells_copied = 4

let max_subobjects = 32

exception Not_modelled

let is_copy_modelled tenv union_name =
  let check ((cells, objects) as budget) =
    if cells > max_cells_copied || objects > max_subobjects then raise_notrace Not_modelled ;
    budget
  in
  (* every record counts each time it is reached, an empty base among them, so that the walk is
     bounded even when bases are shared *)
  let rec record (cells, objects) name =
    let budget = check (cells, objects + 1) in
    match Tenv.lookup tenv name with
    | Some ({fields; supers} as struct_) when Struct.has_bit_fields_marked struct_ ->
        let budget = List.fold supers ~init:budget ~f:record in
        List.fold fields ~init:budget ~f:member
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


let max_class_depth = 8

let max_class_subobjects = 256

let max_unions_in_class = 8

let unions_in_class tenv class_name =
  (* the unions of each record, relative to it, computed once per record; every record reached and
     every field counts, a record reached again or an empty base among them *)
  let records = ref Typ.Name.Map.empty in
  let subobjects = ref 0 in
  let count () =
    incr subobjects ;
    if !subobjects > max_class_subobjects then raise_notrace Not_modelled
  in
  let rec of_record depth name =
    count () ;
    if depth > max_class_depth then raise_notrace Not_modelled ;
    match Typ.Name.Map.find_opt name !records with
    | Some unions ->
        unions
    | None ->
        let unions =
          match Tenv.lookup tenv name with
          | None ->
              []
          | Some {fields; supers} ->
              List.concat_map supers ~f:(of_record (depth + 1))
              @ List.concat_map fields ~f:(fun ({name= field; typ} : Struct.field) ->
                  count () ;
                  match typ.desc with
                  | Tstruct field_class when Typ.Name.is_union field_class ->
                      if is_copy_modelled tenv field_class then [([field], field_class)] else []
                  | Tstruct field_class ->
                      of_record (depth + 1) field_class
                      |> List.map ~f:(fun (fields, union_name) -> (field :: fields, union_name))
                  | Tint _ | Tfloat _ | Tvoid | Tfun _ | Tptr _ | Tarray _ | TVar _ ->
                      [] )
        in
        (* the unions of a base reached twice are there twice: bound the paths too *)
        if List.length unions > max_unions_in_class then raise_notrace Not_modelled ;
        records := Typ.Name.Map.add name unions !records ;
        unions
  in
  match of_record 0 class_name with unions -> unions | exception Not_modelled -> []

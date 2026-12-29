(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

open! IStd

(** Translate an enumeration declaration by adding it to the tenv and *)

(** translating the code and adding it to a fake procdesc *)

(*Check if the constant is in the map, in which case that means that all the *)
(* contants of this enum are in the map, by invariant. Otherwise, add the constant *)
(* to the map. *)
let add_enum_constant_to_map_if_needed decl_pointer pred_decl_opt =
  try
    ignore (CAst_utils.get_enum_constant_exp_exn decl_pointer) ;
    true
  with Not_found_s _ | Stdlib.Not_found ->
    CAst_utils.add_enum_constant decl_pointer pred_decl_opt ;
    false


(** the type of the values of an enumeration, as the plugin exports it from the definition: its
    fixed underlying type; in C its compatible integer type; for a C++ enumeration without a fixed
    type, the type its values are promoted to, which is [int] unless an enumerator does not fit in
    [int]; [int] when it has none, as an enumeration never defined without a fixed type *)
let value_type_desc (edi : Clang_ast_t.enum_decl_info) : Typ.desc =
  let open Clang_ast_t in
  let builtin_desc kind : Typ.desc =
    match (CType_to_sil_type.type_of_builtin_type_kind kind).desc with
    | Tint _ as desc ->
        desc
    | _ ->
        Tint IInt
  in
  match edi.edi_value_type with
  | Some {qt_type_ptr= Clang_ast_extend.Builtin kind} ->
      builtin_desc kind
  | Some {qt_type_ptr} -> (
    match CAst_utils.get_desugared_type qt_type_ptr with
    | Some (BuiltinType (_, kind)) ->
        builtin_desc kind
    | _ ->
        Tint IInt )
  | None ->
      Tint IInt


(* Add the constants of this enum to the map if they are not in the map yet *)
let enum_decl decl =
  let open Clang_ast_t in
  let get_constant_decl_ptr decl =
    match decl with
    | EnumConstantDecl (decl_info, _, _, _) ->
        decl_info.di_pointer
    | _ ->
        assert false
  in
  let rec add_enum_constants_to_map decl_list =
    match decl_list with
    | decl :: pred_decl :: rest ->
        let decl_pointer = get_constant_decl_ptr decl in
        let pred_decl_pointer = get_constant_decl_ptr pred_decl in
        if not (add_enum_constant_to_map_if_needed decl_pointer (Some pred_decl_pointer)) then
          add_enum_constants_to_map (pred_decl :: rest)
    | [decl] ->
        let decl_pointer = get_constant_decl_ptr decl in
        ignore (add_enum_constant_to_map_if_needed decl_pointer None)
    | _ ->
        ()
  in
  match decl with
  | EnumDecl (_, _, type_ptr, decl_list, _, _, edi) ->
      add_enum_constants_to_map (List.rev decl_list) ;
      let sil_desc = value_type_desc edi in
      CAst_utils.update_sil_types_map type_ptr sil_desc ;
      sil_desc
  | _ ->
      assert false


let add_enum_of_constant enum_constant_pointer =
  IInt.Hash.find_opt ClangPointers.enum_constant_to_enum_table enum_constant_pointer
  |> Option.iter ~f:(fun decl -> ignore (enum_decl decl))

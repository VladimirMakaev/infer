(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

open! IStd

let unrolled_array_length (typ : Typ.t) =
  let limit = IntLit.of_int Config.clang_compound_literal_init_limit in
  (* a zero-length dimension makes the total number of elements zero: check every dimension *)
  let rec num_elements (typ : Typ.t) =
    match typ.desc with
    | Tarray {elt; length= Some length} when IntLit.leq length limit ->
        Option.map (num_elements elt) ~f:(IntLit.mul length)
    | Tarray _ ->
        None
    | _ ->
        Some IntLit.one
  in
  match (typ.desc, num_elements typ) with
  | Tarray {length= Some length}, Some n when IntLit.leq n limit ->
      Some (IntLit.to_int_exn length)
  | _ ->
      None


(* nested structs and arrays of structs multiply the number of copies: bound the size of the
   unrolled copy *)
let max_scalar_copies = 16

(** the number of scalar copies of an unrolled copy of [typ], at most [max_scalar_copies + 1] *)
let rec count_scalar_copies tenv (typ : Typ.t) =
  let saturate n = Int.min n (max_scalar_copies + 1) in
  match (typ.desc, unrolled_array_length typ) with
  | Tstruct ((CStruct _ | CUnion _ | CppClass _) as struct_name), _ -> (
    match Tenv.lookup tenv struct_name with
    | Some {Struct.fields} ->
        List.fold fields ~init:0 ~f:(fun n (field : Struct.field) ->
            saturate (n + count_scalar_copies tenv field.typ) )
    | None ->
        1 )
  | Tarray {elt}, Some length ->
      saturate (length * count_scalar_copies tenv elt)
  | _ ->
      1


let is_copy_unrolled tenv typ = count_scalar_copies tenv typ <= max_scalar_copies

(** the copies of the array members of a class add up in its copy constructors and assignment
    operators: they are unrolled only if they copy at most [max_scalar_copies] values together *)
let are_array_members_unrolled tenv class_name =
  Tenv.lookup tenv class_name
  |> Option.for_all ~f:(fun {Struct.fields} ->
      List.sum
        (module Int)
        fields
        ~f:(fun ({typ} : Struct.field) ->
          if Option.is_some (unrolled_array_length typ) then count_scalar_copies tenv typ else 0 )
      <= max_scalar_copies )


let rec member_class_name (exp : Exp.t) =
  match exp with
  | Lindex (exp, _) ->
      member_class_name exp
  | Lfield (_, field_name, _) ->
      Some (Fieldname.get_class_name field_name)
  | _ ->
      None


let unrolled_copy_length tenv ?dest typ =
  Option.filter (unrolled_array_length typ) ~f:(fun _ ->
      is_copy_unrolled tenv typ
      && Option.for_all (Option.bind dest ~f:member_class_name) ~f:(are_array_members_unrolled tenv) )


let unrolled_member_array_length tenv exp typ =
  if Option.is_some (member_class_name exp) then unrolled_copy_length tenv ~dest:exp typ else None


let rec copy tenv ~unroll loc e1 e2 (typ : Typ.t) rev_acc =
  let copy_whole rev_acc =
    let id = Ident.create_fresh Ident.knormal in
    Sil.Store {e1; typ; e2= Exp.Var id; loc} :: Sil.Load {id; e= e2; typ; loc} :: rev_acc
  in
  match (typ.desc, unrolled_array_length typ) with
  | Tstruct ((CStruct _ | CUnion _ | CppClass _) as struct_name), _ ->
      copy_fields tenv ~unroll loc e1 e2 typ struct_name rev_acc
  | Tarray {elt}, Some length when unroll ->
      (* copying an array as a whole does not copy its elements, which are separate from it, but
         some analyses, such as bufferoverrun, model arrays as a whole *)
      List.fold (List.init length ~f:Fn.id) ~init:(copy_whole rev_acc) ~f:(fun rev_acc i ->
          let mk_index e = Exp.Lindex (e, Exp.int (IntLit.of_int i)) in
          copy tenv ~unroll loc (mk_index e1) (mk_index e2) elt rev_acc )
  | _ ->
      copy_whole rev_acc


and copy_fields tenv ~unroll loc e1 e2 typ struct_name rev_acc =
  let {Struct.fields} = Option.value_exn (Tenv.lookup tenv struct_name) in
  List.fold fields ~init:rev_acc ~f:(fun rev_acc {Struct.name= field_name; typ= field_typ} ->
      let mk_field e = Exp.Lfield ({exp= e; is_implicit= false}, field_name, typ) in
      copy tenv ~unroll loc (mk_field e1) (mk_field e2) field_typ rev_acc )


let struct_copy tenv loc e1 e2 ~typ ~struct_name =
  if Exp.equal e1 e2 then []
  else copy_fields tenv ~unroll:(is_copy_unrolled tenv typ) loc e1 e2 typ struct_name [] |> List.rev


let array_copy tenv loc e1 e2 ~typ =
  if Exp.equal e1 e2 then []
  else copy tenv ~unroll:(is_copy_unrolled tenv typ) loc e1 e2 typ [] |> List.rev


(** Pulse models the storage of some unions as a whole (see [__infer_union_zero_storage]): the
    unions that set their own initial value and all of whose members are all-zero bytes when they
    are zero. *)
module Union = struct
  let as_cpp_union (decl : Clang_ast_t.decl) =
    match decl with
    | CXXRecordDecl (_, _, _, _, _, `TTK_Union, _, _)
    | ClassTemplateSpecializationDecl (_, _, _, _, _, `TTK_Union, _, _, _, _, _) ->
        Some decl
    | _ ->
        None


  let parent_union (di : Clang_ast_t.decl_info) =
    Option.bind (CAst_utils.get_decl_opt di.di_parent_pointer) ~f:as_cpp_union


  let members union_decl =
    Clang_ast_proj.get_decl_context_tuple union_decl |> Option.value_map ~f:fst ~default:[]


  (* a member has a default member initializer, or a constructor written in the source initializes a
     member *)
  let initializes_itself union_decl =
    let open Clang_ast_t in
    List.exists (members union_decl) ~f:(function
      | FieldDecl (_, _, _, {fldi_init_expr= Some _}) ->
          true
      | CXXConstructorDecl ({di_is_implicit= false}, _, _, _, {xmdi_cxx_ctor_initializers= _ :: _})
        ->
          true
      | _ ->
          false )


  (** The SIL zero of every scalar of [typ] is its all-zero object representation: integers (enums
      and [bool] included), floating-point numbers and raw pointers. A pointer to member is not: a
      null pointer to data member is all ones on the Itanium ABI. SIL has no type for it ([Tvoid]),
      so a type containing one is rejected, as are types SIL cannot describe. *)
  let rec has_zero_representation tenv ~depth (typ : Typ.t) =
    match typ.desc with
    | Tint _ | Tfloat _ | Tptr (_, Pk_pointer) ->
        true
    | Tarray {elt; length= Some _} ->
        has_zero_representation tenv ~depth elt
    | Tstruct name when depth > 0 -> (
      match Tenv.lookup tenv name with
      | Some {fields= _ :: _ as fields; supers= []} ->
          List.for_all fields ~f:(fun ({typ} : Struct.field) ->
              has_zero_representation tenv ~depth:(depth - 1) typ )
      | _ ->
          false )
    | _ ->
        false


  let is_modelled tenv union_decl =
    initializes_itself union_decl
    &&
    let union_name = CType_decl.get_record_typename ~tenv union_decl in
    match Tenv.lookup tenv union_name with
    | Some {fields= _ :: _ as fields} ->
        List.for_all fields ~f:(fun ({typ} : Struct.field) ->
            has_zero_representation tenv ~depth:8 typ )
    | _ ->
        false


  let covers_storage union_decl (member : Clang_ast_t.decl_ref) =
    let open Clang_ast_t in
    let size_of_member = ref None in
    let sizes =
      List.filter_map (members union_decl) ~f:(function
        | FieldDecl (_, {ni_name; ni_qual_name}, _, {fldi_bit_width_expr= Some _})
          when String.is_empty ni_name || List.hd ni_qual_name |> Option.exists ~f:String.is_empty
          ->
            (* an unnamed bit-field is padding, not a member *)
            None
        | FieldDecl ({di_pointer}, _, _, {fldi_union_member_size}) ->
            if Int.equal di_pointer member.dr_decl_pointer then
              size_of_member := fldi_union_member_size ;
            Some fldi_union_member_size
        | _ ->
            None )
    in
    match !size_of_member with
    | None ->
        false
    | Some member_size ->
        List.for_all sizes ~f:(function Some size -> size <= member_size | None -> false)


  let zero_initializer_covers tenv ~union_typ (member : Clang_ast_t.decl_ref) =
    match CAst_utils.get_decl member.dr_decl_pointer with
    | Some (FieldDecl (di, _, _, {fldi_bit_width_expr= None})) -> (
      match parent_union di with
      | Some union_decl ->
          Typ.Name.equal (CType_decl.get_record_typename ~tenv union_decl) union_typ
          && is_modelled tenv union_decl && covers_storage union_decl member
      | None ->
          false )
    | _ ->
        false


  let of_implicit_copy tenv (method_decl : Clang_ast_t.decl) =
    let union_of di = parent_union di |> Option.filter ~f:(is_modelled tenv) |> Option.is_some in
    match method_decl with
    | CXXConstructorDecl (di, _, _, _, _)
      when di.di_is_implicit
           && ( CMethodProperties.is_cpp_copy_ctor method_decl
              || CMethodProperties.is_cpp_move_ctor method_decl ) ->
        union_of di
    | CXXMethodDecl (di, _, _, _, _)
      when CMethodProperties.is_cpp_implicit_union_assignment method_decl ->
        union_of di
    | _ ->
        false
end

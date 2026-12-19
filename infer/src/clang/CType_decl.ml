(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

open! IStd

(** Processes types and record declarations by adding them to the tenv *)

module BuildMethodSignature = struct
  let get_class_parameter_name method_kind =
    match method_kind with
    | ClangMethodKind.CPP_INSTANCE ->
        Some (Mangled.from_string CFrontend_config.this)
    | ClangMethodKind.OBJC_INSTANCE ->
        Some (Mangled.from_string CFrontend_config.self)
    | _ ->
        None


  let param_type_of_qual_type ?(is_cpp_const_member_function = false) qual_type_to_sil_type tenv
      name qual_type =
    let typ = qual_type_to_sil_type tenv qual_type in
    let is_pointer_to_const = CType.is_pointer_to_const qual_type in
    (* non-static member functions declared as const cannot modify their this*
       object parameter, hence should have pointer to const type
       https://en.cppreference.com/w/cpp/language/member_functions *)
    let typ =
      if Mangled.is_this name && is_cpp_const_member_function then Typ.set_ptr_to_const typ else typ
    in
    let annot = CAst_utils.sil_annot_of_type qual_type in
    CMethodSignature.mk_param_type ~is_pointer_to_const ~annot name typ


  let get_class_param qual_type_to_sil_type tenv method_decl =
    let aux ~is_cpp_const_member_function parent_pointer =
      let method_kind = CMethodProperties.get_method_kind method_decl in
      match method_kind with
      | ClangMethodKind.CPP_INSTANCE | ClangMethodKind.OBJC_INSTANCE -> (
        match (get_class_parameter_name method_kind, parent_pointer) with
        | Some name, Some parent_pointer ->
            let qual_type = CAst_utils.qual_type_of_decl_ptr parent_pointer in
            let pointer_qual_type = Ast_expressions.create_pointer_qual_type qual_type in
            Some
              (param_type_of_qual_type ~is_cpp_const_member_function qual_type_to_sil_type tenv name
                 pointer_qual_type )
        | _ ->
            None )
      | _ ->
          None
    in
    let open Clang_ast_t in
    match method_decl with
    | FunctionDecl _ | BlockDecl _ ->
        None
    | CXXMethodDecl (decl_info, _, _, _, cmdi) ->
        aux ~is_cpp_const_member_function:cmdi.Clang_ast_t.xmdi_is_const decl_info.di_parent_pointer
    | CXXConstructorDecl (decl_info, _, _, _, _)
    | CXXConversionDecl (decl_info, _, _, _, _)
    | CXXDestructorDecl (decl_info, _, _, _, _)
    | ObjCMethodDecl (decl_info, _, _) ->
        aux ~is_cpp_const_member_function:false decl_info.di_parent_pointer
    | _ ->
        raise CFrontend_errors.Invalid_declaration


  let should_add_return_param return_type =
    match return_type.Typ.desc with Tstruct _ -> true | _ -> false


  let get_return_type_and_param_type qual_type_to_sil_type tenv ~block_return_type method_decl =
    let return_qual_type =
      match block_return_type with
      | Some return_type ->
          CType.return_type_of_function_type return_type
      | None ->
          CMethodProperties.get_return_type method_decl
    in
    let return_typ = qual_type_to_sil_type tenv return_qual_type in
    let return_param =
      if should_add_return_param return_typ then
        let name = Mangled.from_string CFrontend_config.return_param in
        let return_qual_type = Ast_expressions.create_pointer_qual_type return_qual_type in
        Some (param_type_of_qual_type qual_type_to_sil_type tenv name return_qual_type)
      else None
    in
    (return_typ, return_qual_type, return_param)


  (** Returns parameters of a function/method. They will have following order:

      + normal parameters
      + return parameter (optional) *)
  let get_parameters qual_type_to_sil_type tenv ~block_return_type method_decl =
    let open Clang_ast_t in
    let par_to_ms_par index par =
      match par with
      | ParmVarDecl (decl_info, name_info, qt, var_decl_info) ->
          let method_decl_info = Clang_ast_proj.get_decl_tuple method_decl in
          let _, name =
            CGeneral_utils.get_var_name_mangled method_decl_info name_info var_decl_info
          in
          let typ =
            ( match CAst_utils.get_decl_from_typ_ptr qt.qt_type_ptr with
              | Some (CXXRecordDecl _) | Some (ClassTemplateSpecializationDecl _) ->
                  Ast_expressions.create_reference_qual_type qt
              | _ ->
                  qt )
            |> qual_type_to_sil_type tenv
          in
          let is_pointer_to_const = CType.is_pointer_to_const qt in
          let is_reference = CType.is_reference_type qt in
          let is_no_escape_block_arg = CAst_utils.is_no_escape_block_arg par in
          let is_declared_unused =
            List.exists decl_info.di_attributes ~f:(function `UnusedAttr _ -> true | _ -> false)
          in
          let annot =
            let fd_ownership =
              if
                List.exists decl_info.di_attributes ~f:(function
                  | `AnnotateAttr (_, annotation) ->
                      String.equal annotation Annotations.takes_fd_ownership
                  | _ ->
                      false )
              then [{Annot.class_name= Annotations.takes_fd_ownership; parameters= []}]
              else []
            in
            let annot = fd_ownership @ CAst_utils.sil_annot_of_type qt in
            if
              (not (Annotations.ia_is_nonnull annot))
              && CType.is_pointer_type qt
              && CAst_utils.is_nonnull_param method_decl ~index par
            then {Annot.class_name= Annotations.nonnull_parameter; parameters= []} :: annot
            else annot
          in
          CMethodSignature.mk_param_type name typ ~is_pointer_to_const ~is_reference ~annot
            ~is_no_escape_block_arg ~is_declared_unused
      | _ ->
          raise CFrontend_errors.Invalid_declaration
    in
    let params = List.mapi ~f:par_to_ms_par (CMethodProperties.get_param_decls method_decl) in
    let return_param =
      Option.to_list
        ( get_return_type_and_param_type qual_type_to_sil_type tenv ~block_return_type method_decl
        |> trd3 )
    in
    params @ return_param


  let structured_binding_var_typ qual_type_to_sil_type tenv qual_type binding_info =
    let typ = qual_type_to_sil_type tenv qual_type in
    (* the fields of a struct can be references, and so can the elements of a tuple-like type, eg
       for [std::tuple<int&>], in which case the binding names the referenced object *)
    let strip_reference typ =
      match typ.Typ.desc with
      | Tptr (typ, (Pk_lvalue_reference | Pk_rvalue_reference)) ->
          typ
      | _ ->
          typ
    in
    match CAst_utils.get_structured_binding qual_type binding_info with
    | Some (BindingTemporary {qual_type}) ->
        qual_type_to_sil_type tenv qual_type
    | Some BindingReference ->
        Typ.mk (Tptr (strip_reference typ, Pk_lvalue_reference))
    | Some (BindingAlias | BindingExpr _) ->
        strip_reference typ
    | None ->
        typ


  let type_of_captured_var qual_type_to_sil_type tenv ~is_block_inside_objc_class_method decl_ref =
    match decl_ref with
    | {Clang_ast_t.dr_name= Some {Clang_ast_t.ni_name}} ->
        (* In Objective-C class methods, self is not the standard self instance, since in this
           context we don't have an instance. Instead it is used to get the class of the method.
           We translate this variables in a different way than normal, we don't treat them as
           variables in Sil, instead we remove them and get the class directly in the frontend.
           For that reason, we shouldn't add them as captured variables of blocks, since they
           don't appear anywhere else in the translation. *)
        if is_block_inside_objc_class_method && String.equal ni_name CFrontend_config.self then None
        else
          Some
            ( match CAst_utils.get_decl decl_ref.Clang_ast_t.dr_decl_pointer with
            | Some (BindingDecl (_, _, qual_type, binding_info)) ->
                structured_binding_var_typ qual_type_to_sil_type tenv qual_type binding_info
            | _ ->
                Option.value_exn decl_ref.Clang_ast_t.dr_qual_type |> qual_type_to_sil_type tenv )
    | _ ->
        assert false


  let types_of_captured_vars qual_type_to_sil_type tenv meth_decl =
    let captured_vars = CMethodProperties.get_block_captured_variables meth_decl in
    let is_block =
      ClangMethodKind.equal (CMethodProperties.get_method_kind meth_decl) ClangMethodKind.BLOCK
    in
    let is_block_inside_objc_class_method =
      is_block && CMethodProperties.is_inside_objc_class_method meth_decl
    in
    List.map ~f:(fun cv -> Option.value_exn cv.Clang_ast_t.bcv_variable) captured_vars
    |> List.filter_map
         ~f:(type_of_captured_var qual_type_to_sil_type tenv ~is_block_inside_objc_class_method)


  (** get return type of the function and optionally type of function's return parameter *)
  let get_return_val_and_param_types qual_type_to_sil_type tenv ~block_return_type method_decl =
    let return_typ, return_qual_type, return_param_type =
      get_return_type_and_param_type qual_type_to_sil_type tenv ~block_return_type method_decl
    in
    let is_ret_typ_pod = CGeneral_utils.is_type_pod return_qual_type in
    match return_param_type with
    | Some _ ->
        ( StdTyp.void
        , Some (CType.add_pointer_to_typ return_typ)
        , Annot.Item.empty
        , true
        , is_ret_typ_pod )
    | None ->
        let return_typ_annot = CAst_utils.sil_annot_of_return_type method_decl return_qual_type in
        (return_typ, None, return_typ_annot, false, is_ret_typ_pod)


  let is_requires_capability_attr = function `RequiresCapabilityAttr _ -> true | _ -> false

  let rec requires_capability_attrs_of_overridden_methods method_decl =
    let open Clang_ast_t in
    match method_decl with
    | CXXMethodDecl (_, _, _, _, {xmdi_overriden_methods})
    | CXXConversionDecl (_, _, _, _, {xmdi_overriden_methods})
    | CXXDestructorDecl (_, _, _, _, {xmdi_overriden_methods}) ->
        List.concat_map xmdi_overriden_methods ~f:(fun {dr_decl_pointer} ->
            match CAst_utils.get_decl dr_decl_pointer with
            | None ->
                []
            | Some base -> (
                let base_attributes = (Clang_ast_proj.get_decl_tuple base).di_attributes in
                match List.filter base_attributes ~f:is_requires_capability_attr with
                | [] ->
                    requires_capability_attrs_of_overridden_methods base
                | attributes ->
                    attributes ) )
    | _ ->
        []


  let method_signature_of_decl qual_type_to_sil_type tenv method_decl ?block_return_type
      ?(block_as_arg_attributes = None) procname =
    let decl_info = Clang_ast_proj.get_decl_tuple method_decl in
    let loc = decl_info.Clang_ast_t.di_source_range in
    let ret_type, return_param_typ, ret_typ_annot, has_added_return_param, is_ret_type_pod =
      get_return_val_and_param_types qual_type_to_sil_type tenv ~block_return_type method_decl
    in
    let is_ret_constexpr = CMethodProperties.is_constexpr method_decl in
    let method_kind = CMethodProperties.get_method_kind method_decl in
    let pointer_to_parent = decl_info.di_parent_pointer in
    let class_param = get_class_param qual_type_to_sil_type tenv method_decl in
    let params = get_parameters qual_type_to_sil_type tenv ~block_return_type method_decl in
    let attributes =
      let attributes = decl_info.Clang_ast_t.di_attributes in
      (* clang checks a virtual call against the declaration it calls, so an override that does
         not repeat [REQUIRES] is still called with the locks required by the overridden method *)
      if List.exists attributes ~f:is_requires_capability_attr then attributes
      else attributes @ requires_capability_attrs_of_overridden_methods method_decl
    in
    let is_cpp_const_member_fun = CMethodProperties.is_cpp_const_member_fun method_decl in
    let is_cpp_virtual = CMethodProperties.is_cpp_virtual method_decl in
    let is_override = CMethodProperties.is_override method_decl in
    let is_cpp_copy_assignment = CMethodProperties.is_cpp_copy_assignment method_decl in
    let is_cpp_copy_ctor = CMethodProperties.is_cpp_copy_ctor method_decl in
    let is_cpp_coroutine = CMethodProperties.is_cpp_coroutine method_decl in
    let is_cpp_move_ctor = CMethodProperties.is_cpp_move_ctor method_decl in
    let is_static_ctor = CMethodProperties.is_static_ctor method_decl in
    let is_cpp_deleted = CMethodProperties.is_cpp_deleted method_decl in
    let is_cpp_implicit = CAst_utils.is_cpp_implicit_decl method_decl in
    let is_no_return = CMethodProperties.is_no_return method_decl in
    let is_variadic = CMethodProperties.is_variadic method_decl in
    let access = decl_info.Clang_ast_t.di_access in
    let pointer_to_property_opt = CMethodProperties.get_pointer_to_property method_decl in
    { CMethodSignature.name= procname
    ; access
    ; class_param
    ; params
    ; is_cpp_const_member_fun
    ; is_cpp_copy_assignment
    ; is_cpp_copy_ctor
    ; is_cpp_coroutine
    ; cpp_constructor_is_nothrow= CMethodProperties.cpp_constructor_is_nothrow method_decl
    ; is_cpp_move_ctor
    ; is_static_ctor
    ; is_cpp_deleted
    ; is_cpp_implicit
    ; ret_type= (ret_type, ret_typ_annot)
    ; is_ret_type_pod
    ; is_ret_constexpr
    ; has_added_return_param
    ; attributes
    ; loc
    ; method_kind
    ; is_cpp_virtual
    ; is_override
    ; block_as_arg_attributes
    ; is_no_return
    ; is_variadic
    ; pointer_to_parent
    ; pointer_to_property_opt
    ; return_param_typ }


  let method_signature_body_of_decl qual_type_to_sil_type tenv method_decl ?block_return_type
      ?block_as_arg_attributes procname =
    let body = CMethodProperties.get_method_body method_decl in
    let init_list_instrs = CMethodProperties.get_init_list_instrs method_decl in
    let ms =
      method_signature_of_decl qual_type_to_sil_type tenv method_decl ?block_return_type
        ?block_as_arg_attributes procname
    in
    (ms, body, init_list_instrs)
end

let get_struct_decls decl =
  Clang_ast_proj.get_decl_context_tuple decl |> Option.value_map ~f:fst ~default:[]


(* A class that declares a destructor or a copy operation has no implicit move operations, so it
   only has the ones it declares. A deleted move operation is no better: [std::move] then does not
   compile. *)
let has_no_move_operations struct_decl =
  let open Clang_ast_t in
  let user_declared =
    List.filter (get_struct_decls struct_decl) ~f:(fun decl ->
        not (CAst_utils.is_cpp_implicit_decl decl) )
  in
  let is_move_assignment decl =
    match decl with
    | CXXMethodDecl
        (_, {ni_name= "operator="}, _, {fdi_parameters= [ParmVarDecl (_, _, param_qual_type, _)]}, _)
      -> (
      match CAst_utils.get_desugared_type param_qual_type.qt_type_ptr with
      | Some (RValueReferenceType _) ->
          true
      | _ ->
          false )
    | _ ->
        false
  in
  List.exists user_declared ~f:(fun decl ->
      (match decl with CXXDestructorDecl _ -> true | _ -> false)
      || CMethodProperties.is_cpp_copy_ctor decl
      || CMethodProperties.is_cpp_copy_assignment decl )
  && not
       (List.exists user_declared ~f:(fun decl ->
            (not (CMethodProperties.is_cpp_deleted decl))
            && (CMethodProperties.is_cpp_move_ctor decl || is_move_assignment decl) ) )


let add_predefined_objc_types tenv =
  ignore (Tenv.mk_struct tenv (CType_to_sil_type.get_builtin_objc_typename `ObjCClass)) ;
  ignore (Tenv.mk_struct tenv (CType_to_sil_type.get_builtin_objc_typename `ObjCId))


let add_predefined_types tenv = add_predefined_objc_types tenv

let create_c_record_typename (tag_kind : Clang_ast_t.tag_kind) =
  match tag_kind with
  | `TTK_Struct | `TTK_Interface | `TTK_Enum ->
      Typ.Name.C.from_qual_name
  | `TTK_Union ->
      Typ.Name.C.union_from_qual_name
  | `TTK_Class ->
      Typ.Name.Cpp.from_qual_name Typ.NoTemplate ~is_union:false


let get_class_template_name = function
  | Clang_ast_t.ClassTemplateDecl (_, name_info, _) ->
      CAst_utils.get_qualified_name name_info
  | _ ->
      assert false


let get_superclass_decls decl =
  let open Clang_ast_t in
  match decl with
  | CXXRecordDecl (_, _, _, _, _, _, _, cxx_rec_info)
  | ClassTemplateSpecializationDecl (_, _, _, _, _, _, _, cxx_rec_info, _, _, _) ->
      (* there is no concept of virtual inheritance in the backend right now *)
      let base_ptr = cxx_rec_info.Clang_ast_t.xrdi_bases @ cxx_rec_info.Clang_ast_t.xrdi_vbases in
      let get_decl_or_fail typ_ptr =
        match CAst_utils.get_decl_from_typ_ptr typ_ptr with
        | Some decl ->
            decl
        | None ->
            assert false
      in
      List.map ~f:get_decl_or_fail base_ptr
  | _ ->
      []


let translate_as_type_ptr_matcher =
  QualifiedCppName.Match.of_fuzzy_qual_names ["infer_traits::TranslateAsType"]


let get_translate_as_friend_decl decl_list =
  let is_translate_as_friend_name (_, name_info) =
    let qual_name = CAst_utils.get_qualified_name name_info in
    QualifiedCppName.Match.match_qualifiers translate_as_type_ptr_matcher qual_name
  in
  let get_friend_decl_opt (decl : Clang_ast_t.decl) =
    match decl with
    | FriendDecl (_, `Type type_ptr) ->
        CAst_utils.get_decl_from_typ_ptr type_ptr
    | _ ->
        None
  in
  let is_translate_as_friend_decl decl =
    match get_friend_decl_opt decl with
    | Some decl ->
        let named_decl_tuple_opt = Clang_ast_proj.get_named_decl_tuple decl in
        Option.exists ~f:is_translate_as_friend_name named_decl_tuple_opt
    | None ->
        false
  in
  match get_friend_decl_opt (List.find_exn ~f:is_translate_as_friend_decl decl_list) with
  | Some
      (Clang_ast_t.ClassTemplateSpecializationDecl
         (_, _, _, _, _, _, _, _, _, _, {tsi_specialization_args= [`Type t_ptr]}) ) ->
      Some t_ptr
  | _ ->
      None
  | exception (Not_found_s _ | Stdlib.Not_found) ->
      None


let get_record_definition decl =
  let open Clang_ast_t in
  match decl with
  | ClassTemplateSpecializationDecl
      (_, _, _, _, _, _, {rdi_is_complete_definition; rdi_definition_ptr}, _, _, _, _)
  | CXXRecordDecl (_, _, _, _, _, _, {rdi_is_complete_definition; rdi_definition_ptr}, _)
  | RecordDecl (_, _, _, _, _, _, {rdi_is_complete_definition; rdi_definition_ptr})
    when (not rdi_is_complete_definition) && rdi_definition_ptr <> 0 ->
      CAst_utils.get_decl rdi_definition_ptr |> Option.value ~default:decl
  | _ ->
      decl


let mk_objc_method class_typename method_name method_kind parameters =
  Procname.ObjC_Cpp
    (Procname.ObjC_Cpp.make class_typename method_name method_kind Typ.NoTemplate parameters)


(** Identity of the functions with internal linkage: [static] (on any of their declarations) or
    [__attribute__((internal_linkage))] functions, members of an anonymous namespace, and the
    methods, lambdas and blocks of the classes and functions that have internal linkage. Every
    translation unit that includes the definition of such a function has its own copy of it, and
    copies can differ even when their text is the same (macros, [__FILE__], the other functions they
    call), so a copy is named after its translation unit when it is defined in another file. *)
module TuLocal = struct
  type linkage = External | Static | Anonymous [@@deriving equal]

  let file_of (decl_info : Clang_ast_t.decl_info) = (fst decl_info.di_source_range).sl_file

  let file_to_hex file =
    SourceFile.from_abs_path file |> SourceFile.to_string |> Utils.string_crc_hex32


  let has_internal_linkage_attr (decl_info : Clang_ast_t.decl_info) =
    List.exists decl_info.di_attributes ~f:(function `InternalLinkageAttr _ -> true | _ -> false)


  (** see {!CFrontend_config.tu_local_scopes}; scans the declarations of the translation unit the
      first time *)
  let scopes () =
    let scopes = CFrontend_config.tu_local_scopes in
    if not !CFrontend_config.tu_local_scopes_scanned then (
      CFrontend_config.tu_local_scopes_scanned := true ;
      let mark ~static ptr =
        if static || not (IInt.Hash.mem scopes ptr) then IInt.Hash.replace scopes ptr static
      in
      let rec scan ~anonymous (decl : Clang_ast_t.decl) =
        match decl with
        | NamespaceDecl (decl_info, {ni_name}, decls, _, _) ->
            let anonymous = anonymous || String.is_empty ni_name in
            if anonymous then mark ~static:false decl_info.di_pointer ;
            List.iter decls ~f:(scan ~anonymous)
        | LinkageSpecDecl (decl_info, decls, _) ->
            if anonymous then mark ~static:false decl_info.di_pointer ;
            List.iter decls ~f:(scan ~anonymous)
        | FunctionTemplateDecl (_, _, {tdi_specializations}) ->
            List.iter tdi_specializations ~f:(scan ~anonymous)
        | FunctionDecl (decl_info, _, _, fdi) ->
            let static = fdi.fdi_is_static || has_internal_linkage_attr decl_info in
            if static || anonymous then (
              mark ~static decl_info.di_pointer ;
              Option.iter fdi.fdi_decl_ptr_with_body ~f:(mark ~static) )
        | _ ->
            ()
      in
      List.iter !CFrontend_config.global_translation_unit_decls ~f:(scan ~anonymous:false) ) ;
    scopes


  (** the declaration that defines the function, when the translation unit defines it *)
  let definition (decl_info : Clang_ast_t.decl_info) =
    CAst_utils.get_function_decl_with_body decl_info.di_pointer


  (** the linkage of a function (not a method), given its declaration and the one that defines it
      ([def], the same when the translation unit does not define it): what makes it internal can be
      written on another declaration *)
  let rec function_linkage (decl_info : Clang_ast_t.decl_info)
      (fdi : Clang_ast_t.function_decl_info)
      ~def:((def_info : Clang_ast_t.decl_info), (def_fdi : Clang_ast_t.function_decl_info)) =
    if
      fdi.fdi_is_static || def_fdi.fdi_is_static
      || has_internal_linkage_attr decl_info
      || has_internal_linkage_attr def_info
    then Static
    else
      let scopes = scopes () in
      match
        ( IInt.Hash.find_opt scopes decl_info.di_pointer
        , IInt.Hash.find_opt scopes def_info.di_pointer )
      with
      | Some true, _ | _, Some true ->
          Static
      | Some false, _ | _, Some false ->
          Anonymous
      | None, None -> (
        (* a template specialized for a class or a function with internal linkage has internal
           linkage *)
        match fdi.fdi_template_specialization with
        | Some {tsi_specialization_args}
          when memo decl_info.di_pointer ~f:(fun () ->
                   args_are_local ~depth:8 tsi_specialization_args ) ->
            Anonymous
        | _ ->
            External )


  and memo ptr ~f =
    match IInt.Hash.find_opt CFrontend_config.tu_local_contexts ptr with
    | Some is_local ->
        is_local
    | None ->
        let is_local = f () in
        IInt.Hash.replace CFrontend_config.tu_local_contexts ptr is_local ;
        is_local


  and args_are_local ~depth (args : Clang_ast_t.template_instantiation_arg_info list) =
    depth > 0
    && List.exists args ~f:(function
      | `Type {Clang_ast_t.qt_type_ptr} ->
          type_is_local ~depth qt_type_ptr
      | `Declaration ptr ->
          context_is_local ptr
      | `Pack args ->
          args_are_local ~depth:(depth - 1) args
      | _ ->
          false )


  (** whether a type names a class with internal linkage, possibly through pointers or references *)
  and type_is_local ~depth type_ptr =
    depth > 0
    &&
    match CAst_utils.get_desugared_type type_ptr with
    | Some (RecordType (_, decl_ptr)) ->
        context_is_local decl_ptr
    | Some
        ( PointerType (_, {qt_type_ptr})
        | LValueReferenceType (_, {qt_type_ptr})
        | RValueReferenceType (_, {qt_type_ptr}) ) ->
        type_is_local ~depth:(depth - 1) qt_type_ptr
    | _ ->
        false


  (** whether what is declared in the namespace, class, function or block [ptr] has internal
      linkage; for a class or a function, also whether it has internal linkage itself *)
  and context_is_local ptr =
    match CAst_utils.get_decl ptr with
    | Some (NamespaceDecl (decl_info, _, _, _, _) | LinkageSpecDecl (decl_info, _, _)) ->
        IInt.Hash.mem (scopes ()) decl_info.di_pointer
    | Some (FunctionDecl (decl_info, _, _, fdi)) ->
        let def =
          match definition decl_info with
          | Some (FunctionDecl (def_info, _, _, def_fdi)) ->
              (def_info, def_fdi)
          | _ ->
              (decl_info, fdi)
        in
        not (equal_linkage (function_linkage decl_info fdi ~def) External)
    | Some (ClassTemplateSpecializationDecl (decl_info, _, _, _, _, _, _, _, _, _, spec_info)) ->
        memo ptr ~f:(fun () ->
            Option.exists decl_info.di_parent_pointer ~f:context_is_local
            || args_are_local ~depth:8 spec_info.tsi_specialization_args )
    | Some
        ( ( CXXMethodDecl _
          | CXXConstructorDecl _
          | CXXConversionDecl _
          | CXXDestructorDecl _
          | BlockDecl _
          | RecordDecl _
          | CXXRecordDecl _
          | ClassTemplatePartialSpecializationDecl _ ) as decl ) ->
        Option.exists (Clang_ast_proj.get_decl_tuple decl).di_parent_pointer ~f:context_is_local
    | _ ->
        false


  (** the crc of the translation unit's source file when the function is defined (or, if the
      translation unit does not define it, declared) in another file, e.g. a header: then each
      translation unit that includes the file has its own copy of the function. A translation unit
      is identified by its source file: one capture compiles each source file once (two compilations
      of a file with different macros would give their copies the same names). *)
  let copy_of_translation_unit (def_info : Clang_ast_t.decl_info) =
    match (file_of def_info, !CFrontend_config.translation_unit_source) with
    | Some file, Some source when not (SourceFile.equal (SourceFile.create file) source) ->
        Utils.string_crc_hex32 (SourceFile.to_string source)
    | _ ->
        ""


  (** the part of the mangled name of a function that tells apart the functions with internal
      linkage:
      - a [static] or [internal_linkage] function gets the crc of the file of its definition, so
        that the definition and a call through an earlier declaration written in another file, or
        through a declaration that does not say [static], get the same name;
      - a copy defined in another file than the translation unit's also gets the crc of the
        translation unit's file ({!copy_of_translation_unit});
      - each program of a multi-program build defines its own [main].

      Modelled static functions keep their plain name: the model is written in another file, so
      taking the file into account would hide the model. *)
  let function_key name linkage (decl_info : Clang_ast_t.decl_info) ~def_info =
    let qual_string = QualifiedCppName.to_qual_string name in
    if String.equal qual_string "main" then
      Option.value_map (file_of decl_info) ~default:"" ~f:file_to_hex
    else if CTrans_models.is_modelled_static_function qual_string then ""
    else
      match linkage with
      | External ->
          ""
      | Static ->
          Option.value_map (file_of def_info) ~default:"" ~f:file_to_hex
          ^ copy_of_translation_unit def_info
      | Anonymous ->
          copy_of_translation_unit def_info


  (** the part of the mangled name of a method or a block, declared in a class or a function with
      internal linkage, that tells apart its copies, see {!copy_of_translation_unit} *)
  let member_key (decl_info : Clang_ast_t.decl_info) =
    if Option.exists decl_info.di_parent_pointer ~f:context_is_local then
      let def_info =
        Option.value_map (definition decl_info) ~default:decl_info ~f:Clang_ast_proj.get_decl_tuple
      in
      match copy_of_translation_unit def_info with
      | "" ->
          (* defined in the translation unit's file, but the class may be declared in a header,
             whose anonymous namespace its name shows *)
          Option.bind decl_info.di_parent_pointer ~f:CAst_utils.get_decl
          |> Option.value_map ~default:"" ~f:(fun parent ->
              copy_of_translation_unit (Clang_ast_proj.get_decl_tuple parent) )
      | key ->
          key
    else ""
end

let rec get_mangled_method_name function_decl_info method_decl_info =
  (* For virtual methods return mangled name of the method from most base class
     Go recursively until there is no method in any parent class. All names
     of the same method need to be the same, otherwise dynamic dispatch won't
     work. *)
  let open Clang_ast_t in
  match method_decl_info.xmdi_overriden_methods with
  | [] ->
      function_decl_info.fdi_mangled_name
  | base1_dr :: _ -> (
      let base1 =
        match CAst_utils.get_decl base1_dr.dr_decl_pointer with Some b -> b | _ -> assert false
      in
      match base1 with
      | CXXMethodDecl (_, _, _, fdi, mdi)
      | CXXConstructorDecl (_, _, _, fdi, mdi)
      | CXXConversionDecl (_, _, _, fdi, mdi)
      | CXXDestructorDecl (_, _, _, fdi, mdi) ->
          get_mangled_method_name fdi mdi
      | _ ->
          assert false )


(* Do not desugar before checking attributes: an aligned typedef still becomes an ordinary
   scalar in SIL. Missing type/declaration information is not a layout proof. *)
let has_dense_scalar_layout (decl_info : Clang_ast_t.decl_info) ?cxx_record_decl_info
    definition_decl =
  let open Clang_ast_t in
  let rec plain_type depth type_ptr =
    if Int.equal depth 0 then None
    else
      let next = plain_type (depth - 1) in
      match CAst_utils.get_type type_ptr with
      | Some
          (BuiltinType
             ( info
             , ( `Bool
               | `Char_U
               | `Char_S
               | `SChar
               | `UChar
               | `Short
               | `UShort
               | `Int
               | `UInt
               | `Long
               | `ULong
               | `LongLong
               | `ULongLong
               | `Int128
               | `UInt128
               | `Float
               | `Double
               | `LongDouble ) ) ) ->
          Some info.ti_pointer
      | Some (TypedefType (_, {tti_decl_ptr; tti_child_type= {qt_type_ptr}})) -> (
        match CAst_utils.get_decl tti_decl_ptr with
        | Some ((TypedefDecl _ | TypeAliasDecl _) as decl)
          when List.is_empty (Clang_ast_proj.get_decl_tuple decl).di_attributes ->
            next qt_type_ptr
        | _ ->
            None )
      | Some (ParenType (_, {qt_type_ptr})) ->
          next qt_type_ptr
      | Some (ElaboratedType (_, {eti_named_type= Some {qt_type_ptr}})) ->
          next qt_type_ptr
      | Some (PointerType (info, {qt_type_ptr})) when plain_pointee (depth - 1) qt_type_ptr ->
          Some info.ti_pointer
      | _ ->
          None
  and plain_pointee depth type_ptr =
    if Int.equal depth 0 then false
    else
      match CAst_utils.get_type type_ptr with
      | Some (BuiltinType (_, `Void)) ->
          true
      | Some (TypedefType (_, {tti_decl_ptr; tti_child_type= {qt_type_ptr}})) -> (
        match CAst_utils.get_decl tti_decl_ptr with
        | Some ((TypedefDecl _ | TypeAliasDecl _) as decl)
          when List.is_empty (Clang_ast_proj.get_decl_tuple decl).di_attributes ->
            plain_pointee (depth - 1) qt_type_ptr
        | _ ->
            false )
      | Some (ParenType (_, {qt_type_ptr}))
      | Some (ElaboratedType (_, {eti_named_type= Some {qt_type_ptr}})) ->
          plain_pointee (depth - 1) qt_type_ptr
      | Some (RecordType (_, pointer)) -> (
        match CAst_utils.get_decl pointer with
        | Some decl -> (
            let decl = get_record_definition decl in
            List.is_empty (Clang_ast_proj.get_decl_tuple decl).di_attributes
            &&
            match decl with
            | RecordDecl (_, _, _, _, _, (`TTK_Struct | `TTK_Class), info)
            | CXXRecordDecl (_, _, _, _, _, (`TTK_Struct | `TTK_Class), info, _) ->
                info.rdi_is_complete_definition && not info.rdi_is_dependent_type
            | _ ->
                false )
        | None ->
            false )
      | _ ->
          Option.is_some (plain_type depth type_ptr)
  in
  let declarations = get_struct_decls definition_decl in
  let field_types =
    List.filter_map declarations ~f:(function
      | FieldDecl ({di_attributes}, _, {qt_type_ptr}, {fldi_bit_width_expr}) ->
          Some
            ( if Option.is_none fldi_bit_width_expr && List.is_empty di_attributes then
                plain_type 32 qt_type_ptr
              else None )
      | _ ->
          None )
  in
  let not_union =
    match definition_decl with
    | RecordDecl (_, _, _, _, _, `TTK_Union, _)
    | CXXRecordDecl (_, _, _, _, _, `TTK_Union, _, _)
    | ClassTemplateSpecializationDecl (_, _, _, _, _, `TTK_Union, _, _, _, _, _) ->
        false
    | RecordDecl _ | CXXRecordDecl _ | ClassTemplateSpecializationDecl _ ->
        true
    | _ ->
        false
  in
  not_union
  && List.is_empty decl_info.di_attributes
  && Option.for_all cxx_record_decl_info ~f:(fun info ->
      List.is_empty info.xrdi_bases && List.is_empty info.xrdi_vbases )
  && (not (List.exists declarations ~f:CMethodProperties.is_cpp_virtual))
  &&
  match field_types with
  | Some first :: rest ->
      List.for_all rest ~f:(Option.exists ~f:(Int.equal first))
  | _ ->
      false


let rec get_struct_fields tenv ?cxx_record_decl_info decl =
  let open Clang_ast_t in
  let decl_list = get_struct_decls decl in
  let class_tname = get_record_typename ~tenv decl in
  let do_one_decl decl =
    match decl with
    | FieldDecl (_, {ni_qual_name= "" :: _}, _, {fldi_bit_width_expr= Some _}) ->
        (* An unnamed bit-field such as [int : 0;] only affects the layout: it is not a member and
           gets no initializer in [InitListExpr]s. The AST exporter names it [__anon_field_<index>]
           but leaves its qualified name empty. *)
        []
    | FieldDecl ({di_attributes}, {ni_name}, qt, _) ->
        let typ = qual_type_to_sil_type tenv qt in
        let annotation_items =
          CAst_utils.sil_annot_of_type qt @ CAst_utils.sil_annot_of_field_attributes di_attributes
        in
        let name = Fieldname.make class_tname ni_name in
        [Struct.mk_field name typ ~annot:annotation_items]
    | _ ->
        []
  in
  let base_decls = get_superclass_decls decl in
  let base_class_fields = List.map ~f:(get_struct_fields tenv ?cxx_record_decl_info) base_decls in
  let fields = List.map ~f:do_one_decl decl_list in
  List.concat (base_class_fields @ fields)


(** For a record declaration it returns/constructs the type *)
and get_record_declaration_type tenv decl =
  let definition_decl = get_record_definition decl in
  match get_record_friend_decl_type tenv definition_decl with
  | Some t ->
      t.Typ.desc
  | None ->
      get_record_struct_type tenv definition_decl


and get_record_friend_decl_type tenv definition_decl =
  let open Clang_ast_t in
  match definition_decl with
  | ClassTemplateSpecializationDecl (_, _, _, decl_list, _, _, _, _, _, _, _)
  | CXXRecordDecl (_, _, _, decl_list, _, _, _, _) ->
      Option.map ~f:(qual_type_to_sil_type tenv) (get_translate_as_friend_decl decl_list)
  | _ ->
      None


(* We need to take the name out of the type as the struct can be anonymous
   If tenv is not passed, then template instantiaion information may be incorrect,
   as it defaults to Typ.NoTemplate *)
and get_record_typename ?tenv decl =
  let open Clang_ast_t in
  let linters_mode = match tenv with Some _ -> false | None -> true in
  let is_union_tag tag_kind = match tag_kind with `TTK_Union -> true | _ -> false in
  match (decl, tenv) with
  | RecordDecl (_, name_info, _, _, _, tag_kind, _), _ ->
      CAst_utils.get_qualified_name ~linters_mode name_info |> create_c_record_typename tag_kind
  | ( ClassTemplateSpecializationDecl (_, _, _, _, _, tag_kind, _, _, mangling, _, spec_info)
    , Some tenv ) ->
      let tname =
        match CAst_utils.get_decl spec_info.tsi_template_decl with
        | Some dec ->
            get_class_template_name dec
        | None ->
            assert false
      in
      let args = get_template_args tenv spec_info.tsi_specialization_args in
      let mangled = if String.equal "" mangling then None else Some mangling in
      Typ.Name.Cpp.from_qual_name
        (Typ.Template {mangled; args})
        ~is_union:(is_union_tag tag_kind) tname
  | CXXRecordDecl (_, name_info, _, _, _, `TTK_Union, _, _), _ ->
      Typ.CUnion (CAst_utils.get_qualified_name ~linters_mode name_info)
  | CXXRecordDecl (_, name_info, _, _, _, tag_kind, _, _), _
  | ClassTemplatePartialSpecializationDecl (_, name_info, _, _, _, tag_kind, _, _, _, _, _), _
  | ClassTemplateSpecializationDecl (_, name_info, _, _, _, tag_kind, _, _, _, _, _), _ ->
      (* we use Typ.CppClass for C++ because we expect Typ.CppClass from *)
      (* types that have methods. And in C++ struct/class/union can have methods *)
      Typ.Name.Cpp.from_qual_name Typ.NoTemplate ~is_union:(is_union_tag tag_kind)
        (CAst_utils.get_qualified_name ~linters_mode name_info)
  | ObjCInterfaceDecl (_, name_info, _, _, _), _ | ObjCImplementationDecl (_, name_info, _, _, _), _
    ->
      CAst_utils.get_qualified_name name_info |> Typ.Name.Objc.from_qual_name
  | ObjCProtocolDecl (_, name_info, _, _, _), _ ->
      CAst_utils.get_qualified_name name_info |> Typ.Name.Objc.protocol_from_qual_name
  | ObjCCategoryDecl (_, _, _, _, {odi_class_interface= Some {dr_name}}), _
  | ObjCCategoryImplDecl (_, _, _, _, {ocidi_class_interface= Some {dr_name}}), _ -> (
    match dr_name with
    | Some name_info ->
        CAst_utils.get_qualified_name name_info |> Typ.Name.Objc.from_qual_name
    | None ->
        assert false )
  | _ ->
      Logging.die InternalError "Unhandled decl: %s." (Clang_ast_proj.get_decl_kind_string decl)


(** fetches list of superclasses for C++ classes *)
and get_superclass_list_cpp tenv decl =
  let base_decls = get_superclass_decls decl in
  let get_super_field super_decl = get_record_typename ~tenv super_decl in
  List.map ~f:get_super_field base_decls


and add_types_from_decl_to_tenv tenv decl =
  let open Clang_ast_t in
  match decl with
  | ClassTemplateSpecializationDecl _ | CXXRecordDecl _ | RecordDecl _ ->
      get_record_declaration_type tenv decl
  | ObjCInterfaceDecl _ ->
      ObjcInterface_decl.interface_declaration qual_type_to_sil_type procname_from_decl tenv decl
  | ObjCImplementationDecl _ ->
      ObjcInterface_decl.interface_impl_declaration qual_type_to_sil_type procname_from_decl tenv
        decl
  | ObjCProtocolDecl _ ->
      ObjcProtocol_decl.protocol_decl qual_type_to_sil_type tenv decl
  | ObjCCategoryDecl _ ->
      ObjcCategory_decl.category_decl qual_type_to_sil_type procname_from_decl tenv decl
  | ObjCCategoryImplDecl _ ->
      ObjcCategory_decl.category_impl_decl qual_type_to_sil_type procname_from_decl tenv decl
  | EnumDecl _ ->
      CEnum_decl.enum_decl decl
  | _ ->
      assert false


and get_template_args tenv (template_args : Clang_ast_t.template_instantiation_arg_info list) =
  let rec aux = function
    | `Type qual_type ->
        (* A template argument is part of the specialization's identity, so a function type has to
           keep its signature here. Translated as [Tfun None] it prints as [_fn_] and every
           [Fn<R()>], [Fn<R(int)>], ... collapses onto the same [Typ.Name], sharing one tenv
           entry. *)
        [Typ.TType (qual_type_to_sil_type_expanding_fn tenv qual_type)]
    | `Expression | `TemplateExpansion | `Template | `Declaration _ ->
        [Typ.TOpaque]
    | `Integral i -> (
      match Int64.of_string i with x -> [Typ.TInt x] | exception Failure _ -> [Typ.TOpaque] )
    | `StructuralValue {Clang_ast_t.svi_qual_type; svi_value} ->
        [Typ.TStructuralValue {typ= qual_type_to_sil_type tenv svi_qual_type; value= svi_value}]
    | `Null ->
        [Typ.TNull]
    | `NullPtr ->
        [Typ.TNullPtr]
    | `Pack p ->
        List.concat_map ~f:aux p
  in
  List.concat_map ~f:aux template_args


and qual_type_to_sil_type tenv qual_type =
  CType_to_sil_type.qual_type_to_sil_type add_types_from_decl_to_tenv tenv qual_type


and qual_type_to_sil_type_expanding_fn tenv qual_type =
  CType_to_sil_type.qual_type_to_sil_type ~expand_function_prototype:true
    add_types_from_decl_to_tenv tenv qual_type


and get_template_info tenv (fdi : Clang_ast_t.function_decl_info) =
  match fdi.fdi_template_specialization with
  | Some {tsi_specialization_args} ->
      Typ.Template
        {mangled= fdi.fdi_mangled_name; args= get_template_args tenv tsi_specialization_args}
  | None ->
      Typ.NoTemplate


and mk_c_function ?tenv ?(tu_local_key = "") name function_decl_info_opt =
  let mangled_opt, is_cpp =
    match function_decl_info_opt with
    | Some (_, function_decl_info) ->
        (function_decl_info.Clang_ast_t.fdi_mangled_name, function_decl_info.Clang_ast_t.fdi_is_cpp)
    | _ ->
        (None, false)
  in
  let mangled_name = match mangled_opt with Some m when is_cpp -> m | _ -> "" in
  let template_info =
    match (function_decl_info_opt, tenv) with
    | Some (_, function_decl_info), Some t ->
        get_template_info t function_decl_info
    | _ ->
        Typ.NoTemplate
  in
  let mangled = tu_local_key ^ mangled_name in
  if String.is_empty mangled then Procname.from_string_c_fun (QualifiedCppName.to_qual_string name)
  else Procname.C (Procname.C.c name ~mangled template_info)


and mk_cpp_method ?tenv class_name method_name ?meth_decl mangled parameters =
  let open Clang_ast_t in
  let method_kind =
    match meth_decl with
    | Some (Clang_ast_t.CXXConstructorDecl (_, _, _, _, _)) ->
        Procname.ObjC_Cpp.CPPConstructor mangled
    | Some (Clang_ast_t.CXXDestructorDecl _) ->
        Procname.ObjC_Cpp.CPPDestructor mangled
    | _ ->
        Procname.ObjC_Cpp.CPPMethod mangled
  in
  let template_info =
    match meth_decl with
    | Some
        ( CXXMethodDecl (_, _, _, fdi, _)
        | CXXConstructorDecl (_, _, _, fdi, _)
        | CXXConversionDecl (_, _, _, fdi, _)
        | CXXDestructorDecl (_, _, _, fdi, _) ) -> (
      match tenv with Some t -> get_template_info t fdi | None -> Typ.NoTemplate )
    | _ ->
        Typ.NoTemplate
  in
  Procname.ObjC_Cpp
    (Procname.ObjC_Cpp.make class_name method_name method_kind template_info parameters)


and get_class_typename ?tenv method_decl_info =
  let class_ptr = Option.value_exn method_decl_info.Clang_ast_t.di_parent_pointer in
  match CAst_utils.get_decl class_ptr with
  | Some class_decl ->
      get_record_typename ?tenv class_decl
  | None ->
      CFrontend_errors.incorrect_assumption __POS__ method_decl_info.Clang_ast_t.di_source_range
        "Expecting class declaration when getting the class typename"


and objc_method_procname ?tenv decl_info method_name parameters mdi =
  let class_typename = get_class_typename ?tenv decl_info in
  let is_instance = mdi.Clang_ast_t.omdi_is_instance_method in
  let method_kind = Procname.ObjC_Cpp.objc_method_kind_of_bool is_instance in
  mk_objc_method class_typename method_name method_kind parameters


and procname_from_decl ?tenv ?block_return_type ?outer_proc meth_decl =
  let open Clang_ast_t in
  let parameters () =
    match tenv with
    | Some tenv ->
        let parameters =
          BuildMethodSignature.get_parameters qual_type_to_sil_type ~block_return_type tenv
            meth_decl
        in
        let parameter_types =
          List.map ~f:(fun ({typ} : CMethodSignature.param_type) -> typ) parameters
        in
        let captured_vars_types =
          BuildMethodSignature.types_of_captured_vars qual_type_to_sil_type tenv meth_decl
        in
        List.map ~f:Procname.Parameter.of_typ (captured_vars_types @ parameter_types)
    | None ->
        []
  in
  let mk_cpp_method decl_info name_info fdi mdi =
    let mangled = get_mangled_method_name fdi mdi in
    let mangled =
      match TuLocal.member_key decl_info with
      | "" ->
          mangled
      | key ->
          (* after the name of the method it overrides, which dynamic dispatch looks it up by *)
          Some (Procname.add_tu_copy (Option.value mangled ~default:"") ~tu:key)
    in
    let method_name = CAst_utils.get_unqualified_name name_info in
    let class_typename = get_class_typename ?tenv decl_info in
    mk_cpp_method ?tenv class_typename method_name ~meth_decl mangled (parameters ())
  in
  match meth_decl with
  | FunctionDecl (decl_info, name_info, _, fdi) ->
      let def_info, def_name_info, def_fdi =
        match TuLocal.definition decl_info with
        | Some (FunctionDecl (def_info, def_name_info, _, def_fdi)) ->
            (def_info, def_name_info, def_fdi)
        | _ ->
            (decl_info, name_info, fdi)
      in
      let linkage = TuLocal.function_linkage decl_info fdi ~def:(def_info, def_fdi) in
      (* a member of an anonymous namespace is named after the namespace declaration around it,
         which can be in another file for a declaration than for the definition *)
      let name_info = if TuLocal.equal_linkage linkage External then name_info else def_name_info in
      let name = CAst_utils.get_qualified_name name_info in
      let tu_local_key = TuLocal.function_key name linkage decl_info ~def_info in
      mk_c_function ?tenv ~tu_local_key name (Some (decl_info, fdi))
  | CXXConstructorDecl (decl_info, {ni_name= ""; ni_qual_name= "" :: qual_names}, _, fdi, mdi) ->
      (* For some constructors of non-class objects in C++, the clang frontend gives empty method
         name, e.g. struct, lambda, and union.  For better readability, we replace them to a
         constant non-empty name. *)
      let name_info =
        { ni_name= CFrontend_config.cxx_constructor
        ; ni_qual_name= CFrontend_config.cxx_constructor :: qual_names }
      in
      mk_cpp_method decl_info name_info fdi mdi
  | CXXMethodDecl (decl_info, name_info, _, fdi, mdi)
  | CXXConstructorDecl (decl_info, name_info, _, fdi, mdi)
  | CXXConversionDecl (decl_info, name_info, _, fdi, mdi)
  | CXXDestructorDecl (decl_info, name_info, _, fdi, mdi) ->
      mk_cpp_method decl_info name_info fdi mdi
  | ObjCMethodDecl (decl_info, name_info, mdi) ->
      objc_method_procname ?tenv decl_info name_info.Clang_ast_t.ni_name (parameters ()) mdi
  | BlockDecl (decl_info, block_decl_info) ->
      let outer_proc_class_name =
        Option.value_map ~default:None ~f:Procname.get_class_type_name outer_proc
      in
      let name, mangled = CAst_utils.create_objc_block_name decl_info block_decl_info in
      let mangled = mangled ^ TuLocal.member_key decl_info in
      Procname.Block {Typ.class_name= outer_proc_class_name; name; mangled}
  | _ ->
      Logging.die InternalError "Expected method decl, but got %s."
        (Clang_ast_proj.get_decl_kind_string meth_decl)


and get_struct_methods struct_decl tenv =
  let open Clang_ast_t in
  let decls =
    List.concat_map (get_struct_decls struct_decl) ~f:(function
      | FunctionTemplateDecl (_, _, {tdi_specializations}) ->
          (* Generic call operators are translated from their instantiations, which are
               absent from the record's direct method declarations. Keep those same methods
               available to callable resolution; do not invent an uninstantiated signature. *)
          List.filter tdi_specializations ~f:(function
            | CXXMethodDecl (_, {ni_name}, _, _, _) ->
                String.equal
                  (String.lsplit2 ni_name ~on:'<' |> Option.value_map ~default:ni_name ~f:fst)
                  "operator()"
            | _ ->
                false )
      | decl ->
          [decl] )
  in
  List.filter_map decls ~f:(fun decl ->
      match decl with
      | FunctionDecl _
      | CXXMethodDecl _
      | CXXConstructorDecl _
      | CXXConversionDecl _
      | CXXDestructorDecl _
      | ObjCMethodDecl _ ->
          Some (procname_from_decl ~tenv decl)
      | _ ->
          None )


and add_record tenv decl_info definition_decl record_decl_info ?cxx_record_decl_info type_ptr =
  let sil_typename = get_record_typename ~tenv definition_decl in
  let sil_desc = Typ.Tstruct sil_typename in
  let is_translatable_definition =
    let open Clang_ast_t in
    record_decl_info.rdi_is_complete_definition && not record_decl_info.rdi_is_dependent_type
  in
  match Tenv.lookup tenv sil_typename with
  | Some {Struct.dummy} when not (dummy && is_translatable_definition) ->
      sil_desc (* just reuse what is already in tenv *)
  | None | Some _ ->
      (* Two different specializations can get the same name, e.g. when their template arguments
         differ only by an enum type (see [get_template_args]). If the one translated first is
         only declared, it leaves a dummy under that name, which the definition replaces. *)
      if is_translatable_definition then (
        CAst_utils.update_sil_types_map type_ptr sil_desc ;
        let fields = get_struct_fields tenv ?cxx_record_decl_info definition_decl in
        (* Note: We treat static field same as global variables *)
        let statics = [] in
        let methods =
          get_struct_methods definition_decl tenv |> List.map ~f:Struct.mk_tenv_method
        in
        let supers =
          get_superclass_list_cpp tenv definition_decl
          (* Mitigation: Sometimes the list of super classes includes the root type. *)
          |> List.filter ~f:(fun super ->
              let is_sil_typename = Typ.Name.equal sil_typename super in
              if is_sil_typename then
                Logging.internal_error "The type %a has a super class of itself.@\n" Typ.Name.pp
                  sil_typename ;
              not is_sil_typename )
        in
        let annots =
          let class_annots =
            if Typ.Name.Cpp.is_class sil_typename then Annot.Class.cpp
            else (* No annotations for structs *) Annot.Item.empty
          in
          (* a thread-safety attribute is meaningful on a struct as much as on a class *)
          class_annots
          @ CAst_utils.sil_annot_of_class_attributes decl_info.Clang_ast_t.di_attributes
          @
          if has_dense_scalar_layout decl_info ?cxx_record_decl_info definition_decl then
            [Struct.dense_scalar_layout]
          else []
        in
        let class_info =
          let is_trivially_copyable =
            Option.exists cxx_record_decl_info ~f:(fun {Clang_ast_t.xrdi_is_trivially_copyable} ->
                xrdi_is_trivially_copyable )
          in
          let has_no_move_operations = has_no_move_operations definition_decl in
          Struct.ClassInfo.CppClassInfo {is_trivially_copyable; has_no_move_operations}
        in
        let source_file =
          (fst decl_info.Clang_ast_t.di_source_range).sl_file
          |> Option.map ~f:SourceFile.from_abs_path
        in
        Tenv.mk_struct tenv ~fields ~statics ~methods ~supers ~annots ~class_info ?source_file
          sil_typename
        |> ignore ;
        CAst_utils.update_sil_types_map type_ptr sil_desc ;
        sil_desc )
      else (
        (* There is no definition for that struct in whole translation unit.
           Put empty struct into tenv to prevent backend problems *)
        ignore (Tenv.mk_struct tenv ~dummy:true sil_typename) ;
        CAst_utils.update_sil_types_map type_ptr sil_desc ;
        sil_desc )


and get_record_struct_type tenv definition_decl : Typ.desc =
  let open Clang_ast_t in
  match definition_decl with
  | RecordDecl (decl_info, _, type_ptr, _, _, _, record_decl_info) ->
      add_record tenv decl_info definition_decl record_decl_info type_ptr
  | CXXRecordDecl (decl_info, _, type_ptr, _, _, _, record_decl_info, cxx_record_decl_info)
  | ClassTemplateSpecializationDecl
      (decl_info, _, type_ptr, _, _, _, record_decl_info, cxx_record_decl_info, _, _, _) ->
      add_record tenv decl_info definition_decl record_decl_info ~cxx_record_decl_info type_ptr
  | _ ->
      assert false


let method_signature_body_of_decl =
  BuildMethodSignature.method_signature_body_of_decl qual_type_to_sil_type


let method_signature_of_decl = BuildMethodSignature.method_signature_of_decl qual_type_to_sil_type

let should_add_return_param = BuildMethodSignature.should_add_return_param

let type_of_captured_var = BuildMethodSignature.type_of_captured_var qual_type_to_sil_type

let structured_binding_var_typ =
  BuildMethodSignature.structured_binding_var_typ qual_type_to_sil_type


module CProcname = struct
  let from_decl = procname_from_decl

  module NoAstDecl = struct
    let c_function_of_string tenv name =
      let qual_name = QualifiedCppName.of_qual_string name in
      mk_c_function ~tenv qual_name None


    let cpp_method_of_string tenv class_name method_name =
      mk_cpp_method ~tenv class_name method_name None []


    let objc_method_of_string_kind class_name method_name method_kind parameters =
      mk_objc_method class_name method_name method_kind parameters
  end
end

let get_type_from_expr_info ei tenv =
  let qt = ei.Clang_ast_t.ei_qual_type in
  qual_type_to_sil_type tenv qt


let class_from_pointer_type tenv qual_type =
  match (qual_type_to_sil_type tenv qual_type).Typ.desc with
  | Tptr ({desc= Tstruct typename}, _) ->
      typename
  | _ ->
      assert false

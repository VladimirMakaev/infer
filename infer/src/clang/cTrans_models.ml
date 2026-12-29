(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

open! IStd

let is_modelled_static_function name =
  let modelled_functions = ["_dispatch_once"; "CFAutorelease"; "CFBridgingRelease"] in
  List.mem ~equal:String.equal modelled_functions name


let class_equal class_typename class_name = String.equal (Typ.Name.name class_typename) class_name

let is_builtin_expect pname = Procname.to_string_equal pname CFrontend_config.builtin_expect

let is_builtin_memcpy pname = Procname.to_string_equal pname CFrontend_config.builtin_memcpy

let is_builtin_object_size pname =
  Procname.to_string_equal pname CFrontend_config.builtin_object_size


let is_std_addressof pname =
  (* since std_addressof is a template function, matching it requires QualifiedCppName *)
  QualifiedCppName.Match.match_qualifiers CFrontend_config.std_addressof
    (Procname.get_qualifiers pname)


let is_replace_with_deref_first_arg pname =
  Procname.to_string_equal pname CFrontend_config.replace_with_deref_first_arg_attr


(* The builtin integer types whose [std::numeric_limits] bounds are those of the integer kind they
   are translated to. An enumeration, [std::nullptr_t] and [__fp16] are translated to integer kinds
   too, and [wchar_t], [char16_t] and [char32_t] to kinds whose width can differ from theirs on the
   target, so they are not listed. *)
let numeric_limits_ikind (qual_type : Clang_ast_t.qual_type) =
  match CAst_utils.get_desugared_type qual_type.qt_type_ptr with
  | Some
      (BuiltinType
         ( _
         , ( ( `Bool
             | `Char_S
             | `Char_U
             | `SChar
             | `UChar
             | `Char8
             | `Short
             | `UShort
             | `Int
             | `UInt
             | `Long
             | `ULong
             | `LongLong
             | `ULongLong ) as kind ) ) ) -> (
    match (CType_to_sil_type.type_of_builtin_type_kind kind).Typ.desc with
    | Tint ikind ->
        Some ikind
    | _ ->
        None )
  | _ ->
      None


(* The declarations of the top-level namespace [std] and of the inline namespaces in it, as
   [std::__1] of libc++, collected once per translation unit. Qualified names leave inline
   namespaces out, so the declarations of the translation unit are searched, which also tells [std]
   apart from a namespace [std] declared in an inline namespace of a program. *)
let std_namespaces () =
  match !CFrontend_config.std_namespace_pointers with
  | Some pointers ->
      pointers
  | None ->
      let rec add_inline_namespaces pointers decls =
        List.fold decls ~init:pointers ~f:(fun pointers (decl : Clang_ast_t.decl) ->
            match decl with
            | NamespaceDecl ({di_pointer}, _, decls, _, {ndi_is_inline= true}) ->
                add_inline_namespaces (IInt.Set.add di_pointer pointers) decls
            | _ ->
                pointers )
      in
      let rec add_top_level pointers decls =
        List.fold decls ~init:pointers ~f:(fun pointers (decl : Clang_ast_t.decl) ->
            match decl with
            | NamespaceDecl ({di_pointer}, {ni_name= "std"}, decls, _, {ndi_is_inline= false}) ->
                add_inline_namespaces (IInt.Set.add di_pointer pointers) decls
            | LinkageSpecDecl (_, decls, _) ->
                add_top_level pointers decls
            | _ ->
                pointers )
      in
      let pointers = add_top_level IInt.Set.empty !CFrontend_config.global_translation_unit_decls in
      CFrontend_config.std_namespace_pointers := Some pointers ;
      pointers


let numeric_limits_value integer_widths callee_stmt =
  let open IOption.Let_syntax in
  let rec callee_decl_pointer : Clang_ast_t.stmt -> _ = function
    | `ImplicitCastExpr (_, [sub], _, _, _) | `ParenExpr (_, [sub], _) ->
        callee_decl_pointer sub
    | `DeclRefExpr (_, _, _, {Clang_ast_t.drti_decl_ref= Some {dr_decl_pointer}}) ->
        Some dr_decl_pointer
    | _ ->
        None
  in
  let* decl_pointer = callee_decl_pointer callee_stmt in
  let* is_max, class_pointer =
    match CAst_utils.get_decl decl_pointer with
    | Some (CXXMethodDecl ({di_parent_pointer}, {ni_name}, _, _, {xmdi_is_static= true})) -> (
      match ni_name with
      | "min" | "lowest" ->
          Some (false, di_parent_pointer)
      | "max" ->
          Some (true, di_parent_pointer)
      | _ ->
          None )
    | _ ->
        None
  in
  (* the template and its argument are checked before the enclosing namespace *)
  let* namespace_pointer, ikind =
    match CAst_utils.get_decl_opt class_pointer with
    | Some
        (ClassTemplateSpecializationDecl
           ( {di_parent_pointer}
           , _
           , _
           , _
           , _
           , _
           , _
           , _
           , _
           , _
           , {tsi_template_decl; tsi_specialization_args= [`Type t]} ) ) -> (
      match CAst_utils.get_decl tsi_template_decl with
      | Some (ClassTemplateDecl (_, {ni_name= "numeric_limits"}, _)) ->
          let* namespace_pointer = di_parent_pointer in
          let* ikind = numeric_limits_ikind t in
          Some (namespace_pointer, ikind)
      | _ ->
          None )
    | _ ->
        None
  in
  if IInt.Set.mem namespace_pointer (std_namespaces ()) then
    let lower, upper = IntegerWidths.range_of_ikind integer_widths ikind in
    Some (IntLit.of_big_int (if is_max then upper else lower))
  else None


let is_modeled_builtin funct = String.equal funct CFrontend_config.builtin_memset_chk

let is_modeled_attribute attr_name =
  List.mem ~equal:String.equal CFrontend_config.modeled_function_attributes attr_name


let is_assert_log_s funct =
  String.equal funct CFrontend_config.assert_rtn
  || String.equal funct CFrontend_config.assert_fail
  || String.equal funct CFrontend_config.fbAssertWithSignalAndLogFunctionHelper
  || String.is_substring ~substring:CFrontend_config.google_MakeCheckOpString funct


let is_handleFailureInMethod funct =
  String.equal funct CFrontend_config.handleFailureInMethod
  || String.equal funct CFrontend_config.handleFailureInFunction


(** If the function is a builtin model, return the model, otherwise return the function *)
let is_assert_log pname =
  match pname with
  | Procname.ObjC_Cpp _ ->
      Procname.to_string_equal pname CFrontend_config.google_LogMessageFatal
  | Procname.C _ ->
      is_assert_log_s (Procname.to_string pname)
  | _ ->
      false


let get_predefined_ms_method condition class_name method_name method_kind clang_params mk_procname
    arguments return_type attributes builtin =
  if condition then
    let procname =
      match builtin with
      | Some procname ->
          procname
      | None ->
          mk_procname class_name method_name method_kind clang_params
    in
    let ms =
      CMethodSignature.mk procname None arguments return_type ~is_ret_constexpr:false attributes
        (CAst_utils.dummy_source_range ())
        ClangMethodKind.C_FUNCTION None None None `None
    in
    Some ms
  else None


let get_predefined_ms_stringWithUTF8String class_name method_name mk_procname =
  let condition =
    class_equal class_name CFrontend_config.nsstring_cl
    && String.equal method_name CFrontend_config.string_with_utf8_m
  in
  let id_type = CType_to_sil_type.type_of_builtin_type_kind `ObjCId in
  let char_star_type =
    let char_type = CType_to_sil_type.type_of_builtin_type_kind ~is_const:true `Char_S in
    Typ.Tptr (char_type, Typ.Pk_pointer) |> Typ.mk ~quals:(Typ.mk_type_quals ())
  in
  let param_name = Mangled.from_string "x" in
  let params = [CMethodSignature.mk_param_type param_name char_star_type] in
  get_predefined_ms_method condition class_name method_name Procname.ObjC_Cpp.ObjCClassMethod [None]
    mk_procname params (id_type, Annot.Item.empty) [] None


let get_predefined_ms_is_kind_of_class class_name method_name mk_procname =
  let condition = String.equal method_name CFrontend_config.is_kind_of_class in
  let class_type = CType_to_sil_type.type_of_builtin_type_kind `ObjCClass in
  let name = Mangled.from_string CFrontend_config.self in
  let params = [CMethodSignature.mk_param_type name class_type] in
  let bool_type = CType_to_sil_type.type_of_builtin_type_kind `Bool in
  get_predefined_ms_method condition class_name method_name Procname.ObjC_Cpp.ObjCInstanceMethod
    [None] mk_procname params (bool_type, Annot.Item.empty) [] (Some BuiltinDecl.__instanceof)


let get_predefined_model_method_signature class_name method_name mk_procname =
  let next_predefined f = function Some _ as x -> x | None -> f method_name mk_procname in
  None
  |> next_predefined (get_predefined_ms_stringWithUTF8String class_name)
  |> next_predefined (get_predefined_ms_is_kind_of_class class_name)

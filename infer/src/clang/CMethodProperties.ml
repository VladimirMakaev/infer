(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)
open! IStd

(** Functions for extracting properties of functions or method declarations *)

let get_method_kind meth_decl =
  let open Clang_ast_t in
  match meth_decl with
  | FunctionDecl _ ->
      ClangMethodKind.C_FUNCTION
  | CXXMethodDecl (_, _, _, _, method_decl_info)
  | CXXConstructorDecl (_, _, _, _, method_decl_info)
  | CXXConversionDecl (_, _, _, _, method_decl_info)
  | CXXDestructorDecl (_, _, _, _, method_decl_info) ->
      if method_decl_info.Clang_ast_t.xmdi_is_static then ClangMethodKind.CPP_CLASS
      else ClangMethodKind.CPP_INSTANCE
  | ObjCMethodDecl (_, _, method_decl_info) ->
      if method_decl_info.Clang_ast_t.omdi_is_instance_method then ClangMethodKind.OBJC_INSTANCE
      else ClangMethodKind.OBJC_CLASS
  | BlockDecl _ ->
      ClangMethodKind.BLOCK
  | _ ->
      raise CFrontend_errors.Invalid_declaration


let rec is_inside_objc_class_method meth_decl =
  let open Clang_ast_t in
  match meth_decl with
  | ObjCMethodDecl _ ->
      ClangMethodKind.equal (get_method_kind meth_decl) ClangMethodKind.OBJC_CLASS
  | BlockDecl (di, _) -> (
    match CAst_utils.get_decl_opt di.di_parent_pointer with
    | Some decl ->
        is_inside_objc_class_method decl
    | None ->
        false )
  | _ ->
      false


let get_return_type method_decl =
  let open Clang_ast_t in
  match method_decl with
  | FunctionDecl (_, _, qt, _)
  | CXXMethodDecl (_, _, qt, _, _)
  | CXXConstructorDecl (_, _, qt, _, _)
  | CXXConversionDecl (_, _, qt, _, _)
  | CXXDestructorDecl (_, _, qt, _, _) ->
      CType.return_type_of_function_type qt
  | ObjCMethodDecl (_, _, omdi) ->
      (* For a property getter, clang strips type sugar (including the [nullable] qualifier) from
         the synthesized accessor's result type; the qualifier survives only on the linked
         [ObjCPropertyDecl]'s [opdi_qual_type]. Use the property's qual_type so [sil_annot_of_type]
         can recover the annotation. *)
      let is_getter = omdi.omdi_is_property_accessor && List.is_empty omdi.omdi_parameters in
      if is_getter then
        match CAst_utils.get_decl_opt_with_decl_ref_opt omdi.omdi_property_decl with
        | Some (ObjCPropertyDecl (_, _, opdi)) ->
            opdi.opdi_qual_type
        | _ ->
            omdi.omdi_result_type
      else omdi.omdi_result_type
  | _ ->
      raise CFrontend_errors.Invalid_declaration


let get_param_decls method_decl =
  let open Clang_ast_t in
  match method_decl with
  | FunctionDecl (_, _, _, function_decl_info)
  | CXXMethodDecl (_, _, _, function_decl_info, _)
  | CXXConstructorDecl (_, _, _, function_decl_info, _)
  | CXXConversionDecl (_, _, _, function_decl_info, _)
  | CXXDestructorDecl (_, _, _, function_decl_info, _) ->
      function_decl_info.fdi_parameters
  | ObjCMethodDecl (_, _, method_decl_info) ->
      method_decl_info.omdi_parameters
  | BlockDecl (_, block_decl_info) ->
      block_decl_info.bdi_parameters
  | _ ->
      raise CFrontend_errors.Invalid_declaration


let get_method_body method_decl =
  let open Clang_ast_t in
  match method_decl with
  | FunctionDecl (_, _, _, function_decl_info)
  | CXXMethodDecl (_, _, _, function_decl_info, _)
  | CXXConstructorDecl (_, _, _, function_decl_info, _)
  | CXXConversionDecl (_, _, _, function_decl_info, _)
  | CXXDestructorDecl (_, _, _, function_decl_info, _) ->
      function_decl_info.fdi_body
  | ObjCMethodDecl (_, _, method_decl_info) ->
      method_decl_info.omdi_body
  | BlockDecl (_, block_decl_info) ->
      block_decl_info.bdi_body
  | _ ->
      raise CFrontend_errors.Invalid_declaration


let get_point_of_instantiation method_decl =
  let open Clang_ast_t in
  match method_decl with
  | FunctionDecl (_, _, _, function_decl_info)
  | CXXMethodDecl (_, _, _, function_decl_info, _)
  | CXXConstructorDecl (_, _, _, function_decl_info, _)
  | CXXConversionDecl (_, _, _, function_decl_info, _)
  | CXXDestructorDecl (_, _, _, function_decl_info, _) ->
      function_decl_info.fdi_point_of_instantiation
  | ObjCMethodDecl _ | BlockDecl _ ->
      None
  | _ ->
      raise CFrontend_errors.Invalid_declaration


let is_cpp_lambda_call_operator meth_decl =
  let open Clang_ast_t in
  let rec lambda_parent parent =
    match CAst_utils.get_decl_opt parent with
    | Some (CXXRecordDecl (_, _, _, _, _, _, _, cxx_rdi)) ->
        Option.is_some cxx_rdi.xrdi_lambda_call_operator
    | Some (FunctionTemplateDecl (di, _, _)) ->
        lambda_parent di.di_parent_pointer
    | _ ->
        false
  in
  match meth_decl with
  | CXXMethodDecl (di, _, _, _, _) ->
      lambda_parent di.di_parent_pointer
  | _ ->
      false


let is_cpp_virtual method_decl =
  let open Clang_ast_t in
  match method_decl with
  | CXXMethodDecl (_, _, _, _, mdi)
  | CXXConstructorDecl (_, _, _, _, mdi)
  | CXXConversionDecl (_, _, _, _, mdi)
  | CXXDestructorDecl (_, _, _, _, mdi) ->
      mdi.xmdi_is_virtual
  | _ ->
      false


(* Does this method override one it inherits? Clang has already decided, and asking it is the
   only way to get the answer right: the relation is not recoverable downstream, because it
   depends on declarations a translation unit need not have translated.

   For C++, [xmdi_overriden_methods] is the set of VIRTUAL methods this one overrides. A method
   that merely HIDES a non-virtual base method has an empty list, which is the distinction the
   suppression cares about and had to be reconstructed by hand before. It is also already
   correct for the cases a signature comparison kept getting wrong -- aliases and typedefs,
   class templates, default arguments, top-level cv-qualifiers, multiple inheritance -- because
   clang resolves them before recording the edge.

   For Objective-C, [omdi_is_overriding] is clang's own answer. Instance and class methods live
   in different method tables, so it does not confuse a [+] with a [-] that share a selector,
   and the selector is matched as a whole rather than by parameter types. *)
let is_override method_decl =
  let open Clang_ast_t in
  match method_decl with
  | CXXMethodDecl (_, _, _, _, mdi)
  | CXXConstructorDecl (_, _, _, _, mdi)
  | CXXConversionDecl (_, _, _, _, mdi)
  | CXXDestructorDecl (_, _, _, _, mdi) ->
      not (List.is_empty mdi.xmdi_overriden_methods)
  | ObjCMethodDecl (_, _, omdi) ->
      omdi.omdi_is_overriding
  | _ ->
      false


(* A coroutine is told apart by its body: clang replaces the written body with a
   [CoroutineBodyStmt] holding the promise object, the initial and final suspensions and the
   return object. Nothing downstream records it -- by the time a procedure reaches the analysis a
   coroutine looks like an ordinary function returning whatever its promise produced. *)
let is_cpp_coroutine method_decl =
  let open Clang_ast_t in
  match method_decl with
  | FunctionDecl (_, _, _, function_decl_info)
  | CXXMethodDecl (_, _, _, function_decl_info, _)
  | CXXConstructorDecl (_, _, _, function_decl_info, _)
  | CXXConversionDecl (_, _, _, function_decl_info, _)
  | CXXDestructorDecl (_, _, _, function_decl_info, _) -> (
    match function_decl_info.fdi_body with Some (`CoroutineBodyStmt _) -> true | _ -> false )
  | _ ->
      false


let is_cpp_copy_assignment method_decl =
  let open Clang_ast_t in
  match method_decl with
  | CXXMethodDecl (_, _, _, _, mdi)
  | CXXConstructorDecl (_, _, _, _, mdi)
  | CXXConversionDecl (_, _, _, _, mdi)
  | CXXDestructorDecl (_, _, _, _, mdi) ->
      mdi.xmdi_is_copy_assignment
  | _ ->
      false


(* The implicitly defined assignment operator of a union has a body of [return *this;] and nothing
   else: copying the object representation is left to code generation by way of the "trivial" flag,
   so no assignment appears in the AST. Translating that body yields a procedure that is *defined*
   and yet writes nothing, which is worse than leaving it untranslated, as the caller then keeps
   whatever the destination held before the assignment. *)
let is_cpp_implicit_union_assignment method_decl =
  let open Clang_ast_t in
  match method_decl with
  | CXXMethodDecl (di, ni, _, _, _) -> (
      di.di_is_implicit
      && String.equal ni.ni_name "operator="
      &&
      match CAst_utils.get_decl_opt di.di_parent_pointer with
      | Some (CXXRecordDecl (_, _, _, _, _, `TTK_Union, _, _))
      | Some (ClassTemplateSpecializationDecl (_, _, _, _, _, `TTK_Union, _, _, _, _, _)) ->
          true
      | _ ->
          false )
  | _ ->
      false


let is_cpp_const_member_fun method_decl =
  let open Clang_ast_t in
  match method_decl with
  | CXXMethodDecl (_, _, _, _, mdi)
  | CXXConstructorDecl (_, _, _, _, mdi)
  | CXXConversionDecl (_, _, _, _, mdi)
  | CXXDestructorDecl (_, _, _, _, mdi) ->
      mdi.xmdi_is_const
  | _ ->
      false


let is_cpp_copy_ctor method_decl =
  let open Clang_ast_t in
  match method_decl with
  | CXXConstructorDecl (_, _, _, _, {xmdi_is_copy_constructor}) ->
      xmdi_is_copy_constructor
  | _ ->
      false


let is_cpp_move_ctor method_decl =
  let open Clang_ast_t in
  match method_decl with
  | CXXConstructorDecl (_, _, _, _, {xmdi_is_move_constructor}) ->
      xmdi_is_move_constructor
  | _ ->
      false


let cpp_constructor_is_nothrow = function
  | Clang_ast_t.CXXConstructorDecl (_, _, _, _, {xmdi_constructor_is_nothrow}) ->
      xmdi_constructor_is_nothrow
  | _ ->
      None


let is_static_ctor method_decl =
  let open Clang_ast_t in
  match method_decl with
  | FunctionDecl (decl_info, _, _, _) ->
      let attributes = decl_info.Clang_ast_t.di_attributes in
      List.exists attributes ~f:(fun attr ->
          match attr with `ConstructorAttr _ -> true | _ -> false )
  | _ ->
      false


let get_definition_linkage method_decl : ProcAttributes.definition_linkage option =
  match method_decl with
  | Clang_ast_t.FunctionDecl (decl_info, _, _, fdi)
    when ((not fdi.fdi_is_inline) || fdi.fdi_is_external_inline_definition)
         && not
              ( fdi.fdi_is_constexpr || fdi.fdi_is_static
              || Option.is_some fdi.fdi_template_specialization
              || List.exists decl_info.di_attributes ~f:(function
                | `DLLImportAttr _ ->
                    true
                | _ ->
                    false ) ) ->
      (* clang also gives the attribute to a definition whose earlier declaration or
         [#pragma weak] makes it weak *)
      if List.exists decl_info.di_attributes ~f:(function `WeakAttr _ -> true | _ -> false) then
        Some Weak
      else Some Strong
  | _ ->
      None


let is_cpp_deleted method_decl =
  let open Clang_ast_t in
  match method_decl with
  | CXXConstructorDecl (_, _, _, fdi, _)
  | CXXConversionDecl (_, _, _, fdi, _)
  | CXXDestructorDecl (_, _, _, fdi, _)
  | CXXMethodDecl (_, _, _, fdi, _) ->
      fdi.fdi_is_deleted
  | _ ->
      false


let is_constexpr decl =
  match Clang_ast_proj.get_function_decl_tuple decl with
  | Some (_, _, _, {Clang_ast_t.fdi_is_constexpr}) ->
      fdi_is_constexpr
  | None ->
      false


let get_init_list_instrs method_decl =
  let open Clang_ast_t in
  match method_decl with
  | CXXMethodDecl (_, _, _, _, mdi)
  | CXXConstructorDecl (_, _, _, _, mdi)
  | CXXConversionDecl (_, _, _, _, mdi)
  | CXXDestructorDecl (_, _, _, _, mdi) ->
      let create_custom_instr construct_instr =
        CFrontend_config.CXXConstructorInit construct_instr
      in
      List.map ~f:create_custom_instr mdi.xmdi_cxx_ctor_initializers
  | _ ->
      []


let get_pointer_to_property method_decl =
  let open Clang_ast_t in
  match method_decl with
  | ObjCMethodDecl (_, _, mdi) -> (
    match mdi.Clang_ast_t.omdi_property_decl with
    | Some decl_ref ->
        Some decl_ref.Clang_ast_t.dr_decl_pointer
    | None ->
        None )
  | _ ->
      None


let is_no_return method_decl =
  match Clang_ast_proj.get_function_decl_tuple method_decl with
  | Some (_, _, _, {Clang_ast_t.fdi_is_no_return= true}) ->
      true
  | _ ->
      false


let is_variadic method_decl =
  let open Clang_ast_t in
  match method_decl with
  | FunctionDecl (_, _, _, function_decl_info)
  | CXXMethodDecl (_, _, _, function_decl_info, _)
  | CXXConstructorDecl (_, _, _, function_decl_info, _)
  | CXXConversionDecl (_, _, _, function_decl_info, _)
  | CXXDestructorDecl (_, _, _, function_decl_info, _) ->
      function_decl_info.fdi_is_variadic
  | ObjCMethodDecl (_, _, method_decl_info) ->
      method_decl_info.Clang_ast_t.omdi_is_variadic
  | BlockDecl (_, block_decl_info) ->
      block_decl_info.bdi_is_variadic
  | _ ->
      raise CFrontend_errors.Invalid_declaration


let get_block_captured_variables method_decl =
  let open Clang_ast_t in
  match method_decl with
  | BlockDecl (_, block_decl_info) ->
      block_decl_info.bdi_captured_variables
  | _ ->
      []

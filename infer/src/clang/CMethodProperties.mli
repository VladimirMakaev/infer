(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

open! IStd

(** Functions for extracting properties of functions or method declarations *)

val get_method_kind : Clang_ast_t.decl -> ClangMethodKind.t

val is_inside_objc_class_method : Clang_ast_t.decl -> bool

val get_return_type : Clang_ast_t.decl -> Clang_ast_t.qual_type

val get_param_decls : Clang_ast_t.decl -> Clang_ast_t.decl list

val get_method_body : Clang_ast_t.decl -> Clang_ast_t.stmt option

val get_point_of_instantiation : Clang_ast_t.decl -> Clang_ast_t.source_location option

val is_cpp_lambda_call_operator : Clang_ast_t.decl -> bool

val is_cpp_const_member_fun : Clang_ast_t.decl -> bool

val is_cpp_virtual : Clang_ast_t.decl -> bool

val is_override : Clang_ast_t.decl -> bool
(** clang's own answer: a C++ method with a non-empty [xmdi_overriden_methods], or an Objective-C
    method with [omdi_is_overriding]. Hiding a non-virtual base method is not overriding and gives
    [false]. *)

val is_cpp_coroutine : Clang_ast_t.decl -> bool

val is_cpp_copy_assignment : Clang_ast_t.decl -> bool

val is_cpp_implicit_union_assignment : Clang_ast_t.decl -> bool
(** the implicitly defined copy or move assignment operator of a union, whose body in the AST is
    [return *this;] and so assigns nothing *)

val is_cpp_copy_ctor : Clang_ast_t.decl -> bool

val is_cpp_move_ctor : Clang_ast_t.decl -> bool

val cpp_constructor_is_nothrow : Clang_ast_t.decl -> bool option

val is_static_ctor : Clang_ast_t.decl -> bool

val get_definition_linkage : Clang_ast_t.decl -> ProcAttributes.definition_linkage option
(** What a linker does with the definition of a non-member function written without [constexpr],
    [static], template arguments or [dllimport], and without [inline] unless clang emits it as an
    external symbol anyway (a C [extern inline] definition, one with a declaration that is not
    inline, or a GNU89 one): clang emits a strong external symbol for it, or a weak one when it is
    declared weak. [None] for every other function (inline only, C++ inline, templates, methods,
    internal...), where the emitted symbol depends on more than the declaration shows. *)

val is_cpp_deleted : Clang_ast_t.decl -> bool

val is_constexpr : Clang_ast_t.decl -> bool

val get_init_list_instrs : Clang_ast_t.decl -> CFrontend_config.instr_type list

val get_pointer_to_property : Clang_ast_t.decl -> Clang_ast_t.pointer option

val is_no_return : Clang_ast_t.decl -> bool

val is_variadic : Clang_ast_t.decl -> bool

val get_block_captured_variables : Clang_ast_t.decl -> Clang_ast_t.block_captured_variable list

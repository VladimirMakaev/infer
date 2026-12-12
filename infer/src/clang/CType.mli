(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

open! IStd

(** Utility module for retrieving types *)

val add_pointer_to_typ : Typ.t -> Typ.t

val add_volatile : volatile:bool -> Typ.t -> Typ.t
(** [typ], volatile-qualified if [volatile] holds. This is the type for a [Load] or [Store] that
    accesses a volatile lvalue: the frontend types such an instruction with the type of the
    expression it translates, and that type has lost the qualifier in four cases. An
    lvalue-to-rvalue conversion strips it in C and C++. In C, an assignment, a compound assignment
    or [++]/[--] has the unqualified type of its operand. A C++ postfix [++]/[--] is a prvalue. A
    struct copy accesses the fields with their declared types. *)

val objc_classname_of_type : Typ.t -> Typ.Name.t

val objc_classname_of_desc : Typ.desc -> Typ.Name.t

val is_class : Typ.t -> bool

val return_type_of_function_type : Clang_ast_t.qual_type -> Clang_ast_t.qual_type

val is_block_type : Clang_ast_t.qual_type -> bool

val is_pointer_type : Clang_ast_t.qual_type -> bool
(** C pointer, Objective-C object pointer or block pointer *)

val is_reference_type : Clang_ast_t.qual_type -> bool

val is_vector_type : Clang_ast_t.qual_type -> bool
(** clang vector types, e.g. [__attribute__((vector_size(N)))] or
    [__attribute__((ext_vector_type(N)))] *)

val is_pointer_to_const : Clang_ast_t.qual_type -> bool

val params_of_function_pointer_type : Clang_ast_t.qual_type -> Clang_ast_t.qual_type list option
(** the parameter types of the prototype of the functions that the type points to *)

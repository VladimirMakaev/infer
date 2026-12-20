(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

open! IStd

(** Functions for transformations of ast nodes *)

val dummy_source_range : unit -> Clang_ast_t.source_range

val dummy_stmt_info : unit -> Clang_ast_t.stmt_info

val get_fresh_pointer : unit -> Clang_ast_t.pointer

val get_decl : Clang_ast_t.pointer -> Clang_ast_t.decl option

val get_decl_opt : Clang_ast_t.pointer option -> Clang_ast_t.decl option

val get_stmt : Clang_ast_t.pointer -> Clang_ast_t.source_range -> Clang_ast_t.stmt option

val get_stmt_exn : Clang_ast_t.pointer -> Clang_ast_t.source_range -> Clang_ast_t.stmt

val get_stmt_opt : Clang_ast_t.pointer option -> Clang_ast_t.source_range -> Clang_ast_t.stmt option

val get_decl_opt_with_decl_ref : Clang_ast_t.decl_ref -> Clang_ast_t.decl option

val get_decl_opt_with_decl_ref_opt : Clang_ast_t.decl_ref option -> Clang_ast_t.decl option

val update_sil_types_map : Clang_ast_t.type_ptr -> Typ.desc -> unit

val update_enum_map_exn : Clang_ast_t.pointer -> Exp.t -> unit

val add_enum_constant : Clang_ast_t.pointer -> Clang_ast_t.pointer option -> unit

val get_enum_constant_exp_exn : Clang_ast_t.pointer -> Clang_ast_t.pointer option * Exp.t option

val get_qualified_name : ?linters_mode:bool -> Clang_ast_t.named_decl_info -> QualifiedCppName.t
(** returns sanitized, fully qualified name given name info *)

val get_unqualified_name : Clang_ast_t.named_decl_info -> string
(** returns sanitized unqualified name given name info *)

val get_class_name_from_member : Clang_ast_t.named_decl_info -> QualifiedCppName.t
(** returns qualified class name given member name info *)

val get_type : Clang_ast_t.type_ptr -> Clang_ast_t.c_type option
(** looks up clang pointer to type and returns c_type. It requires type_ptr to be `TPtr. *)

val get_desugared_type : Clang_ast_t.type_ptr -> Clang_ast_t.c_type option
(** looks up clang pointer to type and resolves any sugar around it. See get_type for more info and
    restrictions *)

val get_decl_from_typ_ptr : Clang_ast_t.type_ptr -> Clang_ast_t.decl option
(** returns declaration of the type for certain types (RecordType, ObjCInterfaceType and None for
    others *)

type qual_type_to_sil_type = Tenv.t -> Clang_ast_t.qual_type -> Typ.t

type procname_from_decl =
     ?tenv:Tenv.t
  -> ?block_return_type:Clang_ast_t.qual_type
  -> ?outer_proc:Procname.t
  -> Clang_ast_t.decl
  -> Procname.t

val qual_type_of_decl_ptr : Clang_ast_t.pointer -> Clang_ast_t.qual_type

val add_type_from_decl_ref_opt :
  qual_type_to_sil_type -> Tenv.t -> Clang_ast_t.decl_ref option -> bool -> unit

val add_type_from_decl_ref_list :
  qual_type_to_sil_type -> Tenv.t -> Clang_ast_t.decl_ref list -> unit

val get_function_decl_with_body : Clang_ast_t.pointer -> Clang_ast_t.decl option

val get_info_from_decl_ref :
  Clang_ast_t.decl_ref -> Clang_ast_t.named_decl_info * Clang_ast_t.pointer * Clang_ast_t.qual_type

val sil_annot_of_type : Clang_ast_t.qual_type -> Annot.Item.t

val sil_annot_of_return_type : Clang_ast_t.decl -> Clang_ast_t.qual_type -> Annot.Item.t
(** [sil_annot_of_type] of the return type of a declaration; for C functions and C++ methods, it
    also finds nullability written in typedefs and type aliases, [_Nullable_result] counts as
    [_Nullable], and the [returns_nonnull] attribute counts as [_Nonnull] when the type is neither
    [_Nullable] nor [_Nonnull] *)

val sil_annot_of_function_attributes : Clang_ast_t.attribute list -> Annot.Item.t
(** [Annotations.requires_capability] with the distinct capabilities as parameters if the function
    must be called with some capability held, ie it has a [requires_capability] attribute with an
    argument that is not a negative capability [!mu]; and [Annotations.acquire_capability],
    [Annotations.release_capability] and [Annotations.try_acquire_capability] with the capabilities
    that the function acquires or releases, ["this"] for the object a method is called on. A
    [try_acquire_capability] that succeeds when the function returns [false] has a parameter
    [Annotations.fails_on_true]. *)

val sil_annot_of_field_attributes : Clang_ast_t.attribute list -> Annot.Item.t

val sil_annot_of_class_attributes : Clang_ast_t.attribute list -> Annot.Item.t
(** [Annotations.capability] if the class is itself a lock, and [Annotations.scoped_lockable] if
    instances of it hold a capability for their lifetime, such as a lock guard. Neither carries
    parameters: only the presence of the attribute is exported. *)

(** [Annotations.guarded_by] with the capability as parameter if the field has a [guarded_by]
    attribute *)

val type_of_decl : Clang_ast_t.decl -> Clang_ast_t.type_ptr option

val get_record_fields : Clang_ast_t.decl -> Clang_ast_t.decl list

val get_cxx_base_classes : Clang_ast_t.decl -> Clang_ast_t.type_ptr list

val get_cxx_virtual_base_classes : Clang_ast_t.decl -> Clang_ast_t.type_ptr list

val is_nonnull_param : Clang_ast_t.decl -> index:int -> Clang_ast_t.decl -> bool
(** whether the parameter [param] at zero-based position [index] of the C function or C++ method
    [decl] must not be null: its type is [_Nonnull], also through typedefs, or it is not [_Nullable]
    and the [nonnull] attribute of [decl] or of [param] covers it; the caller checks that the
    parameter is a pointer, as clang ignores [nonnull] on other parameters *)

val is_no_escape_block_arg : Clang_ast_t.decl -> bool

val is_cpp_implicit_decl : Clang_ast_t.decl -> bool

val get_superclass_curr_class_objc_from_decl : Clang_ast_t.decl -> Clang_ast_t.decl_ref option

val get_captured_mode :
     lci_capture_this:bool
  -> lci_capture_kind:[< `LCK_ByCopy | `LCK_ByRef | `LCK_StarThis | `LCK_This | `LCK_VLAType]
  -> CapturedVar.capture_mode

val create_objc_block_name : Clang_ast_t.decl_info -> Clang_ast_t.block_decl_info -> string * string

(** How a structured binding is translated. Not modelled: the initialization of the decomposed
    object of a global or static local decomposition, and C++26 binding packs, whose bindings the
    clang plugin does not export. *)
type structured_binding =
  | BindingExpr of Clang_ast_t.stmt
      (** decomposition of an array, a vector, a complex number or a struct: the binding is a name
          for this expression, an element or a field of the decomposed object *)
  | BindingTemporary of {init: Clang_ast_t.stmt; qual_type: Clang_ast_t.qual_type}
      (** tuple-like binding to the result of a [get<i>()] that returns by value: the binding is the
          lifetime-extended temporary holding that result, of type [qual_type], and is initialized
          like a variable with [init] *)
  | BindingReference
      (** tuple-like binding when [std::tuple_element<i, E>::type] is a reference, eg for
          [std::tuple<int&>], or when the decomposed object is a reference not bound to a temporary,
          eg [auto& [x, y] = p;]: the binding is a reference to the result of [get<i>()] *)
  | BindingAlias
      (** other tuple-like bindings, when the decomposed object is a copy or a temporary bound to a
          reference: the binding is an alias for the result of [get<i>()], an object that usually
          belongs to the decomposed object *)

val get_structured_binding :
  Clang_ast_t.qual_type -> Clang_ast_t.binding_decl_info -> structured_binding option
(** [get_structured_binding qual_type binding_info] for a binding of type [qual_type]; [None] when
    the AST does not say what the binding refers to *)

val chosen_arm : Clang_ast_t.stmt -> Clang_ast_t.stmt option
(** the arm of [__builtin_choose_expr (c, a, b)] that the constant [c] selects, the only one
    evaluated *)

(** The labels a GNU computed goto, [goto *e], may jump to, read from the AST of a procedure. *)
module IndirectGoto : sig
  type label = {pointer: Clang_ast_t.pointer  (** of the [LabelDecl] *); name: string}

  type t

  val collect : Clang_ast_t.stmt list -> t
  (** reads the statements translated into one procedure: its body and its constructor initializers,
      with the expressions they evaluate outside their children (default arguments, sources of
      opaque values). Unevaluated operands, discarded branches and unselected arms are not read.
      Nested code (lambda and block bodies, local classes) is another procedure: its labels are not
      read, and the variables it names are not tracked. Neither are the variables that code with no
      translation names, such as the size of a variable length array that [sizeof] measures,
      references and what they are bound to, variables with a cleanup function, nor the variables
      read other than by a computed goto or by the definition of another tracked variable. No
      variable is tracked when the procedure, or code nested in it, runs code that is not in the
      AST: the sizes of variable length arrays and the operands of [__typeof__] in types written in
      casts, behind pointers or typedefs, or in [sizeof (type)]. *)

  val label_value : t -> Clang_ast_t.pointer -> IntLit.t option
  (** a constant standing for the address of a label in the computed gotos of the procedure,
      distinct for each label whose address it takes *)

  val tag : t -> expr:Clang_ast_t.pointer -> Clang_ast_t.pointer -> IntLit.t option
  (** [tag t ~expr l] is [label_value t l] when the value of the [&&l] expression [expr] only
      reaches computed gotos, possibly through tracked variables and arrays; other expressions keep
      the address unknown *)

  val constant_target : Clang_ast_t.stmt -> label option
  (** [l] when the target of an indirect goto is [&&l], looking through parentheses, implicit casts,
      [__extension__], [_Generic] and [__builtin_choose_expr] as Clang does: Clang compiles that
      jump as [goto l] *)

  (** where a [goto *e] that is not [goto *&&l] may jump *)
  type jump =
    | Single of label  (** [e] can only be the address of this label *)
    | Values of label list
        (** [e] is the value of one of these labels, read through tracked variables and arrays *)
    | Table of {table: Clang_ast_t.pointer; subscript: Clang_ast_t.stmt; entries: (int * label) list}
        (** [e] is [table[i]], for a tracked array initialized with label addresses: entry [i].
            [subscript] is the [table[i]] expression. *)
    | Any of label list
        (** [e] has an unknown origin: it is the address of any label whose address the procedure
            takes in code it evaluates, or of any label of the procedure when it runs code that is
            not in the AST *)

  val classify : t -> Clang_ast_t.stmt -> jump
end

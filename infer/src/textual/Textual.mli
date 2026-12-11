(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

open! IStd
module F = Format
module Hashtbl = Stdlib.Hashtbl

module Lang : sig
  type t = C | Hack | Java | Python | Rust | Swift | ObjectiveC [@@deriving compare, equal, hash]

  val of_string : string -> t option [@@warning "-unused-value-declaration"]

  val to_string : t -> string

  val is_swift : t -> bool

  val is_c : t -> bool
end

val is_plain_ident : string -> bool
(** whether the lexer reads this name as a plain identifier; in C, C++, Objective-C and Java modules
    the printer writes any other name between backquotes, which reads back as the exact name *)

module Location : sig
  type t =
    | Known of {line: int; col: int}
    | Unknown
    | Macro of {line: int; col: int; macro_file: int option; macro_line: int}
        (** a location in the expansion of a macro: [line] and [col] as for [Known], and the file
            and line SIL records for the expansion (its [Location.macro_file_opt] and [macro_line]),
            written [@[line:col@macro_line]] in a location annotation when the file is the one the
            location reads back with ([macro_file = None]), else [@[line:col@index:macro_line]],
            [index] naming an entry of the module's [.macro_files] *)
  [@@deriving compare]

  val known : line:int -> col:int -> t

  val is_known : t -> bool

  val decr_line : t -> t

  val pp : F.formatter -> t -> unit

  val pp_line : F.formatter -> t -> unit
end

module type NAME = sig
  type t = {value: string; loc: Location.t} [@@deriving compare, equal, hash]

  val of_string : ?loc:Location.t -> string -> t
  (** we replace any dot in the string by '::' because dot is a reserved separator in Textual *)

  val to_string : t -> string

  val pp : F.formatter -> t -> unit

  val is_hack_init : t -> bool
  [@@warning "-unused-value-declaration"]
  (** part of the [NAME] signature; used internally via [ProcName.is_hack_init] *)

  module Hashtbl : Hashtbl.S with type key = t

  module HashSet : HashSet.S with type elt = t

  module Map : Stdlib.Map.S with type key = t

  module Set : Stdlib.Set.S with type elt = t
end

module ProcName : NAME (* procedure names, without their attachement type *)

module VarName : sig
  (* variables names *)
  type t [@@deriving compare, equal, hash]

  val location : t -> Location.t

  val of_string : ?loc:Location.t -> string -> t

  val of_mangled : ?loc:Location.t -> Mangled.t -> t

  val to_string : t -> string

  val to_mangled : t -> Mangled.t

  val pp : F.formatter -> t -> unit

  module Hashtbl : Hashtbl.S with type key = t

  module HashSet : HashSet.S with type elt = t

  module Map : Stdlib.Map.S with type key = t

  module Set : Stdlib.Set.S with type elt = t

  val is_hack_reified_generics_param : t -> bool
end

module FieldName : NAME (* field names, without their enclosing types *)

module NodeName : NAME (* node names, also called labels *)

module BaseTypeName : sig
  include NAME

  val swift_tuple_class_name : t

  val swift_type_name : t

  val swift_any_type_name : t

  val rust_tuple_class_name : t
  [@@warning "-unused-value-declaration"]
  (** used internally by [TypeName.mk_rust_tuple_type_name] *)
end

module TypeName : sig
  (* structured value type name *)
  type t = {name: BaseTypeName.t; args: t list} [@@deriving compare, equal, hash]

  val of_string : ?loc:Location.t -> string -> t
  (** we replace any dot in the string by '::' because dot is a reserved separator in Textual *)

  val of_string_no_dot_escape : string -> t

  val of_template_arg_text : string -> t
  (** a C++ template argument that is not a type name ([int], [3], [?], ...), kept as its Textual
      text and printed as it is: see [TemplateArg] *)

  val template_arg_text : t -> string option
  (** the text of a type name built by [of_template_arg_text] *)

  val mk_swift_tuple_type_name : t list -> t

  val mk_rust_tuple_type_name : t list -> t

  val mk_swift_type_name : ?plain_name:string -> string -> t

  val sil_string : t

  (** the name of the Textual string type *)

  val pp : F.formatter -> t -> unit

  module Hashtbl : Hashtbl.S with type key = t

  module HashSet : HashSet.S with type elt = t

  module Map : Stdlib.Map.S with type key = t

  module Set : Stdlib.Set.S with type elt = t

  val hack_generics : t

  val wildcard : t

  val swift_mangled_name_of_type_name : t -> string option

  val swift_plain_name_of_type_name : t -> string option
end

module QualifiedProcName : sig
  type enclosing_class = TopLevel | Enclosing of TypeName.t [@@deriving equal, hash, compare]

  type method_kind = ClassMethod | InstanceMethod [@@deriving compare, equal, hash]

  type proc_metadata = {lang: Lang.t option; method_kind: method_kind option}
  [@@deriving compare, equal, hash]

  type t = {enclosing_class: enclosing_class; name: ProcName.t; metadata: proc_metadata option}
  [@@deriving compare, equal, hash]
  (* procedure name [name] is attached to the name space [enclosing_class] *)

  val make_qualified_proc_name : ?metadata:proc_metadata -> enclosing_class -> ProcName.t -> t

  val is_cross_lang : t -> bool

  module Map : Stdlib.Map.S with type key = t

  val pp : F.formatter -> t -> unit

  val name : t -> ProcName.t

  val get_class_name : t -> TypeName.t option

  val contains_wildcard : t -> bool

  val is_hack_closure_generated_invoke : t -> bool

  val is_python_builtin : t -> bool

  val is_llvm_builtin : t -> bool

  val is_llvm_init_tuple : t -> bool

  module Hashtbl : Hashtbl.S with type key = t
end

type qualified_fieldname = {enclosing_class: TypeName.t; name: FieldName.t}
[@@deriving equal, compare]
(* field name [name] must be declared in type [enclosing_class] *)

val pp_qualified_fieldname : F.formatter -> qualified_fieldname -> unit

module QualifiedFieldNameSet : Stdlib.Set.S with type elt = qualified_fieldname

(** Types, attributes and annotation values refer to one another: a pointer type has attributes, and
    the value of an annotation parameter can be a class, written as a type. They are defined
    together here and named in [Typ] and [Attr]. *)
type int_kind =
  | Char
  | SChar
  | UChar
  | Bool
  | Short
  | UShort
  | UInt
  | Long
  | ULong
  | LongLong
  | ULongLong
  | I128
  | U128

type float_kind = Double | LongDouble

type typ =
  | Int
  | Float
  | IntKind of int_kind
  | FloatKind of float_kind
  | Null
  | Void
  | Fun of function_prototype option
  | Ptr of typ * attr list
  | Struct of TypeName.t
  | Array of typ * int option
  | Qualified of typ * attr list

and function_prototype = {params_type: typ list; return_type: typ}

and attr = {name: string; values: string list; params: annot_param list; loc: Location.t}

(** a parameter of an annotation, positional or named: [.annot = "Name"(v, name = v)] *)
and annot_param = {param_name: string option; param_value: annot_value}

(** the value of an annotation parameter: a string, [true] or [false], an enum constant [T.V], a
    class [<typ>], an array [{v, ...}] or an annotation ["Name"(params)] *)
and annot_value =
  | AnnotStr of string
  | AnnotBool of bool
  | AnnotEnum of TypeName.t * string
  | AnnotClass of typ
  | AnnotArray of annot_value list
  | AnnotNested of string * annot_param list

module Attr : sig
  (** [params] are the parameters of an annotation, [.annot = "Name"(params)]; empty for every other
      attribute *)
  type t = attr = {name: string; values: string list; params: annot_param list; loc: Location.t}

  val name : t -> string [@@warning "-unused-value-declaration"]

  val values : t -> string list [@@warning "-unused-value-declaration"]

  val mk_source_language : Lang.t -> t

  val mk : string -> t
  (** an attribute without values, [.name] *)

  val mk_static : t

  val mk_variadic : t

  val mk_weak : t

  val mk_annot : ?params:annot_param list -> string -> t
  (** [.annot = "<class>"], or [.annot = "<class>"(params)]: a SIL annotation, on a struct, a field,
      a result or a formal type *)

  val find_annot : t -> string option

  val find_annot_with_params : t -> (string * annot_param list) option
  (** an annotation and its parameters *)

  val mk_final : t

  val is_async : t -> bool

  val is_abstract : t -> bool

  val is_alias : t -> bool

  val is_closure_wrapper : t -> bool

  val is_weak_self_capture : t -> bool

  val is_hack_wrapper : t -> bool

  val is_final : t -> bool

  val is_notnull : t -> bool

  val mk_by_value : t
  (** [.by_value] on a C++ formal of reference type that is not one of the procedure's
      [reference_formals]: a class passed by value, which the clang frontend passes as a reference
      to a copy, or a receiver that a call site types as a reference *)

  val is_by_value : t -> bool

  val mk_const_pointee : t
  (** [.const_pointee] on a C/C++ formal that points to a const value, one of the procedure's
      [const_formals] *)

  val is_const_pointee : t -> bool

  val mk_unused : t
  (** [.unused] on a C/C++ formal declared with the [unused] attribute, one of the procedure's
      [unused_formals] *)

  val is_unused : t -> bool

  val is_static : t -> bool

  val is_weak : t -> bool

  val mk_noreturn : t
  (** [.noreturn] on a procedure: it is known not to return *)

  val is_noreturn : t -> bool

  val mk_added_return_param : t

  val is_added_return_param : t -> bool

  val mk_synchronized : t
  (** [.synchronized] on a Java synchronized method *)

  val is_synchronized : t -> bool

  val mk_access : string -> t
  (** [.access = "private"] (or ["protected"], ["public"]) on a procedure whose access is not the
      default *)

  val find_access : t -> string option

  val mk_instantiated_at : ?macro:string -> string -> t
  (** [.instantiated_at = "<file>:<line>:<column>"] on a template instantiation: where it is first
      instantiated ([ProcAttributes.loc_instantiated]); with [~macro], the second value
      ["<macro file>:<macro line>"] of a place in a macro expansion *)

  val find_instantiated_at : t -> (string * string option) option

  val mk_nothrow : bool -> t
  (** [.nothrow] on a C++ constructor clang knows does not throw, [.nothrow = "false"] on one it
      knows may throw (ProcAttributes.cpp_constructor_is_nothrow) *)

  val find_nothrow : t -> bool option

  val mk_throws : string list -> t
  (** [.throws = "java.io.IOException", ...] on a Java method with a [throws] clause
      (ProcAttributes.exceptions) *)

  val find_throws : t -> string list option

  val mk_interface : t
  (** [.kind = "interface"] on a Java interface (JavaClassInfo.kind), as on a Hack interface *)

  val mk_abstract : t
  (** [.abstract] on a Java abstract class (JavaClassInfo.kind), as on a Hack abstract class *)

  val mk_objc_class : t
  (** [.kind = "objc_class"] on an Objective-C class (Typ.Name.ObjcClass) *)

  val is_objc_class : t -> bool

  val mk_objc_protocol : t
  (** [.kind = "objc_protocol"] on an Objective-C protocol (Typ.Name.ObjcProtocol) *)

  val is_objc_protocol : t -> bool

  val mk_objc_protocols : string list -> t
  (** [.objc_protocols = "P", "protocol Q", ...]: the protocols an Objective-C class adopts
      (Struct.objc_protocols), each the name of a class or [protocol <name>] *)

  val find_objc_protocols : t -> string list option

  val mk_objc_exported : string list -> t
  (** [.objc_exported = "<kind>", "<name>", "<class>", "<parameter>", ...]: one method an
      Objective-C interface declares (Struct.exported_objc_methods) *)

  val find_objc_exported : t -> string list option

  val mk_objc_copy : t
  (** [.objc_copy], [.objc_strong], [.objc_weak]: the field of an Objective-C property declared so
      (Struct.field.objc_property_attributes) *)

  val mk_objc_strong : t

  val mk_objc_weak : t

  val is_objc_copy : t -> bool

  val is_objc_strong : t -> bool

  val is_objc_weak : t -> bool

  val mk_objc_accessor : getter:bool -> class_name:string -> field:string -> t
  (** [.objc_getter = "<class>", "<field>"] or [.objc_setter = ...] on the accessor of an
      Objective-C property (ProcAttributes.objc_accessor) *)

  val find_objc_accessor : t -> ([`Getter | `Setter] * string * string) option

  val mk_block : name:string -> mangled:string -> t
  (** [.block = "<name>", "<mangled>"] on an Objective-C block (Procname.Block) *)

  val find_block : t -> (string * string) option

  val mk_block_class : string -> t
  (** [.block_class = "<class>"]: the class of the method a block is in (objc_block_sig.class_name)
  *)

  val find_block_class : t -> string option

  val mk_block_passed_to : string -> t
  (** [.block_passed_to = "<callee>"] on a block passed as an argument, with [.noescape] and
      [.in_outer_block] (ProcAttributes.block_as_arg_attributes) *)

  val find_block_passed_to : t -> string option

  val mk_not_member : t
  (** [.member = "no"]: a procedure in a class that is not one of its class's methods (Struct.t
      methods), where the reader would assume it is (C, C++, Objective-C) *)

  val is_not_member : t -> bool

  val mk_stored_attributes : t
  (** [.stored = "attributes"]: a declaration the module calls for which the frontend stored its
      attributes only, not a procdesc *)

  val is_stored_attributes : t -> bool

  val mk_noescape : t

  val is_noescape : t -> bool

  val mk_in_outer_block : t

  val is_in_outer_block : t -> bool

  val mk_sentinel : int * int -> t
  (** [.sentinel = "<sentinel>", "<null position>"] on a C function with the [sentinel] attribute
      (ProcAttributes.sentinel_attr) *)

  val find_sentinel : t -> (int * int) option

  val mk_scalar_indexed_return : string -> t
  (** [.scalar_indexed_return = "<C>"] on a C++ method that returns a reference to an element of the
      record [C] it indexes, the record as the text of a template argument
      (ProcAttributes.cpp_scalar_indexed_return, whose element type is the method's return type
      without its reference) *)

  val find_scalar_indexed_return : t -> string option

  val mk_code_block_exit : string -> t
  (** [.code_block_exit = "<label>"] on the label of a node that opens a code block: the node that
      closes it (Procdesc.Node.code_block_exit) *)

  val find_code_block_exit : t -> string option

  val mk_translation_unit : string -> t
  (** [.translation_unit = "<file>"] on a global's declaration: the SIL [Global_var] is defined in
      that translation unit *)

  val find_translation_unit : t -> string option

  (** a [Global_var] flag of a global's declaration; only flags whose value is not the default of
      [Pvar.mk_global] are written *)
  type global_flag =
    | Constexpr
    | Ice
    | Not_pod
    | Static_local
    | Static_global
    | Constant_array
    | Const
    | Volatile
    | Weak
    | Thread_local

  val mk_global_flag : global_flag -> t

  val is_global_flag : global_flag -> t -> bool

  (** the facts of a SIL local variable that differ from the defaults, on its declaration *)
  type local_flag =
    | Modify_in_block
    | Local_constexpr
    | Declared_unused
    | Empty_pod_reference_only
    | Structured_binding
    | Cleanup

  val mk_local_flag : local_flag -> t

  val is_local_flag : local_flag -> t -> bool

  (** the facts of a procedure that differ from the defaults, on its definition or declaration (its
      access is [.access]): those clang records on a C++ procedure, and that a Java method is
      synthetic or a bridge *)
  type proc_flag =
    | Implicit
    | Copy_ctor
    | Move_ctor
    | Copy_assignment
    | Virtual
    | Deleted
    | Const_member
    | Ret_constexpr
    | Empty_user_ctor
    | Coroutine  (** [.coroutine]: a C++20 coroutine *)
    | Synthetic
    | Bridge
    | Override  (** the method overrides one it inherits (ProcAttributes.is_override) *)
    | Ret_not_pod  (** [.ret_not_pod]: clang finds the return type not POD (is_ret_type_pod) *)
    | Static_ctor
        (** [.static_ctor]: a C function with the [constructor] attribute (is_static_ctor) *)
    | Native  (** [.native]: a Java [native] method (ProcAttributes.is_native) *)
    | Objc_arc
        (** [.objc_arc]: an Objective-C procedure compiled with ARC (ProcAttributes.is_objc_arc_on)
        *)

  val all_of_proc_flag : proc_flag list

  val mk_proc_flag : proc_flag -> t

  val is_proc_flag : proc_flag -> t -> bool

  val mk_tmp : int -> t
  (** [.tmp = "<stamp>"]: the local is the temporary of the SIL ident with this stamp *)

  val find_tmp : t -> int option

  val mk_stride : int -> t
  (** [.stride = "<bytes>"], written before an array type whose element type does not give its
      stride, as an array of structs: the size in bytes of an element, which Textual has no layout
      to compute *)

  val find_stride : t -> int option

  val mk_formal_name : string -> t
  (** the name of a formal of a declaration, printed [name: typ] (never as an attribute) *)

  val find_formal_name : t -> string option

  val is_interface : t -> bool

  val is_trait : t -> bool

  val is_member : t -> bool

  val is_stored_none : t -> bool

  val is_union : t -> bool

  val is_trivially_copyable : t -> bool
  (** [.trivially_copyable] on a C++ struct: clang found the class trivially copyable *)

  val is_no_move_operations : t -> bool
  (** [.no_move_operations] on a C++ struct: the class has no move constructor or move assignment to
      use *)

  val is_variadic : t -> bool

  val is_const : t -> bool

  val mk_const : t
  (** [.constant], read back as a const-qualified type *)

  val mk_volatile : t

  val mk_reference : t
  (** [.reference]: the type is a reference in the source (Typ.quals.is_reference), as clang records
      for [T&] and [T&&]; the pointer kind alone does not say it *)

  val is_reference : t -> bool

  val is_volatile : t -> bool

  val mk_restrict : t

  val is_restrict : t -> bool

  val is_rust_reference : t -> bool

  val is_rust_raw : t -> bool

  val is_rust_mut : t -> bool

  val is_rust_const : t -> bool

  val mk_python_args : string list -> t

  val find_python_args : t -> string list option

  val ptr_lvalue_reference : t

  val ptr_rvalue_reference : t

  val ptr_objc_weak : t

  val ptr_unsafe_unretained : t

  val ptr_autoreleasing : t

  val ptr_nonull : t

  val ptr_nullable : t

  val mk_async : t

  val mk_closure_wrapper : t

  val mk_weak_self_capture : t

  val mk_trait : t

  val mk_member : t
  (** [.member] on a Java declaration: the method is one of its class's (a call site may declare its
      callee by the class of the receiver instead) *)

  val mk_stored_none : t
  (** [.stored = "none"] on a declaration, in any language: the procedure has no procdesc and no
      attributes, as a method that clang lists in its class but records nothing for *)

  val mk_union : t
  (** [.kind = "union"] on a C/C++ type declaration: the type is a union, not a struct *)

  val mk_trivially_copyable : t

  val mk_no_move_operations : t

  val ptr_rust_reference : t

  val ptr_rust_raw : t

  val ptr_rust_mut : t

  val ptr_rust_const : t

  val mk_plain_name : string -> t

  val mk_mangled : string -> t
  (** the mangled name of a C++ class template specialization, on its declaration *)

  val get_mangled : t -> string option

  val mk_template_args : string -> t

  val mk_captured :
    ?extras:string list -> plain:string -> mangled:string -> by_ref:bool -> typ:string -> unit -> t

  val get_captured_extras : t -> (string * string option) list
  (** what an Objective-C block's capture records beyond a C++ lambda's: [from=<line>:<col>],
      [from_file=<file>], [from_macro=<file>:<line>] (CapturedVar.captured_info.loc),
      [formal=<procedure>] (is_formal), and [context] with [checked_for_null] and
      [internal_pointer_of=<type>] (CapturedVar.context_info), and [of=<procedure>], the procedure
      the variable is of when it is not the procedure described *)

  val get_captured : t -> (string * string * bool * string) option
  (** the C++ template arguments of a procedure, as [<arg, ...>] (see [TemplateArg]) *)

  val get_template_args : t -> string option

  val mk_template_mangled : string -> t
  (** the mangled name of a procedure's template, when it is not the procedure's own *)

  val get_template_mangled : t -> string option

  val mk_method_offset : int -> t

  val get_plain_name : t -> string option

  val get_method_offset : t -> int option

  val pp : F.formatter -> t -> unit [@@warning "-unused-value-declaration"]

  val pp_with_loc : F.formatter -> t -> unit [@@warning "-unused-value-declaration"]
end

module Typ : sig
  (** The integer and float kinds of SIL other than [int] and [float], one for each of SIL's
      [ikind]/[fkind], written as C writes them between angle brackets: [int<unsigned char>],
      [int<long long>], [int<__int128>], [float<double>], [float<long double>], ... [int] and
      [float] are SIL's [IInt] and [FFloat]; [int<int>] and [float<float>] also read as them.

      A kind is the one the frontend gave SIL: clang types [wchar_t] as [int], [char16_t] and
      [char32_t] as [int<unsigned short>] and [int<unsigned int>], and [_Float16] as [void]; Java's
      [byte] is [int<signed char>], its [char] is [int<unsigned short>], and the Java frontend types
      a [(byte)] cast as [int<bool>]. *)
  type nonrec int_kind = int_kind =
    | Char
    | SChar
    | UChar
    | Bool
    | Short
    | UShort
    | UInt
    | Long
    | ULong
    | LongLong
    | ULongLong
    | I128
    | U128
  [@@deriving equal]

  val all_of_int_kind : int_kind list

  type nonrec float_kind = float_kind = Double | LongDouble [@@deriving equal]

  val all_of_float_kind : float_kind list

  type t = typ =
    | Int  (** integer type: SIL's IInt *)
    | Float  (** float type: SIL's FFloat *)
    | IntKind of int_kind  (** any other integer kind *)
    | FloatKind of float_kind  (** any other float kind *)
    | Null
    | Void  (** void type *)
    | Fun of function_prototype option  (** function type *)
    | Ptr of t * Attr.t list  (** pointer type *)
    | Struct of TypeName.t  (** structured value type name *)
    | Array of t * int option
        (** array type, with its length if known: [typ[4]] has 4 elements, [typ[]] an unknown
            number; [typ[3][2]] is 2 arrays of [typ[3]] *)
    | Qualified of t * Attr.t list
        (** a type that is not a pointer, with the attributes written before it: its qualifiers
            [.constant], [.volatile] and [.restrict], as in [*.constant int]. The attributes written
            before a pointer are those of its [Ptr]. Built by [with_attrs]. *)
  [@@deriving equal]

  type nonrec function_prototype = function_prototype = {params_type: t list; return_type: t}
  [@@deriving equal]

  val pp : F.formatter -> t -> unit

  val int_kind_name : int_kind -> string

  val float_kind_name : float_kind -> string

  val int_of_kind_name : string -> t option
  (** the type [int<name>] stands for: [Int] for [int], else the integer kind C names [name] *)

  val float_of_kind_name : string -> t option
  (** the type [float<name>] stands for: [Float] for [float], else the float kind C names [name] *)

  type annotated = {typ: t; attributes: Attr.t list}

  val is_annotated : f:(Attr.t -> bool) -> annotated -> bool

  val pp_annotated : F.formatter -> annotated -> unit

  val mk_ptr : t -> t

  val mk_without_attributes : t -> annotated

  val is_qualifier : Attr.t -> bool
  (** [.constant], [.volatile] or [.restrict] *)

  val with_attrs : Attr.t list -> t -> t
  (** the type with the attributes written before it: added to those of a pointer, else the
      qualifiers of a [Qualified] type *)

  val strip_qualifiers : t -> t
  (** the type with no qualifiers, at any depth: types that differ only in their qualifiers are
      compatible *)

  val explicit_stride : Attr.t list -> int option
  (** the stride that the attributes written before an array type give it, see [Attr.mk_stride] *)

  val c_lp64_size : t -> int option
  (** the size in bytes of a value of the type on LP64 C targets (Linux, and macOS on x86_64), which
      the C frontend records as the stride of an array of that type. Textual carries no layout for a
      struct: the size of a struct, and of an array of unknown length, is unknown, and an array of
      known length whose stride is written ([.stride = "8" pair[10]]) has [stride * length] bytes.
  *)

  val any_type_llvm : t

  val any_type_swift : t

  val is_pointer : t -> bool
end

(** A C++ template argument, written as an argument of a C type name ([X<int, 3>]) or in the
    [.template_args] of a procedure ([.template_args = "<int, 3>"]) *)
module TemplateArg : sig
  type t =
    | Type of Typ.annotated
    | Int of Z.t
    | Null  (** [null] *)
    | NullPtr  (** [nullptr] *)
    | Opaque  (** [?] *)
    | Structural of Typ.annotated * string  (** [typ: "value"] *)

  val pp : F.formatter -> t -> unit

  val pp_list : F.formatter -> t list -> unit
  (** [<arg, ...>] *)

  val to_type_name : t -> TypeName.t
  (** a type argument that is a type name is that type name; any other argument is its text *)
end

module Ident : sig
  type t [@@deriving equal]

  module Set : Stdlib.Set.S with type elt = t

  module Map : Stdlib.Map.S with type key = t

  val of_int : int -> t

  val to_int : t -> int

  val discarded : t
  (** the identifier of a load whose value is discarded, written [_] ([_:*T = load &x]): the
      dereference a frontend makes to check that a pointer is not null, not a use of the value. Any
      number of loads may have it. *)

  val is_discarded : t -> bool

  val next : t -> t

  val fresh : Set.t -> t

  val to_ssa_var : t -> VarName.t

  val to_temp_var : t -> VarName.t

  val pp : F.formatter -> t -> unit
end

module Const : sig
  type t =
    | Int of Z.t  (** integer constants *)
    | Null
    | Str of string  (** string constants *)
    | Float of float  (** float constants *)
end

module ProcSig : sig
  (** Signature uniquely identifies a called procedure in a target language. *)
  type t =
    | Hack of {qualified_name: QualifiedProcName.t; arity: int option}
        (** Hack doesn't support function overloading but it does support functions with default
            arguments. This means that a procedure is uniquely identified by its name and the number
            of arguments. *)
    | Other of {qualified_name: QualifiedProcName.t}
        (** Catch-all case for languages that currently lack support for function overloading at the
            Textual level.

            Python does not need overloading.

            For instance, in C++ and Java the signature consists of a procedure name and types of
            formals. However, the syntax of procedure calls in Textual doesn't give us the types of
            formals and inferring them from the types of arguments would be brittle. We should
            extend the syntax of Textual to allow unambiguous call target resolution when we need to
            add support for other languages. *)
  [@@deriving equal, hash, show]

  val to_qualified_procname : t -> QualifiedProcName.t

  val arity : t -> int option

  val incr_arity : t -> t

  val decr_arity : t -> int -> t

  val is_hack_init : t -> bool

  module Hashtbl : Hashtbl.S with type key = t
end

module ProcDecl : sig
  type t =
    { qualified_name: QualifiedProcName.t
    ; formals_types: Typ.annotated list option
          (** The list of formal argument types may be unknown. Currently, it is possible only for
              external function declarations when translating from Hack and is denoted with a
              special [...] syntax. Functions defined within a textual module always have a fully
              declared list of formal parameters. *)
    ; result_type: Typ.annotated
    ; attributes: Attr.t list }

  val formals_or_die : ?context:string -> t -> Typ.annotated list

  val to_sig : t -> Lang.t -> ProcSig.t

  val pp : F.formatter -> t -> unit

  val of_unop : Unop.t -> QualifiedProcName.t

  val to_unop : QualifiedProcName.t -> Unop.t option

  val of_binop : Binop.t -> QualifiedProcName.t

  val to_binop : QualifiedProcName.t -> Binop.t option

  val is_cast_builtin : QualifiedProcName.t -> bool

  val cfun_name : QualifiedProcName.t

  val sizeof_name : QualifiedProcName.t

  val is_cfun_builtin : QualifiedProcName.t -> bool

  val unassigned_name : QualifiedProcName.t
  (** [__sil_unassigned(<T>, n)]: the value, of type [T], of an ident [n] that no instruction of the
      procedure assigns, which reads back as [n] itself. The clang frontend gives the value of a
      pointer to member, [&C::f], such an ident: it does not model that value. *)

  val is_unassigned_builtin : QualifiedProcName.t -> bool

  val exn_name : QualifiedProcName.t
  (** [__sil_exn(e)]: SIL's exception expression [Exn e], the value a Java [throw] (or the rethrow
      at the end of a catch) stores into the return variable; it is a reserved name *)

  val is_exn_builtin : QualifiedProcName.t -> bool

  val class_const_name : QualifiedProcName.t
  (** [__sil_class("C")]: SIL's class constant [Cclass C], the [java.lang.Class] object of the Java
      class [C] ([C.class]); it is a reserved name *)

  val is_class_const_builtin : QualifiedProcName.t -> bool

  val is_sizeof_builtin : QualifiedProcName.t -> bool

  val is_generics_constructor_builtin : QualifiedProcName.t -> bool

  val instanceof_name : QualifiedProcName.t

  val is_instanceof_builtin : QualifiedProcName.t -> bool

  val checkcast_name : QualifiedProcName.t
  (** [__sil_checkcast(e, <T>)]: a Java checkcast of [e] to [T], SIL's [__cast(e, sizeof(T))]; its
      value is [e], of type [*T] *)

  val is_checkcast_builtin : QualifiedProcName.t -> bool

  val allocate_object_name : QualifiedProcName.t

  val is_allocate_object_builtin : QualifiedProcName.t -> bool

  val malloc_name : QualifiedProcName.t

  val swift_alloc_name : QualifiedProcName.t

  val objc_alloc_name : QualifiedProcName.t

  val is_malloc_builtin : QualifiedProcName.t -> bool

  val is_swift_alloc_builtin : QualifiedProcName.t -> bool

  val is_objc_alloc_builtin : QualifiedProcName.t -> bool

  val free_name : QualifiedProcName.t [@@warning "-unused-value-declaration"]

  val assert_fail_name : QualifiedProcName.t

  val is_assert_fail_builtin : QualifiedProcName.t -> bool

  val cast_name : QualifiedProcName.t

  val is_free_builtin : QualifiedProcName.t -> bool

  val allocate_array_name : QualifiedProcName.t

  val boxnew_name : QualifiedProcName.t

  val boxdrop_name : QualifiedProcName.t

  val rust_retag_name : QualifiedProcName.t

  val is_allocate_array_builtin : QualifiedProcName.t -> bool

  val is_get_lazy_class_builtin : QualifiedProcName.t -> bool

  val lazy_class_initialize_builtin : QualifiedProcName.t

  val is_side_effect_free_sil_expr : QualifiedProcName.t -> bool

  val is_not_regular_proc : QualifiedProcName.t -> bool

  val is_curry_invoke : t -> bool

  val is_variadic : t -> bool

  val is_c_variadic : t -> bool
  (** [.variadic] on a C procedure: at least its formals, and the extra arguments as they are given
      (the [.variadic] of a Hack formal receives the extra arguments instead) *)

  val is_builtin : QualifiedProcName.t -> Lang.t -> bool

  val sil_metadata_name : string -> QualifiedProcName.t
  (** [sil_metadata_name kind] names the builtin call that stands for a SIL metadata instruction of
      this kind ([abstract], [exit_scope], [variable_lifetime_begins], ...) *)

  val sil_metadata_kind : QualifiedProcName.t -> Lang.t -> string option
  (** the SIL metadata kind a call to this procedure stands for, in the languages whose captures are
      converted to Textual (C and Java) *)
end

module FieldDecl : sig
  type t = {qualified_name: qualified_fieldname; typ: Typ.t; attributes: Attr.t list}
end

module rec Exp : sig
  type call_kind = Virtual | NonVirtual [@@deriving equal]

  type t =
    | Var of Ident.t  (** pure variable: it is not an lvalue *)
    | Load of {exp: t; typ: Typ.t option}
    | Lvar of VarName.t  (** the address of a program variable *)
    | Field of {exp: t; field: qualified_fieldname}  (** field offset *)
    | Index of t * t  (** an array index offset: [exp1[exp2]] *)
    | Const of Const.t
    | If of {cond: BoolExp.t; then_: t; else_: t}
    | Call of
        { proc: QualifiedProcName.t
        ; args: t list
        ; kind: call_kind
        ; attributes: Attr.t list
              (** the SIL call flags other than virtual, written before the callee: [.assign_last],
                  [.injected], [.return_null_checked], [.optional_value_caught], [.interface],
                  [.objc_block], [.objc_getter_setter], and one [.annot = "Nullable"] per annotation
                  the caller gives the call's result ([cf_caller_ret_annots]): the Swift frontend
                  marks the result of an unannotated ObjC method this way when the call site treats
                  it as an [Optional<T>] *)
        ; arg_types: Typ.t option list
              (** the types written after arguments, [f(e1, e2 : *void)]: the type of the argument
                  in the call, in place of the one its formal or its expression gives it. Either
                  empty or one per argument; a virtual call's receiver has none. *) }
    | Closure of
        { proc: QualifiedProcName.t
        ; captured: t list
        ; params: VarName.t list
        ; attributes: Attr.t list }
    | Apply of {closure: t; args: t list}
    | Typ of Typ.t

  val call_non_virtual : QualifiedProcName.t -> t list -> t

  val call_virtual : QualifiedProcName.t -> t -> t list -> t

  val call_sig : QualifiedProcName.t -> int -> Lang.t -> ProcSig.t

  val allocate_object : TypeName.t -> t

  (* logical not ! *)
  val not : t -> t

  val cast : Typ.t -> t -> t

  val vars : t -> Ident.Set.t

  val is_zero_exp : t -> bool

  val is_one_exp : t -> bool

  val pp : F.formatter -> t -> unit
end

and BoolExp : sig
  type t = Exp of Exp.t | Not of t | And of t * t | Or of t * t

  val pp : F.formatter -> t -> unit [@@warning "-unused-value-declaration"]
end

module Instr : sig
  type t =
    | Load of {id: Ident.t; exp: Exp.t; typ: Typ.t option; loc: Location.t}
        (** id <- *exp with *exp:typ *)
    | Store of {exp1: Exp.t; typ: Typ.t option; exp2: Exp.t; loc: Location.t}
        (** *exp1 <- exp2 with exp2:typ *)
    | Prune of {exp: Exp.t; attributes: Attr.t list; loc: Location.t}
        (** assume exp; [attributes] say which branch of which SIL condition the prune is, when it
            is not the then-branch of an [if]: [.false] and the condition kind, e.g. [.bexp] *)
    | Let of {id: Ident.t option; exp: Exp.t; loc: Location.t}  (** id = exp or _ = exp *)
  (* Remark that because Sil operations (add, mult...) are calls, we let the Textual programmer put
     expression in local variables, while SIL forbid that. The to_sil transformation will have to
     inline these definitions. *)

  val loc : t -> Location.t

  val pp : ?show_location:bool -> F.formatter -> t -> unit
end

module Terminator : sig
  type node_call = {label: NodeName.t; ssa_args: Exp.t list}

  type t =
    | If of {bexp: BoolExp.t; then_: t; else_: t}
    | Ret of Exp.t
    | Jump of node_call list  (** non empty list *)
    | Throw of Exp.t
    | Unreachable

  val pp : Format.formatter -> t -> unit
end

[@@@warning "-unused-module"]

module Node : sig
  type t =
    { label: NodeName.t
    ; ssa_parameters: (Ident.t * Typ.t) list
    ; exn_succs: NodeName.t list  (** successor exception nodes *)
    ; last: Terminator.t
    ; instrs: Instr.t list
    ; last_loc: Location.t  (** location of last instruction in file *)
    ; label_loc: Location.t  (** location of label in file *)
    ; attributes: Attr.t list
          (** the kind of a node translated from SIL, after its label, when it is not a method body:
              [#b3 .join:], [#b4 .stmt = "ConditionalStmtBranch":] (see
              [TextualSil.NodeKindAttributes]) *) }
  [@@deriving equal]

  module Set : Stdlib.Set.S with type elt = t
end

module Global : sig
  type t = {name: VarName.t; typ: Typ.t; attributes: Attr.t list; init_exp: Exp.t option}
end

module ProcDesc : sig
  type t =
    { procdecl: ProcDecl.t
    ; nodes: Node.t list
    ; fresh_ident: Ident.t option
          (* an ident that is never defined in this pdesc (used for some later  transformations) *)
    ; start: NodeName.t
    ; params: VarName.t list
    ; locals: (VarName.t * Typ.annotated) list
    ; exit_loc: Location.t }

  val pp : ?show_location:bool -> F.formatter -> t -> unit [@@warning "-unused-value-declaration"]

  val formals : t -> Typ.annotated list

  val is_ready_for_to_sil_conversion : t -> bool
end

module Body : sig
  type t = {nodes: Node.t list; locals: (VarName.t * Typ.annotated) list}

  val dummy : Location.t -> t
end

module Struct : sig
  type t =
    { name: TypeName.t
    ; supers: TypeName.t list
    ; fields: FieldDecl.t list
    ; attributes: Attr.t list
    ; loc: Location.t
          (** the location written after the declaration, [type T = {...} @[line:col]]: the position
              of a Java class in its source file; [Unknown] when none is written *) }

  val pp : F.formatter -> t -> unit
end

module SsaVerification : sig
  val run : ProcDesc.t -> unit
end

module SourceFile : sig
  type t

  val create : ?check_abs_path:bool -> ?line_map:LineMap.t -> string -> t

  val line_map : t -> LineMap.t option

  val file : t -> SourceFile.t
  (** the file locations and the capture use: the origin when set, else the Textual file *)

  val set_origin : t -> SourceFile.t -> unit
  (** the source file this Textual file was printed from, from its [.source_file] attribute *)

  val add_annotation : t -> line:int -> Location.t -> unit
  (** the location annotation ([@[l:c]], [@l], [@?]) that ends line [line] of the Textual file *)

  val annotation : t -> int -> Location.t option

  val has_annotations : t -> bool

  val set_line_file : t -> line:int -> SourceFile.t -> unit
  (** [line] belongs to a procedure whose own [.source_file] attribute names another file *)

  val file_of_line : t -> int -> SourceFile.t

  val set_macro_files : t -> SourceFile.t list -> unit
  (** the files the macro locations of this Textual file name by index, from its [.macro_files]
      attribute *)

  val macro_file : t -> int -> SourceFile.t option

  val pp : F.formatter -> t -> unit

  module Map : PrettyPrintable.PPMap with type key = t
end

module Module : sig
  type decl =
    | Global of Global.t
    | Struct of Struct.t
    | Procdecl of ProcDecl.t
    | Proc of ProcDesc.t

  type t = {attrs: Attr.t list; decls: decl list; sourcefile: SourceFile.t}

  val lang : t -> Lang.t

  val lang_opt : t -> Lang.t option

  val pp : ?show_location:bool -> F.formatter -> t -> unit [@@warning "-unused-value-declaration"]

  exception ProcMetadataConflict of Location.t * string

  val declare_proc_metadata : result_type:Typ.t -> t -> t
  (** the procedure metadata of the names the module uses (QualifiedProcName.metadata), written as
      the attributes [.lang] and [.method_kind] of each name's declaration; a name the module does
      not declare gets one, with unknown formals and [result_type]. Raises [ProcMetadataConflict]
      when two uses of a name have different metadata. *)

  val read_proc_metadata : t -> t
  (** the converse of [declare_proc_metadata]: the metadata a declaration's attributes give is set
      on every use of the name. Raises [ProcMetadataConflict] on a malformed or conflicting
      declaration. *)
end

type transform_error = {loc: Location.t; msg: string Lazy.t}

val pp_transform_error : SourceFile.t -> F.formatter -> transform_error -> unit

val seq_fallible_fold :
     ?errors:transform_error list
  -> init:'a
  -> f:('a -> 'b -> 'a)
  -> 'b Seq.t
  -> 'a * transform_error list

exception TextualTransformError of transform_error list

val is_error_on_input : exn -> bool
(** the exceptions Textual code raises on input it does not handle: errors, failed assertions and
    incomplete matches. Interrupts, timeouts, resource exhaustion and exits are not among them; they
    must keep stopping infer. *)

exception SpecialSyntaxError of Location.t * string

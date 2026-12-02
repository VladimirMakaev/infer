
(** Code for capture_procname.proto *)

(* generated from "capture_procname.proto", do not edit *)



(** {2 Types} *)

type java_like_proc = private {
  mutable _presence: Pbrt.Bitfield.t; (** presence for 4 fields *)
  mutable method_name : string;
  mutable parameters : int32 list;
  mutable class_name : int32;
  mutable return_type : int32;
  mutable is_static : bool;
}

type erlang_proc = private {
  mutable _presence: Pbrt.Bitfield.t; (** presence for 3 fields *)
  mutable module_name : string;
  mutable function_name : string;
  mutable arity : int64;
}

type hack_proc = private {
  mutable _presence: Pbrt.Bitfield.t; (** presence for 2 fields *)
  mutable class_name : Capture_typ.hack_class_name option;
  mutable function_name : string;
  mutable arity : int64;
}

type mangled_opt = private {
  mutable _presence: Pbrt.Bitfield.t; (** presence for 1 fields *)
  mutable mangled : string;
}

type objc_cpp_kind =
  | Cpp_method of mangled_opt
  | Cpp_constructor of mangled_opt
  | Cpp_destructor of mangled_opt
  | Objc_class_method of bool
  | Objc_instance_method of bool

type clang_parameter = private {
  mutable _presence: Pbrt.Bitfield.t; (** presence for 1 fields *)
  mutable name : int32;
}

type objc_cpp_proc = private {
  mutable _presence: Pbrt.Bitfield.t; (** presence for 2 fields *)
  mutable class_name : int32;
  mutable kind : objc_cpp_kind option;
  mutable method_name : string;
  mutable parameters : clang_parameter list;
  mutable template_args : Capture_typ.template_spec option;
}

type python_regular = private {
  mutable _presence: Pbrt.Bitfield.t; (** presence for 1 fields *)
  mutable module_name : Capture_typ.python_class_name option;
  mutable function_name : string;
}

type python_proc =
  | Builtin of string
  | Regular of python_regular

type swift_class_method = private {
  mutable _presence: Pbrt.Bitfield.t; (** presence for 1 fields *)
  mutable class_name : int32;
  mutable method_name : Capture_typ.mangled option;
}

type swift_proc =
  | Class_method of swift_class_method
  | Func of Capture_typ.mangled
  | Builtin of string

type procname =
  | Block of Capture_typ.objc_block_sig
  | C of Capture_typ.cfunction_sig
  | Csharp of java_like_proc
  | Erlang of erlang_proc
  | Hack of hack_proc
  | Java of java_like_proc
  | Objc_cpp of objc_cpp_proc
  | Python of python_proc
  | Rust of Capture_typ.cfunction_sig
  | Swift of swift_proc


(** {2 Basic values} *)

val default_java_like_proc : unit -> java_like_proc 
(** [default_java_like_proc ()] is a new empty value for type [java_like_proc] *)

val default_erlang_proc : unit -> erlang_proc 
(** [default_erlang_proc ()] is a new empty value for type [erlang_proc] *)

val default_hack_proc : unit -> hack_proc 
(** [default_hack_proc ()] is a new empty value for type [hack_proc] *)

val default_mangled_opt : unit -> mangled_opt 
(** [default_mangled_opt ()] is a new empty value for type [mangled_opt] *)

val default_objc_cpp_kind : unit -> objc_cpp_kind
(** [default_objc_cpp_kind ()] is a new empty value for type [objc_cpp_kind] *)

val default_clang_parameter : unit -> clang_parameter 
(** [default_clang_parameter ()] is a new empty value for type [clang_parameter] *)

val default_objc_cpp_proc : unit -> objc_cpp_proc 
(** [default_objc_cpp_proc ()] is a new empty value for type [objc_cpp_proc] *)

val default_python_regular : unit -> python_regular 
(** [default_python_regular ()] is a new empty value for type [python_regular] *)

val default_python_proc : unit -> python_proc
(** [default_python_proc ()] is a new empty value for type [python_proc] *)

val default_swift_class_method : unit -> swift_class_method 
(** [default_swift_class_method ()] is a new empty value for type [swift_class_method] *)

val default_swift_proc : unit -> swift_proc
(** [default_swift_proc ()] is a new empty value for type [swift_proc] *)

val default_procname : unit -> procname
(** [default_procname ()] is a new empty value for type [procname] *)


(** {2 Make functions} *)

val make_java_like_proc : 
  ?method_name:string ->
  ?parameters:int32 list ->
  ?class_name:int32 ->
  ?return_type:int32 ->
  ?is_static:bool ->
  unit ->
  java_like_proc
(** [make_java_like_proc … ()] is a builder for type [java_like_proc] *)

val copy_java_like_proc : java_like_proc -> java_like_proc

val java_like_proc_has_method_name : java_like_proc -> bool
  (** presence of field "method_name" in [java_like_proc] *)

val java_like_proc_set_method_name : java_like_proc -> string -> unit
  (** set field method_name in java_like_proc *)

val java_like_proc_set_parameters : java_like_proc -> int32 list -> unit
  (** set field parameters in java_like_proc *)

val java_like_proc_has_class_name : java_like_proc -> bool
  (** presence of field "class_name" in [java_like_proc] *)

val java_like_proc_set_class_name : java_like_proc -> int32 -> unit
  (** set field class_name in java_like_proc *)

val java_like_proc_has_return_type : java_like_proc -> bool
  (** presence of field "return_type" in [java_like_proc] *)

val java_like_proc_set_return_type : java_like_proc -> int32 -> unit
  (** set field return_type in java_like_proc *)

val java_like_proc_has_is_static : java_like_proc -> bool
  (** presence of field "is_static" in [java_like_proc] *)

val java_like_proc_set_is_static : java_like_proc -> bool -> unit
  (** set field is_static in java_like_proc *)

val make_erlang_proc : 
  ?module_name:string ->
  ?function_name:string ->
  ?arity:int64 ->
  unit ->
  erlang_proc
(** [make_erlang_proc … ()] is a builder for type [erlang_proc] *)

val copy_erlang_proc : erlang_proc -> erlang_proc

val erlang_proc_has_module_name : erlang_proc -> bool
  (** presence of field "module_name" in [erlang_proc] *)

val erlang_proc_set_module_name : erlang_proc -> string -> unit
  (** set field module_name in erlang_proc *)

val erlang_proc_has_function_name : erlang_proc -> bool
  (** presence of field "function_name" in [erlang_proc] *)

val erlang_proc_set_function_name : erlang_proc -> string -> unit
  (** set field function_name in erlang_proc *)

val erlang_proc_has_arity : erlang_proc -> bool
  (** presence of field "arity" in [erlang_proc] *)

val erlang_proc_set_arity : erlang_proc -> int64 -> unit
  (** set field arity in erlang_proc *)

val make_hack_proc : 
  ?class_name:Capture_typ.hack_class_name ->
  ?function_name:string ->
  ?arity:int64 ->
  unit ->
  hack_proc
(** [make_hack_proc … ()] is a builder for type [hack_proc] *)

val copy_hack_proc : hack_proc -> hack_proc

val hack_proc_has_class_name : hack_proc -> bool
  (** presence of field "class_name" in [hack_proc] *)

val hack_proc_set_class_name : hack_proc -> Capture_typ.hack_class_name -> unit
  (** set field class_name in hack_proc *)

val hack_proc_has_function_name : hack_proc -> bool
  (** presence of field "function_name" in [hack_proc] *)

val hack_proc_set_function_name : hack_proc -> string -> unit
  (** set field function_name in hack_proc *)

val hack_proc_has_arity : hack_proc -> bool
  (** presence of field "arity" in [hack_proc] *)

val hack_proc_set_arity : hack_proc -> int64 -> unit
  (** set field arity in hack_proc *)

val make_mangled_opt : 
  ?mangled:string ->
  unit ->
  mangled_opt
(** [make_mangled_opt … ()] is a builder for type [mangled_opt] *)

val copy_mangled_opt : mangled_opt -> mangled_opt

val mangled_opt_has_mangled : mangled_opt -> bool
  (** presence of field "mangled" in [mangled_opt] *)

val mangled_opt_set_mangled : mangled_opt -> string -> unit
  (** set field mangled in mangled_opt *)

val make_clang_parameter : 
  ?name:int32 ->
  unit ->
  clang_parameter
(** [make_clang_parameter … ()] is a builder for type [clang_parameter] *)

val copy_clang_parameter : clang_parameter -> clang_parameter

val clang_parameter_has_name : clang_parameter -> bool
  (** presence of field "name" in [clang_parameter] *)

val clang_parameter_set_name : clang_parameter -> int32 -> unit
  (** set field name in clang_parameter *)

val make_objc_cpp_proc : 
  ?class_name:int32 ->
  ?kind:objc_cpp_kind ->
  ?method_name:string ->
  ?parameters:clang_parameter list ->
  ?template_args:Capture_typ.template_spec ->
  unit ->
  objc_cpp_proc
(** [make_objc_cpp_proc … ()] is a builder for type [objc_cpp_proc] *)

val copy_objc_cpp_proc : objc_cpp_proc -> objc_cpp_proc

val objc_cpp_proc_has_class_name : objc_cpp_proc -> bool
  (** presence of field "class_name" in [objc_cpp_proc] *)

val objc_cpp_proc_set_class_name : objc_cpp_proc -> int32 -> unit
  (** set field class_name in objc_cpp_proc *)

val objc_cpp_proc_has_kind : objc_cpp_proc -> bool
  (** presence of field "kind" in [objc_cpp_proc] *)

val objc_cpp_proc_set_kind : objc_cpp_proc -> objc_cpp_kind -> unit
  (** set field kind in objc_cpp_proc *)

val objc_cpp_proc_has_method_name : objc_cpp_proc -> bool
  (** presence of field "method_name" in [objc_cpp_proc] *)

val objc_cpp_proc_set_method_name : objc_cpp_proc -> string -> unit
  (** set field method_name in objc_cpp_proc *)

val objc_cpp_proc_set_parameters : objc_cpp_proc -> clang_parameter list -> unit
  (** set field parameters in objc_cpp_proc *)

val objc_cpp_proc_has_template_args : objc_cpp_proc -> bool
  (** presence of field "template_args" in [objc_cpp_proc] *)

val objc_cpp_proc_set_template_args : objc_cpp_proc -> Capture_typ.template_spec -> unit
  (** set field template_args in objc_cpp_proc *)

val make_python_regular : 
  ?module_name:Capture_typ.python_class_name ->
  ?function_name:string ->
  unit ->
  python_regular
(** [make_python_regular … ()] is a builder for type [python_regular] *)

val copy_python_regular : python_regular -> python_regular

val python_regular_has_module_name : python_regular -> bool
  (** presence of field "module_name" in [python_regular] *)

val python_regular_set_module_name : python_regular -> Capture_typ.python_class_name -> unit
  (** set field module_name in python_regular *)

val python_regular_has_function_name : python_regular -> bool
  (** presence of field "function_name" in [python_regular] *)

val python_regular_set_function_name : python_regular -> string -> unit
  (** set field function_name in python_regular *)

val make_swift_class_method : 
  ?class_name:int32 ->
  ?method_name:Capture_typ.mangled ->
  unit ->
  swift_class_method
(** [make_swift_class_method … ()] is a builder for type [swift_class_method] *)

val copy_swift_class_method : swift_class_method -> swift_class_method

val swift_class_method_has_class_name : swift_class_method -> bool
  (** presence of field "class_name" in [swift_class_method] *)

val swift_class_method_set_class_name : swift_class_method -> int32 -> unit
  (** set field class_name in swift_class_method *)

val swift_class_method_has_method_name : swift_class_method -> bool
  (** presence of field "method_name" in [swift_class_method] *)

val swift_class_method_set_method_name : swift_class_method -> Capture_typ.mangled -> unit
  (** set field method_name in swift_class_method *)


(** {2 Protobuf Encoding} *)

val encode_pb_java_like_proc : java_like_proc -> Pbrt.Encoder.t -> unit
(** [encode_pb_java_like_proc v encoder] encodes [v] with the given [encoder] *)

val encode_pb_erlang_proc : erlang_proc -> Pbrt.Encoder.t -> unit
(** [encode_pb_erlang_proc v encoder] encodes [v] with the given [encoder] *)

val encode_pb_hack_proc : hack_proc -> Pbrt.Encoder.t -> unit
(** [encode_pb_hack_proc v encoder] encodes [v] with the given [encoder] *)

val encode_pb_mangled_opt : mangled_opt -> Pbrt.Encoder.t -> unit
(** [encode_pb_mangled_opt v encoder] encodes [v] with the given [encoder] *)

val encode_pb_objc_cpp_kind : objc_cpp_kind -> Pbrt.Encoder.t -> unit
(** [encode_pb_objc_cpp_kind v encoder] encodes [v] with the given [encoder] *)

val encode_pb_clang_parameter : clang_parameter -> Pbrt.Encoder.t -> unit
(** [encode_pb_clang_parameter v encoder] encodes [v] with the given [encoder] *)

val encode_pb_objc_cpp_proc : objc_cpp_proc -> Pbrt.Encoder.t -> unit
(** [encode_pb_objc_cpp_proc v encoder] encodes [v] with the given [encoder] *)

val encode_pb_python_regular : python_regular -> Pbrt.Encoder.t -> unit
(** [encode_pb_python_regular v encoder] encodes [v] with the given [encoder] *)

val encode_pb_python_proc : python_proc -> Pbrt.Encoder.t -> unit
(** [encode_pb_python_proc v encoder] encodes [v] with the given [encoder] *)

val encode_pb_swift_class_method : swift_class_method -> Pbrt.Encoder.t -> unit
(** [encode_pb_swift_class_method v encoder] encodes [v] with the given [encoder] *)

val encode_pb_swift_proc : swift_proc -> Pbrt.Encoder.t -> unit
(** [encode_pb_swift_proc v encoder] encodes [v] with the given [encoder] *)

val encode_pb_procname : procname -> Pbrt.Encoder.t -> unit
(** [encode_pb_procname v encoder] encodes [v] with the given [encoder] *)


(** {2 Protobuf Decoding} *)

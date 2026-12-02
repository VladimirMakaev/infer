
(** Code for capture_typ.proto *)

(* generated from "capture_typ.proto", do not edit *)



(** {2 Types} *)

type int_lit_value =
  | Small of int64
  | Big of string

type int_lit = private {
  mutable _presence: Pbrt.Bitfield.t; (** presence for 2 fields *)
  mutable value : int_lit_value option;
  mutable is_unsigned : bool;
  mutable is_pointer : bool;
}

type mangled = private {
  mutable _presence: Pbrt.Bitfield.t; (** presence for 2 fields *)
  mutable plain : string;
  mutable mangled : string;
}

type qual_name = private {
  mutable parts : string list;
}

type location = private {
  mutable _presence: Pbrt.Bitfield.t; (** presence for 5 fields *)
  mutable file : int32;
  mutable line : int64;
  mutable col : int64;
  mutable macro_file : int32;
  mutable macro_line : int64;
}

type type_quals = private {
  mutable _presence: Pbrt.Bitfield.t; (** presence for 4 fields *)
  mutable is_const : bool;
  mutable is_reference : bool;
  mutable is_restrict : bool;
  mutable is_volatile : bool;
}

type fun_proto = private {
  mutable _presence: Pbrt.Bitfield.t; (** presence for 1 fields *)
  mutable params : int32 list;
  mutable ret : int32;
}

type tptr = private {
  mutable _presence: Pbrt.Bitfield.t; (** presence for 2 fields *)
  mutable elt : int32;
  mutable kind : int32;
}

type tarray = private {
  mutable _presence: Pbrt.Bitfield.t; (** presence for 1 fields *)
  mutable elt : int32;
  mutable length : int_lit option;
  mutable stride : int_lit option;
}

type typ_desc =
  | Tint of int32
  | Tfloat of int32
  | Tvoid of bool
  | Tfun of fun_proto
  | Tfun_unknown of bool
  | Tptr of tptr
  | Tstruct of int32
  | Tvar of string
  | Tarray of tarray

type typ = private {
  mutable desc : typ_desc option;
  mutable quals : type_quals option;
}

type template_arg =
  | Ttype of int32
  | Tint of int64
  | Tnull of bool
  | Tnullptr of bool
  | Topaque of bool

type template = private {
  mutable _presence: Pbrt.Bitfield.t; (** presence for 1 fields *)
  mutable mangled : string;
  mutable args : template_arg list;
}

type template_spec =
  | No_template of bool
  | Template of template

type cpp_class_name = private {
  mutable _presence: Pbrt.Bitfield.t; (** presence for 1 fields *)
  mutable name : qual_name option;
  mutable template_spec_info : template_spec option;
  mutable is_union : bool;
}

type csharp_class_name = private {
  mutable _presence: Pbrt.Bitfield.t; (** presence for 2 fields *)
  mutable classname : string;
  mutable namespace : string;
}

type gen_server_pid = private {
  mutable _presence: Pbrt.Bitfield.t; (** presence for 1 fields *)
  mutable module_name : string;
}

type erlang_type_name =
  | Any of bool
  | Atom of bool
  | Integer of bool
  | Cons of bool
  | Nil of bool
  | Tuple of int64
  | Gen_server_pid of gen_server_pid
  | Map of bool
  | Module_info of bool

type hack_class_name = private {
  mutable _presence: Pbrt.Bitfield.t; (** presence for 2 fields *)
  mutable namespace : string;
  mutable classname : string;
}

type java_class_name = private {
  mutable _presence: Pbrt.Bitfield.t; (** presence for 2 fields *)
  mutable classname : string;
  mutable package : string;
}

type py_module_class = private {
  mutable _presence: Pbrt.Bitfield.t; (** presence for 2 fields *)
  mutable module_name : string;
  mutable class_name : string;
}

type py_module_attr = private {
  mutable _presence: Pbrt.Bitfield.t; (** presence for 2 fields *)
  mutable module_name : string;
  mutable attr_name : string;
}

type python_class_name =
  | Builtin of string
  | Globals of string
  | Closure of string
  | Builtin_closure of string
  | Class_companion of py_module_class
  | Class_instance of py_module_class
  | Module_attribute of py_module_attr
  | Filename of string
  | Package of string
  | Wildcard of bool

type swift_class_name = private {
  mutable _presence: Pbrt.Bitfield.t; (** presence for 2 fields *)
  mutable mangled : string;
  mutable plain_name : string;
  mutable args : swift_class_name list;
}

type objc_block_sig = private {
  mutable _presence: Pbrt.Bitfield.t; (** presence for 3 fields *)
  mutable class_name : int32;
  mutable name : string;
  mutable mangled : string;
}

type cfunction_sig = private {
  mutable _presence: Pbrt.Bitfield.t; (** presence for 1 fields *)
  mutable c_name : qual_name option;
  mutable c_mangled : string;
  mutable c_template_args : template_spec option;
}

type typ_name =
  | Cstruct of qual_name
  | Cunion of qual_name
  | Cpp_class of cpp_class_name
  | Csharp_class of csharp_class_name
  | Erlang_type of erlang_type_name
  | Hack_class of hack_class_name
  | Java_class of java_class_name
  | Objc_class of qual_name
  | Objc_protocol of qual_name
  | Python_class of python_class_name
  | Swift_class of swift_class_name
  | Objc_block of objc_block_sig
  | C_function of cfunction_sig
  | Swift_closure of mangled

type annot_enum = private {
  mutable _presence: Pbrt.Bitfield.t; (** presence for 2 fields *)
  mutable class_typ : int32;
  mutable value : string;
}

type annot = private {
  mutable _presence: Pbrt.Bitfield.t; (** presence for 1 fields *)
  mutable class_name : string;
  mutable parameters : annot_param list;
}

and annot_param = private {
  mutable _presence: Pbrt.Bitfield.t; (** presence for 1 fields *)
  mutable name : string;
  mutable value : annot_value option;
}

and annot_value =
  | Str of string
  | Boolean of bool
  | Enum_value of annot_enum
  | Array of annot_array
  | Class_typ of int32
  | Annot of annot

and annot_array = private {
  mutable values : annot_value list;
}

type annot_item = private {
  mutable annots : annot list;
}


(** {2 Basic values} *)

val default_int_lit_value : unit -> int_lit_value
(** [default_int_lit_value ()] is a new empty value for type [int_lit_value] *)

val default_int_lit : unit -> int_lit 
(** [default_int_lit ()] is a new empty value for type [int_lit] *)

val default_mangled : unit -> mangled 
(** [default_mangled ()] is a new empty value for type [mangled] *)

val default_qual_name : unit -> qual_name 
(** [default_qual_name ()] is a new empty value for type [qual_name] *)

val default_location : unit -> location 
(** [default_location ()] is a new empty value for type [location] *)

val default_type_quals : unit -> type_quals 
(** [default_type_quals ()] is a new empty value for type [type_quals] *)

val default_fun_proto : unit -> fun_proto 
(** [default_fun_proto ()] is a new empty value for type [fun_proto] *)

val default_tptr : unit -> tptr 
(** [default_tptr ()] is a new empty value for type [tptr] *)

val default_tarray : unit -> tarray 
(** [default_tarray ()] is a new empty value for type [tarray] *)

val default_typ_desc : unit -> typ_desc
(** [default_typ_desc ()] is a new empty value for type [typ_desc] *)

val default_typ : unit -> typ 
(** [default_typ ()] is a new empty value for type [typ] *)

val default_template_arg : unit -> template_arg
(** [default_template_arg ()] is a new empty value for type [template_arg] *)

val default_template : unit -> template 
(** [default_template ()] is a new empty value for type [template] *)

val default_template_spec : unit -> template_spec
(** [default_template_spec ()] is a new empty value for type [template_spec] *)

val default_cpp_class_name : unit -> cpp_class_name 
(** [default_cpp_class_name ()] is a new empty value for type [cpp_class_name] *)

val default_csharp_class_name : unit -> csharp_class_name 
(** [default_csharp_class_name ()] is a new empty value for type [csharp_class_name] *)

val default_gen_server_pid : unit -> gen_server_pid 
(** [default_gen_server_pid ()] is a new empty value for type [gen_server_pid] *)

val default_erlang_type_name : unit -> erlang_type_name
(** [default_erlang_type_name ()] is a new empty value for type [erlang_type_name] *)

val default_hack_class_name : unit -> hack_class_name 
(** [default_hack_class_name ()] is a new empty value for type [hack_class_name] *)

val default_java_class_name : unit -> java_class_name 
(** [default_java_class_name ()] is a new empty value for type [java_class_name] *)

val default_py_module_class : unit -> py_module_class 
(** [default_py_module_class ()] is a new empty value for type [py_module_class] *)

val default_py_module_attr : unit -> py_module_attr 
(** [default_py_module_attr ()] is a new empty value for type [py_module_attr] *)

val default_python_class_name : unit -> python_class_name
(** [default_python_class_name ()] is a new empty value for type [python_class_name] *)

val default_swift_class_name : unit -> swift_class_name 
(** [default_swift_class_name ()] is a new empty value for type [swift_class_name] *)

val default_objc_block_sig : unit -> objc_block_sig 
(** [default_objc_block_sig ()] is a new empty value for type [objc_block_sig] *)

val default_cfunction_sig : unit -> cfunction_sig 
(** [default_cfunction_sig ()] is a new empty value for type [cfunction_sig] *)

val default_typ_name : unit -> typ_name
(** [default_typ_name ()] is a new empty value for type [typ_name] *)

val default_annot_enum : unit -> annot_enum 
(** [default_annot_enum ()] is a new empty value for type [annot_enum] *)

val default_annot : unit -> annot 
(** [default_annot ()] is a new empty value for type [annot] *)

val default_annot_param : unit -> annot_param 
(** [default_annot_param ()] is a new empty value for type [annot_param] *)

val default_annot_value : unit -> annot_value
(** [default_annot_value ()] is a new empty value for type [annot_value] *)

val default_annot_array : unit -> annot_array 
(** [default_annot_array ()] is a new empty value for type [annot_array] *)

val default_annot_item : unit -> annot_item 
(** [default_annot_item ()] is a new empty value for type [annot_item] *)


(** {2 Make functions} *)

val make_int_lit : 
  ?value:int_lit_value ->
  ?is_unsigned:bool ->
  ?is_pointer:bool ->
  unit ->
  int_lit
(** [make_int_lit … ()] is a builder for type [int_lit] *)

val copy_int_lit : int_lit -> int_lit

val int_lit_has_value : int_lit -> bool
  (** presence of field "value" in [int_lit] *)

val int_lit_set_value : int_lit -> int_lit_value -> unit
  (** set field value in int_lit *)

val int_lit_has_is_unsigned : int_lit -> bool
  (** presence of field "is_unsigned" in [int_lit] *)

val int_lit_set_is_unsigned : int_lit -> bool -> unit
  (** set field is_unsigned in int_lit *)

val int_lit_has_is_pointer : int_lit -> bool
  (** presence of field "is_pointer" in [int_lit] *)

val int_lit_set_is_pointer : int_lit -> bool -> unit
  (** set field is_pointer in int_lit *)

val make_mangled : 
  ?plain:string ->
  ?mangled:string ->
  unit ->
  mangled
(** [make_mangled … ()] is a builder for type [mangled] *)

val copy_mangled : mangled -> mangled

val mangled_has_plain : mangled -> bool
  (** presence of field "plain" in [mangled] *)

val mangled_set_plain : mangled -> string -> unit
  (** set field plain in mangled *)

val mangled_has_mangled : mangled -> bool
  (** presence of field "mangled" in [mangled] *)

val mangled_set_mangled : mangled -> string -> unit
  (** set field mangled in mangled *)

val make_qual_name : 
  ?parts:string list ->
  unit ->
  qual_name
(** [make_qual_name … ()] is a builder for type [qual_name] *)

val copy_qual_name : qual_name -> qual_name

val qual_name_set_parts : qual_name -> string list -> unit
  (** set field parts in qual_name *)

val make_location : 
  ?file:int32 ->
  ?line:int64 ->
  ?col:int64 ->
  ?macro_file:int32 ->
  ?macro_line:int64 ->
  unit ->
  location
(** [make_location … ()] is a builder for type [location] *)

val copy_location : location -> location

val location_has_file : location -> bool
  (** presence of field "file" in [location] *)

val location_set_file : location -> int32 -> unit
  (** set field file in location *)

val location_has_line : location -> bool
  (** presence of field "line" in [location] *)

val location_set_line : location -> int64 -> unit
  (** set field line in location *)

val location_has_col : location -> bool
  (** presence of field "col" in [location] *)

val location_set_col : location -> int64 -> unit
  (** set field col in location *)

val location_has_macro_file : location -> bool
  (** presence of field "macro_file" in [location] *)

val location_set_macro_file : location -> int32 -> unit
  (** set field macro_file in location *)

val location_has_macro_line : location -> bool
  (** presence of field "macro_line" in [location] *)

val location_set_macro_line : location -> int64 -> unit
  (** set field macro_line in location *)

val make_type_quals : 
  ?is_const:bool ->
  ?is_reference:bool ->
  ?is_restrict:bool ->
  ?is_volatile:bool ->
  unit ->
  type_quals
(** [make_type_quals … ()] is a builder for type [type_quals] *)

val copy_type_quals : type_quals -> type_quals

val type_quals_has_is_const : type_quals -> bool
  (** presence of field "is_const" in [type_quals] *)

val type_quals_set_is_const : type_quals -> bool -> unit
  (** set field is_const in type_quals *)

val type_quals_has_is_reference : type_quals -> bool
  (** presence of field "is_reference" in [type_quals] *)

val type_quals_set_is_reference : type_quals -> bool -> unit
  (** set field is_reference in type_quals *)

val type_quals_has_is_restrict : type_quals -> bool
  (** presence of field "is_restrict" in [type_quals] *)

val type_quals_set_is_restrict : type_quals -> bool -> unit
  (** set field is_restrict in type_quals *)

val type_quals_has_is_volatile : type_quals -> bool
  (** presence of field "is_volatile" in [type_quals] *)

val type_quals_set_is_volatile : type_quals -> bool -> unit
  (** set field is_volatile in type_quals *)

val make_fun_proto : 
  ?params:int32 list ->
  ?ret:int32 ->
  unit ->
  fun_proto
(** [make_fun_proto … ()] is a builder for type [fun_proto] *)

val copy_fun_proto : fun_proto -> fun_proto

val fun_proto_set_params : fun_proto -> int32 list -> unit
  (** set field params in fun_proto *)

val fun_proto_has_ret : fun_proto -> bool
  (** presence of field "ret" in [fun_proto] *)

val fun_proto_set_ret : fun_proto -> int32 -> unit
  (** set field ret in fun_proto *)

val make_tptr : 
  ?elt:int32 ->
  ?kind:int32 ->
  unit ->
  tptr
(** [make_tptr … ()] is a builder for type [tptr] *)

val copy_tptr : tptr -> tptr

val tptr_has_elt : tptr -> bool
  (** presence of field "elt" in [tptr] *)

val tptr_set_elt : tptr -> int32 -> unit
  (** set field elt in tptr *)

val tptr_has_kind : tptr -> bool
  (** presence of field "kind" in [tptr] *)

val tptr_set_kind : tptr -> int32 -> unit
  (** set field kind in tptr *)

val make_tarray : 
  ?elt:int32 ->
  ?length:int_lit ->
  ?stride:int_lit ->
  unit ->
  tarray
(** [make_tarray … ()] is a builder for type [tarray] *)

val copy_tarray : tarray -> tarray

val tarray_has_elt : tarray -> bool
  (** presence of field "elt" in [tarray] *)

val tarray_set_elt : tarray -> int32 -> unit
  (** set field elt in tarray *)

val tarray_has_length : tarray -> bool
  (** presence of field "length" in [tarray] *)

val tarray_set_length : tarray -> int_lit -> unit
  (** set field length in tarray *)

val tarray_has_stride : tarray -> bool
  (** presence of field "stride" in [tarray] *)

val tarray_set_stride : tarray -> int_lit -> unit
  (** set field stride in tarray *)

val make_typ : 
  ?desc:typ_desc ->
  ?quals:type_quals ->
  unit ->
  typ
(** [make_typ … ()] is a builder for type [typ] *)

val copy_typ : typ -> typ

val typ_has_desc : typ -> bool
  (** presence of field "desc" in [typ] *)

val typ_set_desc : typ -> typ_desc -> unit
  (** set field desc in typ *)

val typ_has_quals : typ -> bool
  (** presence of field "quals" in [typ] *)

val typ_set_quals : typ -> type_quals -> unit
  (** set field quals in typ *)

val make_template : 
  ?mangled:string ->
  ?args:template_arg list ->
  unit ->
  template
(** [make_template … ()] is a builder for type [template] *)

val copy_template : template -> template

val template_has_mangled : template -> bool
  (** presence of field "mangled" in [template] *)

val template_set_mangled : template -> string -> unit
  (** set field mangled in template *)

val template_set_args : template -> template_arg list -> unit
  (** set field args in template *)

val make_cpp_class_name : 
  ?name:qual_name ->
  ?template_spec_info:template_spec ->
  ?is_union:bool ->
  unit ->
  cpp_class_name
(** [make_cpp_class_name … ()] is a builder for type [cpp_class_name] *)

val copy_cpp_class_name : cpp_class_name -> cpp_class_name

val cpp_class_name_has_name : cpp_class_name -> bool
  (** presence of field "name" in [cpp_class_name] *)

val cpp_class_name_set_name : cpp_class_name -> qual_name -> unit
  (** set field name in cpp_class_name *)

val cpp_class_name_has_template_spec_info : cpp_class_name -> bool
  (** presence of field "template_spec_info" in [cpp_class_name] *)

val cpp_class_name_set_template_spec_info : cpp_class_name -> template_spec -> unit
  (** set field template_spec_info in cpp_class_name *)

val cpp_class_name_has_is_union : cpp_class_name -> bool
  (** presence of field "is_union" in [cpp_class_name] *)

val cpp_class_name_set_is_union : cpp_class_name -> bool -> unit
  (** set field is_union in cpp_class_name *)

val make_csharp_class_name : 
  ?classname:string ->
  ?namespace:string ->
  unit ->
  csharp_class_name
(** [make_csharp_class_name … ()] is a builder for type [csharp_class_name] *)

val copy_csharp_class_name : csharp_class_name -> csharp_class_name

val csharp_class_name_has_classname : csharp_class_name -> bool
  (** presence of field "classname" in [csharp_class_name] *)

val csharp_class_name_set_classname : csharp_class_name -> string -> unit
  (** set field classname in csharp_class_name *)

val csharp_class_name_has_namespace : csharp_class_name -> bool
  (** presence of field "namespace" in [csharp_class_name] *)

val csharp_class_name_set_namespace : csharp_class_name -> string -> unit
  (** set field namespace in csharp_class_name *)

val make_gen_server_pid : 
  ?module_name:string ->
  unit ->
  gen_server_pid
(** [make_gen_server_pid … ()] is a builder for type [gen_server_pid] *)

val copy_gen_server_pid : gen_server_pid -> gen_server_pid

val gen_server_pid_has_module_name : gen_server_pid -> bool
  (** presence of field "module_name" in [gen_server_pid] *)

val gen_server_pid_set_module_name : gen_server_pid -> string -> unit
  (** set field module_name in gen_server_pid *)

val make_hack_class_name : 
  ?namespace:string ->
  ?classname:string ->
  unit ->
  hack_class_name
(** [make_hack_class_name … ()] is a builder for type [hack_class_name] *)

val copy_hack_class_name : hack_class_name -> hack_class_name

val hack_class_name_has_namespace : hack_class_name -> bool
  (** presence of field "namespace" in [hack_class_name] *)

val hack_class_name_set_namespace : hack_class_name -> string -> unit
  (** set field namespace in hack_class_name *)

val hack_class_name_has_classname : hack_class_name -> bool
  (** presence of field "classname" in [hack_class_name] *)

val hack_class_name_set_classname : hack_class_name -> string -> unit
  (** set field classname in hack_class_name *)

val make_java_class_name : 
  ?classname:string ->
  ?package:string ->
  unit ->
  java_class_name
(** [make_java_class_name … ()] is a builder for type [java_class_name] *)

val copy_java_class_name : java_class_name -> java_class_name

val java_class_name_has_classname : java_class_name -> bool
  (** presence of field "classname" in [java_class_name] *)

val java_class_name_set_classname : java_class_name -> string -> unit
  (** set field classname in java_class_name *)

val java_class_name_has_package : java_class_name -> bool
  (** presence of field "package" in [java_class_name] *)

val java_class_name_set_package : java_class_name -> string -> unit
  (** set field package in java_class_name *)

val make_py_module_class : 
  ?module_name:string ->
  ?class_name:string ->
  unit ->
  py_module_class
(** [make_py_module_class … ()] is a builder for type [py_module_class] *)

val copy_py_module_class : py_module_class -> py_module_class

val py_module_class_has_module_name : py_module_class -> bool
  (** presence of field "module_name" in [py_module_class] *)

val py_module_class_set_module_name : py_module_class -> string -> unit
  (** set field module_name in py_module_class *)

val py_module_class_has_class_name : py_module_class -> bool
  (** presence of field "class_name" in [py_module_class] *)

val py_module_class_set_class_name : py_module_class -> string -> unit
  (** set field class_name in py_module_class *)

val make_py_module_attr : 
  ?module_name:string ->
  ?attr_name:string ->
  unit ->
  py_module_attr
(** [make_py_module_attr … ()] is a builder for type [py_module_attr] *)

val copy_py_module_attr : py_module_attr -> py_module_attr

val py_module_attr_has_module_name : py_module_attr -> bool
  (** presence of field "module_name" in [py_module_attr] *)

val py_module_attr_set_module_name : py_module_attr -> string -> unit
  (** set field module_name in py_module_attr *)

val py_module_attr_has_attr_name : py_module_attr -> bool
  (** presence of field "attr_name" in [py_module_attr] *)

val py_module_attr_set_attr_name : py_module_attr -> string -> unit
  (** set field attr_name in py_module_attr *)

val make_swift_class_name : 
  ?mangled:string ->
  ?plain_name:string ->
  ?args:swift_class_name list ->
  unit ->
  swift_class_name
(** [make_swift_class_name … ()] is a builder for type [swift_class_name] *)

val copy_swift_class_name : swift_class_name -> swift_class_name

val swift_class_name_has_mangled : swift_class_name -> bool
  (** presence of field "mangled" in [swift_class_name] *)

val swift_class_name_set_mangled : swift_class_name -> string -> unit
  (** set field mangled in swift_class_name *)

val swift_class_name_has_plain_name : swift_class_name -> bool
  (** presence of field "plain_name" in [swift_class_name] *)

val swift_class_name_set_plain_name : swift_class_name -> string -> unit
  (** set field plain_name in swift_class_name *)

val swift_class_name_set_args : swift_class_name -> swift_class_name list -> unit
  (** set field args in swift_class_name *)

val make_objc_block_sig : 
  ?class_name:int32 ->
  ?name:string ->
  ?mangled:string ->
  unit ->
  objc_block_sig
(** [make_objc_block_sig … ()] is a builder for type [objc_block_sig] *)

val copy_objc_block_sig : objc_block_sig -> objc_block_sig

val objc_block_sig_has_class_name : objc_block_sig -> bool
  (** presence of field "class_name" in [objc_block_sig] *)

val objc_block_sig_set_class_name : objc_block_sig -> int32 -> unit
  (** set field class_name in objc_block_sig *)

val objc_block_sig_has_name : objc_block_sig -> bool
  (** presence of field "name" in [objc_block_sig] *)

val objc_block_sig_set_name : objc_block_sig -> string -> unit
  (** set field name in objc_block_sig *)

val objc_block_sig_has_mangled : objc_block_sig -> bool
  (** presence of field "mangled" in [objc_block_sig] *)

val objc_block_sig_set_mangled : objc_block_sig -> string -> unit
  (** set field mangled in objc_block_sig *)

val make_cfunction_sig : 
  ?c_name:qual_name ->
  ?c_mangled:string ->
  ?c_template_args:template_spec ->
  unit ->
  cfunction_sig
(** [make_cfunction_sig … ()] is a builder for type [cfunction_sig] *)

val copy_cfunction_sig : cfunction_sig -> cfunction_sig

val cfunction_sig_has_c_name : cfunction_sig -> bool
  (** presence of field "c_name" in [cfunction_sig] *)

val cfunction_sig_set_c_name : cfunction_sig -> qual_name -> unit
  (** set field c_name in cfunction_sig *)

val cfunction_sig_has_c_mangled : cfunction_sig -> bool
  (** presence of field "c_mangled" in [cfunction_sig] *)

val cfunction_sig_set_c_mangled : cfunction_sig -> string -> unit
  (** set field c_mangled in cfunction_sig *)

val cfunction_sig_has_c_template_args : cfunction_sig -> bool
  (** presence of field "c_template_args" in [cfunction_sig] *)

val cfunction_sig_set_c_template_args : cfunction_sig -> template_spec -> unit
  (** set field c_template_args in cfunction_sig *)

val make_annot_enum : 
  ?class_typ:int32 ->
  ?value:string ->
  unit ->
  annot_enum
(** [make_annot_enum … ()] is a builder for type [annot_enum] *)

val copy_annot_enum : annot_enum -> annot_enum

val annot_enum_has_class_typ : annot_enum -> bool
  (** presence of field "class_typ" in [annot_enum] *)

val annot_enum_set_class_typ : annot_enum -> int32 -> unit
  (** set field class_typ in annot_enum *)

val annot_enum_has_value : annot_enum -> bool
  (** presence of field "value" in [annot_enum] *)

val annot_enum_set_value : annot_enum -> string -> unit
  (** set field value in annot_enum *)

val make_annot : 
  ?class_name:string ->
  ?parameters:annot_param list ->
  unit ->
  annot
(** [make_annot … ()] is a builder for type [annot] *)

val copy_annot : annot -> annot

val annot_has_class_name : annot -> bool
  (** presence of field "class_name" in [annot] *)

val annot_set_class_name : annot -> string -> unit
  (** set field class_name in annot *)

val annot_set_parameters : annot -> annot_param list -> unit
  (** set field parameters in annot *)

val make_annot_param : 
  ?name:string ->
  ?value:annot_value ->
  unit ->
  annot_param
(** [make_annot_param … ()] is a builder for type [annot_param] *)

val copy_annot_param : annot_param -> annot_param

val annot_param_has_name : annot_param -> bool
  (** presence of field "name" in [annot_param] *)

val annot_param_set_name : annot_param -> string -> unit
  (** set field name in annot_param *)

val annot_param_has_value : annot_param -> bool
  (** presence of field "value" in [annot_param] *)

val annot_param_set_value : annot_param -> annot_value -> unit
  (** set field value in annot_param *)

val make_annot_array : 
  ?values:annot_value list ->
  unit ->
  annot_array
(** [make_annot_array … ()] is a builder for type [annot_array] *)

val copy_annot_array : annot_array -> annot_array

val annot_array_set_values : annot_array -> annot_value list -> unit
  (** set field values in annot_array *)

val make_annot_item : 
  ?annots:annot list ->
  unit ->
  annot_item
(** [make_annot_item … ()] is a builder for type [annot_item] *)

val copy_annot_item : annot_item -> annot_item

val annot_item_set_annots : annot_item -> annot list -> unit
  (** set field annots in annot_item *)


(** {2 Protobuf Encoding} *)

val encode_pb_int_lit_value : int_lit_value -> Pbrt.Encoder.t -> unit
(** [encode_pb_int_lit_value v encoder] encodes [v] with the given [encoder] *)

val encode_pb_int_lit : int_lit -> Pbrt.Encoder.t -> unit
(** [encode_pb_int_lit v encoder] encodes [v] with the given [encoder] *)

val encode_pb_mangled : mangled -> Pbrt.Encoder.t -> unit
(** [encode_pb_mangled v encoder] encodes [v] with the given [encoder] *)

val encode_pb_qual_name : qual_name -> Pbrt.Encoder.t -> unit
(** [encode_pb_qual_name v encoder] encodes [v] with the given [encoder] *)

val encode_pb_location : location -> Pbrt.Encoder.t -> unit
(** [encode_pb_location v encoder] encodes [v] with the given [encoder] *)

val encode_pb_type_quals : type_quals -> Pbrt.Encoder.t -> unit
(** [encode_pb_type_quals v encoder] encodes [v] with the given [encoder] *)

val encode_pb_fun_proto : fun_proto -> Pbrt.Encoder.t -> unit
(** [encode_pb_fun_proto v encoder] encodes [v] with the given [encoder] *)

val encode_pb_tptr : tptr -> Pbrt.Encoder.t -> unit
(** [encode_pb_tptr v encoder] encodes [v] with the given [encoder] *)

val encode_pb_tarray : tarray -> Pbrt.Encoder.t -> unit
(** [encode_pb_tarray v encoder] encodes [v] with the given [encoder] *)

val encode_pb_typ_desc : typ_desc -> Pbrt.Encoder.t -> unit
(** [encode_pb_typ_desc v encoder] encodes [v] with the given [encoder] *)

val encode_pb_typ : typ -> Pbrt.Encoder.t -> unit
(** [encode_pb_typ v encoder] encodes [v] with the given [encoder] *)

val encode_pb_template_arg : template_arg -> Pbrt.Encoder.t -> unit
(** [encode_pb_template_arg v encoder] encodes [v] with the given [encoder] *)

val encode_pb_template : template -> Pbrt.Encoder.t -> unit
(** [encode_pb_template v encoder] encodes [v] with the given [encoder] *)

val encode_pb_template_spec : template_spec -> Pbrt.Encoder.t -> unit
(** [encode_pb_template_spec v encoder] encodes [v] with the given [encoder] *)

val encode_pb_cpp_class_name : cpp_class_name -> Pbrt.Encoder.t -> unit
(** [encode_pb_cpp_class_name v encoder] encodes [v] with the given [encoder] *)

val encode_pb_csharp_class_name : csharp_class_name -> Pbrt.Encoder.t -> unit
(** [encode_pb_csharp_class_name v encoder] encodes [v] with the given [encoder] *)

val encode_pb_gen_server_pid : gen_server_pid -> Pbrt.Encoder.t -> unit
(** [encode_pb_gen_server_pid v encoder] encodes [v] with the given [encoder] *)

val encode_pb_erlang_type_name : erlang_type_name -> Pbrt.Encoder.t -> unit
(** [encode_pb_erlang_type_name v encoder] encodes [v] with the given [encoder] *)

val encode_pb_hack_class_name : hack_class_name -> Pbrt.Encoder.t -> unit
(** [encode_pb_hack_class_name v encoder] encodes [v] with the given [encoder] *)

val encode_pb_java_class_name : java_class_name -> Pbrt.Encoder.t -> unit
(** [encode_pb_java_class_name v encoder] encodes [v] with the given [encoder] *)

val encode_pb_py_module_class : py_module_class -> Pbrt.Encoder.t -> unit
(** [encode_pb_py_module_class v encoder] encodes [v] with the given [encoder] *)

val encode_pb_py_module_attr : py_module_attr -> Pbrt.Encoder.t -> unit
(** [encode_pb_py_module_attr v encoder] encodes [v] with the given [encoder] *)

val encode_pb_python_class_name : python_class_name -> Pbrt.Encoder.t -> unit
(** [encode_pb_python_class_name v encoder] encodes [v] with the given [encoder] *)

val encode_pb_swift_class_name : swift_class_name -> Pbrt.Encoder.t -> unit
(** [encode_pb_swift_class_name v encoder] encodes [v] with the given [encoder] *)

val encode_pb_objc_block_sig : objc_block_sig -> Pbrt.Encoder.t -> unit
(** [encode_pb_objc_block_sig v encoder] encodes [v] with the given [encoder] *)

val encode_pb_cfunction_sig : cfunction_sig -> Pbrt.Encoder.t -> unit
(** [encode_pb_cfunction_sig v encoder] encodes [v] with the given [encoder] *)

val encode_pb_typ_name : typ_name -> Pbrt.Encoder.t -> unit
(** [encode_pb_typ_name v encoder] encodes [v] with the given [encoder] *)

val encode_pb_annot_enum : annot_enum -> Pbrt.Encoder.t -> unit
(** [encode_pb_annot_enum v encoder] encodes [v] with the given [encoder] *)

val encode_pb_annot : annot -> Pbrt.Encoder.t -> unit
(** [encode_pb_annot v encoder] encodes [v] with the given [encoder] *)

val encode_pb_annot_param : annot_param -> Pbrt.Encoder.t -> unit
(** [encode_pb_annot_param v encoder] encodes [v] with the given [encoder] *)

val encode_pb_annot_value : annot_value -> Pbrt.Encoder.t -> unit
(** [encode_pb_annot_value v encoder] encodes [v] with the given [encoder] *)

val encode_pb_annot_array : annot_array -> Pbrt.Encoder.t -> unit
(** [encode_pb_annot_array v encoder] encodes [v] with the given [encoder] *)

val encode_pb_annot_item : annot_item -> Pbrt.Encoder.t -> unit
(** [encode_pb_annot_item v encoder] encodes [v] with the given [encoder] *)


(** {2 Protobuf Decoding} *)

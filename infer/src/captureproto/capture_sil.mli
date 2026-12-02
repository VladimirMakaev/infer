
(** Code for capture_sil.proto *)

(* generated from "capture_sil.proto", do not edit *)



(** {2 Types} *)

type ident_name =
  | Primed of bool
  | Normal of bool
  | Footprint of bool
  | Spec of bool
  | From_string of string

type ident = private {
  mutable _presence: Pbrt.Bitfield.t; (** presence for 2 fields *)
  mutable kind : int32;
  mutable name : ident_name option;
  mutable stamp : int64;
}

type abduced_retvar = private {
  mutable _presence: Pbrt.Bitfield.t; (** presence for 1 fields *)
  mutable proc : int32;
  mutable loc : Capture_typ.location option;
}

type abduced_ref_param = private {
  mutable _presence: Pbrt.Bitfield.t; (** presence for 2 fields *)
  mutable proc : int32;
  mutable index : int64;
  mutable loc : Capture_typ.location option;
}

type global_var = private {
  mutable _presence: Pbrt.Bitfield.t; (** presence for 8 fields *)
  mutable translation_unit : int32;
  mutable template_args : Capture_typ.template_spec option;
  mutable is_constexpr : bool;
  mutable is_ice : bool;
  mutable is_pod : bool;
  mutable is_static_local : bool;
  mutable is_static_global : bool;
  mutable is_constant_array : bool;
  mutable is_const : bool;
}

type pvar_kind =
  | Local_var of int32
  | Callee_var of int32
  | Abduced_retvar of abduced_retvar
  | Abduced_ref_param of abduced_ref_param
  | Global_var of global_var
  | Seed_var of bool

type pvar = private {
  mutable _presence: Pbrt.Bitfield.t; (** presence for 2 fields *)
  mutable pv_hash : int64;
  mutable pv_name : Capture_typ.mangled option;
  mutable pv_kind : pvar_kind option;
  mutable pv_tmp_id : ident option;
  mutable pv_is_syntactic : bool;
}

type captured_data = private {
  mutable _presence: Pbrt.Bitfield.t; (** presence for 2 fields *)
  mutable capture_mode : int32;
  mutable is_function_pointer : bool;
}

type fieldname = private {
  mutable _presence: Pbrt.Bitfield.t; (** presence for 3 fields *)
  mutable class_name : int32;
  mutable field_name : string;
  mutable captured_data : captured_data option;
  mutable is_weak : bool;
}

type captured_info = private {
  mutable _presence: Pbrt.Bitfield.t; (** presence for 1 fields *)
  mutable loc : Capture_typ.location option;
  mutable is_formal : int32;
}

type context_info = private {
  mutable _presence: Pbrt.Bitfield.t; (** presence for 2 fields *)
  mutable is_checked_for_null : bool;
  mutable is_internal_pointer_of : int32;
}

type captured_var = private {
  mutable _presence: Pbrt.Bitfield.t; (** presence for 2 fields *)
  mutable pvar : pvar option;
  mutable typ : int32;
  mutable capture_mode : int32;
  mutable captured_from : captured_info option;
  mutable context_info : context_info option;
}

type const =
  | Cint of Capture_typ.int_lit
  | Cfun of int32
  | Cstr of string
  | Cfloat of int64
  | Cclass of ident_name

type binop = private {
  mutable _presence: Pbrt.Bitfield.t; (** presence for 2 fields *)
  mutable code : int32;
  mutable ikind : int32;
}

type name_list = private {
  mutable names : int32 list;
}

type subtype_t =
  | Exact of bool
  | Subtypes of name_list

type subtype = private {
  mutable _presence: Pbrt.Bitfield.t; (** presence for 1 fields *)
  mutable t : subtype_t option;
  mutable kind : int32;
}

type exp =
  | Var of ident
  | Unop of un_op
  | Binop of bin_op
  | Exn of exp
  | Closure of closure
  | Const of const
  | Cast of cast
  | Lvar of pvar
  | Lfield of lfield
  | Lindex of lindex
  | Sizeof of sizeof

and un_op = private {
  mutable _presence: Pbrt.Bitfield.t; (** presence for 2 fields *)
  mutable op : int32;
  mutable arg : exp option;
  mutable typ : int32;
}

and bin_op = private {
  mutable op : binop option;
  mutable lhs : exp option;
  mutable rhs : exp option;
}

and closure = private {
  mutable _presence: Pbrt.Bitfield.t; (** presence for 1 fields *)
  mutable name : int32;
  mutable captured_vars : closure_capture list;
}

and closure_capture = private {
  mutable exp : exp option;
  mutable var : captured_var option;
}

and cast = private {
  mutable _presence: Pbrt.Bitfield.t; (** presence for 1 fields *)
  mutable typ : int32;
  mutable arg : exp option;
}

and lfield = private {
  mutable _presence: Pbrt.Bitfield.t; (** presence for 2 fields *)
  mutable obj : exp option;
  mutable is_implicit : bool;
  mutable field : fieldname option;
  mutable typ : int32;
}

and lindex = private {
  mutable arr : exp option;
  mutable index : exp option;
}

and sizeof = private {
  mutable _presence: Pbrt.Bitfield.t; (** presence for 3 fields *)
  mutable typ : int32;
  mutable nbytes : int64;
  mutable dynamic_length : exp option;
  mutable subtype : subtype option;
  mutable nullable : bool;
}

type call_flags = private {
  mutable _presence: Pbrt.Bitfield.t; (** presence for 7 fields *)
  mutable cf_assign_last_arg : bool;
  mutable cf_injected_destructor : bool;
  mutable cf_interface : bool;
  mutable cf_is_objc_block : bool;
  mutable cf_is_objc_getter_setter : bool;
  mutable cf_virtual : bool;
  mutable cf_return_null_checked : bool;
  mutable cf_caller_ret_annots : Capture_typ.annot_item option;
}

type var =
  | Logical_var of ident
  | Program_var of pvar

type load = private {
  mutable _presence: Pbrt.Bitfield.t; (** presence for 1 fields *)
  mutable id : ident option;
  mutable addr : exp option;
  mutable typ : int32;
  mutable loc : Capture_typ.location option;
}

type store = private {
  mutable _presence: Pbrt.Bitfield.t; (** presence for 1 fields *)
  mutable lhs : exp option;
  mutable typ : int32;
  mutable rhs : exp option;
  mutable loc : Capture_typ.location option;
}

type prune = private {
  mutable _presence: Pbrt.Bitfield.t; (** presence for 2 fields *)
  mutable cond : exp option;
  mutable loc : Capture_typ.location option;
  mutable is_then_branch : bool;
  mutable if_kind : int32;
}

type call_arg = private {
  mutable _presence: Pbrt.Bitfield.t; (** presence for 1 fields *)
  mutable exp : exp option;
  mutable typ : int32;
}

type call = private {
  mutable _presence: Pbrt.Bitfield.t; (** presence for 1 fields *)
  mutable ret_id : ident option;
  mutable ret_typ : int32;
  mutable callee : exp option;
  mutable args : call_arg list;
  mutable loc : Capture_typ.location option;
  mutable flags : call_flags option;
}

type try_loc = private {
  mutable _presence: Pbrt.Bitfield.t; (** presence for 1 fields *)
  mutable try_id : int64;
  mutable loc : Capture_typ.location option;
}

type exit_scope = private {
  mutable vars : var list;
  mutable loc : Capture_typ.location option;
}

type nullify = private {
  mutable pvar : pvar option;
  mutable loc : Capture_typ.location option;
}

type variable_lifetime_begins = private {
  mutable _presence: Pbrt.Bitfield.t; (** presence for 2 fields *)
  mutable pvar : pvar option;
  mutable typ : int32;
  mutable loc : Capture_typ.location option;
  mutable is_cpp_structured_binding : bool;
}

type metadata =
  | Abstract of Capture_typ.location
  | Catch_entry of try_loc
  | Exit_scope of exit_scope
  | Nullify of nullify
  | Loop_back_edge of int64
  | Loop_entry of int64
  | Loop_exit of int64
  | Skip of bool
  | Try_entry of try_loc
  | Try_exit of try_loc
  | Variable_lifetime_begins of variable_lifetime_begins

type instr =
  | Load of load
  | Store of store
  | Prune of prune
  | Call of call
  | Metadata of metadata

type struct_field = private {
  mutable _presence: Pbrt.Bitfield.t; (** presence for 1 fields *)
  mutable name : fieldname option;
  mutable typ : int32;
  mutable annot : Capture_typ.annot_item option;
  mutable objc_property_attributes : int32 list;
}

type cpp_class_info = private {
  mutable _presence: Pbrt.Bitfield.t; (** presence for 1 fields *)
  mutable is_trivially_copyable : bool;
}

type java_class_info = private {
  mutable _presence: Pbrt.Bitfield.t; (** presence for 1 fields *)
  mutable kind : int32;
  mutable loc : Capture_typ.location option;
}

type class_info =
  | No_info of bool
  | Cpp_class_info of cpp_class_info
  | Java_class_info of java_class_info
  | Hack_class_info of int32

type tenv_method = private {
  mutable _presence: Pbrt.Bitfield.t; (** presence for 2 fields *)
  mutable name : int32;
  mutable llvm_offset : int64;
}

type struct_def = private {
  mutable _presence: Pbrt.Bitfield.t; (** presence for 2 fields *)
  mutable fields : struct_field list;
  mutable statics : struct_field list;
  mutable supers : int32 list;
  mutable objc_protocols : int32 list;
  mutable methods : tenv_method list;
  mutable exported_objc_methods : int32 list;
  mutable annots : Capture_typ.annot_item option;
  mutable class_info : class_info option;
  mutable dummy : bool;
  mutable source_file : int32;
}


(** {2 Basic values} *)

val default_ident_name : unit -> ident_name
(** [default_ident_name ()] is a new empty value for type [ident_name] *)

val default_ident : unit -> ident 
(** [default_ident ()] is a new empty value for type [ident] *)

val default_abduced_retvar : unit -> abduced_retvar 
(** [default_abduced_retvar ()] is a new empty value for type [abduced_retvar] *)

val default_abduced_ref_param : unit -> abduced_ref_param 
(** [default_abduced_ref_param ()] is a new empty value for type [abduced_ref_param] *)

val default_global_var : unit -> global_var 
(** [default_global_var ()] is a new empty value for type [global_var] *)

val default_pvar_kind : unit -> pvar_kind
(** [default_pvar_kind ()] is a new empty value for type [pvar_kind] *)

val default_pvar : unit -> pvar 
(** [default_pvar ()] is a new empty value for type [pvar] *)

val default_captured_data : unit -> captured_data 
(** [default_captured_data ()] is a new empty value for type [captured_data] *)

val default_fieldname : unit -> fieldname 
(** [default_fieldname ()] is a new empty value for type [fieldname] *)

val default_captured_info : unit -> captured_info 
(** [default_captured_info ()] is a new empty value for type [captured_info] *)

val default_context_info : unit -> context_info 
(** [default_context_info ()] is a new empty value for type [context_info] *)

val default_captured_var : unit -> captured_var 
(** [default_captured_var ()] is a new empty value for type [captured_var] *)

val default_const : unit -> const
(** [default_const ()] is a new empty value for type [const] *)

val default_binop : unit -> binop 
(** [default_binop ()] is a new empty value for type [binop] *)

val default_name_list : unit -> name_list 
(** [default_name_list ()] is a new empty value for type [name_list] *)

val default_subtype_t : unit -> subtype_t
(** [default_subtype_t ()] is a new empty value for type [subtype_t] *)

val default_subtype : unit -> subtype 
(** [default_subtype ()] is a new empty value for type [subtype] *)

val default_exp : unit -> exp
(** [default_exp ()] is a new empty value for type [exp] *)

val default_un_op : unit -> un_op 
(** [default_un_op ()] is a new empty value for type [un_op] *)

val default_bin_op : unit -> bin_op 
(** [default_bin_op ()] is a new empty value for type [bin_op] *)

val default_closure : unit -> closure 
(** [default_closure ()] is a new empty value for type [closure] *)

val default_closure_capture : unit -> closure_capture 
(** [default_closure_capture ()] is a new empty value for type [closure_capture] *)

val default_cast : unit -> cast 
(** [default_cast ()] is a new empty value for type [cast] *)

val default_lfield : unit -> lfield 
(** [default_lfield ()] is a new empty value for type [lfield] *)

val default_lindex : unit -> lindex 
(** [default_lindex ()] is a new empty value for type [lindex] *)

val default_sizeof : unit -> sizeof 
(** [default_sizeof ()] is a new empty value for type [sizeof] *)

val default_call_flags : unit -> call_flags 
(** [default_call_flags ()] is a new empty value for type [call_flags] *)

val default_var : unit -> var
(** [default_var ()] is a new empty value for type [var] *)

val default_load : unit -> load 
(** [default_load ()] is a new empty value for type [load] *)

val default_store : unit -> store 
(** [default_store ()] is a new empty value for type [store] *)

val default_prune : unit -> prune 
(** [default_prune ()] is a new empty value for type [prune] *)

val default_call_arg : unit -> call_arg 
(** [default_call_arg ()] is a new empty value for type [call_arg] *)

val default_call : unit -> call 
(** [default_call ()] is a new empty value for type [call] *)

val default_try_loc : unit -> try_loc 
(** [default_try_loc ()] is a new empty value for type [try_loc] *)

val default_exit_scope : unit -> exit_scope 
(** [default_exit_scope ()] is a new empty value for type [exit_scope] *)

val default_nullify : unit -> nullify 
(** [default_nullify ()] is a new empty value for type [nullify] *)

val default_variable_lifetime_begins : unit -> variable_lifetime_begins 
(** [default_variable_lifetime_begins ()] is a new empty value for type [variable_lifetime_begins] *)

val default_metadata : unit -> metadata
(** [default_metadata ()] is a new empty value for type [metadata] *)

val default_instr : unit -> instr
(** [default_instr ()] is a new empty value for type [instr] *)

val default_struct_field : unit -> struct_field 
(** [default_struct_field ()] is a new empty value for type [struct_field] *)

val default_cpp_class_info : unit -> cpp_class_info 
(** [default_cpp_class_info ()] is a new empty value for type [cpp_class_info] *)

val default_java_class_info : unit -> java_class_info 
(** [default_java_class_info ()] is a new empty value for type [java_class_info] *)

val default_class_info : unit -> class_info
(** [default_class_info ()] is a new empty value for type [class_info] *)

val default_tenv_method : unit -> tenv_method 
(** [default_tenv_method ()] is a new empty value for type [tenv_method] *)

val default_struct_def : unit -> struct_def 
(** [default_struct_def ()] is a new empty value for type [struct_def] *)


(** {2 Make functions} *)

val make_ident : 
  ?kind:int32 ->
  ?name:ident_name ->
  ?stamp:int64 ->
  unit ->
  ident
(** [make_ident … ()] is a builder for type [ident] *)

val copy_ident : ident -> ident

val ident_has_kind : ident -> bool
  (** presence of field "kind" in [ident] *)

val ident_set_kind : ident -> int32 -> unit
  (** set field kind in ident *)

val ident_has_name : ident -> bool
  (** presence of field "name" in [ident] *)

val ident_set_name : ident -> ident_name -> unit
  (** set field name in ident *)

val ident_has_stamp : ident -> bool
  (** presence of field "stamp" in [ident] *)

val ident_set_stamp : ident -> int64 -> unit
  (** set field stamp in ident *)

val make_abduced_retvar : 
  ?proc:int32 ->
  ?loc:Capture_typ.location ->
  unit ->
  abduced_retvar
(** [make_abduced_retvar … ()] is a builder for type [abduced_retvar] *)

val copy_abduced_retvar : abduced_retvar -> abduced_retvar

val abduced_retvar_has_proc : abduced_retvar -> bool
  (** presence of field "proc" in [abduced_retvar] *)

val abduced_retvar_set_proc : abduced_retvar -> int32 -> unit
  (** set field proc in abduced_retvar *)

val abduced_retvar_has_loc : abduced_retvar -> bool
  (** presence of field "loc" in [abduced_retvar] *)

val abduced_retvar_set_loc : abduced_retvar -> Capture_typ.location -> unit
  (** set field loc in abduced_retvar *)

val make_abduced_ref_param : 
  ?proc:int32 ->
  ?index:int64 ->
  ?loc:Capture_typ.location ->
  unit ->
  abduced_ref_param
(** [make_abduced_ref_param … ()] is a builder for type [abduced_ref_param] *)

val copy_abduced_ref_param : abduced_ref_param -> abduced_ref_param

val abduced_ref_param_has_proc : abduced_ref_param -> bool
  (** presence of field "proc" in [abduced_ref_param] *)

val abduced_ref_param_set_proc : abduced_ref_param -> int32 -> unit
  (** set field proc in abduced_ref_param *)

val abduced_ref_param_has_index : abduced_ref_param -> bool
  (** presence of field "index" in [abduced_ref_param] *)

val abduced_ref_param_set_index : abduced_ref_param -> int64 -> unit
  (** set field index in abduced_ref_param *)

val abduced_ref_param_has_loc : abduced_ref_param -> bool
  (** presence of field "loc" in [abduced_ref_param] *)

val abduced_ref_param_set_loc : abduced_ref_param -> Capture_typ.location -> unit
  (** set field loc in abduced_ref_param *)

val make_global_var : 
  ?translation_unit:int32 ->
  ?template_args:Capture_typ.template_spec ->
  ?is_constexpr:bool ->
  ?is_ice:bool ->
  ?is_pod:bool ->
  ?is_static_local:bool ->
  ?is_static_global:bool ->
  ?is_constant_array:bool ->
  ?is_const:bool ->
  unit ->
  global_var
(** [make_global_var … ()] is a builder for type [global_var] *)

val copy_global_var : global_var -> global_var

val global_var_has_translation_unit : global_var -> bool
  (** presence of field "translation_unit" in [global_var] *)

val global_var_set_translation_unit : global_var -> int32 -> unit
  (** set field translation_unit in global_var *)

val global_var_has_template_args : global_var -> bool
  (** presence of field "template_args" in [global_var] *)

val global_var_set_template_args : global_var -> Capture_typ.template_spec -> unit
  (** set field template_args in global_var *)

val global_var_has_is_constexpr : global_var -> bool
  (** presence of field "is_constexpr" in [global_var] *)

val global_var_set_is_constexpr : global_var -> bool -> unit
  (** set field is_constexpr in global_var *)

val global_var_has_is_ice : global_var -> bool
  (** presence of field "is_ice" in [global_var] *)

val global_var_set_is_ice : global_var -> bool -> unit
  (** set field is_ice in global_var *)

val global_var_has_is_pod : global_var -> bool
  (** presence of field "is_pod" in [global_var] *)

val global_var_set_is_pod : global_var -> bool -> unit
  (** set field is_pod in global_var *)

val global_var_has_is_static_local : global_var -> bool
  (** presence of field "is_static_local" in [global_var] *)

val global_var_set_is_static_local : global_var -> bool -> unit
  (** set field is_static_local in global_var *)

val global_var_has_is_static_global : global_var -> bool
  (** presence of field "is_static_global" in [global_var] *)

val global_var_set_is_static_global : global_var -> bool -> unit
  (** set field is_static_global in global_var *)

val global_var_has_is_constant_array : global_var -> bool
  (** presence of field "is_constant_array" in [global_var] *)

val global_var_set_is_constant_array : global_var -> bool -> unit
  (** set field is_constant_array in global_var *)

val global_var_has_is_const : global_var -> bool
  (** presence of field "is_const" in [global_var] *)

val global_var_set_is_const : global_var -> bool -> unit
  (** set field is_const in global_var *)

val make_pvar : 
  ?pv_hash:int64 ->
  ?pv_name:Capture_typ.mangled ->
  ?pv_kind:pvar_kind ->
  ?pv_tmp_id:ident ->
  ?pv_is_syntactic:bool ->
  unit ->
  pvar
(** [make_pvar … ()] is a builder for type [pvar] *)

val copy_pvar : pvar -> pvar

val pvar_has_pv_hash : pvar -> bool
  (** presence of field "pv_hash" in [pvar] *)

val pvar_set_pv_hash : pvar -> int64 -> unit
  (** set field pv_hash in pvar *)

val pvar_has_pv_name : pvar -> bool
  (** presence of field "pv_name" in [pvar] *)

val pvar_set_pv_name : pvar -> Capture_typ.mangled -> unit
  (** set field pv_name in pvar *)

val pvar_has_pv_kind : pvar -> bool
  (** presence of field "pv_kind" in [pvar] *)

val pvar_set_pv_kind : pvar -> pvar_kind -> unit
  (** set field pv_kind in pvar *)

val pvar_has_pv_tmp_id : pvar -> bool
  (** presence of field "pv_tmp_id" in [pvar] *)

val pvar_set_pv_tmp_id : pvar -> ident -> unit
  (** set field pv_tmp_id in pvar *)

val pvar_has_pv_is_syntactic : pvar -> bool
  (** presence of field "pv_is_syntactic" in [pvar] *)

val pvar_set_pv_is_syntactic : pvar -> bool -> unit
  (** set field pv_is_syntactic in pvar *)

val make_captured_data : 
  ?capture_mode:int32 ->
  ?is_function_pointer:bool ->
  unit ->
  captured_data
(** [make_captured_data … ()] is a builder for type [captured_data] *)

val copy_captured_data : captured_data -> captured_data

val captured_data_has_capture_mode : captured_data -> bool
  (** presence of field "capture_mode" in [captured_data] *)

val captured_data_set_capture_mode : captured_data -> int32 -> unit
  (** set field capture_mode in captured_data *)

val captured_data_has_is_function_pointer : captured_data -> bool
  (** presence of field "is_function_pointer" in [captured_data] *)

val captured_data_set_is_function_pointer : captured_data -> bool -> unit
  (** set field is_function_pointer in captured_data *)

val make_fieldname : 
  ?class_name:int32 ->
  ?field_name:string ->
  ?captured_data:captured_data ->
  ?is_weak:bool ->
  unit ->
  fieldname
(** [make_fieldname … ()] is a builder for type [fieldname] *)

val copy_fieldname : fieldname -> fieldname

val fieldname_has_class_name : fieldname -> bool
  (** presence of field "class_name" in [fieldname] *)

val fieldname_set_class_name : fieldname -> int32 -> unit
  (** set field class_name in fieldname *)

val fieldname_has_field_name : fieldname -> bool
  (** presence of field "field_name" in [fieldname] *)

val fieldname_set_field_name : fieldname -> string -> unit
  (** set field field_name in fieldname *)

val fieldname_has_captured_data : fieldname -> bool
  (** presence of field "captured_data" in [fieldname] *)

val fieldname_set_captured_data : fieldname -> captured_data -> unit
  (** set field captured_data in fieldname *)

val fieldname_has_is_weak : fieldname -> bool
  (** presence of field "is_weak" in [fieldname] *)

val fieldname_set_is_weak : fieldname -> bool -> unit
  (** set field is_weak in fieldname *)

val make_captured_info : 
  ?loc:Capture_typ.location ->
  ?is_formal:int32 ->
  unit ->
  captured_info
(** [make_captured_info … ()] is a builder for type [captured_info] *)

val copy_captured_info : captured_info -> captured_info

val captured_info_has_loc : captured_info -> bool
  (** presence of field "loc" in [captured_info] *)

val captured_info_set_loc : captured_info -> Capture_typ.location -> unit
  (** set field loc in captured_info *)

val captured_info_has_is_formal : captured_info -> bool
  (** presence of field "is_formal" in [captured_info] *)

val captured_info_set_is_formal : captured_info -> int32 -> unit
  (** set field is_formal in captured_info *)

val make_context_info : 
  ?is_checked_for_null:bool ->
  ?is_internal_pointer_of:int32 ->
  unit ->
  context_info
(** [make_context_info … ()] is a builder for type [context_info] *)

val copy_context_info : context_info -> context_info

val context_info_has_is_checked_for_null : context_info -> bool
  (** presence of field "is_checked_for_null" in [context_info] *)

val context_info_set_is_checked_for_null : context_info -> bool -> unit
  (** set field is_checked_for_null in context_info *)

val context_info_has_is_internal_pointer_of : context_info -> bool
  (** presence of field "is_internal_pointer_of" in [context_info] *)

val context_info_set_is_internal_pointer_of : context_info -> int32 -> unit
  (** set field is_internal_pointer_of in context_info *)

val make_captured_var : 
  ?pvar:pvar ->
  ?typ:int32 ->
  ?capture_mode:int32 ->
  ?captured_from:captured_info ->
  ?context_info:context_info ->
  unit ->
  captured_var
(** [make_captured_var … ()] is a builder for type [captured_var] *)

val copy_captured_var : captured_var -> captured_var

val captured_var_has_pvar : captured_var -> bool
  (** presence of field "pvar" in [captured_var] *)

val captured_var_set_pvar : captured_var -> pvar -> unit
  (** set field pvar in captured_var *)

val captured_var_has_typ : captured_var -> bool
  (** presence of field "typ" in [captured_var] *)

val captured_var_set_typ : captured_var -> int32 -> unit
  (** set field typ in captured_var *)

val captured_var_has_capture_mode : captured_var -> bool
  (** presence of field "capture_mode" in [captured_var] *)

val captured_var_set_capture_mode : captured_var -> int32 -> unit
  (** set field capture_mode in captured_var *)

val captured_var_has_captured_from : captured_var -> bool
  (** presence of field "captured_from" in [captured_var] *)

val captured_var_set_captured_from : captured_var -> captured_info -> unit
  (** set field captured_from in captured_var *)

val captured_var_has_context_info : captured_var -> bool
  (** presence of field "context_info" in [captured_var] *)

val captured_var_set_context_info : captured_var -> context_info -> unit
  (** set field context_info in captured_var *)

val make_binop : 
  ?code:int32 ->
  ?ikind:int32 ->
  unit ->
  binop
(** [make_binop … ()] is a builder for type [binop] *)

val copy_binop : binop -> binop

val binop_has_code : binop -> bool
  (** presence of field "code" in [binop] *)

val binop_set_code : binop -> int32 -> unit
  (** set field code in binop *)

val binop_has_ikind : binop -> bool
  (** presence of field "ikind" in [binop] *)

val binop_set_ikind : binop -> int32 -> unit
  (** set field ikind in binop *)

val make_name_list : 
  ?names:int32 list ->
  unit ->
  name_list
(** [make_name_list … ()] is a builder for type [name_list] *)

val copy_name_list : name_list -> name_list

val name_list_set_names : name_list -> int32 list -> unit
  (** set field names in name_list *)

val make_subtype : 
  ?t:subtype_t ->
  ?kind:int32 ->
  unit ->
  subtype
(** [make_subtype … ()] is a builder for type [subtype] *)

val copy_subtype : subtype -> subtype

val subtype_has_t : subtype -> bool
  (** presence of field "t" in [subtype] *)

val subtype_set_t : subtype -> subtype_t -> unit
  (** set field t in subtype *)

val subtype_has_kind : subtype -> bool
  (** presence of field "kind" in [subtype] *)

val subtype_set_kind : subtype -> int32 -> unit
  (** set field kind in subtype *)

val make_un_op : 
  ?op:int32 ->
  ?arg:exp ->
  ?typ:int32 ->
  unit ->
  un_op
(** [make_un_op … ()] is a builder for type [un_op] *)

val copy_un_op : un_op -> un_op

val un_op_has_op : un_op -> bool
  (** presence of field "op" in [un_op] *)

val un_op_set_op : un_op -> int32 -> unit
  (** set field op in un_op *)

val un_op_has_arg : un_op -> bool
  (** presence of field "arg" in [un_op] *)

val un_op_set_arg : un_op -> exp -> unit
  (** set field arg in un_op *)

val un_op_has_typ : un_op -> bool
  (** presence of field "typ" in [un_op] *)

val un_op_set_typ : un_op -> int32 -> unit
  (** set field typ in un_op *)

val make_bin_op : 
  ?op:binop ->
  ?lhs:exp ->
  ?rhs:exp ->
  unit ->
  bin_op
(** [make_bin_op … ()] is a builder for type [bin_op] *)

val copy_bin_op : bin_op -> bin_op

val bin_op_has_op : bin_op -> bool
  (** presence of field "op" in [bin_op] *)

val bin_op_set_op : bin_op -> binop -> unit
  (** set field op in bin_op *)

val bin_op_has_lhs : bin_op -> bool
  (** presence of field "lhs" in [bin_op] *)

val bin_op_set_lhs : bin_op -> exp -> unit
  (** set field lhs in bin_op *)

val bin_op_has_rhs : bin_op -> bool
  (** presence of field "rhs" in [bin_op] *)

val bin_op_set_rhs : bin_op -> exp -> unit
  (** set field rhs in bin_op *)

val make_closure : 
  ?name:int32 ->
  ?captured_vars:closure_capture list ->
  unit ->
  closure
(** [make_closure … ()] is a builder for type [closure] *)

val copy_closure : closure -> closure

val closure_has_name : closure -> bool
  (** presence of field "name" in [closure] *)

val closure_set_name : closure -> int32 -> unit
  (** set field name in closure *)

val closure_set_captured_vars : closure -> closure_capture list -> unit
  (** set field captured_vars in closure *)

val make_closure_capture : 
  ?exp:exp ->
  ?var:captured_var ->
  unit ->
  closure_capture
(** [make_closure_capture … ()] is a builder for type [closure_capture] *)

val copy_closure_capture : closure_capture -> closure_capture

val closure_capture_has_exp : closure_capture -> bool
  (** presence of field "exp" in [closure_capture] *)

val closure_capture_set_exp : closure_capture -> exp -> unit
  (** set field exp in closure_capture *)

val closure_capture_has_var : closure_capture -> bool
  (** presence of field "var" in [closure_capture] *)

val closure_capture_set_var : closure_capture -> captured_var -> unit
  (** set field var in closure_capture *)

val make_cast : 
  ?typ:int32 ->
  ?arg:exp ->
  unit ->
  cast
(** [make_cast … ()] is a builder for type [cast] *)

val copy_cast : cast -> cast

val cast_has_typ : cast -> bool
  (** presence of field "typ" in [cast] *)

val cast_set_typ : cast -> int32 -> unit
  (** set field typ in cast *)

val cast_has_arg : cast -> bool
  (** presence of field "arg" in [cast] *)

val cast_set_arg : cast -> exp -> unit
  (** set field arg in cast *)

val make_lfield : 
  ?obj:exp ->
  ?is_implicit:bool ->
  ?field:fieldname ->
  ?typ:int32 ->
  unit ->
  lfield
(** [make_lfield … ()] is a builder for type [lfield] *)

val copy_lfield : lfield -> lfield

val lfield_has_obj : lfield -> bool
  (** presence of field "obj" in [lfield] *)

val lfield_set_obj : lfield -> exp -> unit
  (** set field obj in lfield *)

val lfield_has_is_implicit : lfield -> bool
  (** presence of field "is_implicit" in [lfield] *)

val lfield_set_is_implicit : lfield -> bool -> unit
  (** set field is_implicit in lfield *)

val lfield_has_field : lfield -> bool
  (** presence of field "field" in [lfield] *)

val lfield_set_field : lfield -> fieldname -> unit
  (** set field field in lfield *)

val lfield_has_typ : lfield -> bool
  (** presence of field "typ" in [lfield] *)

val lfield_set_typ : lfield -> int32 -> unit
  (** set field typ in lfield *)

val make_lindex : 
  ?arr:exp ->
  ?index:exp ->
  unit ->
  lindex
(** [make_lindex … ()] is a builder for type [lindex] *)

val copy_lindex : lindex -> lindex

val lindex_has_arr : lindex -> bool
  (** presence of field "arr" in [lindex] *)

val lindex_set_arr : lindex -> exp -> unit
  (** set field arr in lindex *)

val lindex_has_index : lindex -> bool
  (** presence of field "index" in [lindex] *)

val lindex_set_index : lindex -> exp -> unit
  (** set field index in lindex *)

val make_sizeof : 
  ?typ:int32 ->
  ?nbytes:int64 ->
  ?dynamic_length:exp ->
  ?subtype:subtype ->
  ?nullable:bool ->
  unit ->
  sizeof
(** [make_sizeof … ()] is a builder for type [sizeof] *)

val copy_sizeof : sizeof -> sizeof

val sizeof_has_typ : sizeof -> bool
  (** presence of field "typ" in [sizeof] *)

val sizeof_set_typ : sizeof -> int32 -> unit
  (** set field typ in sizeof *)

val sizeof_has_nbytes : sizeof -> bool
  (** presence of field "nbytes" in [sizeof] *)

val sizeof_set_nbytes : sizeof -> int64 -> unit
  (** set field nbytes in sizeof *)

val sizeof_has_dynamic_length : sizeof -> bool
  (** presence of field "dynamic_length" in [sizeof] *)

val sizeof_set_dynamic_length : sizeof -> exp -> unit
  (** set field dynamic_length in sizeof *)

val sizeof_has_subtype : sizeof -> bool
  (** presence of field "subtype" in [sizeof] *)

val sizeof_set_subtype : sizeof -> subtype -> unit
  (** set field subtype in sizeof *)

val sizeof_has_nullable : sizeof -> bool
  (** presence of field "nullable" in [sizeof] *)

val sizeof_set_nullable : sizeof -> bool -> unit
  (** set field nullable in sizeof *)

val make_call_flags : 
  ?cf_assign_last_arg:bool ->
  ?cf_injected_destructor:bool ->
  ?cf_interface:bool ->
  ?cf_is_objc_block:bool ->
  ?cf_is_objc_getter_setter:bool ->
  ?cf_virtual:bool ->
  ?cf_return_null_checked:bool ->
  ?cf_caller_ret_annots:Capture_typ.annot_item ->
  unit ->
  call_flags
(** [make_call_flags … ()] is a builder for type [call_flags] *)

val copy_call_flags : call_flags -> call_flags

val call_flags_has_cf_assign_last_arg : call_flags -> bool
  (** presence of field "cf_assign_last_arg" in [call_flags] *)

val call_flags_set_cf_assign_last_arg : call_flags -> bool -> unit
  (** set field cf_assign_last_arg in call_flags *)

val call_flags_has_cf_injected_destructor : call_flags -> bool
  (** presence of field "cf_injected_destructor" in [call_flags] *)

val call_flags_set_cf_injected_destructor : call_flags -> bool -> unit
  (** set field cf_injected_destructor in call_flags *)

val call_flags_has_cf_interface : call_flags -> bool
  (** presence of field "cf_interface" in [call_flags] *)

val call_flags_set_cf_interface : call_flags -> bool -> unit
  (** set field cf_interface in call_flags *)

val call_flags_has_cf_is_objc_block : call_flags -> bool
  (** presence of field "cf_is_objc_block" in [call_flags] *)

val call_flags_set_cf_is_objc_block : call_flags -> bool -> unit
  (** set field cf_is_objc_block in call_flags *)

val call_flags_has_cf_is_objc_getter_setter : call_flags -> bool
  (** presence of field "cf_is_objc_getter_setter" in [call_flags] *)

val call_flags_set_cf_is_objc_getter_setter : call_flags -> bool -> unit
  (** set field cf_is_objc_getter_setter in call_flags *)

val call_flags_has_cf_virtual : call_flags -> bool
  (** presence of field "cf_virtual" in [call_flags] *)

val call_flags_set_cf_virtual : call_flags -> bool -> unit
  (** set field cf_virtual in call_flags *)

val call_flags_has_cf_return_null_checked : call_flags -> bool
  (** presence of field "cf_return_null_checked" in [call_flags] *)

val call_flags_set_cf_return_null_checked : call_flags -> bool -> unit
  (** set field cf_return_null_checked in call_flags *)

val call_flags_has_cf_caller_ret_annots : call_flags -> bool
  (** presence of field "cf_caller_ret_annots" in [call_flags] *)

val call_flags_set_cf_caller_ret_annots : call_flags -> Capture_typ.annot_item -> unit
  (** set field cf_caller_ret_annots in call_flags *)

val make_load : 
  ?id:ident ->
  ?addr:exp ->
  ?typ:int32 ->
  ?loc:Capture_typ.location ->
  unit ->
  load
(** [make_load … ()] is a builder for type [load] *)

val copy_load : load -> load

val load_has_id : load -> bool
  (** presence of field "id" in [load] *)

val load_set_id : load -> ident -> unit
  (** set field id in load *)

val load_has_addr : load -> bool
  (** presence of field "addr" in [load] *)

val load_set_addr : load -> exp -> unit
  (** set field addr in load *)

val load_has_typ : load -> bool
  (** presence of field "typ" in [load] *)

val load_set_typ : load -> int32 -> unit
  (** set field typ in load *)

val load_has_loc : load -> bool
  (** presence of field "loc" in [load] *)

val load_set_loc : load -> Capture_typ.location -> unit
  (** set field loc in load *)

val make_store : 
  ?lhs:exp ->
  ?typ:int32 ->
  ?rhs:exp ->
  ?loc:Capture_typ.location ->
  unit ->
  store
(** [make_store … ()] is a builder for type [store] *)

val copy_store : store -> store

val store_has_lhs : store -> bool
  (** presence of field "lhs" in [store] *)

val store_set_lhs : store -> exp -> unit
  (** set field lhs in store *)

val store_has_typ : store -> bool
  (** presence of field "typ" in [store] *)

val store_set_typ : store -> int32 -> unit
  (** set field typ in store *)

val store_has_rhs : store -> bool
  (** presence of field "rhs" in [store] *)

val store_set_rhs : store -> exp -> unit
  (** set field rhs in store *)

val store_has_loc : store -> bool
  (** presence of field "loc" in [store] *)

val store_set_loc : store -> Capture_typ.location -> unit
  (** set field loc in store *)

val make_prune : 
  ?cond:exp ->
  ?loc:Capture_typ.location ->
  ?is_then_branch:bool ->
  ?if_kind:int32 ->
  unit ->
  prune
(** [make_prune … ()] is a builder for type [prune] *)

val copy_prune : prune -> prune

val prune_has_cond : prune -> bool
  (** presence of field "cond" in [prune] *)

val prune_set_cond : prune -> exp -> unit
  (** set field cond in prune *)

val prune_has_loc : prune -> bool
  (** presence of field "loc" in [prune] *)

val prune_set_loc : prune -> Capture_typ.location -> unit
  (** set field loc in prune *)

val prune_has_is_then_branch : prune -> bool
  (** presence of field "is_then_branch" in [prune] *)

val prune_set_is_then_branch : prune -> bool -> unit
  (** set field is_then_branch in prune *)

val prune_has_if_kind : prune -> bool
  (** presence of field "if_kind" in [prune] *)

val prune_set_if_kind : prune -> int32 -> unit
  (** set field if_kind in prune *)

val make_call_arg : 
  ?exp:exp ->
  ?typ:int32 ->
  unit ->
  call_arg
(** [make_call_arg … ()] is a builder for type [call_arg] *)

val copy_call_arg : call_arg -> call_arg

val call_arg_has_exp : call_arg -> bool
  (** presence of field "exp" in [call_arg] *)

val call_arg_set_exp : call_arg -> exp -> unit
  (** set field exp in call_arg *)

val call_arg_has_typ : call_arg -> bool
  (** presence of field "typ" in [call_arg] *)

val call_arg_set_typ : call_arg -> int32 -> unit
  (** set field typ in call_arg *)

val make_call : 
  ?ret_id:ident ->
  ?ret_typ:int32 ->
  ?callee:exp ->
  ?args:call_arg list ->
  ?loc:Capture_typ.location ->
  ?flags:call_flags ->
  unit ->
  call
(** [make_call … ()] is a builder for type [call] *)

val copy_call : call -> call

val call_has_ret_id : call -> bool
  (** presence of field "ret_id" in [call] *)

val call_set_ret_id : call -> ident -> unit
  (** set field ret_id in call *)

val call_has_ret_typ : call -> bool
  (** presence of field "ret_typ" in [call] *)

val call_set_ret_typ : call -> int32 -> unit
  (** set field ret_typ in call *)

val call_has_callee : call -> bool
  (** presence of field "callee" in [call] *)

val call_set_callee : call -> exp -> unit
  (** set field callee in call *)

val call_set_args : call -> call_arg list -> unit
  (** set field args in call *)

val call_has_loc : call -> bool
  (** presence of field "loc" in [call] *)

val call_set_loc : call -> Capture_typ.location -> unit
  (** set field loc in call *)

val call_has_flags : call -> bool
  (** presence of field "flags" in [call] *)

val call_set_flags : call -> call_flags -> unit
  (** set field flags in call *)

val make_try_loc : 
  ?try_id:int64 ->
  ?loc:Capture_typ.location ->
  unit ->
  try_loc
(** [make_try_loc … ()] is a builder for type [try_loc] *)

val copy_try_loc : try_loc -> try_loc

val try_loc_has_try_id : try_loc -> bool
  (** presence of field "try_id" in [try_loc] *)

val try_loc_set_try_id : try_loc -> int64 -> unit
  (** set field try_id in try_loc *)

val try_loc_has_loc : try_loc -> bool
  (** presence of field "loc" in [try_loc] *)

val try_loc_set_loc : try_loc -> Capture_typ.location -> unit
  (** set field loc in try_loc *)

val make_exit_scope : 
  ?vars:var list ->
  ?loc:Capture_typ.location ->
  unit ->
  exit_scope
(** [make_exit_scope … ()] is a builder for type [exit_scope] *)

val copy_exit_scope : exit_scope -> exit_scope

val exit_scope_set_vars : exit_scope -> var list -> unit
  (** set field vars in exit_scope *)

val exit_scope_has_loc : exit_scope -> bool
  (** presence of field "loc" in [exit_scope] *)

val exit_scope_set_loc : exit_scope -> Capture_typ.location -> unit
  (** set field loc in exit_scope *)

val make_nullify : 
  ?pvar:pvar ->
  ?loc:Capture_typ.location ->
  unit ->
  nullify
(** [make_nullify … ()] is a builder for type [nullify] *)

val copy_nullify : nullify -> nullify

val nullify_has_pvar : nullify -> bool
  (** presence of field "pvar" in [nullify] *)

val nullify_set_pvar : nullify -> pvar -> unit
  (** set field pvar in nullify *)

val nullify_has_loc : nullify -> bool
  (** presence of field "loc" in [nullify] *)

val nullify_set_loc : nullify -> Capture_typ.location -> unit
  (** set field loc in nullify *)

val make_variable_lifetime_begins : 
  ?pvar:pvar ->
  ?typ:int32 ->
  ?loc:Capture_typ.location ->
  ?is_cpp_structured_binding:bool ->
  unit ->
  variable_lifetime_begins
(** [make_variable_lifetime_begins … ()] is a builder for type [variable_lifetime_begins] *)

val copy_variable_lifetime_begins : variable_lifetime_begins -> variable_lifetime_begins

val variable_lifetime_begins_has_pvar : variable_lifetime_begins -> bool
  (** presence of field "pvar" in [variable_lifetime_begins] *)

val variable_lifetime_begins_set_pvar : variable_lifetime_begins -> pvar -> unit
  (** set field pvar in variable_lifetime_begins *)

val variable_lifetime_begins_has_typ : variable_lifetime_begins -> bool
  (** presence of field "typ" in [variable_lifetime_begins] *)

val variable_lifetime_begins_set_typ : variable_lifetime_begins -> int32 -> unit
  (** set field typ in variable_lifetime_begins *)

val variable_lifetime_begins_has_loc : variable_lifetime_begins -> bool
  (** presence of field "loc" in [variable_lifetime_begins] *)

val variable_lifetime_begins_set_loc : variable_lifetime_begins -> Capture_typ.location -> unit
  (** set field loc in variable_lifetime_begins *)

val variable_lifetime_begins_has_is_cpp_structured_binding : variable_lifetime_begins -> bool
  (** presence of field "is_cpp_structured_binding" in [variable_lifetime_begins] *)

val variable_lifetime_begins_set_is_cpp_structured_binding : variable_lifetime_begins -> bool -> unit
  (** set field is_cpp_structured_binding in variable_lifetime_begins *)

val make_struct_field : 
  ?name:fieldname ->
  ?typ:int32 ->
  ?annot:Capture_typ.annot_item ->
  ?objc_property_attributes:int32 list ->
  unit ->
  struct_field
(** [make_struct_field … ()] is a builder for type [struct_field] *)

val copy_struct_field : struct_field -> struct_field

val struct_field_has_name : struct_field -> bool
  (** presence of field "name" in [struct_field] *)

val struct_field_set_name : struct_field -> fieldname -> unit
  (** set field name in struct_field *)

val struct_field_has_typ : struct_field -> bool
  (** presence of field "typ" in [struct_field] *)

val struct_field_set_typ : struct_field -> int32 -> unit
  (** set field typ in struct_field *)

val struct_field_has_annot : struct_field -> bool
  (** presence of field "annot" in [struct_field] *)

val struct_field_set_annot : struct_field -> Capture_typ.annot_item -> unit
  (** set field annot in struct_field *)

val struct_field_set_objc_property_attributes : struct_field -> int32 list -> unit
  (** set field objc_property_attributes in struct_field *)

val make_cpp_class_info : 
  ?is_trivially_copyable:bool ->
  unit ->
  cpp_class_info
(** [make_cpp_class_info … ()] is a builder for type [cpp_class_info] *)

val copy_cpp_class_info : cpp_class_info -> cpp_class_info

val cpp_class_info_has_is_trivially_copyable : cpp_class_info -> bool
  (** presence of field "is_trivially_copyable" in [cpp_class_info] *)

val cpp_class_info_set_is_trivially_copyable : cpp_class_info -> bool -> unit
  (** set field is_trivially_copyable in cpp_class_info *)

val make_java_class_info : 
  ?kind:int32 ->
  ?loc:Capture_typ.location ->
  unit ->
  java_class_info
(** [make_java_class_info … ()] is a builder for type [java_class_info] *)

val copy_java_class_info : java_class_info -> java_class_info

val java_class_info_has_kind : java_class_info -> bool
  (** presence of field "kind" in [java_class_info] *)

val java_class_info_set_kind : java_class_info -> int32 -> unit
  (** set field kind in java_class_info *)

val java_class_info_has_loc : java_class_info -> bool
  (** presence of field "loc" in [java_class_info] *)

val java_class_info_set_loc : java_class_info -> Capture_typ.location -> unit
  (** set field loc in java_class_info *)

val make_tenv_method : 
  ?name:int32 ->
  ?llvm_offset:int64 ->
  unit ->
  tenv_method
(** [make_tenv_method … ()] is a builder for type [tenv_method] *)

val copy_tenv_method : tenv_method -> tenv_method

val tenv_method_has_name : tenv_method -> bool
  (** presence of field "name" in [tenv_method] *)

val tenv_method_set_name : tenv_method -> int32 -> unit
  (** set field name in tenv_method *)

val tenv_method_has_llvm_offset : tenv_method -> bool
  (** presence of field "llvm_offset" in [tenv_method] *)

val tenv_method_set_llvm_offset : tenv_method -> int64 -> unit
  (** set field llvm_offset in tenv_method *)

val make_struct_def : 
  ?fields:struct_field list ->
  ?statics:struct_field list ->
  ?supers:int32 list ->
  ?objc_protocols:int32 list ->
  ?methods:tenv_method list ->
  ?exported_objc_methods:int32 list ->
  ?annots:Capture_typ.annot_item ->
  ?class_info:class_info ->
  ?dummy:bool ->
  ?source_file:int32 ->
  unit ->
  struct_def
(** [make_struct_def … ()] is a builder for type [struct_def] *)

val copy_struct_def : struct_def -> struct_def

val struct_def_set_fields : struct_def -> struct_field list -> unit
  (** set field fields in struct_def *)

val struct_def_set_statics : struct_def -> struct_field list -> unit
  (** set field statics in struct_def *)

val struct_def_set_supers : struct_def -> int32 list -> unit
  (** set field supers in struct_def *)

val struct_def_set_objc_protocols : struct_def -> int32 list -> unit
  (** set field objc_protocols in struct_def *)

val struct_def_set_methods : struct_def -> tenv_method list -> unit
  (** set field methods in struct_def *)

val struct_def_set_exported_objc_methods : struct_def -> int32 list -> unit
  (** set field exported_objc_methods in struct_def *)

val struct_def_has_annots : struct_def -> bool
  (** presence of field "annots" in [struct_def] *)

val struct_def_set_annots : struct_def -> Capture_typ.annot_item -> unit
  (** set field annots in struct_def *)

val struct_def_has_class_info : struct_def -> bool
  (** presence of field "class_info" in [struct_def] *)

val struct_def_set_class_info : struct_def -> class_info -> unit
  (** set field class_info in struct_def *)

val struct_def_has_dummy : struct_def -> bool
  (** presence of field "dummy" in [struct_def] *)

val struct_def_set_dummy : struct_def -> bool -> unit
  (** set field dummy in struct_def *)

val struct_def_has_source_file : struct_def -> bool
  (** presence of field "source_file" in [struct_def] *)

val struct_def_set_source_file : struct_def -> int32 -> unit
  (** set field source_file in struct_def *)


(** {2 Protobuf Encoding} *)

val encode_pb_ident_name : ident_name -> Pbrt.Encoder.t -> unit
(** [encode_pb_ident_name v encoder] encodes [v] with the given [encoder] *)

val encode_pb_ident : ident -> Pbrt.Encoder.t -> unit
(** [encode_pb_ident v encoder] encodes [v] with the given [encoder] *)

val encode_pb_abduced_retvar : abduced_retvar -> Pbrt.Encoder.t -> unit
(** [encode_pb_abduced_retvar v encoder] encodes [v] with the given [encoder] *)

val encode_pb_abduced_ref_param : abduced_ref_param -> Pbrt.Encoder.t -> unit
(** [encode_pb_abduced_ref_param v encoder] encodes [v] with the given [encoder] *)

val encode_pb_global_var : global_var -> Pbrt.Encoder.t -> unit
(** [encode_pb_global_var v encoder] encodes [v] with the given [encoder] *)

val encode_pb_pvar_kind : pvar_kind -> Pbrt.Encoder.t -> unit
(** [encode_pb_pvar_kind v encoder] encodes [v] with the given [encoder] *)

val encode_pb_pvar : pvar -> Pbrt.Encoder.t -> unit
(** [encode_pb_pvar v encoder] encodes [v] with the given [encoder] *)

val encode_pb_captured_data : captured_data -> Pbrt.Encoder.t -> unit
(** [encode_pb_captured_data v encoder] encodes [v] with the given [encoder] *)

val encode_pb_fieldname : fieldname -> Pbrt.Encoder.t -> unit
(** [encode_pb_fieldname v encoder] encodes [v] with the given [encoder] *)

val encode_pb_captured_info : captured_info -> Pbrt.Encoder.t -> unit
(** [encode_pb_captured_info v encoder] encodes [v] with the given [encoder] *)

val encode_pb_context_info : context_info -> Pbrt.Encoder.t -> unit
(** [encode_pb_context_info v encoder] encodes [v] with the given [encoder] *)

val encode_pb_captured_var : captured_var -> Pbrt.Encoder.t -> unit
(** [encode_pb_captured_var v encoder] encodes [v] with the given [encoder] *)

val encode_pb_const : const -> Pbrt.Encoder.t -> unit
(** [encode_pb_const v encoder] encodes [v] with the given [encoder] *)

val encode_pb_binop : binop -> Pbrt.Encoder.t -> unit
(** [encode_pb_binop v encoder] encodes [v] with the given [encoder] *)

val encode_pb_name_list : name_list -> Pbrt.Encoder.t -> unit
(** [encode_pb_name_list v encoder] encodes [v] with the given [encoder] *)

val encode_pb_subtype_t : subtype_t -> Pbrt.Encoder.t -> unit
(** [encode_pb_subtype_t v encoder] encodes [v] with the given [encoder] *)

val encode_pb_subtype : subtype -> Pbrt.Encoder.t -> unit
(** [encode_pb_subtype v encoder] encodes [v] with the given [encoder] *)

val encode_pb_exp : exp -> Pbrt.Encoder.t -> unit
(** [encode_pb_exp v encoder] encodes [v] with the given [encoder] *)

val encode_pb_un_op : un_op -> Pbrt.Encoder.t -> unit
(** [encode_pb_un_op v encoder] encodes [v] with the given [encoder] *)

val encode_pb_bin_op : bin_op -> Pbrt.Encoder.t -> unit
(** [encode_pb_bin_op v encoder] encodes [v] with the given [encoder] *)

val encode_pb_closure : closure -> Pbrt.Encoder.t -> unit
(** [encode_pb_closure v encoder] encodes [v] with the given [encoder] *)

val encode_pb_closure_capture : closure_capture -> Pbrt.Encoder.t -> unit
(** [encode_pb_closure_capture v encoder] encodes [v] with the given [encoder] *)

val encode_pb_cast : cast -> Pbrt.Encoder.t -> unit
(** [encode_pb_cast v encoder] encodes [v] with the given [encoder] *)

val encode_pb_lfield : lfield -> Pbrt.Encoder.t -> unit
(** [encode_pb_lfield v encoder] encodes [v] with the given [encoder] *)

val encode_pb_lindex : lindex -> Pbrt.Encoder.t -> unit
(** [encode_pb_lindex v encoder] encodes [v] with the given [encoder] *)

val encode_pb_sizeof : sizeof -> Pbrt.Encoder.t -> unit
(** [encode_pb_sizeof v encoder] encodes [v] with the given [encoder] *)

val encode_pb_call_flags : call_flags -> Pbrt.Encoder.t -> unit
(** [encode_pb_call_flags v encoder] encodes [v] with the given [encoder] *)

val encode_pb_var : var -> Pbrt.Encoder.t -> unit
(** [encode_pb_var v encoder] encodes [v] with the given [encoder] *)

val encode_pb_load : load -> Pbrt.Encoder.t -> unit
(** [encode_pb_load v encoder] encodes [v] with the given [encoder] *)

val encode_pb_store : store -> Pbrt.Encoder.t -> unit
(** [encode_pb_store v encoder] encodes [v] with the given [encoder] *)

val encode_pb_prune : prune -> Pbrt.Encoder.t -> unit
(** [encode_pb_prune v encoder] encodes [v] with the given [encoder] *)

val encode_pb_call_arg : call_arg -> Pbrt.Encoder.t -> unit
(** [encode_pb_call_arg v encoder] encodes [v] with the given [encoder] *)

val encode_pb_call : call -> Pbrt.Encoder.t -> unit
(** [encode_pb_call v encoder] encodes [v] with the given [encoder] *)

val encode_pb_try_loc : try_loc -> Pbrt.Encoder.t -> unit
(** [encode_pb_try_loc v encoder] encodes [v] with the given [encoder] *)

val encode_pb_exit_scope : exit_scope -> Pbrt.Encoder.t -> unit
(** [encode_pb_exit_scope v encoder] encodes [v] with the given [encoder] *)

val encode_pb_nullify : nullify -> Pbrt.Encoder.t -> unit
(** [encode_pb_nullify v encoder] encodes [v] with the given [encoder] *)

val encode_pb_variable_lifetime_begins : variable_lifetime_begins -> Pbrt.Encoder.t -> unit
(** [encode_pb_variable_lifetime_begins v encoder] encodes [v] with the given [encoder] *)

val encode_pb_metadata : metadata -> Pbrt.Encoder.t -> unit
(** [encode_pb_metadata v encoder] encodes [v] with the given [encoder] *)

val encode_pb_instr : instr -> Pbrt.Encoder.t -> unit
(** [encode_pb_instr v encoder] encodes [v] with the given [encoder] *)

val encode_pb_struct_field : struct_field -> Pbrt.Encoder.t -> unit
(** [encode_pb_struct_field v encoder] encodes [v] with the given [encoder] *)

val encode_pb_cpp_class_info : cpp_class_info -> Pbrt.Encoder.t -> unit
(** [encode_pb_cpp_class_info v encoder] encodes [v] with the given [encoder] *)

val encode_pb_java_class_info : java_class_info -> Pbrt.Encoder.t -> unit
(** [encode_pb_java_class_info v encoder] encodes [v] with the given [encoder] *)

val encode_pb_class_info : class_info -> Pbrt.Encoder.t -> unit
(** [encode_pb_class_info v encoder] encodes [v] with the given [encoder] *)

val encode_pb_tenv_method : tenv_method -> Pbrt.Encoder.t -> unit
(** [encode_pb_tenv_method v encoder] encodes [v] with the given [encoder] *)

val encode_pb_struct_def : struct_def -> Pbrt.Encoder.t -> unit
(** [encode_pb_struct_def v encoder] encodes [v] with the given [encoder] *)


(** {2 Protobuf Decoding} *)


(** Code for capture_row.proto *)

(* generated from "capture_row.proto", do not edit *)



(** {2 Types} *)

type tables = private {
  mutable types : Capture_typ.typ list;
  mutable names : Capture_typ.typ_name list;
  mutable procnames : Capture_procname.procname list;
  mutable files : string list;
}

type formal = private {
  mutable _presence: Pbrt.Bitfield.t; (** presence for 1 fields *)
  mutable name : Capture_typ.mangled option;
  mutable typ : int32;
  mutable annot : Capture_typ.annot_item option;
}

type var_data = private {
  mutable _presence: Pbrt.Bitfield.t; (** presence for 6 fields *)
  mutable name : Capture_typ.mangled option;
  mutable typ : int32;
  mutable modify_in_block : bool;
  mutable tmp_id : Capture_sil.ident option;
  mutable is_constexpr : bool;
  mutable is_declared_unused : bool;
  mutable is_structured_binding : bool;
  mutable has_cleanup_attribute : bool;
}

type block_as_arg = private {
  mutable _presence: Pbrt.Bitfield.t; (** presence for 3 fields *)
  mutable passed_to : int32;
  mutable passed_as_noescape_block : bool;
  mutable in_outer_block : bool;
}

type objc_accessor =
  | Objc_getter of Capture_sil.struct_field
  | Objc_setter of Capture_sil.struct_field

type sentinel_attr = private {
  mutable _presence: Pbrt.Bitfield.t; (** presence for 2 fields *)
  mutable first : int64;
  mutable second : int64;
}

type proc_attributes = private {
  mutable _presence: Pbrt.Bitfield.t; (** presence for 31 fields *)
  mutable access : int32;
  mutable captured : Capture_sil.captured_var list;
  mutable changed : bool;
  mutable exceptions : string list;
  mutable formals : formal list;
  mutable const_formals : int64 list;
  mutable reference_formals : int64 list;
  mutable is_abstract : bool;
  mutable is_bridge_method : bool;
  mutable is_cpp_const_member_fun : bool;
  mutable is_cpp_copy_assignment : bool;
  mutable is_cpp_copy_ctor : bool;
  mutable is_cpp_move_ctor : bool;
  mutable is_static_ctor : bool;
  mutable is_cpp_deleted : bool;
  mutable is_cpp_implicit : bool;
  mutable is_defined : bool;
  mutable is_java_synchronized_method : bool;
  mutable is_csharp_synchronized_method : bool;
  mutable is_async : bool;
  mutable is_closure_wrapper : bool;
  mutable swift_captures_self_weakly : bool;
  mutable is_hack_wrapper : bool;
  mutable block_as_arg_attributes : block_as_arg option;
  mutable is_no_return : bool;
  mutable is_objc_arc_on : bool;
  mutable is_specialized : bool;
  mutable is_synthetic_method : bool;
  mutable is_clang_variadic : bool;
  mutable hack_variadic_position : int64;
  mutable python_args : string list;
  mutable sentinel_attr : sentinel_attr option;
  mutable clang_method_kind : int32;
  mutable loc : Capture_typ.location option;
  mutable loc_instantiated : Capture_typ.location option;
  mutable translation_unit : int32;
  mutable locals : var_data list;
  mutable objc_accessor : objc_accessor option;
  mutable proc_name : int32;
  mutable ret_type : int32;
  mutable ret_annots : Capture_typ.annot_item option;
  mutable has_added_return_param : bool;
  mutable is_ret_type_pod : bool;
  mutable is_ret_constexpr : bool;
}

type stmt_node_kind = private {
  mutable _presence: Pbrt.Bitfield.t; (** presence for 2 fields *)
  mutable kind : string;
  mutable arg : string;
}

type prune_node_kind = private {
  mutable _presence: Pbrt.Bitfield.t; (** presence for 3 fields *)
  mutable branch : bool;
  mutable if_kind : int32;
  mutable kind : int32;
}

type node_kind =
  | Start_node of bool
  | Exit_node of bool
  | Stmt_node of stmt_node_kind
  | Join_node of bool
  | Prune_node of prune_node_kind
  | Skip_node of string

type node = private {
  mutable _presence: Pbrt.Bitfield.t; (** presence for 5 fields *)
  mutable id : int64;
  mutable dist_exit : int64;
  mutable wto_index : int64;
  mutable exn : int64 list;
  mutable instrs : Capture_sil.instr list;
  mutable kind : node_kind option;
  mutable loc : Capture_typ.location option;
  mutable preds : int64 list;
  mutable pname : int32;
  mutable succs : int64 list;
  mutable code_block_exit : int64;
}

type procdesc = private {
  mutable _presence: Pbrt.Bitfield.t; (** presence for 3 fields *)
  mutable attributes : proc_attributes option;
  mutable nodes : node list;
  mutable nodes_num : int64;
  mutable start_node : int64;
  mutable exit_node : int64;
  mutable start_node_detached : node option;
  mutable exit_node_detached : node option;
}

type proc_attributes_row = private {
  mutable _presence: Pbrt.Bitfield.t; (** presence for 1 fields *)
  mutable schema_minor : int32;
  mutable tables : tables option;
  mutable attributes : proc_attributes option;
}

type cfg_row = private {
  mutable _presence: Pbrt.Bitfield.t; (** presence for 1 fields *)
  mutable schema_minor : int32;
  mutable tables : tables option;
  mutable procdesc : procdesc option;
}

type procname_list_row = private {
  mutable _presence: Pbrt.Bitfield.t; (** presence for 1 fields *)
  mutable schema_minor : int32;
  mutable tables : tables option;
  mutable procnames : int32 list;
}

type tenv_entry = private {
  mutable _presence: Pbrt.Bitfield.t; (** presence for 1 fields *)
  mutable name : int32;
  mutable def : Capture_sil.struct_def option;
}

type tenv_row = private {
  mutable _presence: Pbrt.Bitfield.t; (** presence for 1 fields *)
  mutable schema_minor : int32;
  mutable tables : tables option;
  mutable entries : tenv_entry list;
}

type integer_widths_row = private {
  mutable _presence: Pbrt.Bitfield.t; (** presence for 6 fields *)
  mutable schema_minor : int32;
  mutable char_width : int64;
  mutable short_width : int64;
  mutable int_width : int64;
  mutable long_width : int64;
  mutable longlong_width : int64;
}


(** {2 Basic values} *)

val default_tables : unit -> tables 
(** [default_tables ()] is a new empty value for type [tables] *)

val default_formal : unit -> formal 
(** [default_formal ()] is a new empty value for type [formal] *)

val default_var_data : unit -> var_data 
(** [default_var_data ()] is a new empty value for type [var_data] *)

val default_block_as_arg : unit -> block_as_arg 
(** [default_block_as_arg ()] is a new empty value for type [block_as_arg] *)

val default_objc_accessor : unit -> objc_accessor
(** [default_objc_accessor ()] is a new empty value for type [objc_accessor] *)

val default_sentinel_attr : unit -> sentinel_attr 
(** [default_sentinel_attr ()] is a new empty value for type [sentinel_attr] *)

val default_proc_attributes : unit -> proc_attributes 
(** [default_proc_attributes ()] is a new empty value for type [proc_attributes] *)

val default_stmt_node_kind : unit -> stmt_node_kind 
(** [default_stmt_node_kind ()] is a new empty value for type [stmt_node_kind] *)

val default_prune_node_kind : unit -> prune_node_kind 
(** [default_prune_node_kind ()] is a new empty value for type [prune_node_kind] *)

val default_node_kind : unit -> node_kind
(** [default_node_kind ()] is a new empty value for type [node_kind] *)

val default_node : unit -> node 
(** [default_node ()] is a new empty value for type [node] *)

val default_procdesc : unit -> procdesc 
(** [default_procdesc ()] is a new empty value for type [procdesc] *)

val default_proc_attributes_row : unit -> proc_attributes_row 
(** [default_proc_attributes_row ()] is a new empty value for type [proc_attributes_row] *)

val default_cfg_row : unit -> cfg_row 
(** [default_cfg_row ()] is a new empty value for type [cfg_row] *)

val default_procname_list_row : unit -> procname_list_row 
(** [default_procname_list_row ()] is a new empty value for type [procname_list_row] *)

val default_tenv_entry : unit -> tenv_entry 
(** [default_tenv_entry ()] is a new empty value for type [tenv_entry] *)

val default_tenv_row : unit -> tenv_row 
(** [default_tenv_row ()] is a new empty value for type [tenv_row] *)

val default_integer_widths_row : unit -> integer_widths_row 
(** [default_integer_widths_row ()] is a new empty value for type [integer_widths_row] *)


(** {2 Make functions} *)

val make_tables : 
  ?types:Capture_typ.typ list ->
  ?names:Capture_typ.typ_name list ->
  ?procnames:Capture_procname.procname list ->
  ?files:string list ->
  unit ->
  tables
(** [make_tables … ()] is a builder for type [tables] *)

val copy_tables : tables -> tables

val tables_set_types : tables -> Capture_typ.typ list -> unit
  (** set field types in tables *)

val tables_set_names : tables -> Capture_typ.typ_name list -> unit
  (** set field names in tables *)

val tables_set_procnames : tables -> Capture_procname.procname list -> unit
  (** set field procnames in tables *)

val tables_set_files : tables -> string list -> unit
  (** set field files in tables *)

val make_formal : 
  ?name:Capture_typ.mangled ->
  ?typ:int32 ->
  ?annot:Capture_typ.annot_item ->
  unit ->
  formal
(** [make_formal … ()] is a builder for type [formal] *)

val copy_formal : formal -> formal

val formal_has_name : formal -> bool
  (** presence of field "name" in [formal] *)

val formal_set_name : formal -> Capture_typ.mangled -> unit
  (** set field name in formal *)

val formal_has_typ : formal -> bool
  (** presence of field "typ" in [formal] *)

val formal_set_typ : formal -> int32 -> unit
  (** set field typ in formal *)

val formal_has_annot : formal -> bool
  (** presence of field "annot" in [formal] *)

val formal_set_annot : formal -> Capture_typ.annot_item -> unit
  (** set field annot in formal *)

val make_var_data : 
  ?name:Capture_typ.mangled ->
  ?typ:int32 ->
  ?modify_in_block:bool ->
  ?tmp_id:Capture_sil.ident ->
  ?is_constexpr:bool ->
  ?is_declared_unused:bool ->
  ?is_structured_binding:bool ->
  ?has_cleanup_attribute:bool ->
  unit ->
  var_data
(** [make_var_data … ()] is a builder for type [var_data] *)

val copy_var_data : var_data -> var_data

val var_data_has_name : var_data -> bool
  (** presence of field "name" in [var_data] *)

val var_data_set_name : var_data -> Capture_typ.mangled -> unit
  (** set field name in var_data *)

val var_data_has_typ : var_data -> bool
  (** presence of field "typ" in [var_data] *)

val var_data_set_typ : var_data -> int32 -> unit
  (** set field typ in var_data *)

val var_data_has_modify_in_block : var_data -> bool
  (** presence of field "modify_in_block" in [var_data] *)

val var_data_set_modify_in_block : var_data -> bool -> unit
  (** set field modify_in_block in var_data *)

val var_data_has_tmp_id : var_data -> bool
  (** presence of field "tmp_id" in [var_data] *)

val var_data_set_tmp_id : var_data -> Capture_sil.ident -> unit
  (** set field tmp_id in var_data *)

val var_data_has_is_constexpr : var_data -> bool
  (** presence of field "is_constexpr" in [var_data] *)

val var_data_set_is_constexpr : var_data -> bool -> unit
  (** set field is_constexpr in var_data *)

val var_data_has_is_declared_unused : var_data -> bool
  (** presence of field "is_declared_unused" in [var_data] *)

val var_data_set_is_declared_unused : var_data -> bool -> unit
  (** set field is_declared_unused in var_data *)

val var_data_has_is_structured_binding : var_data -> bool
  (** presence of field "is_structured_binding" in [var_data] *)

val var_data_set_is_structured_binding : var_data -> bool -> unit
  (** set field is_structured_binding in var_data *)

val var_data_has_has_cleanup_attribute : var_data -> bool
  (** presence of field "has_cleanup_attribute" in [var_data] *)

val var_data_set_has_cleanup_attribute : var_data -> bool -> unit
  (** set field has_cleanup_attribute in var_data *)

val make_block_as_arg : 
  ?passed_to:int32 ->
  ?passed_as_noescape_block:bool ->
  ?in_outer_block:bool ->
  unit ->
  block_as_arg
(** [make_block_as_arg … ()] is a builder for type [block_as_arg] *)

val copy_block_as_arg : block_as_arg -> block_as_arg

val block_as_arg_has_passed_to : block_as_arg -> bool
  (** presence of field "passed_to" in [block_as_arg] *)

val block_as_arg_set_passed_to : block_as_arg -> int32 -> unit
  (** set field passed_to in block_as_arg *)

val block_as_arg_has_passed_as_noescape_block : block_as_arg -> bool
  (** presence of field "passed_as_noescape_block" in [block_as_arg] *)

val block_as_arg_set_passed_as_noescape_block : block_as_arg -> bool -> unit
  (** set field passed_as_noescape_block in block_as_arg *)

val block_as_arg_has_in_outer_block : block_as_arg -> bool
  (** presence of field "in_outer_block" in [block_as_arg] *)

val block_as_arg_set_in_outer_block : block_as_arg -> bool -> unit
  (** set field in_outer_block in block_as_arg *)

val make_sentinel_attr : 
  ?first:int64 ->
  ?second:int64 ->
  unit ->
  sentinel_attr
(** [make_sentinel_attr … ()] is a builder for type [sentinel_attr] *)

val copy_sentinel_attr : sentinel_attr -> sentinel_attr

val sentinel_attr_has_first : sentinel_attr -> bool
  (** presence of field "first" in [sentinel_attr] *)

val sentinel_attr_set_first : sentinel_attr -> int64 -> unit
  (** set field first in sentinel_attr *)

val sentinel_attr_has_second : sentinel_attr -> bool
  (** presence of field "second" in [sentinel_attr] *)

val sentinel_attr_set_second : sentinel_attr -> int64 -> unit
  (** set field second in sentinel_attr *)

val make_proc_attributes : 
  ?access:int32 ->
  ?captured:Capture_sil.captured_var list ->
  ?changed:bool ->
  ?exceptions:string list ->
  ?formals:formal list ->
  ?const_formals:int64 list ->
  ?reference_formals:int64 list ->
  ?is_abstract:bool ->
  ?is_bridge_method:bool ->
  ?is_cpp_const_member_fun:bool ->
  ?is_cpp_copy_assignment:bool ->
  ?is_cpp_copy_ctor:bool ->
  ?is_cpp_move_ctor:bool ->
  ?is_static_ctor:bool ->
  ?is_cpp_deleted:bool ->
  ?is_cpp_implicit:bool ->
  ?is_defined:bool ->
  ?is_java_synchronized_method:bool ->
  ?is_csharp_synchronized_method:bool ->
  ?is_async:bool ->
  ?is_closure_wrapper:bool ->
  ?swift_captures_self_weakly:bool ->
  ?is_hack_wrapper:bool ->
  ?block_as_arg_attributes:block_as_arg ->
  ?is_no_return:bool ->
  ?is_objc_arc_on:bool ->
  ?is_specialized:bool ->
  ?is_synthetic_method:bool ->
  ?is_clang_variadic:bool ->
  ?hack_variadic_position:int64 ->
  ?python_args:string list ->
  ?sentinel_attr:sentinel_attr ->
  ?clang_method_kind:int32 ->
  ?loc:Capture_typ.location ->
  ?loc_instantiated:Capture_typ.location ->
  ?translation_unit:int32 ->
  ?locals:var_data list ->
  ?objc_accessor:objc_accessor ->
  ?proc_name:int32 ->
  ?ret_type:int32 ->
  ?ret_annots:Capture_typ.annot_item ->
  ?has_added_return_param:bool ->
  ?is_ret_type_pod:bool ->
  ?is_ret_constexpr:bool ->
  unit ->
  proc_attributes
(** [make_proc_attributes … ()] is a builder for type [proc_attributes] *)

val copy_proc_attributes : proc_attributes -> proc_attributes

val proc_attributes_has_access : proc_attributes -> bool
  (** presence of field "access" in [proc_attributes] *)

val proc_attributes_set_access : proc_attributes -> int32 -> unit
  (** set field access in proc_attributes *)

val proc_attributes_set_captured : proc_attributes -> Capture_sil.captured_var list -> unit
  (** set field captured in proc_attributes *)

val proc_attributes_has_changed : proc_attributes -> bool
  (** presence of field "changed" in [proc_attributes] *)

val proc_attributes_set_changed : proc_attributes -> bool -> unit
  (** set field changed in proc_attributes *)

val proc_attributes_set_exceptions : proc_attributes -> string list -> unit
  (** set field exceptions in proc_attributes *)

val proc_attributes_set_formals : proc_attributes -> formal list -> unit
  (** set field formals in proc_attributes *)

val proc_attributes_set_const_formals : proc_attributes -> int64 list -> unit
  (** set field const_formals in proc_attributes *)

val proc_attributes_set_reference_formals : proc_attributes -> int64 list -> unit
  (** set field reference_formals in proc_attributes *)

val proc_attributes_has_is_abstract : proc_attributes -> bool
  (** presence of field "is_abstract" in [proc_attributes] *)

val proc_attributes_set_is_abstract : proc_attributes -> bool -> unit
  (** set field is_abstract in proc_attributes *)

val proc_attributes_has_is_bridge_method : proc_attributes -> bool
  (** presence of field "is_bridge_method" in [proc_attributes] *)

val proc_attributes_set_is_bridge_method : proc_attributes -> bool -> unit
  (** set field is_bridge_method in proc_attributes *)

val proc_attributes_has_is_cpp_const_member_fun : proc_attributes -> bool
  (** presence of field "is_cpp_const_member_fun" in [proc_attributes] *)

val proc_attributes_set_is_cpp_const_member_fun : proc_attributes -> bool -> unit
  (** set field is_cpp_const_member_fun in proc_attributes *)

val proc_attributes_has_is_cpp_copy_assignment : proc_attributes -> bool
  (** presence of field "is_cpp_copy_assignment" in [proc_attributes] *)

val proc_attributes_set_is_cpp_copy_assignment : proc_attributes -> bool -> unit
  (** set field is_cpp_copy_assignment in proc_attributes *)

val proc_attributes_has_is_cpp_copy_ctor : proc_attributes -> bool
  (** presence of field "is_cpp_copy_ctor" in [proc_attributes] *)

val proc_attributes_set_is_cpp_copy_ctor : proc_attributes -> bool -> unit
  (** set field is_cpp_copy_ctor in proc_attributes *)

val proc_attributes_has_is_cpp_move_ctor : proc_attributes -> bool
  (** presence of field "is_cpp_move_ctor" in [proc_attributes] *)

val proc_attributes_set_is_cpp_move_ctor : proc_attributes -> bool -> unit
  (** set field is_cpp_move_ctor in proc_attributes *)

val proc_attributes_has_is_static_ctor : proc_attributes -> bool
  (** presence of field "is_static_ctor" in [proc_attributes] *)

val proc_attributes_set_is_static_ctor : proc_attributes -> bool -> unit
  (** set field is_static_ctor in proc_attributes *)

val proc_attributes_has_is_cpp_deleted : proc_attributes -> bool
  (** presence of field "is_cpp_deleted" in [proc_attributes] *)

val proc_attributes_set_is_cpp_deleted : proc_attributes -> bool -> unit
  (** set field is_cpp_deleted in proc_attributes *)

val proc_attributes_has_is_cpp_implicit : proc_attributes -> bool
  (** presence of field "is_cpp_implicit" in [proc_attributes] *)

val proc_attributes_set_is_cpp_implicit : proc_attributes -> bool -> unit
  (** set field is_cpp_implicit in proc_attributes *)

val proc_attributes_has_is_defined : proc_attributes -> bool
  (** presence of field "is_defined" in [proc_attributes] *)

val proc_attributes_set_is_defined : proc_attributes -> bool -> unit
  (** set field is_defined in proc_attributes *)

val proc_attributes_has_is_java_synchronized_method : proc_attributes -> bool
  (** presence of field "is_java_synchronized_method" in [proc_attributes] *)

val proc_attributes_set_is_java_synchronized_method : proc_attributes -> bool -> unit
  (** set field is_java_synchronized_method in proc_attributes *)

val proc_attributes_has_is_csharp_synchronized_method : proc_attributes -> bool
  (** presence of field "is_csharp_synchronized_method" in [proc_attributes] *)

val proc_attributes_set_is_csharp_synchronized_method : proc_attributes -> bool -> unit
  (** set field is_csharp_synchronized_method in proc_attributes *)

val proc_attributes_has_is_async : proc_attributes -> bool
  (** presence of field "is_async" in [proc_attributes] *)

val proc_attributes_set_is_async : proc_attributes -> bool -> unit
  (** set field is_async in proc_attributes *)

val proc_attributes_has_is_closure_wrapper : proc_attributes -> bool
  (** presence of field "is_closure_wrapper" in [proc_attributes] *)

val proc_attributes_set_is_closure_wrapper : proc_attributes -> bool -> unit
  (** set field is_closure_wrapper in proc_attributes *)

val proc_attributes_has_swift_captures_self_weakly : proc_attributes -> bool
  (** presence of field "swift_captures_self_weakly" in [proc_attributes] *)

val proc_attributes_set_swift_captures_self_weakly : proc_attributes -> bool -> unit
  (** set field swift_captures_self_weakly in proc_attributes *)

val proc_attributes_has_is_hack_wrapper : proc_attributes -> bool
  (** presence of field "is_hack_wrapper" in [proc_attributes] *)

val proc_attributes_set_is_hack_wrapper : proc_attributes -> bool -> unit
  (** set field is_hack_wrapper in proc_attributes *)

val proc_attributes_has_block_as_arg_attributes : proc_attributes -> bool
  (** presence of field "block_as_arg_attributes" in [proc_attributes] *)

val proc_attributes_set_block_as_arg_attributes : proc_attributes -> block_as_arg -> unit
  (** set field block_as_arg_attributes in proc_attributes *)

val proc_attributes_has_is_no_return : proc_attributes -> bool
  (** presence of field "is_no_return" in [proc_attributes] *)

val proc_attributes_set_is_no_return : proc_attributes -> bool -> unit
  (** set field is_no_return in proc_attributes *)

val proc_attributes_has_is_objc_arc_on : proc_attributes -> bool
  (** presence of field "is_objc_arc_on" in [proc_attributes] *)

val proc_attributes_set_is_objc_arc_on : proc_attributes -> bool -> unit
  (** set field is_objc_arc_on in proc_attributes *)

val proc_attributes_has_is_specialized : proc_attributes -> bool
  (** presence of field "is_specialized" in [proc_attributes] *)

val proc_attributes_set_is_specialized : proc_attributes -> bool -> unit
  (** set field is_specialized in proc_attributes *)

val proc_attributes_has_is_synthetic_method : proc_attributes -> bool
  (** presence of field "is_synthetic_method" in [proc_attributes] *)

val proc_attributes_set_is_synthetic_method : proc_attributes -> bool -> unit
  (** set field is_synthetic_method in proc_attributes *)

val proc_attributes_has_is_clang_variadic : proc_attributes -> bool
  (** presence of field "is_clang_variadic" in [proc_attributes] *)

val proc_attributes_set_is_clang_variadic : proc_attributes -> bool -> unit
  (** set field is_clang_variadic in proc_attributes *)

val proc_attributes_has_hack_variadic_position : proc_attributes -> bool
  (** presence of field "hack_variadic_position" in [proc_attributes] *)

val proc_attributes_set_hack_variadic_position : proc_attributes -> int64 -> unit
  (** set field hack_variadic_position in proc_attributes *)

val proc_attributes_set_python_args : proc_attributes -> string list -> unit
  (** set field python_args in proc_attributes *)

val proc_attributes_has_sentinel_attr : proc_attributes -> bool
  (** presence of field "sentinel_attr" in [proc_attributes] *)

val proc_attributes_set_sentinel_attr : proc_attributes -> sentinel_attr -> unit
  (** set field sentinel_attr in proc_attributes *)

val proc_attributes_has_clang_method_kind : proc_attributes -> bool
  (** presence of field "clang_method_kind" in [proc_attributes] *)

val proc_attributes_set_clang_method_kind : proc_attributes -> int32 -> unit
  (** set field clang_method_kind in proc_attributes *)

val proc_attributes_has_loc : proc_attributes -> bool
  (** presence of field "loc" in [proc_attributes] *)

val proc_attributes_set_loc : proc_attributes -> Capture_typ.location -> unit
  (** set field loc in proc_attributes *)

val proc_attributes_has_loc_instantiated : proc_attributes -> bool
  (** presence of field "loc_instantiated" in [proc_attributes] *)

val proc_attributes_set_loc_instantiated : proc_attributes -> Capture_typ.location -> unit
  (** set field loc_instantiated in proc_attributes *)

val proc_attributes_has_translation_unit : proc_attributes -> bool
  (** presence of field "translation_unit" in [proc_attributes] *)

val proc_attributes_set_translation_unit : proc_attributes -> int32 -> unit
  (** set field translation_unit in proc_attributes *)

val proc_attributes_set_locals : proc_attributes -> var_data list -> unit
  (** set field locals in proc_attributes *)

val proc_attributes_has_objc_accessor : proc_attributes -> bool
  (** presence of field "objc_accessor" in [proc_attributes] *)

val proc_attributes_set_objc_accessor : proc_attributes -> objc_accessor -> unit
  (** set field objc_accessor in proc_attributes *)

val proc_attributes_has_proc_name : proc_attributes -> bool
  (** presence of field "proc_name" in [proc_attributes] *)

val proc_attributes_set_proc_name : proc_attributes -> int32 -> unit
  (** set field proc_name in proc_attributes *)

val proc_attributes_has_ret_type : proc_attributes -> bool
  (** presence of field "ret_type" in [proc_attributes] *)

val proc_attributes_set_ret_type : proc_attributes -> int32 -> unit
  (** set field ret_type in proc_attributes *)

val proc_attributes_has_ret_annots : proc_attributes -> bool
  (** presence of field "ret_annots" in [proc_attributes] *)

val proc_attributes_set_ret_annots : proc_attributes -> Capture_typ.annot_item -> unit
  (** set field ret_annots in proc_attributes *)

val proc_attributes_has_has_added_return_param : proc_attributes -> bool
  (** presence of field "has_added_return_param" in [proc_attributes] *)

val proc_attributes_set_has_added_return_param : proc_attributes -> bool -> unit
  (** set field has_added_return_param in proc_attributes *)

val proc_attributes_has_is_ret_type_pod : proc_attributes -> bool
  (** presence of field "is_ret_type_pod" in [proc_attributes] *)

val proc_attributes_set_is_ret_type_pod : proc_attributes -> bool -> unit
  (** set field is_ret_type_pod in proc_attributes *)

val proc_attributes_has_is_ret_constexpr : proc_attributes -> bool
  (** presence of field "is_ret_constexpr" in [proc_attributes] *)

val proc_attributes_set_is_ret_constexpr : proc_attributes -> bool -> unit
  (** set field is_ret_constexpr in proc_attributes *)

val make_stmt_node_kind : 
  ?kind:string ->
  ?arg:string ->
  unit ->
  stmt_node_kind
(** [make_stmt_node_kind … ()] is a builder for type [stmt_node_kind] *)

val copy_stmt_node_kind : stmt_node_kind -> stmt_node_kind

val stmt_node_kind_has_kind : stmt_node_kind -> bool
  (** presence of field "kind" in [stmt_node_kind] *)

val stmt_node_kind_set_kind : stmt_node_kind -> string -> unit
  (** set field kind in stmt_node_kind *)

val stmt_node_kind_has_arg : stmt_node_kind -> bool
  (** presence of field "arg" in [stmt_node_kind] *)

val stmt_node_kind_set_arg : stmt_node_kind -> string -> unit
  (** set field arg in stmt_node_kind *)

val make_prune_node_kind : 
  ?branch:bool ->
  ?if_kind:int32 ->
  ?kind:int32 ->
  unit ->
  prune_node_kind
(** [make_prune_node_kind … ()] is a builder for type [prune_node_kind] *)

val copy_prune_node_kind : prune_node_kind -> prune_node_kind

val prune_node_kind_has_branch : prune_node_kind -> bool
  (** presence of field "branch" in [prune_node_kind] *)

val prune_node_kind_set_branch : prune_node_kind -> bool -> unit
  (** set field branch in prune_node_kind *)

val prune_node_kind_has_if_kind : prune_node_kind -> bool
  (** presence of field "if_kind" in [prune_node_kind] *)

val prune_node_kind_set_if_kind : prune_node_kind -> int32 -> unit
  (** set field if_kind in prune_node_kind *)

val prune_node_kind_has_kind : prune_node_kind -> bool
  (** presence of field "kind" in [prune_node_kind] *)

val prune_node_kind_set_kind : prune_node_kind -> int32 -> unit
  (** set field kind in prune_node_kind *)

val make_node : 
  ?id:int64 ->
  ?dist_exit:int64 ->
  ?wto_index:int64 ->
  ?exn:int64 list ->
  ?instrs:Capture_sil.instr list ->
  ?kind:node_kind ->
  ?loc:Capture_typ.location ->
  ?preds:int64 list ->
  ?pname:int32 ->
  ?succs:int64 list ->
  ?code_block_exit:int64 ->
  unit ->
  node
(** [make_node … ()] is a builder for type [node] *)

val copy_node : node -> node

val node_has_id : node -> bool
  (** presence of field "id" in [node] *)

val node_set_id : node -> int64 -> unit
  (** set field id in node *)

val node_has_dist_exit : node -> bool
  (** presence of field "dist_exit" in [node] *)

val node_set_dist_exit : node -> int64 -> unit
  (** set field dist_exit in node *)

val node_has_wto_index : node -> bool
  (** presence of field "wto_index" in [node] *)

val node_set_wto_index : node -> int64 -> unit
  (** set field wto_index in node *)

val node_set_exn : node -> int64 list -> unit
  (** set field exn in node *)

val node_set_instrs : node -> Capture_sil.instr list -> unit
  (** set field instrs in node *)

val node_has_kind : node -> bool
  (** presence of field "kind" in [node] *)

val node_set_kind : node -> node_kind -> unit
  (** set field kind in node *)

val node_has_loc : node -> bool
  (** presence of field "loc" in [node] *)

val node_set_loc : node -> Capture_typ.location -> unit
  (** set field loc in node *)

val node_set_preds : node -> int64 list -> unit
  (** set field preds in node *)

val node_has_pname : node -> bool
  (** presence of field "pname" in [node] *)

val node_set_pname : node -> int32 -> unit
  (** set field pname in node *)

val node_set_succs : node -> int64 list -> unit
  (** set field succs in node *)

val node_has_code_block_exit : node -> bool
  (** presence of field "code_block_exit" in [node] *)

val node_set_code_block_exit : node -> int64 -> unit
  (** set field code_block_exit in node *)

val make_procdesc : 
  ?attributes:proc_attributes ->
  ?nodes:node list ->
  ?nodes_num:int64 ->
  ?start_node:int64 ->
  ?exit_node:int64 ->
  ?start_node_detached:node ->
  ?exit_node_detached:node ->
  unit ->
  procdesc
(** [make_procdesc … ()] is a builder for type [procdesc] *)

val copy_procdesc : procdesc -> procdesc

val procdesc_has_attributes : procdesc -> bool
  (** presence of field "attributes" in [procdesc] *)

val procdesc_set_attributes : procdesc -> proc_attributes -> unit
  (** set field attributes in procdesc *)

val procdesc_set_nodes : procdesc -> node list -> unit
  (** set field nodes in procdesc *)

val procdesc_has_nodes_num : procdesc -> bool
  (** presence of field "nodes_num" in [procdesc] *)

val procdesc_set_nodes_num : procdesc -> int64 -> unit
  (** set field nodes_num in procdesc *)

val procdesc_has_start_node : procdesc -> bool
  (** presence of field "start_node" in [procdesc] *)

val procdesc_set_start_node : procdesc -> int64 -> unit
  (** set field start_node in procdesc *)

val procdesc_has_exit_node : procdesc -> bool
  (** presence of field "exit_node" in [procdesc] *)

val procdesc_set_exit_node : procdesc -> int64 -> unit
  (** set field exit_node in procdesc *)

val procdesc_has_start_node_detached : procdesc -> bool
  (** presence of field "start_node_detached" in [procdesc] *)

val procdesc_set_start_node_detached : procdesc -> node -> unit
  (** set field start_node_detached in procdesc *)

val procdesc_has_exit_node_detached : procdesc -> bool
  (** presence of field "exit_node_detached" in [procdesc] *)

val procdesc_set_exit_node_detached : procdesc -> node -> unit
  (** set field exit_node_detached in procdesc *)

val make_proc_attributes_row : 
  ?schema_minor:int32 ->
  ?tables:tables ->
  ?attributes:proc_attributes ->
  unit ->
  proc_attributes_row
(** [make_proc_attributes_row … ()] is a builder for type [proc_attributes_row] *)

val copy_proc_attributes_row : proc_attributes_row -> proc_attributes_row

val proc_attributes_row_has_schema_minor : proc_attributes_row -> bool
  (** presence of field "schema_minor" in [proc_attributes_row] *)

val proc_attributes_row_set_schema_minor : proc_attributes_row -> int32 -> unit
  (** set field schema_minor in proc_attributes_row *)

val proc_attributes_row_has_tables : proc_attributes_row -> bool
  (** presence of field "tables" in [proc_attributes_row] *)

val proc_attributes_row_set_tables : proc_attributes_row -> tables -> unit
  (** set field tables in proc_attributes_row *)

val proc_attributes_row_has_attributes : proc_attributes_row -> bool
  (** presence of field "attributes" in [proc_attributes_row] *)

val proc_attributes_row_set_attributes : proc_attributes_row -> proc_attributes -> unit
  (** set field attributes in proc_attributes_row *)

val make_cfg_row : 
  ?schema_minor:int32 ->
  ?tables:tables ->
  ?procdesc:procdesc ->
  unit ->
  cfg_row
(** [make_cfg_row … ()] is a builder for type [cfg_row] *)

val copy_cfg_row : cfg_row -> cfg_row

val cfg_row_has_schema_minor : cfg_row -> bool
  (** presence of field "schema_minor" in [cfg_row] *)

val cfg_row_set_schema_minor : cfg_row -> int32 -> unit
  (** set field schema_minor in cfg_row *)

val cfg_row_has_tables : cfg_row -> bool
  (** presence of field "tables" in [cfg_row] *)

val cfg_row_set_tables : cfg_row -> tables -> unit
  (** set field tables in cfg_row *)

val cfg_row_has_procdesc : cfg_row -> bool
  (** presence of field "procdesc" in [cfg_row] *)

val cfg_row_set_procdesc : cfg_row -> procdesc -> unit
  (** set field procdesc in cfg_row *)

val make_procname_list_row : 
  ?schema_minor:int32 ->
  ?tables:tables ->
  ?procnames:int32 list ->
  unit ->
  procname_list_row
(** [make_procname_list_row … ()] is a builder for type [procname_list_row] *)

val copy_procname_list_row : procname_list_row -> procname_list_row

val procname_list_row_has_schema_minor : procname_list_row -> bool
  (** presence of field "schema_minor" in [procname_list_row] *)

val procname_list_row_set_schema_minor : procname_list_row -> int32 -> unit
  (** set field schema_minor in procname_list_row *)

val procname_list_row_has_tables : procname_list_row -> bool
  (** presence of field "tables" in [procname_list_row] *)

val procname_list_row_set_tables : procname_list_row -> tables -> unit
  (** set field tables in procname_list_row *)

val procname_list_row_set_procnames : procname_list_row -> int32 list -> unit
  (** set field procnames in procname_list_row *)

val make_tenv_entry : 
  ?name:int32 ->
  ?def:Capture_sil.struct_def ->
  unit ->
  tenv_entry
(** [make_tenv_entry … ()] is a builder for type [tenv_entry] *)

val copy_tenv_entry : tenv_entry -> tenv_entry

val tenv_entry_has_name : tenv_entry -> bool
  (** presence of field "name" in [tenv_entry] *)

val tenv_entry_set_name : tenv_entry -> int32 -> unit
  (** set field name in tenv_entry *)

val tenv_entry_has_def : tenv_entry -> bool
  (** presence of field "def" in [tenv_entry] *)

val tenv_entry_set_def : tenv_entry -> Capture_sil.struct_def -> unit
  (** set field def in tenv_entry *)

val make_tenv_row : 
  ?schema_minor:int32 ->
  ?tables:tables ->
  ?entries:tenv_entry list ->
  unit ->
  tenv_row
(** [make_tenv_row … ()] is a builder for type [tenv_row] *)

val copy_tenv_row : tenv_row -> tenv_row

val tenv_row_has_schema_minor : tenv_row -> bool
  (** presence of field "schema_minor" in [tenv_row] *)

val tenv_row_set_schema_minor : tenv_row -> int32 -> unit
  (** set field schema_minor in tenv_row *)

val tenv_row_has_tables : tenv_row -> bool
  (** presence of field "tables" in [tenv_row] *)

val tenv_row_set_tables : tenv_row -> tables -> unit
  (** set field tables in tenv_row *)

val tenv_row_set_entries : tenv_row -> tenv_entry list -> unit
  (** set field entries in tenv_row *)

val make_integer_widths_row : 
  ?schema_minor:int32 ->
  ?char_width:int64 ->
  ?short_width:int64 ->
  ?int_width:int64 ->
  ?long_width:int64 ->
  ?longlong_width:int64 ->
  unit ->
  integer_widths_row
(** [make_integer_widths_row … ()] is a builder for type [integer_widths_row] *)

val copy_integer_widths_row : integer_widths_row -> integer_widths_row

val integer_widths_row_has_schema_minor : integer_widths_row -> bool
  (** presence of field "schema_minor" in [integer_widths_row] *)

val integer_widths_row_set_schema_minor : integer_widths_row -> int32 -> unit
  (** set field schema_minor in integer_widths_row *)

val integer_widths_row_has_char_width : integer_widths_row -> bool
  (** presence of field "char_width" in [integer_widths_row] *)

val integer_widths_row_set_char_width : integer_widths_row -> int64 -> unit
  (** set field char_width in integer_widths_row *)

val integer_widths_row_has_short_width : integer_widths_row -> bool
  (** presence of field "short_width" in [integer_widths_row] *)

val integer_widths_row_set_short_width : integer_widths_row -> int64 -> unit
  (** set field short_width in integer_widths_row *)

val integer_widths_row_has_int_width : integer_widths_row -> bool
  (** presence of field "int_width" in [integer_widths_row] *)

val integer_widths_row_set_int_width : integer_widths_row -> int64 -> unit
  (** set field int_width in integer_widths_row *)

val integer_widths_row_has_long_width : integer_widths_row -> bool
  (** presence of field "long_width" in [integer_widths_row] *)

val integer_widths_row_set_long_width : integer_widths_row -> int64 -> unit
  (** set field long_width in integer_widths_row *)

val integer_widths_row_has_longlong_width : integer_widths_row -> bool
  (** presence of field "longlong_width" in [integer_widths_row] *)

val integer_widths_row_set_longlong_width : integer_widths_row -> int64 -> unit
  (** set field longlong_width in integer_widths_row *)


(** {2 Protobuf Encoding} *)

val encode_pb_tables : tables -> Pbrt.Encoder.t -> unit
(** [encode_pb_tables v encoder] encodes [v] with the given [encoder] *)

val encode_pb_formal : formal -> Pbrt.Encoder.t -> unit
(** [encode_pb_formal v encoder] encodes [v] with the given [encoder] *)

val encode_pb_var_data : var_data -> Pbrt.Encoder.t -> unit
(** [encode_pb_var_data v encoder] encodes [v] with the given [encoder] *)

val encode_pb_block_as_arg : block_as_arg -> Pbrt.Encoder.t -> unit
(** [encode_pb_block_as_arg v encoder] encodes [v] with the given [encoder] *)

val encode_pb_objc_accessor : objc_accessor -> Pbrt.Encoder.t -> unit
(** [encode_pb_objc_accessor v encoder] encodes [v] with the given [encoder] *)

val encode_pb_sentinel_attr : sentinel_attr -> Pbrt.Encoder.t -> unit
(** [encode_pb_sentinel_attr v encoder] encodes [v] with the given [encoder] *)

val encode_pb_proc_attributes : proc_attributes -> Pbrt.Encoder.t -> unit
(** [encode_pb_proc_attributes v encoder] encodes [v] with the given [encoder] *)

val encode_pb_stmt_node_kind : stmt_node_kind -> Pbrt.Encoder.t -> unit
(** [encode_pb_stmt_node_kind v encoder] encodes [v] with the given [encoder] *)

val encode_pb_prune_node_kind : prune_node_kind -> Pbrt.Encoder.t -> unit
(** [encode_pb_prune_node_kind v encoder] encodes [v] with the given [encoder] *)

val encode_pb_node_kind : node_kind -> Pbrt.Encoder.t -> unit
(** [encode_pb_node_kind v encoder] encodes [v] with the given [encoder] *)

val encode_pb_node : node -> Pbrt.Encoder.t -> unit
(** [encode_pb_node v encoder] encodes [v] with the given [encoder] *)

val encode_pb_procdesc : procdesc -> Pbrt.Encoder.t -> unit
(** [encode_pb_procdesc v encoder] encodes [v] with the given [encoder] *)

val encode_pb_proc_attributes_row : proc_attributes_row -> Pbrt.Encoder.t -> unit
(** [encode_pb_proc_attributes_row v encoder] encodes [v] with the given [encoder] *)

val encode_pb_cfg_row : cfg_row -> Pbrt.Encoder.t -> unit
(** [encode_pb_cfg_row v encoder] encodes [v] with the given [encoder] *)

val encode_pb_procname_list_row : procname_list_row -> Pbrt.Encoder.t -> unit
(** [encode_pb_procname_list_row v encoder] encodes [v] with the given [encoder] *)

val encode_pb_tenv_entry : tenv_entry -> Pbrt.Encoder.t -> unit
(** [encode_pb_tenv_entry v encoder] encodes [v] with the given [encoder] *)

val encode_pb_tenv_row : tenv_row -> Pbrt.Encoder.t -> unit
(** [encode_pb_tenv_row v encoder] encodes [v] with the given [encoder] *)

val encode_pb_integer_widths_row : integer_widths_row -> Pbrt.Encoder.t -> unit
(** [encode_pb_integer_widths_row v encoder] encodes [v] with the given [encoder] *)


(** {2 Protobuf Decoding} *)

[@@@ocaml.warning "-23-27-30-39-44"]

type tables = {
  mutable types : Capture_typ.typ list;
  mutable names : Capture_typ.typ_name list;
  mutable procnames : Capture_procname.procname list;
  mutable files : string list;
}

type formal = {
  mutable _presence: Pbrt.Bitfield.t; (** presence for 1 fields *)
  mutable name : Capture_typ.mangled option;
  mutable typ : int32;
  mutable annot : Capture_typ.annot_item option;
}

type var_data = {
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

type block_as_arg = {
  mutable _presence: Pbrt.Bitfield.t; (** presence for 3 fields *)
  mutable passed_to : int32;
  mutable passed_as_noescape_block : bool;
  mutable in_outer_block : bool;
}

type objc_accessor =
  | Objc_getter of Capture_sil.struct_field
  | Objc_setter of Capture_sil.struct_field

type sentinel_attr = {
  mutable _presence: Pbrt.Bitfield.t; (** presence for 2 fields *)
  mutable first : int64;
  mutable second : int64;
}

type proc_attributes = {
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

type stmt_node_kind = {
  mutable _presence: Pbrt.Bitfield.t; (** presence for 2 fields *)
  mutable kind : string;
  mutable arg : string;
}

type prune_node_kind = {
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

type node = {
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

type procdesc = {
  mutable _presence: Pbrt.Bitfield.t; (** presence for 3 fields *)
  mutable attributes : proc_attributes option;
  mutable nodes : node list;
  mutable nodes_num : int64;
  mutable start_node : int64;
  mutable exit_node : int64;
  mutable start_node_detached : node option;
  mutable exit_node_detached : node option;
}

type proc_attributes_row = {
  mutable _presence: Pbrt.Bitfield.t; (** presence for 1 fields *)
  mutable schema_minor : int32;
  mutable tables : tables option;
  mutable attributes : proc_attributes option;
}

type cfg_row = {
  mutable _presence: Pbrt.Bitfield.t; (** presence for 1 fields *)
  mutable schema_minor : int32;
  mutable tables : tables option;
  mutable procdesc : procdesc option;
}

type procname_list_row = {
  mutable _presence: Pbrt.Bitfield.t; (** presence for 1 fields *)
  mutable schema_minor : int32;
  mutable tables : tables option;
  mutable procnames : int32 list;
}

type tenv_entry = {
  mutable _presence: Pbrt.Bitfield.t; (** presence for 1 fields *)
  mutable name : int32;
  mutable def : Capture_sil.struct_def option;
}

type tenv_row = {
  mutable _presence: Pbrt.Bitfield.t; (** presence for 1 fields *)
  mutable schema_minor : int32;
  mutable tables : tables option;
  mutable entries : tenv_entry list;
}

type integer_widths_row = {
  mutable _presence: Pbrt.Bitfield.t; (** presence for 6 fields *)
  mutable schema_minor : int32;
  mutable char_width : int64;
  mutable short_width : int64;
  mutable int_width : int64;
  mutable long_width : int64;
  mutable longlong_width : int64;
}

let default_tables (): tables =
{
  types=[];
  names=[];
  procnames=[];
  files=[];
}

let default_formal (): formal =
{
  _presence=Pbrt.Bitfield.empty;
  name=None;
  typ=0l;
  annot=None;
}

let default_var_data (): var_data =
{
  _presence=Pbrt.Bitfield.empty;
  name=None;
  typ=0l;
  modify_in_block=false;
  tmp_id=None;
  is_constexpr=false;
  is_declared_unused=false;
  is_structured_binding=false;
  has_cleanup_attribute=false;
}

let default_block_as_arg (): block_as_arg =
{
  _presence=Pbrt.Bitfield.empty;
  passed_to=0l;
  passed_as_noescape_block=false;
  in_outer_block=false;
}

let default_objc_accessor (): objc_accessor = Objc_getter (Capture_sil.default_struct_field ())

let default_sentinel_attr (): sentinel_attr =
{
  _presence=Pbrt.Bitfield.empty;
  first=0L;
  second=0L;
}

let default_proc_attributes (): proc_attributes =
{
  _presence=Pbrt.Bitfield.empty;
  access=0l;
  captured=[];
  changed=false;
  exceptions=[];
  formals=[];
  const_formals=[];
  reference_formals=[];
  is_abstract=false;
  is_bridge_method=false;
  is_cpp_const_member_fun=false;
  is_cpp_copy_assignment=false;
  is_cpp_copy_ctor=false;
  is_cpp_move_ctor=false;
  is_static_ctor=false;
  is_cpp_deleted=false;
  is_cpp_implicit=false;
  is_defined=false;
  is_java_synchronized_method=false;
  is_csharp_synchronized_method=false;
  is_async=false;
  is_closure_wrapper=false;
  swift_captures_self_weakly=false;
  is_hack_wrapper=false;
  block_as_arg_attributes=None;
  is_no_return=false;
  is_objc_arc_on=false;
  is_specialized=false;
  is_synthetic_method=false;
  is_clang_variadic=false;
  hack_variadic_position=0L;
  python_args=[];
  sentinel_attr=None;
  clang_method_kind=0l;
  loc=None;
  loc_instantiated=None;
  translation_unit=0l;
  locals=[];
  objc_accessor=None;
  proc_name=0l;
  ret_type=0l;
  ret_annots=None;
  has_added_return_param=false;
  is_ret_type_pod=false;
  is_ret_constexpr=false;
}

let default_stmt_node_kind (): stmt_node_kind =
{
  _presence=Pbrt.Bitfield.empty;
  kind="";
  arg="";
}

let default_prune_node_kind (): prune_node_kind =
{
  _presence=Pbrt.Bitfield.empty;
  branch=false;
  if_kind=0l;
  kind=0l;
}

let default_node_kind (): node_kind = Start_node (false)

let default_node (): node =
{
  _presence=Pbrt.Bitfield.empty;
  id=0L;
  dist_exit=0L;
  wto_index=0L;
  exn=[];
  instrs=[];
  kind=None;
  loc=None;
  preds=[];
  pname=0l;
  succs=[];
  code_block_exit=0L;
}

let default_procdesc (): procdesc =
{
  _presence=Pbrt.Bitfield.empty;
  attributes=None;
  nodes=[];
  nodes_num=0L;
  start_node=0L;
  exit_node=0L;
  start_node_detached=None;
  exit_node_detached=None;
}

let default_proc_attributes_row (): proc_attributes_row =
{
  _presence=Pbrt.Bitfield.empty;
  schema_minor=0l;
  tables=None;
  attributes=None;
}

let default_cfg_row (): cfg_row =
{
  _presence=Pbrt.Bitfield.empty;
  schema_minor=0l;
  tables=None;
  procdesc=None;
}

let default_procname_list_row (): procname_list_row =
{
  _presence=Pbrt.Bitfield.empty;
  schema_minor=0l;
  tables=None;
  procnames=[];
}

let default_tenv_entry (): tenv_entry =
{
  _presence=Pbrt.Bitfield.empty;
  name=0l;
  def=None;
}

let default_tenv_row (): tenv_row =
{
  _presence=Pbrt.Bitfield.empty;
  schema_minor=0l;
  tables=None;
  entries=[];
}

let default_integer_widths_row (): integer_widths_row =
{
  _presence=Pbrt.Bitfield.empty;
  schema_minor=0l;
  char_width=0L;
  short_width=0L;
  int_width=0L;
  long_width=0L;
  longlong_width=0L;
}


(** {2 Make functions} *)


let[@inline] tables_set_types (self:tables) (x:Capture_typ.typ list) : unit =
  self.types <- x
let[@inline] tables_set_names (self:tables) (x:Capture_typ.typ_name list) : unit =
  self.names <- x
let[@inline] tables_set_procnames (self:tables) (x:Capture_procname.procname list) : unit =
  self.procnames <- x
let[@inline] tables_set_files (self:tables) (x:string list) : unit =
  self.files <- x

let copy_tables (self:tables) : tables =
  { self with types = self.types }

let make_tables 
  ?(types=[])
  ?(names=[])
  ?(procnames=[])
  ?(files=[])
  () : tables  =
  let _res = default_tables () in
  tables_set_types _res types;
  tables_set_names _res names;
  tables_set_procnames _res procnames;
  tables_set_files _res files;
  _res

let[@inline] formal_has_name (self:formal) : bool = self.name != None
let[@inline] formal_has_typ (self:formal) : bool = (Pbrt.Bitfield.get self._presence 0)
let[@inline] formal_has_annot (self:formal) : bool = self.annot != None

let[@inline] formal_set_name (self:formal) (x:Capture_typ.mangled) : unit =
  self.name <- Some x
let[@inline] formal_set_typ (self:formal) (x:int32) : unit =
  self._presence <- (Pbrt.Bitfield.set self._presence 0); self.typ <- x
let[@inline] formal_set_annot (self:formal) (x:Capture_typ.annot_item) : unit =
  self.annot <- Some x

let copy_formal (self:formal) : formal =
  { self with name = self.name }

let make_formal 
  ?(name:Capture_typ.mangled option)
  ?(typ:int32 option)
  ?(annot:Capture_typ.annot_item option)
  () : formal  =
  let _res = default_formal () in
  (match name with
  | None -> ()
  | Some v -> formal_set_name _res v);
  (match typ with
  | None -> ()
  | Some v -> formal_set_typ _res v);
  (match annot with
  | None -> ()
  | Some v -> formal_set_annot _res v);
  _res

let[@inline] var_data_has_name (self:var_data) : bool = self.name != None
let[@inline] var_data_has_typ (self:var_data) : bool = (Pbrt.Bitfield.get self._presence 0)
let[@inline] var_data_has_modify_in_block (self:var_data) : bool = (Pbrt.Bitfield.get self._presence 1)
let[@inline] var_data_has_tmp_id (self:var_data) : bool = self.tmp_id != None
let[@inline] var_data_has_is_constexpr (self:var_data) : bool = (Pbrt.Bitfield.get self._presence 2)
let[@inline] var_data_has_is_declared_unused (self:var_data) : bool = (Pbrt.Bitfield.get self._presence 3)
let[@inline] var_data_has_is_structured_binding (self:var_data) : bool = (Pbrt.Bitfield.get self._presence 4)
let[@inline] var_data_has_has_cleanup_attribute (self:var_data) : bool = (Pbrt.Bitfield.get self._presence 5)

let[@inline] var_data_set_name (self:var_data) (x:Capture_typ.mangled) : unit =
  self.name <- Some x
let[@inline] var_data_set_typ (self:var_data) (x:int32) : unit =
  self._presence <- (Pbrt.Bitfield.set self._presence 0); self.typ <- x
let[@inline] var_data_set_modify_in_block (self:var_data) (x:bool) : unit =
  self._presence <- (Pbrt.Bitfield.set self._presence 1); self.modify_in_block <- x
let[@inline] var_data_set_tmp_id (self:var_data) (x:Capture_sil.ident) : unit =
  self.tmp_id <- Some x
let[@inline] var_data_set_is_constexpr (self:var_data) (x:bool) : unit =
  self._presence <- (Pbrt.Bitfield.set self._presence 2); self.is_constexpr <- x
let[@inline] var_data_set_is_declared_unused (self:var_data) (x:bool) : unit =
  self._presence <- (Pbrt.Bitfield.set self._presence 3); self.is_declared_unused <- x
let[@inline] var_data_set_is_structured_binding (self:var_data) (x:bool) : unit =
  self._presence <- (Pbrt.Bitfield.set self._presence 4); self.is_structured_binding <- x
let[@inline] var_data_set_has_cleanup_attribute (self:var_data) (x:bool) : unit =
  self._presence <- (Pbrt.Bitfield.set self._presence 5); self.has_cleanup_attribute <- x

let copy_var_data (self:var_data) : var_data =
  { self with name = self.name }

let make_var_data 
  ?(name:Capture_typ.mangled option)
  ?(typ:int32 option)
  ?(modify_in_block:bool option)
  ?(tmp_id:Capture_sil.ident option)
  ?(is_constexpr:bool option)
  ?(is_declared_unused:bool option)
  ?(is_structured_binding:bool option)
  ?(has_cleanup_attribute:bool option)
  () : var_data  =
  let _res = default_var_data () in
  (match name with
  | None -> ()
  | Some v -> var_data_set_name _res v);
  (match typ with
  | None -> ()
  | Some v -> var_data_set_typ _res v);
  (match modify_in_block with
  | None -> ()
  | Some v -> var_data_set_modify_in_block _res v);
  (match tmp_id with
  | None -> ()
  | Some v -> var_data_set_tmp_id _res v);
  (match is_constexpr with
  | None -> ()
  | Some v -> var_data_set_is_constexpr _res v);
  (match is_declared_unused with
  | None -> ()
  | Some v -> var_data_set_is_declared_unused _res v);
  (match is_structured_binding with
  | None -> ()
  | Some v -> var_data_set_is_structured_binding _res v);
  (match has_cleanup_attribute with
  | None -> ()
  | Some v -> var_data_set_has_cleanup_attribute _res v);
  _res

let[@inline] block_as_arg_has_passed_to (self:block_as_arg) : bool = (Pbrt.Bitfield.get self._presence 0)
let[@inline] block_as_arg_has_passed_as_noescape_block (self:block_as_arg) : bool = (Pbrt.Bitfield.get self._presence 1)
let[@inline] block_as_arg_has_in_outer_block (self:block_as_arg) : bool = (Pbrt.Bitfield.get self._presence 2)

let[@inline] block_as_arg_set_passed_to (self:block_as_arg) (x:int32) : unit =
  self._presence <- (Pbrt.Bitfield.set self._presence 0); self.passed_to <- x
let[@inline] block_as_arg_set_passed_as_noescape_block (self:block_as_arg) (x:bool) : unit =
  self._presence <- (Pbrt.Bitfield.set self._presence 1); self.passed_as_noescape_block <- x
let[@inline] block_as_arg_set_in_outer_block (self:block_as_arg) (x:bool) : unit =
  self._presence <- (Pbrt.Bitfield.set self._presence 2); self.in_outer_block <- x

let copy_block_as_arg (self:block_as_arg) : block_as_arg =
  { self with passed_to = self.passed_to }

let make_block_as_arg 
  ?(passed_to:int32 option)
  ?(passed_as_noescape_block:bool option)
  ?(in_outer_block:bool option)
  () : block_as_arg  =
  let _res = default_block_as_arg () in
  (match passed_to with
  | None -> ()
  | Some v -> block_as_arg_set_passed_to _res v);
  (match passed_as_noescape_block with
  | None -> ()
  | Some v -> block_as_arg_set_passed_as_noescape_block _res v);
  (match in_outer_block with
  | None -> ()
  | Some v -> block_as_arg_set_in_outer_block _res v);
  _res

let[@inline] sentinel_attr_has_first (self:sentinel_attr) : bool = (Pbrt.Bitfield.get self._presence 0)
let[@inline] sentinel_attr_has_second (self:sentinel_attr) : bool = (Pbrt.Bitfield.get self._presence 1)

let[@inline] sentinel_attr_set_first (self:sentinel_attr) (x:int64) : unit =
  self._presence <- (Pbrt.Bitfield.set self._presence 0); self.first <- x
let[@inline] sentinel_attr_set_second (self:sentinel_attr) (x:int64) : unit =
  self._presence <- (Pbrt.Bitfield.set self._presence 1); self.second <- x

let copy_sentinel_attr (self:sentinel_attr) : sentinel_attr =
  { self with first = self.first }

let make_sentinel_attr 
  ?(first:int64 option)
  ?(second:int64 option)
  () : sentinel_attr  =
  let _res = default_sentinel_attr () in
  (match first with
  | None -> ()
  | Some v -> sentinel_attr_set_first _res v);
  (match second with
  | None -> ()
  | Some v -> sentinel_attr_set_second _res v);
  _res

let[@inline] proc_attributes_has_access (self:proc_attributes) : bool = (Pbrt.Bitfield.get self._presence 0)
let[@inline] proc_attributes_has_changed (self:proc_attributes) : bool = (Pbrt.Bitfield.get self._presence 1)
let[@inline] proc_attributes_has_is_abstract (self:proc_attributes) : bool = (Pbrt.Bitfield.get self._presence 2)
let[@inline] proc_attributes_has_is_bridge_method (self:proc_attributes) : bool = (Pbrt.Bitfield.get self._presence 3)
let[@inline] proc_attributes_has_is_cpp_const_member_fun (self:proc_attributes) : bool = (Pbrt.Bitfield.get self._presence 4)
let[@inline] proc_attributes_has_is_cpp_copy_assignment (self:proc_attributes) : bool = (Pbrt.Bitfield.get self._presence 5)
let[@inline] proc_attributes_has_is_cpp_copy_ctor (self:proc_attributes) : bool = (Pbrt.Bitfield.get self._presence 6)
let[@inline] proc_attributes_has_is_cpp_move_ctor (self:proc_attributes) : bool = (Pbrt.Bitfield.get self._presence 7)
let[@inline] proc_attributes_has_is_static_ctor (self:proc_attributes) : bool = (Pbrt.Bitfield.get self._presence 8)
let[@inline] proc_attributes_has_is_cpp_deleted (self:proc_attributes) : bool = (Pbrt.Bitfield.get self._presence 9)
let[@inline] proc_attributes_has_is_cpp_implicit (self:proc_attributes) : bool = (Pbrt.Bitfield.get self._presence 10)
let[@inline] proc_attributes_has_is_defined (self:proc_attributes) : bool = (Pbrt.Bitfield.get self._presence 11)
let[@inline] proc_attributes_has_is_java_synchronized_method (self:proc_attributes) : bool = (Pbrt.Bitfield.get self._presence 12)
let[@inline] proc_attributes_has_is_csharp_synchronized_method (self:proc_attributes) : bool = (Pbrt.Bitfield.get self._presence 13)
let[@inline] proc_attributes_has_is_async (self:proc_attributes) : bool = (Pbrt.Bitfield.get self._presence 14)
let[@inline] proc_attributes_has_is_closure_wrapper (self:proc_attributes) : bool = (Pbrt.Bitfield.get self._presence 15)
let[@inline] proc_attributes_has_swift_captures_self_weakly (self:proc_attributes) : bool = (Pbrt.Bitfield.get self._presence 16)
let[@inline] proc_attributes_has_is_hack_wrapper (self:proc_attributes) : bool = (Pbrt.Bitfield.get self._presence 17)
let[@inline] proc_attributes_has_block_as_arg_attributes (self:proc_attributes) : bool = self.block_as_arg_attributes != None
let[@inline] proc_attributes_has_is_no_return (self:proc_attributes) : bool = (Pbrt.Bitfield.get self._presence 18)
let[@inline] proc_attributes_has_is_objc_arc_on (self:proc_attributes) : bool = (Pbrt.Bitfield.get self._presence 19)
let[@inline] proc_attributes_has_is_specialized (self:proc_attributes) : bool = (Pbrt.Bitfield.get self._presence 20)
let[@inline] proc_attributes_has_is_synthetic_method (self:proc_attributes) : bool = (Pbrt.Bitfield.get self._presence 21)
let[@inline] proc_attributes_has_is_clang_variadic (self:proc_attributes) : bool = (Pbrt.Bitfield.get self._presence 22)
let[@inline] proc_attributes_has_hack_variadic_position (self:proc_attributes) : bool = (Pbrt.Bitfield.get self._presence 23)
let[@inline] proc_attributes_has_sentinel_attr (self:proc_attributes) : bool = self.sentinel_attr != None
let[@inline] proc_attributes_has_clang_method_kind (self:proc_attributes) : bool = (Pbrt.Bitfield.get self._presence 24)
let[@inline] proc_attributes_has_loc (self:proc_attributes) : bool = self.loc != None
let[@inline] proc_attributes_has_loc_instantiated (self:proc_attributes) : bool = self.loc_instantiated != None
let[@inline] proc_attributes_has_translation_unit (self:proc_attributes) : bool = (Pbrt.Bitfield.get self._presence 25)
let[@inline] proc_attributes_has_objc_accessor (self:proc_attributes) : bool = self.objc_accessor != None
let[@inline] proc_attributes_has_proc_name (self:proc_attributes) : bool = (Pbrt.Bitfield.get self._presence 26)
let[@inline] proc_attributes_has_ret_type (self:proc_attributes) : bool = (Pbrt.Bitfield.get self._presence 27)
let[@inline] proc_attributes_has_ret_annots (self:proc_attributes) : bool = self.ret_annots != None
let[@inline] proc_attributes_has_has_added_return_param (self:proc_attributes) : bool = (Pbrt.Bitfield.get self._presence 28)
let[@inline] proc_attributes_has_is_ret_type_pod (self:proc_attributes) : bool = (Pbrt.Bitfield.get self._presence 29)
let[@inline] proc_attributes_has_is_ret_constexpr (self:proc_attributes) : bool = (Pbrt.Bitfield.get self._presence 30)

let[@inline] proc_attributes_set_access (self:proc_attributes) (x:int32) : unit =
  self._presence <- (Pbrt.Bitfield.set self._presence 0); self.access <- x
let[@inline] proc_attributes_set_captured (self:proc_attributes) (x:Capture_sil.captured_var list) : unit =
  self.captured <- x
let[@inline] proc_attributes_set_changed (self:proc_attributes) (x:bool) : unit =
  self._presence <- (Pbrt.Bitfield.set self._presence 1); self.changed <- x
let[@inline] proc_attributes_set_exceptions (self:proc_attributes) (x:string list) : unit =
  self.exceptions <- x
let[@inline] proc_attributes_set_formals (self:proc_attributes) (x:formal list) : unit =
  self.formals <- x
let[@inline] proc_attributes_set_const_formals (self:proc_attributes) (x:int64 list) : unit =
  self.const_formals <- x
let[@inline] proc_attributes_set_reference_formals (self:proc_attributes) (x:int64 list) : unit =
  self.reference_formals <- x
let[@inline] proc_attributes_set_is_abstract (self:proc_attributes) (x:bool) : unit =
  self._presence <- (Pbrt.Bitfield.set self._presence 2); self.is_abstract <- x
let[@inline] proc_attributes_set_is_bridge_method (self:proc_attributes) (x:bool) : unit =
  self._presence <- (Pbrt.Bitfield.set self._presence 3); self.is_bridge_method <- x
let[@inline] proc_attributes_set_is_cpp_const_member_fun (self:proc_attributes) (x:bool) : unit =
  self._presence <- (Pbrt.Bitfield.set self._presence 4); self.is_cpp_const_member_fun <- x
let[@inline] proc_attributes_set_is_cpp_copy_assignment (self:proc_attributes) (x:bool) : unit =
  self._presence <- (Pbrt.Bitfield.set self._presence 5); self.is_cpp_copy_assignment <- x
let[@inline] proc_attributes_set_is_cpp_copy_ctor (self:proc_attributes) (x:bool) : unit =
  self._presence <- (Pbrt.Bitfield.set self._presence 6); self.is_cpp_copy_ctor <- x
let[@inline] proc_attributes_set_is_cpp_move_ctor (self:proc_attributes) (x:bool) : unit =
  self._presence <- (Pbrt.Bitfield.set self._presence 7); self.is_cpp_move_ctor <- x
let[@inline] proc_attributes_set_is_static_ctor (self:proc_attributes) (x:bool) : unit =
  self._presence <- (Pbrt.Bitfield.set self._presence 8); self.is_static_ctor <- x
let[@inline] proc_attributes_set_is_cpp_deleted (self:proc_attributes) (x:bool) : unit =
  self._presence <- (Pbrt.Bitfield.set self._presence 9); self.is_cpp_deleted <- x
let[@inline] proc_attributes_set_is_cpp_implicit (self:proc_attributes) (x:bool) : unit =
  self._presence <- (Pbrt.Bitfield.set self._presence 10); self.is_cpp_implicit <- x
let[@inline] proc_attributes_set_is_defined (self:proc_attributes) (x:bool) : unit =
  self._presence <- (Pbrt.Bitfield.set self._presence 11); self.is_defined <- x
let[@inline] proc_attributes_set_is_java_synchronized_method (self:proc_attributes) (x:bool) : unit =
  self._presence <- (Pbrt.Bitfield.set self._presence 12); self.is_java_synchronized_method <- x
let[@inline] proc_attributes_set_is_csharp_synchronized_method (self:proc_attributes) (x:bool) : unit =
  self._presence <- (Pbrt.Bitfield.set self._presence 13); self.is_csharp_synchronized_method <- x
let[@inline] proc_attributes_set_is_async (self:proc_attributes) (x:bool) : unit =
  self._presence <- (Pbrt.Bitfield.set self._presence 14); self.is_async <- x
let[@inline] proc_attributes_set_is_closure_wrapper (self:proc_attributes) (x:bool) : unit =
  self._presence <- (Pbrt.Bitfield.set self._presence 15); self.is_closure_wrapper <- x
let[@inline] proc_attributes_set_swift_captures_self_weakly (self:proc_attributes) (x:bool) : unit =
  self._presence <- (Pbrt.Bitfield.set self._presence 16); self.swift_captures_self_weakly <- x
let[@inline] proc_attributes_set_is_hack_wrapper (self:proc_attributes) (x:bool) : unit =
  self._presence <- (Pbrt.Bitfield.set self._presence 17); self.is_hack_wrapper <- x
let[@inline] proc_attributes_set_block_as_arg_attributes (self:proc_attributes) (x:block_as_arg) : unit =
  self.block_as_arg_attributes <- Some x
let[@inline] proc_attributes_set_is_no_return (self:proc_attributes) (x:bool) : unit =
  self._presence <- (Pbrt.Bitfield.set self._presence 18); self.is_no_return <- x
let[@inline] proc_attributes_set_is_objc_arc_on (self:proc_attributes) (x:bool) : unit =
  self._presence <- (Pbrt.Bitfield.set self._presence 19); self.is_objc_arc_on <- x
let[@inline] proc_attributes_set_is_specialized (self:proc_attributes) (x:bool) : unit =
  self._presence <- (Pbrt.Bitfield.set self._presence 20); self.is_specialized <- x
let[@inline] proc_attributes_set_is_synthetic_method (self:proc_attributes) (x:bool) : unit =
  self._presence <- (Pbrt.Bitfield.set self._presence 21); self.is_synthetic_method <- x
let[@inline] proc_attributes_set_is_clang_variadic (self:proc_attributes) (x:bool) : unit =
  self._presence <- (Pbrt.Bitfield.set self._presence 22); self.is_clang_variadic <- x
let[@inline] proc_attributes_set_hack_variadic_position (self:proc_attributes) (x:int64) : unit =
  self._presence <- (Pbrt.Bitfield.set self._presence 23); self.hack_variadic_position <- x
let[@inline] proc_attributes_set_python_args (self:proc_attributes) (x:string list) : unit =
  self.python_args <- x
let[@inline] proc_attributes_set_sentinel_attr (self:proc_attributes) (x:sentinel_attr) : unit =
  self.sentinel_attr <- Some x
let[@inline] proc_attributes_set_clang_method_kind (self:proc_attributes) (x:int32) : unit =
  self._presence <- (Pbrt.Bitfield.set self._presence 24); self.clang_method_kind <- x
let[@inline] proc_attributes_set_loc (self:proc_attributes) (x:Capture_typ.location) : unit =
  self.loc <- Some x
let[@inline] proc_attributes_set_loc_instantiated (self:proc_attributes) (x:Capture_typ.location) : unit =
  self.loc_instantiated <- Some x
let[@inline] proc_attributes_set_translation_unit (self:proc_attributes) (x:int32) : unit =
  self._presence <- (Pbrt.Bitfield.set self._presence 25); self.translation_unit <- x
let[@inline] proc_attributes_set_locals (self:proc_attributes) (x:var_data list) : unit =
  self.locals <- x
let[@inline] proc_attributes_set_objc_accessor (self:proc_attributes) (x:objc_accessor) : unit =
  self.objc_accessor <- Some x
let[@inline] proc_attributes_set_proc_name (self:proc_attributes) (x:int32) : unit =
  self._presence <- (Pbrt.Bitfield.set self._presence 26); self.proc_name <- x
let[@inline] proc_attributes_set_ret_type (self:proc_attributes) (x:int32) : unit =
  self._presence <- (Pbrt.Bitfield.set self._presence 27); self.ret_type <- x
let[@inline] proc_attributes_set_ret_annots (self:proc_attributes) (x:Capture_typ.annot_item) : unit =
  self.ret_annots <- Some x
let[@inline] proc_attributes_set_has_added_return_param (self:proc_attributes) (x:bool) : unit =
  self._presence <- (Pbrt.Bitfield.set self._presence 28); self.has_added_return_param <- x
let[@inline] proc_attributes_set_is_ret_type_pod (self:proc_attributes) (x:bool) : unit =
  self._presence <- (Pbrt.Bitfield.set self._presence 29); self.is_ret_type_pod <- x
let[@inline] proc_attributes_set_is_ret_constexpr (self:proc_attributes) (x:bool) : unit =
  self._presence <- (Pbrt.Bitfield.set self._presence 30); self.is_ret_constexpr <- x

let copy_proc_attributes (self:proc_attributes) : proc_attributes =
  { self with access = self.access }

let make_proc_attributes 
  ?(access:int32 option)
  ?(captured=[])
  ?(changed:bool option)
  ?(exceptions=[])
  ?(formals=[])
  ?(const_formals=[])
  ?(reference_formals=[])
  ?(is_abstract:bool option)
  ?(is_bridge_method:bool option)
  ?(is_cpp_const_member_fun:bool option)
  ?(is_cpp_copy_assignment:bool option)
  ?(is_cpp_copy_ctor:bool option)
  ?(is_cpp_move_ctor:bool option)
  ?(is_static_ctor:bool option)
  ?(is_cpp_deleted:bool option)
  ?(is_cpp_implicit:bool option)
  ?(is_defined:bool option)
  ?(is_java_synchronized_method:bool option)
  ?(is_csharp_synchronized_method:bool option)
  ?(is_async:bool option)
  ?(is_closure_wrapper:bool option)
  ?(swift_captures_self_weakly:bool option)
  ?(is_hack_wrapper:bool option)
  ?(block_as_arg_attributes:block_as_arg option)
  ?(is_no_return:bool option)
  ?(is_objc_arc_on:bool option)
  ?(is_specialized:bool option)
  ?(is_synthetic_method:bool option)
  ?(is_clang_variadic:bool option)
  ?(hack_variadic_position:int64 option)
  ?(python_args=[])
  ?(sentinel_attr:sentinel_attr option)
  ?(clang_method_kind:int32 option)
  ?(loc:Capture_typ.location option)
  ?(loc_instantiated:Capture_typ.location option)
  ?(translation_unit:int32 option)
  ?(locals=[])
  ?(objc_accessor:objc_accessor option)
  ?(proc_name:int32 option)
  ?(ret_type:int32 option)
  ?(ret_annots:Capture_typ.annot_item option)
  ?(has_added_return_param:bool option)
  ?(is_ret_type_pod:bool option)
  ?(is_ret_constexpr:bool option)
  () : proc_attributes  =
  let _res = default_proc_attributes () in
  (match access with
  | None -> ()
  | Some v -> proc_attributes_set_access _res v);
  proc_attributes_set_captured _res captured;
  (match changed with
  | None -> ()
  | Some v -> proc_attributes_set_changed _res v);
  proc_attributes_set_exceptions _res exceptions;
  proc_attributes_set_formals _res formals;
  proc_attributes_set_const_formals _res const_formals;
  proc_attributes_set_reference_formals _res reference_formals;
  (match is_abstract with
  | None -> ()
  | Some v -> proc_attributes_set_is_abstract _res v);
  (match is_bridge_method with
  | None -> ()
  | Some v -> proc_attributes_set_is_bridge_method _res v);
  (match is_cpp_const_member_fun with
  | None -> ()
  | Some v -> proc_attributes_set_is_cpp_const_member_fun _res v);
  (match is_cpp_copy_assignment with
  | None -> ()
  | Some v -> proc_attributes_set_is_cpp_copy_assignment _res v);
  (match is_cpp_copy_ctor with
  | None -> ()
  | Some v -> proc_attributes_set_is_cpp_copy_ctor _res v);
  (match is_cpp_move_ctor with
  | None -> ()
  | Some v -> proc_attributes_set_is_cpp_move_ctor _res v);
  (match is_static_ctor with
  | None -> ()
  | Some v -> proc_attributes_set_is_static_ctor _res v);
  (match is_cpp_deleted with
  | None -> ()
  | Some v -> proc_attributes_set_is_cpp_deleted _res v);
  (match is_cpp_implicit with
  | None -> ()
  | Some v -> proc_attributes_set_is_cpp_implicit _res v);
  (match is_defined with
  | None -> ()
  | Some v -> proc_attributes_set_is_defined _res v);
  (match is_java_synchronized_method with
  | None -> ()
  | Some v -> proc_attributes_set_is_java_synchronized_method _res v);
  (match is_csharp_synchronized_method with
  | None -> ()
  | Some v -> proc_attributes_set_is_csharp_synchronized_method _res v);
  (match is_async with
  | None -> ()
  | Some v -> proc_attributes_set_is_async _res v);
  (match is_closure_wrapper with
  | None -> ()
  | Some v -> proc_attributes_set_is_closure_wrapper _res v);
  (match swift_captures_self_weakly with
  | None -> ()
  | Some v -> proc_attributes_set_swift_captures_self_weakly _res v);
  (match is_hack_wrapper with
  | None -> ()
  | Some v -> proc_attributes_set_is_hack_wrapper _res v);
  (match block_as_arg_attributes with
  | None -> ()
  | Some v -> proc_attributes_set_block_as_arg_attributes _res v);
  (match is_no_return with
  | None -> ()
  | Some v -> proc_attributes_set_is_no_return _res v);
  (match is_objc_arc_on with
  | None -> ()
  | Some v -> proc_attributes_set_is_objc_arc_on _res v);
  (match is_specialized with
  | None -> ()
  | Some v -> proc_attributes_set_is_specialized _res v);
  (match is_synthetic_method with
  | None -> ()
  | Some v -> proc_attributes_set_is_synthetic_method _res v);
  (match is_clang_variadic with
  | None -> ()
  | Some v -> proc_attributes_set_is_clang_variadic _res v);
  (match hack_variadic_position with
  | None -> ()
  | Some v -> proc_attributes_set_hack_variadic_position _res v);
  proc_attributes_set_python_args _res python_args;
  (match sentinel_attr with
  | None -> ()
  | Some v -> proc_attributes_set_sentinel_attr _res v);
  (match clang_method_kind with
  | None -> ()
  | Some v -> proc_attributes_set_clang_method_kind _res v);
  (match loc with
  | None -> ()
  | Some v -> proc_attributes_set_loc _res v);
  (match loc_instantiated with
  | None -> ()
  | Some v -> proc_attributes_set_loc_instantiated _res v);
  (match translation_unit with
  | None -> ()
  | Some v -> proc_attributes_set_translation_unit _res v);
  proc_attributes_set_locals _res locals;
  (match objc_accessor with
  | None -> ()
  | Some v -> proc_attributes_set_objc_accessor _res v);
  (match proc_name with
  | None -> ()
  | Some v -> proc_attributes_set_proc_name _res v);
  (match ret_type with
  | None -> ()
  | Some v -> proc_attributes_set_ret_type _res v);
  (match ret_annots with
  | None -> ()
  | Some v -> proc_attributes_set_ret_annots _res v);
  (match has_added_return_param with
  | None -> ()
  | Some v -> proc_attributes_set_has_added_return_param _res v);
  (match is_ret_type_pod with
  | None -> ()
  | Some v -> proc_attributes_set_is_ret_type_pod _res v);
  (match is_ret_constexpr with
  | None -> ()
  | Some v -> proc_attributes_set_is_ret_constexpr _res v);
  _res

let[@inline] stmt_node_kind_has_kind (self:stmt_node_kind) : bool = (Pbrt.Bitfield.get self._presence 0)
let[@inline] stmt_node_kind_has_arg (self:stmt_node_kind) : bool = (Pbrt.Bitfield.get self._presence 1)

let[@inline] stmt_node_kind_set_kind (self:stmt_node_kind) (x:string) : unit =
  self._presence <- (Pbrt.Bitfield.set self._presence 0); self.kind <- x
let[@inline] stmt_node_kind_set_arg (self:stmt_node_kind) (x:string) : unit =
  self._presence <- (Pbrt.Bitfield.set self._presence 1); self.arg <- x

let copy_stmt_node_kind (self:stmt_node_kind) : stmt_node_kind =
  { self with kind = self.kind }

let make_stmt_node_kind 
  ?(kind:string option)
  ?(arg:string option)
  () : stmt_node_kind  =
  let _res = default_stmt_node_kind () in
  (match kind with
  | None -> ()
  | Some v -> stmt_node_kind_set_kind _res v);
  (match arg with
  | None -> ()
  | Some v -> stmt_node_kind_set_arg _res v);
  _res

let[@inline] prune_node_kind_has_branch (self:prune_node_kind) : bool = (Pbrt.Bitfield.get self._presence 0)
let[@inline] prune_node_kind_has_if_kind (self:prune_node_kind) : bool = (Pbrt.Bitfield.get self._presence 1)
let[@inline] prune_node_kind_has_kind (self:prune_node_kind) : bool = (Pbrt.Bitfield.get self._presence 2)

let[@inline] prune_node_kind_set_branch (self:prune_node_kind) (x:bool) : unit =
  self._presence <- (Pbrt.Bitfield.set self._presence 0); self.branch <- x
let[@inline] prune_node_kind_set_if_kind (self:prune_node_kind) (x:int32) : unit =
  self._presence <- (Pbrt.Bitfield.set self._presence 1); self.if_kind <- x
let[@inline] prune_node_kind_set_kind (self:prune_node_kind) (x:int32) : unit =
  self._presence <- (Pbrt.Bitfield.set self._presence 2); self.kind <- x

let copy_prune_node_kind (self:prune_node_kind) : prune_node_kind =
  { self with branch = self.branch }

let make_prune_node_kind 
  ?(branch:bool option)
  ?(if_kind:int32 option)
  ?(kind:int32 option)
  () : prune_node_kind  =
  let _res = default_prune_node_kind () in
  (match branch with
  | None -> ()
  | Some v -> prune_node_kind_set_branch _res v);
  (match if_kind with
  | None -> ()
  | Some v -> prune_node_kind_set_if_kind _res v);
  (match kind with
  | None -> ()
  | Some v -> prune_node_kind_set_kind _res v);
  _res

let[@inline] node_has_id (self:node) : bool = (Pbrt.Bitfield.get self._presence 0)
let[@inline] node_has_dist_exit (self:node) : bool = (Pbrt.Bitfield.get self._presence 1)
let[@inline] node_has_wto_index (self:node) : bool = (Pbrt.Bitfield.get self._presence 2)
let[@inline] node_has_kind (self:node) : bool = self.kind != None
let[@inline] node_has_loc (self:node) : bool = self.loc != None
let[@inline] node_has_pname (self:node) : bool = (Pbrt.Bitfield.get self._presence 3)
let[@inline] node_has_code_block_exit (self:node) : bool = (Pbrt.Bitfield.get self._presence 4)

let[@inline] node_set_id (self:node) (x:int64) : unit =
  self._presence <- (Pbrt.Bitfield.set self._presence 0); self.id <- x
let[@inline] node_set_dist_exit (self:node) (x:int64) : unit =
  self._presence <- (Pbrt.Bitfield.set self._presence 1); self.dist_exit <- x
let[@inline] node_set_wto_index (self:node) (x:int64) : unit =
  self._presence <- (Pbrt.Bitfield.set self._presence 2); self.wto_index <- x
let[@inline] node_set_exn (self:node) (x:int64 list) : unit =
  self.exn <- x
let[@inline] node_set_instrs (self:node) (x:Capture_sil.instr list) : unit =
  self.instrs <- x
let[@inline] node_set_kind (self:node) (x:node_kind) : unit =
  self.kind <- Some x
let[@inline] node_set_loc (self:node) (x:Capture_typ.location) : unit =
  self.loc <- Some x
let[@inline] node_set_preds (self:node) (x:int64 list) : unit =
  self.preds <- x
let[@inline] node_set_pname (self:node) (x:int32) : unit =
  self._presence <- (Pbrt.Bitfield.set self._presence 3); self.pname <- x
let[@inline] node_set_succs (self:node) (x:int64 list) : unit =
  self.succs <- x
let[@inline] node_set_code_block_exit (self:node) (x:int64) : unit =
  self._presence <- (Pbrt.Bitfield.set self._presence 4); self.code_block_exit <- x

let copy_node (self:node) : node =
  { self with id = self.id }

let make_node 
  ?(id:int64 option)
  ?(dist_exit:int64 option)
  ?(wto_index:int64 option)
  ?(exn=[])
  ?(instrs=[])
  ?(kind:node_kind option)
  ?(loc:Capture_typ.location option)
  ?(preds=[])
  ?(pname:int32 option)
  ?(succs=[])
  ?(code_block_exit:int64 option)
  () : node  =
  let _res = default_node () in
  (match id with
  | None -> ()
  | Some v -> node_set_id _res v);
  (match dist_exit with
  | None -> ()
  | Some v -> node_set_dist_exit _res v);
  (match wto_index with
  | None -> ()
  | Some v -> node_set_wto_index _res v);
  node_set_exn _res exn;
  node_set_instrs _res instrs;
  (match kind with
  | None -> ()
  | Some v -> node_set_kind _res v);
  (match loc with
  | None -> ()
  | Some v -> node_set_loc _res v);
  node_set_preds _res preds;
  (match pname with
  | None -> ()
  | Some v -> node_set_pname _res v);
  node_set_succs _res succs;
  (match code_block_exit with
  | None -> ()
  | Some v -> node_set_code_block_exit _res v);
  _res

let[@inline] procdesc_has_attributes (self:procdesc) : bool = self.attributes != None
let[@inline] procdesc_has_nodes_num (self:procdesc) : bool = (Pbrt.Bitfield.get self._presence 0)
let[@inline] procdesc_has_start_node (self:procdesc) : bool = (Pbrt.Bitfield.get self._presence 1)
let[@inline] procdesc_has_exit_node (self:procdesc) : bool = (Pbrt.Bitfield.get self._presence 2)
let[@inline] procdesc_has_start_node_detached (self:procdesc) : bool = self.start_node_detached != None
let[@inline] procdesc_has_exit_node_detached (self:procdesc) : bool = self.exit_node_detached != None

let[@inline] procdesc_set_attributes (self:procdesc) (x:proc_attributes) : unit =
  self.attributes <- Some x
let[@inline] procdesc_set_nodes (self:procdesc) (x:node list) : unit =
  self.nodes <- x
let[@inline] procdesc_set_nodes_num (self:procdesc) (x:int64) : unit =
  self._presence <- (Pbrt.Bitfield.set self._presence 0); self.nodes_num <- x
let[@inline] procdesc_set_start_node (self:procdesc) (x:int64) : unit =
  self._presence <- (Pbrt.Bitfield.set self._presence 1); self.start_node <- x
let[@inline] procdesc_set_exit_node (self:procdesc) (x:int64) : unit =
  self._presence <- (Pbrt.Bitfield.set self._presence 2); self.exit_node <- x
let[@inline] procdesc_set_start_node_detached (self:procdesc) (x:node) : unit =
  self.start_node_detached <- Some x
let[@inline] procdesc_set_exit_node_detached (self:procdesc) (x:node) : unit =
  self.exit_node_detached <- Some x

let copy_procdesc (self:procdesc) : procdesc =
  { self with attributes = self.attributes }

let make_procdesc 
  ?(attributes:proc_attributes option)
  ?(nodes=[])
  ?(nodes_num:int64 option)
  ?(start_node:int64 option)
  ?(exit_node:int64 option)
  ?(start_node_detached:node option)
  ?(exit_node_detached:node option)
  () : procdesc  =
  let _res = default_procdesc () in
  (match attributes with
  | None -> ()
  | Some v -> procdesc_set_attributes _res v);
  procdesc_set_nodes _res nodes;
  (match nodes_num with
  | None -> ()
  | Some v -> procdesc_set_nodes_num _res v);
  (match start_node with
  | None -> ()
  | Some v -> procdesc_set_start_node _res v);
  (match exit_node with
  | None -> ()
  | Some v -> procdesc_set_exit_node _res v);
  (match start_node_detached with
  | None -> ()
  | Some v -> procdesc_set_start_node_detached _res v);
  (match exit_node_detached with
  | None -> ()
  | Some v -> procdesc_set_exit_node_detached _res v);
  _res

let[@inline] proc_attributes_row_has_schema_minor (self:proc_attributes_row) : bool = (Pbrt.Bitfield.get self._presence 0)
let[@inline] proc_attributes_row_has_tables (self:proc_attributes_row) : bool = self.tables != None
let[@inline] proc_attributes_row_has_attributes (self:proc_attributes_row) : bool = self.attributes != None

let[@inline] proc_attributes_row_set_schema_minor (self:proc_attributes_row) (x:int32) : unit =
  self._presence <- (Pbrt.Bitfield.set self._presence 0); self.schema_minor <- x
let[@inline] proc_attributes_row_set_tables (self:proc_attributes_row) (x:tables) : unit =
  self.tables <- Some x
let[@inline] proc_attributes_row_set_attributes (self:proc_attributes_row) (x:proc_attributes) : unit =
  self.attributes <- Some x

let copy_proc_attributes_row (self:proc_attributes_row) : proc_attributes_row =
  { self with schema_minor = self.schema_minor }

let make_proc_attributes_row 
  ?(schema_minor:int32 option)
  ?(tables:tables option)
  ?(attributes:proc_attributes option)
  () : proc_attributes_row  =
  let _res = default_proc_attributes_row () in
  (match schema_minor with
  | None -> ()
  | Some v -> proc_attributes_row_set_schema_minor _res v);
  (match tables with
  | None -> ()
  | Some v -> proc_attributes_row_set_tables _res v);
  (match attributes with
  | None -> ()
  | Some v -> proc_attributes_row_set_attributes _res v);
  _res

let[@inline] cfg_row_has_schema_minor (self:cfg_row) : bool = (Pbrt.Bitfield.get self._presence 0)
let[@inline] cfg_row_has_tables (self:cfg_row) : bool = self.tables != None
let[@inline] cfg_row_has_procdesc (self:cfg_row) : bool = self.procdesc != None

let[@inline] cfg_row_set_schema_minor (self:cfg_row) (x:int32) : unit =
  self._presence <- (Pbrt.Bitfield.set self._presence 0); self.schema_minor <- x
let[@inline] cfg_row_set_tables (self:cfg_row) (x:tables) : unit =
  self.tables <- Some x
let[@inline] cfg_row_set_procdesc (self:cfg_row) (x:procdesc) : unit =
  self.procdesc <- Some x

let copy_cfg_row (self:cfg_row) : cfg_row =
  { self with schema_minor = self.schema_minor }

let make_cfg_row 
  ?(schema_minor:int32 option)
  ?(tables:tables option)
  ?(procdesc:procdesc option)
  () : cfg_row  =
  let _res = default_cfg_row () in
  (match schema_minor with
  | None -> ()
  | Some v -> cfg_row_set_schema_minor _res v);
  (match tables with
  | None -> ()
  | Some v -> cfg_row_set_tables _res v);
  (match procdesc with
  | None -> ()
  | Some v -> cfg_row_set_procdesc _res v);
  _res

let[@inline] procname_list_row_has_schema_minor (self:procname_list_row) : bool = (Pbrt.Bitfield.get self._presence 0)
let[@inline] procname_list_row_has_tables (self:procname_list_row) : bool = self.tables != None

let[@inline] procname_list_row_set_schema_minor (self:procname_list_row) (x:int32) : unit =
  self._presence <- (Pbrt.Bitfield.set self._presence 0); self.schema_minor <- x
let[@inline] procname_list_row_set_tables (self:procname_list_row) (x:tables) : unit =
  self.tables <- Some x
let[@inline] procname_list_row_set_procnames (self:procname_list_row) (x:int32 list) : unit =
  self.procnames <- x

let copy_procname_list_row (self:procname_list_row) : procname_list_row =
  { self with schema_minor = self.schema_minor }

let make_procname_list_row 
  ?(schema_minor:int32 option)
  ?(tables:tables option)
  ?(procnames=[])
  () : procname_list_row  =
  let _res = default_procname_list_row () in
  (match schema_minor with
  | None -> ()
  | Some v -> procname_list_row_set_schema_minor _res v);
  (match tables with
  | None -> ()
  | Some v -> procname_list_row_set_tables _res v);
  procname_list_row_set_procnames _res procnames;
  _res

let[@inline] tenv_entry_has_name (self:tenv_entry) : bool = (Pbrt.Bitfield.get self._presence 0)
let[@inline] tenv_entry_has_def (self:tenv_entry) : bool = self.def != None

let[@inline] tenv_entry_set_name (self:tenv_entry) (x:int32) : unit =
  self._presence <- (Pbrt.Bitfield.set self._presence 0); self.name <- x
let[@inline] tenv_entry_set_def (self:tenv_entry) (x:Capture_sil.struct_def) : unit =
  self.def <- Some x

let copy_tenv_entry (self:tenv_entry) : tenv_entry =
  { self with name = self.name }

let make_tenv_entry 
  ?(name:int32 option)
  ?(def:Capture_sil.struct_def option)
  () : tenv_entry  =
  let _res = default_tenv_entry () in
  (match name with
  | None -> ()
  | Some v -> tenv_entry_set_name _res v);
  (match def with
  | None -> ()
  | Some v -> tenv_entry_set_def _res v);
  _res

let[@inline] tenv_row_has_schema_minor (self:tenv_row) : bool = (Pbrt.Bitfield.get self._presence 0)
let[@inline] tenv_row_has_tables (self:tenv_row) : bool = self.tables != None

let[@inline] tenv_row_set_schema_minor (self:tenv_row) (x:int32) : unit =
  self._presence <- (Pbrt.Bitfield.set self._presence 0); self.schema_minor <- x
let[@inline] tenv_row_set_tables (self:tenv_row) (x:tables) : unit =
  self.tables <- Some x
let[@inline] tenv_row_set_entries (self:tenv_row) (x:tenv_entry list) : unit =
  self.entries <- x

let copy_tenv_row (self:tenv_row) : tenv_row =
  { self with schema_minor = self.schema_minor }

let make_tenv_row 
  ?(schema_minor:int32 option)
  ?(tables:tables option)
  ?(entries=[])
  () : tenv_row  =
  let _res = default_tenv_row () in
  (match schema_minor with
  | None -> ()
  | Some v -> tenv_row_set_schema_minor _res v);
  (match tables with
  | None -> ()
  | Some v -> tenv_row_set_tables _res v);
  tenv_row_set_entries _res entries;
  _res

let[@inline] integer_widths_row_has_schema_minor (self:integer_widths_row) : bool = (Pbrt.Bitfield.get self._presence 0)
let[@inline] integer_widths_row_has_char_width (self:integer_widths_row) : bool = (Pbrt.Bitfield.get self._presence 1)
let[@inline] integer_widths_row_has_short_width (self:integer_widths_row) : bool = (Pbrt.Bitfield.get self._presence 2)
let[@inline] integer_widths_row_has_int_width (self:integer_widths_row) : bool = (Pbrt.Bitfield.get self._presence 3)
let[@inline] integer_widths_row_has_long_width (self:integer_widths_row) : bool = (Pbrt.Bitfield.get self._presence 4)
let[@inline] integer_widths_row_has_longlong_width (self:integer_widths_row) : bool = (Pbrt.Bitfield.get self._presence 5)

let[@inline] integer_widths_row_set_schema_minor (self:integer_widths_row) (x:int32) : unit =
  self._presence <- (Pbrt.Bitfield.set self._presence 0); self.schema_minor <- x
let[@inline] integer_widths_row_set_char_width (self:integer_widths_row) (x:int64) : unit =
  self._presence <- (Pbrt.Bitfield.set self._presence 1); self.char_width <- x
let[@inline] integer_widths_row_set_short_width (self:integer_widths_row) (x:int64) : unit =
  self._presence <- (Pbrt.Bitfield.set self._presence 2); self.short_width <- x
let[@inline] integer_widths_row_set_int_width (self:integer_widths_row) (x:int64) : unit =
  self._presence <- (Pbrt.Bitfield.set self._presence 3); self.int_width <- x
let[@inline] integer_widths_row_set_long_width (self:integer_widths_row) (x:int64) : unit =
  self._presence <- (Pbrt.Bitfield.set self._presence 4); self.long_width <- x
let[@inline] integer_widths_row_set_longlong_width (self:integer_widths_row) (x:int64) : unit =
  self._presence <- (Pbrt.Bitfield.set self._presence 5); self.longlong_width <- x

let copy_integer_widths_row (self:integer_widths_row) : integer_widths_row =
  { self with schema_minor = self.schema_minor }

let make_integer_widths_row 
  ?(schema_minor:int32 option)
  ?(char_width:int64 option)
  ?(short_width:int64 option)
  ?(int_width:int64 option)
  ?(long_width:int64 option)
  ?(longlong_width:int64 option)
  () : integer_widths_row  =
  let _res = default_integer_widths_row () in
  (match schema_minor with
  | None -> ()
  | Some v -> integer_widths_row_set_schema_minor _res v);
  (match char_width with
  | None -> ()
  | Some v -> integer_widths_row_set_char_width _res v);
  (match short_width with
  | None -> ()
  | Some v -> integer_widths_row_set_short_width _res v);
  (match int_width with
  | None -> ()
  | Some v -> integer_widths_row_set_int_width _res v);
  (match long_width with
  | None -> ()
  | Some v -> integer_widths_row_set_long_width _res v);
  (match longlong_width with
  | None -> ()
  | Some v -> integer_widths_row_set_longlong_width _res v);
  _res

[@@@ocaml.warning "-23-27-30-39"]

(** {2 Protobuf Encoding} *)

let rec encode_pb_tables (v:tables) encoder = 
  Pbrt.List_util.rev_iter_with (fun x encoder ->
    Pbrt.Encoder.nested Capture_typ.encode_pb_typ x encoder;
    Pbrt.Encoder.key 1 Pbrt.Bytes encoder; 
  ) v.types encoder;
  Pbrt.List_util.rev_iter_with (fun x encoder ->
    Pbrt.Encoder.nested Capture_typ.encode_pb_typ_name x encoder;
    Pbrt.Encoder.key 2 Pbrt.Bytes encoder; 
  ) v.names encoder;
  Pbrt.List_util.rev_iter_with (fun x encoder ->
    Pbrt.Encoder.nested Capture_procname.encode_pb_procname x encoder;
    Pbrt.Encoder.key 3 Pbrt.Bytes encoder; 
  ) v.procnames encoder;
  Pbrt.List_util.rev_iter_with (fun x encoder ->
    Pbrt.Encoder.string x encoder;
    Pbrt.Encoder.key 4 Pbrt.Bytes encoder; 
  ) v.files encoder;
  ()

let rec encode_pb_formal (v:formal) encoder = 
  begin match v.name with
  | Some x -> 
    Pbrt.Encoder.nested Capture_typ.encode_pb_mangled x encoder;
    Pbrt.Encoder.key 1 Pbrt.Bytes encoder; 
  | None -> ();
  end;
  if formal_has_typ v then (
    Pbrt.Encoder.int32_as_varint v.typ encoder;
    Pbrt.Encoder.key 2 Pbrt.Varint encoder; 
  );
  begin match v.annot with
  | Some x -> 
    Pbrt.Encoder.nested Capture_typ.encode_pb_annot_item x encoder;
    Pbrt.Encoder.key 3 Pbrt.Bytes encoder; 
  | None -> ();
  end;
  ()

let rec encode_pb_var_data (v:var_data) encoder = 
  begin match v.name with
  | Some x -> 
    Pbrt.Encoder.nested Capture_typ.encode_pb_mangled x encoder;
    Pbrt.Encoder.key 1 Pbrt.Bytes encoder; 
  | None -> ();
  end;
  if var_data_has_typ v then (
    Pbrt.Encoder.int32_as_varint v.typ encoder;
    Pbrt.Encoder.key 2 Pbrt.Varint encoder; 
  );
  if var_data_has_modify_in_block v then (
    Pbrt.Encoder.bool v.modify_in_block encoder;
    Pbrt.Encoder.key 3 Pbrt.Varint encoder; 
  );
  begin match v.tmp_id with
  | Some x -> 
    Pbrt.Encoder.nested Capture_sil.encode_pb_ident x encoder;
    Pbrt.Encoder.key 4 Pbrt.Bytes encoder; 
  | None -> ();
  end;
  if var_data_has_is_constexpr v then (
    Pbrt.Encoder.bool v.is_constexpr encoder;
    Pbrt.Encoder.key 5 Pbrt.Varint encoder; 
  );
  if var_data_has_is_declared_unused v then (
    Pbrt.Encoder.bool v.is_declared_unused encoder;
    Pbrt.Encoder.key 6 Pbrt.Varint encoder; 
  );
  if var_data_has_is_structured_binding v then (
    Pbrt.Encoder.bool v.is_structured_binding encoder;
    Pbrt.Encoder.key 7 Pbrt.Varint encoder; 
  );
  if var_data_has_has_cleanup_attribute v then (
    Pbrt.Encoder.bool v.has_cleanup_attribute encoder;
    Pbrt.Encoder.key 8 Pbrt.Varint encoder; 
  );
  ()

let rec encode_pb_block_as_arg (v:block_as_arg) encoder = 
  if block_as_arg_has_passed_to v then (
    Pbrt.Encoder.int32_as_varint v.passed_to encoder;
    Pbrt.Encoder.key 1 Pbrt.Varint encoder; 
  );
  if block_as_arg_has_passed_as_noescape_block v then (
    Pbrt.Encoder.bool v.passed_as_noescape_block encoder;
    Pbrt.Encoder.key 2 Pbrt.Varint encoder; 
  );
  if block_as_arg_has_in_outer_block v then (
    Pbrt.Encoder.bool v.in_outer_block encoder;
    Pbrt.Encoder.key 3 Pbrt.Varint encoder; 
  );
  ()

let rec encode_pb_objc_accessor (v:objc_accessor) encoder = 
  begin match v with
  | Objc_getter x ->
    Pbrt.Encoder.nested Capture_sil.encode_pb_struct_field x encoder;
    Pbrt.Encoder.key 1 Pbrt.Bytes encoder; 
  | Objc_setter x ->
    Pbrt.Encoder.nested Capture_sil.encode_pb_struct_field x encoder;
    Pbrt.Encoder.key 2 Pbrt.Bytes encoder; 
  end

let rec encode_pb_sentinel_attr (v:sentinel_attr) encoder = 
  if sentinel_attr_has_first v then (
    Pbrt.Encoder.int64_as_zigzag v.first encoder;
    Pbrt.Encoder.key 1 Pbrt.Varint encoder; 
  );
  if sentinel_attr_has_second v then (
    Pbrt.Encoder.int64_as_zigzag v.second encoder;
    Pbrt.Encoder.key 2 Pbrt.Varint encoder; 
  );
  ()

let rec encode_pb_proc_attributes (v:proc_attributes) encoder = 
  if proc_attributes_has_access v then (
    Pbrt.Encoder.int32_as_varint v.access encoder;
    Pbrt.Encoder.key 1 Pbrt.Varint encoder; 
  );
  Pbrt.List_util.rev_iter_with (fun x encoder ->
    Pbrt.Encoder.nested Capture_sil.encode_pb_captured_var x encoder;
    Pbrt.Encoder.key 2 Pbrt.Bytes encoder; 
  ) v.captured encoder;
  if proc_attributes_has_changed v then (
    Pbrt.Encoder.bool v.changed encoder;
    Pbrt.Encoder.key 3 Pbrt.Varint encoder; 
  );
  Pbrt.List_util.rev_iter_with (fun x encoder ->
    Pbrt.Encoder.string x encoder;
    Pbrt.Encoder.key 4 Pbrt.Bytes encoder; 
  ) v.exceptions encoder;
  Pbrt.List_util.rev_iter_with (fun x encoder ->
    Pbrt.Encoder.nested encode_pb_formal x encoder;
    Pbrt.Encoder.key 5 Pbrt.Bytes encoder; 
  ) v.formals encoder;
  Pbrt.Encoder.nested (fun lst encoder ->
    Pbrt.List_util.rev_iter_with (fun x encoder ->
      Pbrt.Encoder.int64_as_zigzag x encoder;
    ) lst encoder;
  ) v.const_formals encoder;
  Pbrt.Encoder.key 6 Pbrt.Bytes encoder; 
  Pbrt.Encoder.nested (fun lst encoder ->
    Pbrt.List_util.rev_iter_with (fun x encoder ->
      Pbrt.Encoder.int64_as_zigzag x encoder;
    ) lst encoder;
  ) v.reference_formals encoder;
  Pbrt.Encoder.key 7 Pbrt.Bytes encoder; 
  if proc_attributes_has_is_abstract v then (
    Pbrt.Encoder.bool v.is_abstract encoder;
    Pbrt.Encoder.key 8 Pbrt.Varint encoder; 
  );
  if proc_attributes_has_is_bridge_method v then (
    Pbrt.Encoder.bool v.is_bridge_method encoder;
    Pbrt.Encoder.key 9 Pbrt.Varint encoder; 
  );
  if proc_attributes_has_is_cpp_const_member_fun v then (
    Pbrt.Encoder.bool v.is_cpp_const_member_fun encoder;
    Pbrt.Encoder.key 10 Pbrt.Varint encoder; 
  );
  if proc_attributes_has_is_cpp_copy_assignment v then (
    Pbrt.Encoder.bool v.is_cpp_copy_assignment encoder;
    Pbrt.Encoder.key 11 Pbrt.Varint encoder; 
  );
  if proc_attributes_has_is_cpp_copy_ctor v then (
    Pbrt.Encoder.bool v.is_cpp_copy_ctor encoder;
    Pbrt.Encoder.key 12 Pbrt.Varint encoder; 
  );
  if proc_attributes_has_is_cpp_move_ctor v then (
    Pbrt.Encoder.bool v.is_cpp_move_ctor encoder;
    Pbrt.Encoder.key 13 Pbrt.Varint encoder; 
  );
  if proc_attributes_has_is_static_ctor v then (
    Pbrt.Encoder.bool v.is_static_ctor encoder;
    Pbrt.Encoder.key 14 Pbrt.Varint encoder; 
  );
  if proc_attributes_has_is_cpp_deleted v then (
    Pbrt.Encoder.bool v.is_cpp_deleted encoder;
    Pbrt.Encoder.key 15 Pbrt.Varint encoder; 
  );
  if proc_attributes_has_is_cpp_implicit v then (
    Pbrt.Encoder.bool v.is_cpp_implicit encoder;
    Pbrt.Encoder.key 16 Pbrt.Varint encoder; 
  );
  if proc_attributes_has_is_defined v then (
    Pbrt.Encoder.bool v.is_defined encoder;
    Pbrt.Encoder.key 17 Pbrt.Varint encoder; 
  );
  if proc_attributes_has_is_java_synchronized_method v then (
    Pbrt.Encoder.bool v.is_java_synchronized_method encoder;
    Pbrt.Encoder.key 18 Pbrt.Varint encoder; 
  );
  if proc_attributes_has_is_csharp_synchronized_method v then (
    Pbrt.Encoder.bool v.is_csharp_synchronized_method encoder;
    Pbrt.Encoder.key 19 Pbrt.Varint encoder; 
  );
  if proc_attributes_has_is_async v then (
    Pbrt.Encoder.bool v.is_async encoder;
    Pbrt.Encoder.key 20 Pbrt.Varint encoder; 
  );
  if proc_attributes_has_is_closure_wrapper v then (
    Pbrt.Encoder.bool v.is_closure_wrapper encoder;
    Pbrt.Encoder.key 21 Pbrt.Varint encoder; 
  );
  if proc_attributes_has_swift_captures_self_weakly v then (
    Pbrt.Encoder.bool v.swift_captures_self_weakly encoder;
    Pbrt.Encoder.key 22 Pbrt.Varint encoder; 
  );
  if proc_attributes_has_is_hack_wrapper v then (
    Pbrt.Encoder.bool v.is_hack_wrapper encoder;
    Pbrt.Encoder.key 23 Pbrt.Varint encoder; 
  );
  begin match v.block_as_arg_attributes with
  | Some x -> 
    Pbrt.Encoder.nested encode_pb_block_as_arg x encoder;
    Pbrt.Encoder.key 24 Pbrt.Bytes encoder; 
  | None -> ();
  end;
  if proc_attributes_has_is_no_return v then (
    Pbrt.Encoder.bool v.is_no_return encoder;
    Pbrt.Encoder.key 25 Pbrt.Varint encoder; 
  );
  if proc_attributes_has_is_objc_arc_on v then (
    Pbrt.Encoder.bool v.is_objc_arc_on encoder;
    Pbrt.Encoder.key 26 Pbrt.Varint encoder; 
  );
  if proc_attributes_has_is_specialized v then (
    Pbrt.Encoder.bool v.is_specialized encoder;
    Pbrt.Encoder.key 27 Pbrt.Varint encoder; 
  );
  if proc_attributes_has_is_synthetic_method v then (
    Pbrt.Encoder.bool v.is_synthetic_method encoder;
    Pbrt.Encoder.key 28 Pbrt.Varint encoder; 
  );
  if proc_attributes_has_is_clang_variadic v then (
    Pbrt.Encoder.bool v.is_clang_variadic encoder;
    Pbrt.Encoder.key 29 Pbrt.Varint encoder; 
  );
  if proc_attributes_has_hack_variadic_position v then (
    Pbrt.Encoder.int64_as_zigzag v.hack_variadic_position encoder;
    Pbrt.Encoder.key 30 Pbrt.Varint encoder; 
  );
  Pbrt.List_util.rev_iter_with (fun x encoder ->
    Pbrt.Encoder.string x encoder;
    Pbrt.Encoder.key 31 Pbrt.Bytes encoder; 
  ) v.python_args encoder;
  begin match v.sentinel_attr with
  | Some x -> 
    Pbrt.Encoder.nested encode_pb_sentinel_attr x encoder;
    Pbrt.Encoder.key 32 Pbrt.Bytes encoder; 
  | None -> ();
  end;
  if proc_attributes_has_clang_method_kind v then (
    Pbrt.Encoder.int32_as_varint v.clang_method_kind encoder;
    Pbrt.Encoder.key 33 Pbrt.Varint encoder; 
  );
  begin match v.loc with
  | Some x -> 
    Pbrt.Encoder.nested Capture_typ.encode_pb_location x encoder;
    Pbrt.Encoder.key 34 Pbrt.Bytes encoder; 
  | None -> ();
  end;
  begin match v.loc_instantiated with
  | Some x -> 
    Pbrt.Encoder.nested Capture_typ.encode_pb_location x encoder;
    Pbrt.Encoder.key 35 Pbrt.Bytes encoder; 
  | None -> ();
  end;
  if proc_attributes_has_translation_unit v then (
    Pbrt.Encoder.int32_as_varint v.translation_unit encoder;
    Pbrt.Encoder.key 36 Pbrt.Varint encoder; 
  );
  Pbrt.List_util.rev_iter_with (fun x encoder ->
    Pbrt.Encoder.nested encode_pb_var_data x encoder;
    Pbrt.Encoder.key 37 Pbrt.Bytes encoder; 
  ) v.locals encoder;
  begin match v.objc_accessor with
  | Some x -> 
    Pbrt.Encoder.nested encode_pb_objc_accessor x encoder;
    Pbrt.Encoder.key 38 Pbrt.Bytes encoder; 
  | None -> ();
  end;
  if proc_attributes_has_proc_name v then (
    Pbrt.Encoder.int32_as_varint v.proc_name encoder;
    Pbrt.Encoder.key 39 Pbrt.Varint encoder; 
  );
  if proc_attributes_has_ret_type v then (
    Pbrt.Encoder.int32_as_varint v.ret_type encoder;
    Pbrt.Encoder.key 40 Pbrt.Varint encoder; 
  );
  begin match v.ret_annots with
  | Some x -> 
    Pbrt.Encoder.nested Capture_typ.encode_pb_annot_item x encoder;
    Pbrt.Encoder.key 41 Pbrt.Bytes encoder; 
  | None -> ();
  end;
  if proc_attributes_has_has_added_return_param v then (
    Pbrt.Encoder.bool v.has_added_return_param encoder;
    Pbrt.Encoder.key 42 Pbrt.Varint encoder; 
  );
  if proc_attributes_has_is_ret_type_pod v then (
    Pbrt.Encoder.bool v.is_ret_type_pod encoder;
    Pbrt.Encoder.key 43 Pbrt.Varint encoder; 
  );
  if proc_attributes_has_is_ret_constexpr v then (
    Pbrt.Encoder.bool v.is_ret_constexpr encoder;
    Pbrt.Encoder.key 44 Pbrt.Varint encoder; 
  );
  ()

let rec encode_pb_stmt_node_kind (v:stmt_node_kind) encoder = 
  if stmt_node_kind_has_kind v then (
    Pbrt.Encoder.string v.kind encoder;
    Pbrt.Encoder.key 1 Pbrt.Bytes encoder; 
  );
  if stmt_node_kind_has_arg v then (
    Pbrt.Encoder.string v.arg encoder;
    Pbrt.Encoder.key 2 Pbrt.Bytes encoder; 
  );
  ()

let rec encode_pb_prune_node_kind (v:prune_node_kind) encoder = 
  if prune_node_kind_has_branch v then (
    Pbrt.Encoder.bool v.branch encoder;
    Pbrt.Encoder.key 1 Pbrt.Varint encoder; 
  );
  if prune_node_kind_has_if_kind v then (
    Pbrt.Encoder.int32_as_varint v.if_kind encoder;
    Pbrt.Encoder.key 2 Pbrt.Varint encoder; 
  );
  if prune_node_kind_has_kind v then (
    Pbrt.Encoder.int32_as_varint v.kind encoder;
    Pbrt.Encoder.key 3 Pbrt.Varint encoder; 
  );
  ()

let rec encode_pb_node_kind (v:node_kind) encoder = 
  begin match v with
  | Start_node x ->
    Pbrt.Encoder.bool x encoder;
    Pbrt.Encoder.key 1 Pbrt.Varint encoder; 
  | Exit_node x ->
    Pbrt.Encoder.bool x encoder;
    Pbrt.Encoder.key 2 Pbrt.Varint encoder; 
  | Stmt_node x ->
    Pbrt.Encoder.nested encode_pb_stmt_node_kind x encoder;
    Pbrt.Encoder.key 3 Pbrt.Bytes encoder; 
  | Join_node x ->
    Pbrt.Encoder.bool x encoder;
    Pbrt.Encoder.key 4 Pbrt.Varint encoder; 
  | Prune_node x ->
    Pbrt.Encoder.nested encode_pb_prune_node_kind x encoder;
    Pbrt.Encoder.key 5 Pbrt.Bytes encoder; 
  | Skip_node x ->
    Pbrt.Encoder.string x encoder;
    Pbrt.Encoder.key 6 Pbrt.Bytes encoder; 
  end

let rec encode_pb_node (v:node) encoder = 
  if node_has_id v then (
    Pbrt.Encoder.int64_as_zigzag v.id encoder;
    Pbrt.Encoder.key 1 Pbrt.Varint encoder; 
  );
  if node_has_dist_exit v then (
    Pbrt.Encoder.int64_as_zigzag v.dist_exit encoder;
    Pbrt.Encoder.key 2 Pbrt.Varint encoder; 
  );
  if node_has_wto_index v then (
    Pbrt.Encoder.int64_as_zigzag v.wto_index encoder;
    Pbrt.Encoder.key 3 Pbrt.Varint encoder; 
  );
  Pbrt.Encoder.nested (fun lst encoder ->
    Pbrt.List_util.rev_iter_with (fun x encoder ->
      Pbrt.Encoder.int64_as_zigzag x encoder;
    ) lst encoder;
  ) v.exn encoder;
  Pbrt.Encoder.key 4 Pbrt.Bytes encoder; 
  Pbrt.List_util.rev_iter_with (fun x encoder ->
    Pbrt.Encoder.nested Capture_sil.encode_pb_instr x encoder;
    Pbrt.Encoder.key 5 Pbrt.Bytes encoder; 
  ) v.instrs encoder;
  begin match v.kind with
  | Some x -> 
    Pbrt.Encoder.nested encode_pb_node_kind x encoder;
    Pbrt.Encoder.key 6 Pbrt.Bytes encoder; 
  | None -> ();
  end;
  begin match v.loc with
  | Some x -> 
    Pbrt.Encoder.nested Capture_typ.encode_pb_location x encoder;
    Pbrt.Encoder.key 7 Pbrt.Bytes encoder; 
  | None -> ();
  end;
  Pbrt.Encoder.nested (fun lst encoder ->
    Pbrt.List_util.rev_iter_with (fun x encoder ->
      Pbrt.Encoder.int64_as_zigzag x encoder;
    ) lst encoder;
  ) v.preds encoder;
  Pbrt.Encoder.key 8 Pbrt.Bytes encoder; 
  if node_has_pname v then (
    Pbrt.Encoder.int32_as_varint v.pname encoder;
    Pbrt.Encoder.key 9 Pbrt.Varint encoder; 
  );
  Pbrt.Encoder.nested (fun lst encoder ->
    Pbrt.List_util.rev_iter_with (fun x encoder ->
      Pbrt.Encoder.int64_as_zigzag x encoder;
    ) lst encoder;
  ) v.succs encoder;
  Pbrt.Encoder.key 10 Pbrt.Bytes encoder; 
  if node_has_code_block_exit v then (
    Pbrt.Encoder.int64_as_zigzag v.code_block_exit encoder;
    Pbrt.Encoder.key 11 Pbrt.Varint encoder; 
  );
  ()

let rec encode_pb_procdesc (v:procdesc) encoder = 
  begin match v.attributes with
  | Some x -> 
    Pbrt.Encoder.nested encode_pb_proc_attributes x encoder;
    Pbrt.Encoder.key 1 Pbrt.Bytes encoder; 
  | None -> ();
  end;
  Pbrt.List_util.rev_iter_with (fun x encoder ->
    Pbrt.Encoder.nested encode_pb_node x encoder;
    Pbrt.Encoder.key 2 Pbrt.Bytes encoder; 
  ) v.nodes encoder;
  if procdesc_has_nodes_num v then (
    Pbrt.Encoder.int64_as_zigzag v.nodes_num encoder;
    Pbrt.Encoder.key 3 Pbrt.Varint encoder; 
  );
  if procdesc_has_start_node v then (
    Pbrt.Encoder.int64_as_zigzag v.start_node encoder;
    Pbrt.Encoder.key 4 Pbrt.Varint encoder; 
  );
  if procdesc_has_exit_node v then (
    Pbrt.Encoder.int64_as_zigzag v.exit_node encoder;
    Pbrt.Encoder.key 5 Pbrt.Varint encoder; 
  );
  begin match v.start_node_detached with
  | Some x -> 
    Pbrt.Encoder.nested encode_pb_node x encoder;
    Pbrt.Encoder.key 6 Pbrt.Bytes encoder; 
  | None -> ();
  end;
  begin match v.exit_node_detached with
  | Some x -> 
    Pbrt.Encoder.nested encode_pb_node x encoder;
    Pbrt.Encoder.key 7 Pbrt.Bytes encoder; 
  | None -> ();
  end;
  ()

let rec encode_pb_proc_attributes_row (v:proc_attributes_row) encoder = 
  if proc_attributes_row_has_schema_minor v then (
    Pbrt.Encoder.int32_as_varint v.schema_minor encoder;
    Pbrt.Encoder.key 1 Pbrt.Varint encoder; 
  );
  begin match v.tables with
  | Some x -> 
    Pbrt.Encoder.nested encode_pb_tables x encoder;
    Pbrt.Encoder.key 2 Pbrt.Bytes encoder; 
  | None -> ();
  end;
  begin match v.attributes with
  | Some x -> 
    Pbrt.Encoder.nested encode_pb_proc_attributes x encoder;
    Pbrt.Encoder.key 3 Pbrt.Bytes encoder; 
  | None -> ();
  end;
  ()

let rec encode_pb_cfg_row (v:cfg_row) encoder = 
  if cfg_row_has_schema_minor v then (
    Pbrt.Encoder.int32_as_varint v.schema_minor encoder;
    Pbrt.Encoder.key 1 Pbrt.Varint encoder; 
  );
  begin match v.tables with
  | Some x -> 
    Pbrt.Encoder.nested encode_pb_tables x encoder;
    Pbrt.Encoder.key 2 Pbrt.Bytes encoder; 
  | None -> ();
  end;
  begin match v.procdesc with
  | Some x -> 
    Pbrt.Encoder.nested encode_pb_procdesc x encoder;
    Pbrt.Encoder.key 3 Pbrt.Bytes encoder; 
  | None -> ();
  end;
  ()

let rec encode_pb_procname_list_row (v:procname_list_row) encoder = 
  if procname_list_row_has_schema_minor v then (
    Pbrt.Encoder.int32_as_varint v.schema_minor encoder;
    Pbrt.Encoder.key 1 Pbrt.Varint encoder; 
  );
  begin match v.tables with
  | Some x -> 
    Pbrt.Encoder.nested encode_pb_tables x encoder;
    Pbrt.Encoder.key 2 Pbrt.Bytes encoder; 
  | None -> ();
  end;
  Pbrt.Encoder.nested (fun lst encoder ->
    Pbrt.List_util.rev_iter_with (fun x encoder ->
      Pbrt.Encoder.int32_as_varint x encoder;
    ) lst encoder;
  ) v.procnames encoder;
  Pbrt.Encoder.key 3 Pbrt.Bytes encoder; 
  ()

let rec encode_pb_tenv_entry (v:tenv_entry) encoder = 
  if tenv_entry_has_name v then (
    Pbrt.Encoder.int32_as_varint v.name encoder;
    Pbrt.Encoder.key 1 Pbrt.Varint encoder; 
  );
  begin match v.def with
  | Some x -> 
    Pbrt.Encoder.nested Capture_sil.encode_pb_struct_def x encoder;
    Pbrt.Encoder.key 2 Pbrt.Bytes encoder; 
  | None -> ();
  end;
  ()

let rec encode_pb_tenv_row (v:tenv_row) encoder = 
  if tenv_row_has_schema_minor v then (
    Pbrt.Encoder.int32_as_varint v.schema_minor encoder;
    Pbrt.Encoder.key 1 Pbrt.Varint encoder; 
  );
  begin match v.tables with
  | Some x -> 
    Pbrt.Encoder.nested encode_pb_tables x encoder;
    Pbrt.Encoder.key 2 Pbrt.Bytes encoder; 
  | None -> ();
  end;
  Pbrt.List_util.rev_iter_with (fun x encoder ->
    Pbrt.Encoder.nested encode_pb_tenv_entry x encoder;
    Pbrt.Encoder.key 3 Pbrt.Bytes encoder; 
  ) v.entries encoder;
  ()

let rec encode_pb_integer_widths_row (v:integer_widths_row) encoder = 
  if integer_widths_row_has_schema_minor v then (
    Pbrt.Encoder.int32_as_varint v.schema_minor encoder;
    Pbrt.Encoder.key 1 Pbrt.Varint encoder; 
  );
  if integer_widths_row_has_char_width v then (
    Pbrt.Encoder.int64_as_zigzag v.char_width encoder;
    Pbrt.Encoder.key 2 Pbrt.Varint encoder; 
  );
  if integer_widths_row_has_short_width v then (
    Pbrt.Encoder.int64_as_zigzag v.short_width encoder;
    Pbrt.Encoder.key 3 Pbrt.Varint encoder; 
  );
  if integer_widths_row_has_int_width v then (
    Pbrt.Encoder.int64_as_zigzag v.int_width encoder;
    Pbrt.Encoder.key 4 Pbrt.Varint encoder; 
  );
  if integer_widths_row_has_long_width v then (
    Pbrt.Encoder.int64_as_zigzag v.long_width encoder;
    Pbrt.Encoder.key 5 Pbrt.Varint encoder; 
  );
  if integer_widths_row_has_longlong_width v then (
    Pbrt.Encoder.int64_as_zigzag v.longlong_width encoder;
    Pbrt.Encoder.key 6 Pbrt.Varint encoder; 
  );
  ()

[@@@ocaml.warning "-23-27-30-39"]

(** {2 Protobuf Decoding} *)

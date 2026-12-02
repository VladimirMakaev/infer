[@@@ocaml.warning "-23-27-30-39-44"]

type ident_name =
  | Primed of bool
  | Normal of bool
  | Footprint of bool
  | Spec of bool
  | From_string of string

type ident = {
  mutable _presence: Pbrt.Bitfield.t; (** presence for 2 fields *)
  mutable kind : int32;
  mutable name : ident_name option;
  mutable stamp : int64;
}

type abduced_retvar = {
  mutable _presence: Pbrt.Bitfield.t; (** presence for 1 fields *)
  mutable proc : int32;
  mutable loc : Capture_typ.location option;
}

type abduced_ref_param = {
  mutable _presence: Pbrt.Bitfield.t; (** presence for 2 fields *)
  mutable proc : int32;
  mutable index : int64;
  mutable loc : Capture_typ.location option;
}

type global_var = {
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

type pvar = {
  mutable _presence: Pbrt.Bitfield.t; (** presence for 2 fields *)
  mutable pv_hash : int64;
  mutable pv_name : Capture_typ.mangled option;
  mutable pv_kind : pvar_kind option;
  mutable pv_tmp_id : ident option;
  mutable pv_is_syntactic : bool;
}

type captured_data = {
  mutable _presence: Pbrt.Bitfield.t; (** presence for 2 fields *)
  mutable capture_mode : int32;
  mutable is_function_pointer : bool;
}

type fieldname = {
  mutable _presence: Pbrt.Bitfield.t; (** presence for 3 fields *)
  mutable class_name : int32;
  mutable field_name : string;
  mutable captured_data : captured_data option;
  mutable is_weak : bool;
}

type captured_info = {
  mutable _presence: Pbrt.Bitfield.t; (** presence for 1 fields *)
  mutable loc : Capture_typ.location option;
  mutable is_formal : int32;
}

type context_info = {
  mutable _presence: Pbrt.Bitfield.t; (** presence for 2 fields *)
  mutable is_checked_for_null : bool;
  mutable is_internal_pointer_of : int32;
}

type captured_var = {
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

type binop = {
  mutable _presence: Pbrt.Bitfield.t; (** presence for 2 fields *)
  mutable code : int32;
  mutable ikind : int32;
}

type name_list = {
  mutable names : int32 list;
}

type subtype_t =
  | Exact of bool
  | Subtypes of name_list

type subtype = {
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

and un_op = {
  mutable _presence: Pbrt.Bitfield.t; (** presence for 2 fields *)
  mutable op : int32;
  mutable arg : exp option;
  mutable typ : int32;
}

and bin_op = {
  mutable op : binop option;
  mutable lhs : exp option;
  mutable rhs : exp option;
}

and closure = {
  mutable _presence: Pbrt.Bitfield.t; (** presence for 1 fields *)
  mutable name : int32;
  mutable captured_vars : closure_capture list;
}

and closure_capture = {
  mutable exp : exp option;
  mutable var : captured_var option;
}

and cast = {
  mutable _presence: Pbrt.Bitfield.t; (** presence for 1 fields *)
  mutable typ : int32;
  mutable arg : exp option;
}

and lfield = {
  mutable _presence: Pbrt.Bitfield.t; (** presence for 2 fields *)
  mutable obj : exp option;
  mutable is_implicit : bool;
  mutable field : fieldname option;
  mutable typ : int32;
}

and lindex = {
  mutable arr : exp option;
  mutable index : exp option;
}

and sizeof = {
  mutable _presence: Pbrt.Bitfield.t; (** presence for 3 fields *)
  mutable typ : int32;
  mutable nbytes : int64;
  mutable dynamic_length : exp option;
  mutable subtype : subtype option;
  mutable nullable : bool;
}

type call_flags = {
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

type load = {
  mutable _presence: Pbrt.Bitfield.t; (** presence for 1 fields *)
  mutable id : ident option;
  mutable addr : exp option;
  mutable typ : int32;
  mutable loc : Capture_typ.location option;
}

type store = {
  mutable _presence: Pbrt.Bitfield.t; (** presence for 1 fields *)
  mutable lhs : exp option;
  mutable typ : int32;
  mutable rhs : exp option;
  mutable loc : Capture_typ.location option;
}

type prune = {
  mutable _presence: Pbrt.Bitfield.t; (** presence for 2 fields *)
  mutable cond : exp option;
  mutable loc : Capture_typ.location option;
  mutable is_then_branch : bool;
  mutable if_kind : int32;
}

type call_arg = {
  mutable _presence: Pbrt.Bitfield.t; (** presence for 1 fields *)
  mutable exp : exp option;
  mutable typ : int32;
}

type call = {
  mutable _presence: Pbrt.Bitfield.t; (** presence for 1 fields *)
  mutable ret_id : ident option;
  mutable ret_typ : int32;
  mutable callee : exp option;
  mutable args : call_arg list;
  mutable loc : Capture_typ.location option;
  mutable flags : call_flags option;
}

type try_loc = {
  mutable _presence: Pbrt.Bitfield.t; (** presence for 1 fields *)
  mutable try_id : int64;
  mutable loc : Capture_typ.location option;
}

type exit_scope = {
  mutable vars : var list;
  mutable loc : Capture_typ.location option;
}

type nullify = {
  mutable pvar : pvar option;
  mutable loc : Capture_typ.location option;
}

type variable_lifetime_begins = {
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

type struct_field = {
  mutable _presence: Pbrt.Bitfield.t; (** presence for 1 fields *)
  mutable name : fieldname option;
  mutable typ : int32;
  mutable annot : Capture_typ.annot_item option;
  mutable objc_property_attributes : int32 list;
}

type cpp_class_info = {
  mutable _presence: Pbrt.Bitfield.t; (** presence for 1 fields *)
  mutable is_trivially_copyable : bool;
}

type java_class_info = {
  mutable _presence: Pbrt.Bitfield.t; (** presence for 1 fields *)
  mutable kind : int32;
  mutable loc : Capture_typ.location option;
}

type class_info =
  | No_info of bool
  | Cpp_class_info of cpp_class_info
  | Java_class_info of java_class_info
  | Hack_class_info of int32

type tenv_method = {
  mutable _presence: Pbrt.Bitfield.t; (** presence for 2 fields *)
  mutable name : int32;
  mutable llvm_offset : int64;
}

type struct_def = {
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

let default_ident_name (): ident_name = Primed (false)

let default_ident (): ident =
{
  _presence=Pbrt.Bitfield.empty;
  kind=0l;
  name=None;
  stamp=0L;
}

let default_abduced_retvar (): abduced_retvar =
{
  _presence=Pbrt.Bitfield.empty;
  proc=0l;
  loc=None;
}

let default_abduced_ref_param (): abduced_ref_param =
{
  _presence=Pbrt.Bitfield.empty;
  proc=0l;
  index=0L;
  loc=None;
}

let default_global_var (): global_var =
{
  _presence=Pbrt.Bitfield.empty;
  translation_unit=0l;
  template_args=None;
  is_constexpr=false;
  is_ice=false;
  is_pod=false;
  is_static_local=false;
  is_static_global=false;
  is_constant_array=false;
  is_const=false;
}

let default_pvar_kind (): pvar_kind = Local_var (0l)

let default_pvar (): pvar =
{
  _presence=Pbrt.Bitfield.empty;
  pv_hash=0L;
  pv_name=None;
  pv_kind=None;
  pv_tmp_id=None;
  pv_is_syntactic=false;
}

let default_captured_data (): captured_data =
{
  _presence=Pbrt.Bitfield.empty;
  capture_mode=0l;
  is_function_pointer=false;
}

let default_fieldname (): fieldname =
{
  _presence=Pbrt.Bitfield.empty;
  class_name=0l;
  field_name="";
  captured_data=None;
  is_weak=false;
}

let default_captured_info (): captured_info =
{
  _presence=Pbrt.Bitfield.empty;
  loc=None;
  is_formal=0l;
}

let default_context_info (): context_info =
{
  _presence=Pbrt.Bitfield.empty;
  is_checked_for_null=false;
  is_internal_pointer_of=0l;
}

let default_captured_var (): captured_var =
{
  _presence=Pbrt.Bitfield.empty;
  pvar=None;
  typ=0l;
  capture_mode=0l;
  captured_from=None;
  context_info=None;
}

let default_const (): const = Cint (Capture_typ.default_int_lit ())

let default_binop (): binop =
{
  _presence=Pbrt.Bitfield.empty;
  code=0l;
  ikind=0l;
}

let default_name_list (): name_list =
{
  names=[];
}

let default_subtype_t (): subtype_t = Exact (false)

let default_subtype (): subtype =
{
  _presence=Pbrt.Bitfield.empty;
  t=None;
  kind=0l;
}

let default_exp (): exp = Var (default_ident ())

let default_un_op (): un_op =
{
  _presence=Pbrt.Bitfield.empty;
  op=0l;
  arg=None;
  typ=0l;
}

let default_bin_op (): bin_op =
{
  op=None;
  lhs=None;
  rhs=None;
}

let default_closure (): closure =
{
  _presence=Pbrt.Bitfield.empty;
  name=0l;
  captured_vars=[];
}

let default_closure_capture (): closure_capture =
{
  exp=None;
  var=None;
}

let default_cast (): cast =
{
  _presence=Pbrt.Bitfield.empty;
  typ=0l;
  arg=None;
}

let default_lfield (): lfield =
{
  _presence=Pbrt.Bitfield.empty;
  obj=None;
  is_implicit=false;
  field=None;
  typ=0l;
}

let default_lindex (): lindex =
{
  arr=None;
  index=None;
}

let default_sizeof (): sizeof =
{
  _presence=Pbrt.Bitfield.empty;
  typ=0l;
  nbytes=0L;
  dynamic_length=None;
  subtype=None;
  nullable=false;
}

let default_call_flags (): call_flags =
{
  _presence=Pbrt.Bitfield.empty;
  cf_assign_last_arg=false;
  cf_injected_destructor=false;
  cf_interface=false;
  cf_is_objc_block=false;
  cf_is_objc_getter_setter=false;
  cf_virtual=false;
  cf_return_null_checked=false;
  cf_caller_ret_annots=None;
}

let default_var (): var = Logical_var (default_ident ())

let default_load (): load =
{
  _presence=Pbrt.Bitfield.empty;
  id=None;
  addr=None;
  typ=0l;
  loc=None;
}

let default_store (): store =
{
  _presence=Pbrt.Bitfield.empty;
  lhs=None;
  typ=0l;
  rhs=None;
  loc=None;
}

let default_prune (): prune =
{
  _presence=Pbrt.Bitfield.empty;
  cond=None;
  loc=None;
  is_then_branch=false;
  if_kind=0l;
}

let default_call_arg (): call_arg =
{
  _presence=Pbrt.Bitfield.empty;
  exp=None;
  typ=0l;
}

let default_call (): call =
{
  _presence=Pbrt.Bitfield.empty;
  ret_id=None;
  ret_typ=0l;
  callee=None;
  args=[];
  loc=None;
  flags=None;
}

let default_try_loc (): try_loc =
{
  _presence=Pbrt.Bitfield.empty;
  try_id=0L;
  loc=None;
}

let default_exit_scope (): exit_scope =
{
  vars=[];
  loc=None;
}

let default_nullify (): nullify =
{
  pvar=None;
  loc=None;
}

let default_variable_lifetime_begins (): variable_lifetime_begins =
{
  _presence=Pbrt.Bitfield.empty;
  pvar=None;
  typ=0l;
  loc=None;
  is_cpp_structured_binding=false;
}

let default_metadata (): metadata = Abstract (Capture_typ.default_location ())

let default_instr (): instr = Load (default_load ())

let default_struct_field (): struct_field =
{
  _presence=Pbrt.Bitfield.empty;
  name=None;
  typ=0l;
  annot=None;
  objc_property_attributes=[];
}

let default_cpp_class_info (): cpp_class_info =
{
  _presence=Pbrt.Bitfield.empty;
  is_trivially_copyable=false;
}

let default_java_class_info (): java_class_info =
{
  _presence=Pbrt.Bitfield.empty;
  kind=0l;
  loc=None;
}

let default_class_info (): class_info = No_info (false)

let default_tenv_method (): tenv_method =
{
  _presence=Pbrt.Bitfield.empty;
  name=0l;
  llvm_offset=0L;
}

let default_struct_def (): struct_def =
{
  _presence=Pbrt.Bitfield.empty;
  fields=[];
  statics=[];
  supers=[];
  objc_protocols=[];
  methods=[];
  exported_objc_methods=[];
  annots=None;
  class_info=None;
  dummy=false;
  source_file=0l;
}


(** {2 Make functions} *)

let[@inline] ident_has_kind (self:ident) : bool = (Pbrt.Bitfield.get self._presence 0)
let[@inline] ident_has_name (self:ident) : bool = self.name != None
let[@inline] ident_has_stamp (self:ident) : bool = (Pbrt.Bitfield.get self._presence 1)

let[@inline] ident_set_kind (self:ident) (x:int32) : unit =
  self._presence <- (Pbrt.Bitfield.set self._presence 0); self.kind <- x
let[@inline] ident_set_name (self:ident) (x:ident_name) : unit =
  self.name <- Some x
let[@inline] ident_set_stamp (self:ident) (x:int64) : unit =
  self._presence <- (Pbrt.Bitfield.set self._presence 1); self.stamp <- x

let copy_ident (self:ident) : ident =
  { self with kind = self.kind }

let make_ident 
  ?(kind:int32 option)
  ?(name:ident_name option)
  ?(stamp:int64 option)
  () : ident  =
  let _res = default_ident () in
  (match kind with
  | None -> ()
  | Some v -> ident_set_kind _res v);
  (match name with
  | None -> ()
  | Some v -> ident_set_name _res v);
  (match stamp with
  | None -> ()
  | Some v -> ident_set_stamp _res v);
  _res

let[@inline] abduced_retvar_has_proc (self:abduced_retvar) : bool = (Pbrt.Bitfield.get self._presence 0)
let[@inline] abduced_retvar_has_loc (self:abduced_retvar) : bool = self.loc != None

let[@inline] abduced_retvar_set_proc (self:abduced_retvar) (x:int32) : unit =
  self._presence <- (Pbrt.Bitfield.set self._presence 0); self.proc <- x
let[@inline] abduced_retvar_set_loc (self:abduced_retvar) (x:Capture_typ.location) : unit =
  self.loc <- Some x

let copy_abduced_retvar (self:abduced_retvar) : abduced_retvar =
  { self with proc = self.proc }

let make_abduced_retvar 
  ?(proc:int32 option)
  ?(loc:Capture_typ.location option)
  () : abduced_retvar  =
  let _res = default_abduced_retvar () in
  (match proc with
  | None -> ()
  | Some v -> abduced_retvar_set_proc _res v);
  (match loc with
  | None -> ()
  | Some v -> abduced_retvar_set_loc _res v);
  _res

let[@inline] abduced_ref_param_has_proc (self:abduced_ref_param) : bool = (Pbrt.Bitfield.get self._presence 0)
let[@inline] abduced_ref_param_has_index (self:abduced_ref_param) : bool = (Pbrt.Bitfield.get self._presence 1)
let[@inline] abduced_ref_param_has_loc (self:abduced_ref_param) : bool = self.loc != None

let[@inline] abduced_ref_param_set_proc (self:abduced_ref_param) (x:int32) : unit =
  self._presence <- (Pbrt.Bitfield.set self._presence 0); self.proc <- x
let[@inline] abduced_ref_param_set_index (self:abduced_ref_param) (x:int64) : unit =
  self._presence <- (Pbrt.Bitfield.set self._presence 1); self.index <- x
let[@inline] abduced_ref_param_set_loc (self:abduced_ref_param) (x:Capture_typ.location) : unit =
  self.loc <- Some x

let copy_abduced_ref_param (self:abduced_ref_param) : abduced_ref_param =
  { self with proc = self.proc }

let make_abduced_ref_param 
  ?(proc:int32 option)
  ?(index:int64 option)
  ?(loc:Capture_typ.location option)
  () : abduced_ref_param  =
  let _res = default_abduced_ref_param () in
  (match proc with
  | None -> ()
  | Some v -> abduced_ref_param_set_proc _res v);
  (match index with
  | None -> ()
  | Some v -> abduced_ref_param_set_index _res v);
  (match loc with
  | None -> ()
  | Some v -> abduced_ref_param_set_loc _res v);
  _res

let[@inline] global_var_has_translation_unit (self:global_var) : bool = (Pbrt.Bitfield.get self._presence 0)
let[@inline] global_var_has_template_args (self:global_var) : bool = self.template_args != None
let[@inline] global_var_has_is_constexpr (self:global_var) : bool = (Pbrt.Bitfield.get self._presence 1)
let[@inline] global_var_has_is_ice (self:global_var) : bool = (Pbrt.Bitfield.get self._presence 2)
let[@inline] global_var_has_is_pod (self:global_var) : bool = (Pbrt.Bitfield.get self._presence 3)
let[@inline] global_var_has_is_static_local (self:global_var) : bool = (Pbrt.Bitfield.get self._presence 4)
let[@inline] global_var_has_is_static_global (self:global_var) : bool = (Pbrt.Bitfield.get self._presence 5)
let[@inline] global_var_has_is_constant_array (self:global_var) : bool = (Pbrt.Bitfield.get self._presence 6)
let[@inline] global_var_has_is_const (self:global_var) : bool = (Pbrt.Bitfield.get self._presence 7)

let[@inline] global_var_set_translation_unit (self:global_var) (x:int32) : unit =
  self._presence <- (Pbrt.Bitfield.set self._presence 0); self.translation_unit <- x
let[@inline] global_var_set_template_args (self:global_var) (x:Capture_typ.template_spec) : unit =
  self.template_args <- Some x
let[@inline] global_var_set_is_constexpr (self:global_var) (x:bool) : unit =
  self._presence <- (Pbrt.Bitfield.set self._presence 1); self.is_constexpr <- x
let[@inline] global_var_set_is_ice (self:global_var) (x:bool) : unit =
  self._presence <- (Pbrt.Bitfield.set self._presence 2); self.is_ice <- x
let[@inline] global_var_set_is_pod (self:global_var) (x:bool) : unit =
  self._presence <- (Pbrt.Bitfield.set self._presence 3); self.is_pod <- x
let[@inline] global_var_set_is_static_local (self:global_var) (x:bool) : unit =
  self._presence <- (Pbrt.Bitfield.set self._presence 4); self.is_static_local <- x
let[@inline] global_var_set_is_static_global (self:global_var) (x:bool) : unit =
  self._presence <- (Pbrt.Bitfield.set self._presence 5); self.is_static_global <- x
let[@inline] global_var_set_is_constant_array (self:global_var) (x:bool) : unit =
  self._presence <- (Pbrt.Bitfield.set self._presence 6); self.is_constant_array <- x
let[@inline] global_var_set_is_const (self:global_var) (x:bool) : unit =
  self._presence <- (Pbrt.Bitfield.set self._presence 7); self.is_const <- x

let copy_global_var (self:global_var) : global_var =
  { self with translation_unit = self.translation_unit }

let make_global_var 
  ?(translation_unit:int32 option)
  ?(template_args:Capture_typ.template_spec option)
  ?(is_constexpr:bool option)
  ?(is_ice:bool option)
  ?(is_pod:bool option)
  ?(is_static_local:bool option)
  ?(is_static_global:bool option)
  ?(is_constant_array:bool option)
  ?(is_const:bool option)
  () : global_var  =
  let _res = default_global_var () in
  (match translation_unit with
  | None -> ()
  | Some v -> global_var_set_translation_unit _res v);
  (match template_args with
  | None -> ()
  | Some v -> global_var_set_template_args _res v);
  (match is_constexpr with
  | None -> ()
  | Some v -> global_var_set_is_constexpr _res v);
  (match is_ice with
  | None -> ()
  | Some v -> global_var_set_is_ice _res v);
  (match is_pod with
  | None -> ()
  | Some v -> global_var_set_is_pod _res v);
  (match is_static_local with
  | None -> ()
  | Some v -> global_var_set_is_static_local _res v);
  (match is_static_global with
  | None -> ()
  | Some v -> global_var_set_is_static_global _res v);
  (match is_constant_array with
  | None -> ()
  | Some v -> global_var_set_is_constant_array _res v);
  (match is_const with
  | None -> ()
  | Some v -> global_var_set_is_const _res v);
  _res

let[@inline] pvar_has_pv_hash (self:pvar) : bool = (Pbrt.Bitfield.get self._presence 0)
let[@inline] pvar_has_pv_name (self:pvar) : bool = self.pv_name != None
let[@inline] pvar_has_pv_kind (self:pvar) : bool = self.pv_kind != None
let[@inline] pvar_has_pv_tmp_id (self:pvar) : bool = self.pv_tmp_id != None
let[@inline] pvar_has_pv_is_syntactic (self:pvar) : bool = (Pbrt.Bitfield.get self._presence 1)

let[@inline] pvar_set_pv_hash (self:pvar) (x:int64) : unit =
  self._presence <- (Pbrt.Bitfield.set self._presence 0); self.pv_hash <- x
let[@inline] pvar_set_pv_name (self:pvar) (x:Capture_typ.mangled) : unit =
  self.pv_name <- Some x
let[@inline] pvar_set_pv_kind (self:pvar) (x:pvar_kind) : unit =
  self.pv_kind <- Some x
let[@inline] pvar_set_pv_tmp_id (self:pvar) (x:ident) : unit =
  self.pv_tmp_id <- Some x
let[@inline] pvar_set_pv_is_syntactic (self:pvar) (x:bool) : unit =
  self._presence <- (Pbrt.Bitfield.set self._presence 1); self.pv_is_syntactic <- x

let copy_pvar (self:pvar) : pvar =
  { self with pv_hash = self.pv_hash }

let make_pvar 
  ?(pv_hash:int64 option)
  ?(pv_name:Capture_typ.mangled option)
  ?(pv_kind:pvar_kind option)
  ?(pv_tmp_id:ident option)
  ?(pv_is_syntactic:bool option)
  () : pvar  =
  let _res = default_pvar () in
  (match pv_hash with
  | None -> ()
  | Some v -> pvar_set_pv_hash _res v);
  (match pv_name with
  | None -> ()
  | Some v -> pvar_set_pv_name _res v);
  (match pv_kind with
  | None -> ()
  | Some v -> pvar_set_pv_kind _res v);
  (match pv_tmp_id with
  | None -> ()
  | Some v -> pvar_set_pv_tmp_id _res v);
  (match pv_is_syntactic with
  | None -> ()
  | Some v -> pvar_set_pv_is_syntactic _res v);
  _res

let[@inline] captured_data_has_capture_mode (self:captured_data) : bool = (Pbrt.Bitfield.get self._presence 0)
let[@inline] captured_data_has_is_function_pointer (self:captured_data) : bool = (Pbrt.Bitfield.get self._presence 1)

let[@inline] captured_data_set_capture_mode (self:captured_data) (x:int32) : unit =
  self._presence <- (Pbrt.Bitfield.set self._presence 0); self.capture_mode <- x
let[@inline] captured_data_set_is_function_pointer (self:captured_data) (x:bool) : unit =
  self._presence <- (Pbrt.Bitfield.set self._presence 1); self.is_function_pointer <- x

let copy_captured_data (self:captured_data) : captured_data =
  { self with capture_mode = self.capture_mode }

let make_captured_data 
  ?(capture_mode:int32 option)
  ?(is_function_pointer:bool option)
  () : captured_data  =
  let _res = default_captured_data () in
  (match capture_mode with
  | None -> ()
  | Some v -> captured_data_set_capture_mode _res v);
  (match is_function_pointer with
  | None -> ()
  | Some v -> captured_data_set_is_function_pointer _res v);
  _res

let[@inline] fieldname_has_class_name (self:fieldname) : bool = (Pbrt.Bitfield.get self._presence 0)
let[@inline] fieldname_has_field_name (self:fieldname) : bool = (Pbrt.Bitfield.get self._presence 1)
let[@inline] fieldname_has_captured_data (self:fieldname) : bool = self.captured_data != None
let[@inline] fieldname_has_is_weak (self:fieldname) : bool = (Pbrt.Bitfield.get self._presence 2)

let[@inline] fieldname_set_class_name (self:fieldname) (x:int32) : unit =
  self._presence <- (Pbrt.Bitfield.set self._presence 0); self.class_name <- x
let[@inline] fieldname_set_field_name (self:fieldname) (x:string) : unit =
  self._presence <- (Pbrt.Bitfield.set self._presence 1); self.field_name <- x
let[@inline] fieldname_set_captured_data (self:fieldname) (x:captured_data) : unit =
  self.captured_data <- Some x
let[@inline] fieldname_set_is_weak (self:fieldname) (x:bool) : unit =
  self._presence <- (Pbrt.Bitfield.set self._presence 2); self.is_weak <- x

let copy_fieldname (self:fieldname) : fieldname =
  { self with class_name = self.class_name }

let make_fieldname 
  ?(class_name:int32 option)
  ?(field_name:string option)
  ?(captured_data:captured_data option)
  ?(is_weak:bool option)
  () : fieldname  =
  let _res = default_fieldname () in
  (match class_name with
  | None -> ()
  | Some v -> fieldname_set_class_name _res v);
  (match field_name with
  | None -> ()
  | Some v -> fieldname_set_field_name _res v);
  (match captured_data with
  | None -> ()
  | Some v -> fieldname_set_captured_data _res v);
  (match is_weak with
  | None -> ()
  | Some v -> fieldname_set_is_weak _res v);
  _res

let[@inline] captured_info_has_loc (self:captured_info) : bool = self.loc != None
let[@inline] captured_info_has_is_formal (self:captured_info) : bool = (Pbrt.Bitfield.get self._presence 0)

let[@inline] captured_info_set_loc (self:captured_info) (x:Capture_typ.location) : unit =
  self.loc <- Some x
let[@inline] captured_info_set_is_formal (self:captured_info) (x:int32) : unit =
  self._presence <- (Pbrt.Bitfield.set self._presence 0); self.is_formal <- x

let copy_captured_info (self:captured_info) : captured_info =
  { self with loc = self.loc }

let make_captured_info 
  ?(loc:Capture_typ.location option)
  ?(is_formal:int32 option)
  () : captured_info  =
  let _res = default_captured_info () in
  (match loc with
  | None -> ()
  | Some v -> captured_info_set_loc _res v);
  (match is_formal with
  | None -> ()
  | Some v -> captured_info_set_is_formal _res v);
  _res

let[@inline] context_info_has_is_checked_for_null (self:context_info) : bool = (Pbrt.Bitfield.get self._presence 0)
let[@inline] context_info_has_is_internal_pointer_of (self:context_info) : bool = (Pbrt.Bitfield.get self._presence 1)

let[@inline] context_info_set_is_checked_for_null (self:context_info) (x:bool) : unit =
  self._presence <- (Pbrt.Bitfield.set self._presence 0); self.is_checked_for_null <- x
let[@inline] context_info_set_is_internal_pointer_of (self:context_info) (x:int32) : unit =
  self._presence <- (Pbrt.Bitfield.set self._presence 1); self.is_internal_pointer_of <- x

let copy_context_info (self:context_info) : context_info =
  { self with is_checked_for_null = self.is_checked_for_null }

let make_context_info 
  ?(is_checked_for_null:bool option)
  ?(is_internal_pointer_of:int32 option)
  () : context_info  =
  let _res = default_context_info () in
  (match is_checked_for_null with
  | None -> ()
  | Some v -> context_info_set_is_checked_for_null _res v);
  (match is_internal_pointer_of with
  | None -> ()
  | Some v -> context_info_set_is_internal_pointer_of _res v);
  _res

let[@inline] captured_var_has_pvar (self:captured_var) : bool = self.pvar != None
let[@inline] captured_var_has_typ (self:captured_var) : bool = (Pbrt.Bitfield.get self._presence 0)
let[@inline] captured_var_has_capture_mode (self:captured_var) : bool = (Pbrt.Bitfield.get self._presence 1)
let[@inline] captured_var_has_captured_from (self:captured_var) : bool = self.captured_from != None
let[@inline] captured_var_has_context_info (self:captured_var) : bool = self.context_info != None

let[@inline] captured_var_set_pvar (self:captured_var) (x:pvar) : unit =
  self.pvar <- Some x
let[@inline] captured_var_set_typ (self:captured_var) (x:int32) : unit =
  self._presence <- (Pbrt.Bitfield.set self._presence 0); self.typ <- x
let[@inline] captured_var_set_capture_mode (self:captured_var) (x:int32) : unit =
  self._presence <- (Pbrt.Bitfield.set self._presence 1); self.capture_mode <- x
let[@inline] captured_var_set_captured_from (self:captured_var) (x:captured_info) : unit =
  self.captured_from <- Some x
let[@inline] captured_var_set_context_info (self:captured_var) (x:context_info) : unit =
  self.context_info <- Some x

let copy_captured_var (self:captured_var) : captured_var =
  { self with pvar = self.pvar }

let make_captured_var 
  ?(pvar:pvar option)
  ?(typ:int32 option)
  ?(capture_mode:int32 option)
  ?(captured_from:captured_info option)
  ?(context_info:context_info option)
  () : captured_var  =
  let _res = default_captured_var () in
  (match pvar with
  | None -> ()
  | Some v -> captured_var_set_pvar _res v);
  (match typ with
  | None -> ()
  | Some v -> captured_var_set_typ _res v);
  (match capture_mode with
  | None -> ()
  | Some v -> captured_var_set_capture_mode _res v);
  (match captured_from with
  | None -> ()
  | Some v -> captured_var_set_captured_from _res v);
  (match context_info with
  | None -> ()
  | Some v -> captured_var_set_context_info _res v);
  _res

let[@inline] binop_has_code (self:binop) : bool = (Pbrt.Bitfield.get self._presence 0)
let[@inline] binop_has_ikind (self:binop) : bool = (Pbrt.Bitfield.get self._presence 1)

let[@inline] binop_set_code (self:binop) (x:int32) : unit =
  self._presence <- (Pbrt.Bitfield.set self._presence 0); self.code <- x
let[@inline] binop_set_ikind (self:binop) (x:int32) : unit =
  self._presence <- (Pbrt.Bitfield.set self._presence 1); self.ikind <- x

let copy_binop (self:binop) : binop =
  { self with code = self.code }

let make_binop 
  ?(code:int32 option)
  ?(ikind:int32 option)
  () : binop  =
  let _res = default_binop () in
  (match code with
  | None -> ()
  | Some v -> binop_set_code _res v);
  (match ikind with
  | None -> ()
  | Some v -> binop_set_ikind _res v);
  _res


let[@inline] name_list_set_names (self:name_list) (x:int32 list) : unit =
  self.names <- x

let copy_name_list (self:name_list) : name_list =
  { self with names = self.names }

let make_name_list 
  ?(names=[])
  () : name_list  =
  let _res = default_name_list () in
  name_list_set_names _res names;
  _res

let[@inline] subtype_has_t (self:subtype) : bool = self.t != None
let[@inline] subtype_has_kind (self:subtype) : bool = (Pbrt.Bitfield.get self._presence 0)

let[@inline] subtype_set_t (self:subtype) (x:subtype_t) : unit =
  self.t <- Some x
let[@inline] subtype_set_kind (self:subtype) (x:int32) : unit =
  self._presence <- (Pbrt.Bitfield.set self._presence 0); self.kind <- x

let copy_subtype (self:subtype) : subtype =
  { self with t = self.t }

let make_subtype 
  ?(t:subtype_t option)
  ?(kind:int32 option)
  () : subtype  =
  let _res = default_subtype () in
  (match t with
  | None -> ()
  | Some v -> subtype_set_t _res v);
  (match kind with
  | None -> ()
  | Some v -> subtype_set_kind _res v);
  _res

let[@inline] un_op_has_op (self:un_op) : bool = (Pbrt.Bitfield.get self._presence 0)
let[@inline] un_op_has_arg (self:un_op) : bool = self.arg != None
let[@inline] un_op_has_typ (self:un_op) : bool = (Pbrt.Bitfield.get self._presence 1)

let[@inline] un_op_set_op (self:un_op) (x:int32) : unit =
  self._presence <- (Pbrt.Bitfield.set self._presence 0); self.op <- x
let[@inline] un_op_set_arg (self:un_op) (x:exp) : unit =
  self.arg <- Some x
let[@inline] un_op_set_typ (self:un_op) (x:int32) : unit =
  self._presence <- (Pbrt.Bitfield.set self._presence 1); self.typ <- x

let copy_un_op (self:un_op) : un_op =
  { self with op = self.op }

let make_un_op 
  ?(op:int32 option)
  ?(arg:exp option)
  ?(typ:int32 option)
  () : un_op  =
  let _res = default_un_op () in
  (match op with
  | None -> ()
  | Some v -> un_op_set_op _res v);
  (match arg with
  | None -> ()
  | Some v -> un_op_set_arg _res v);
  (match typ with
  | None -> ()
  | Some v -> un_op_set_typ _res v);
  _res

let[@inline] bin_op_has_op (self:bin_op) : bool = self.op != None
let[@inline] bin_op_has_lhs (self:bin_op) : bool = self.lhs != None
let[@inline] bin_op_has_rhs (self:bin_op) : bool = self.rhs != None

let[@inline] bin_op_set_op (self:bin_op) (x:binop) : unit =
  self.op <- Some x
let[@inline] bin_op_set_lhs (self:bin_op) (x:exp) : unit =
  self.lhs <- Some x
let[@inline] bin_op_set_rhs (self:bin_op) (x:exp) : unit =
  self.rhs <- Some x

let copy_bin_op (self:bin_op) : bin_op =
  { self with op = self.op }

let make_bin_op 
  ?(op:binop option)
  ?(lhs:exp option)
  ?(rhs:exp option)
  () : bin_op  =
  let _res = default_bin_op () in
  (match op with
  | None -> ()
  | Some v -> bin_op_set_op _res v);
  (match lhs with
  | None -> ()
  | Some v -> bin_op_set_lhs _res v);
  (match rhs with
  | None -> ()
  | Some v -> bin_op_set_rhs _res v);
  _res

let[@inline] closure_has_name (self:closure) : bool = (Pbrt.Bitfield.get self._presence 0)

let[@inline] closure_set_name (self:closure) (x:int32) : unit =
  self._presence <- (Pbrt.Bitfield.set self._presence 0); self.name <- x
let[@inline] closure_set_captured_vars (self:closure) (x:closure_capture list) : unit =
  self.captured_vars <- x

let copy_closure (self:closure) : closure =
  { self with name = self.name }

let make_closure 
  ?(name:int32 option)
  ?(captured_vars=[])
  () : closure  =
  let _res = default_closure () in
  (match name with
  | None -> ()
  | Some v -> closure_set_name _res v);
  closure_set_captured_vars _res captured_vars;
  _res

let[@inline] closure_capture_has_exp (self:closure_capture) : bool = self.exp != None
let[@inline] closure_capture_has_var (self:closure_capture) : bool = self.var != None

let[@inline] closure_capture_set_exp (self:closure_capture) (x:exp) : unit =
  self.exp <- Some x
let[@inline] closure_capture_set_var (self:closure_capture) (x:captured_var) : unit =
  self.var <- Some x

let copy_closure_capture (self:closure_capture) : closure_capture =
  { self with exp = self.exp }

let make_closure_capture 
  ?(exp:exp option)
  ?(var:captured_var option)
  () : closure_capture  =
  let _res = default_closure_capture () in
  (match exp with
  | None -> ()
  | Some v -> closure_capture_set_exp _res v);
  (match var with
  | None -> ()
  | Some v -> closure_capture_set_var _res v);
  _res

let[@inline] cast_has_typ (self:cast) : bool = (Pbrt.Bitfield.get self._presence 0)
let[@inline] cast_has_arg (self:cast) : bool = self.arg != None

let[@inline] cast_set_typ (self:cast) (x:int32) : unit =
  self._presence <- (Pbrt.Bitfield.set self._presence 0); self.typ <- x
let[@inline] cast_set_arg (self:cast) (x:exp) : unit =
  self.arg <- Some x

let copy_cast (self:cast) : cast =
  { self with typ = self.typ }

let make_cast 
  ?(typ:int32 option)
  ?(arg:exp option)
  () : cast  =
  let _res = default_cast () in
  (match typ with
  | None -> ()
  | Some v -> cast_set_typ _res v);
  (match arg with
  | None -> ()
  | Some v -> cast_set_arg _res v);
  _res

let[@inline] lfield_has_obj (self:lfield) : bool = self.obj != None
let[@inline] lfield_has_is_implicit (self:lfield) : bool = (Pbrt.Bitfield.get self._presence 0)
let[@inline] lfield_has_field (self:lfield) : bool = self.field != None
let[@inline] lfield_has_typ (self:lfield) : bool = (Pbrt.Bitfield.get self._presence 1)

let[@inline] lfield_set_obj (self:lfield) (x:exp) : unit =
  self.obj <- Some x
let[@inline] lfield_set_is_implicit (self:lfield) (x:bool) : unit =
  self._presence <- (Pbrt.Bitfield.set self._presence 0); self.is_implicit <- x
let[@inline] lfield_set_field (self:lfield) (x:fieldname) : unit =
  self.field <- Some x
let[@inline] lfield_set_typ (self:lfield) (x:int32) : unit =
  self._presence <- (Pbrt.Bitfield.set self._presence 1); self.typ <- x

let copy_lfield (self:lfield) : lfield =
  { self with obj = self.obj }

let make_lfield 
  ?(obj:exp option)
  ?(is_implicit:bool option)
  ?(field:fieldname option)
  ?(typ:int32 option)
  () : lfield  =
  let _res = default_lfield () in
  (match obj with
  | None -> ()
  | Some v -> lfield_set_obj _res v);
  (match is_implicit with
  | None -> ()
  | Some v -> lfield_set_is_implicit _res v);
  (match field with
  | None -> ()
  | Some v -> lfield_set_field _res v);
  (match typ with
  | None -> ()
  | Some v -> lfield_set_typ _res v);
  _res

let[@inline] lindex_has_arr (self:lindex) : bool = self.arr != None
let[@inline] lindex_has_index (self:lindex) : bool = self.index != None

let[@inline] lindex_set_arr (self:lindex) (x:exp) : unit =
  self.arr <- Some x
let[@inline] lindex_set_index (self:lindex) (x:exp) : unit =
  self.index <- Some x

let copy_lindex (self:lindex) : lindex =
  { self with arr = self.arr }

let make_lindex 
  ?(arr:exp option)
  ?(index:exp option)
  () : lindex  =
  let _res = default_lindex () in
  (match arr with
  | None -> ()
  | Some v -> lindex_set_arr _res v);
  (match index with
  | None -> ()
  | Some v -> lindex_set_index _res v);
  _res

let[@inline] sizeof_has_typ (self:sizeof) : bool = (Pbrt.Bitfield.get self._presence 0)
let[@inline] sizeof_has_nbytes (self:sizeof) : bool = (Pbrt.Bitfield.get self._presence 1)
let[@inline] sizeof_has_dynamic_length (self:sizeof) : bool = self.dynamic_length != None
let[@inline] sizeof_has_subtype (self:sizeof) : bool = self.subtype != None
let[@inline] sizeof_has_nullable (self:sizeof) : bool = (Pbrt.Bitfield.get self._presence 2)

let[@inline] sizeof_set_typ (self:sizeof) (x:int32) : unit =
  self._presence <- (Pbrt.Bitfield.set self._presence 0); self.typ <- x
let[@inline] sizeof_set_nbytes (self:sizeof) (x:int64) : unit =
  self._presence <- (Pbrt.Bitfield.set self._presence 1); self.nbytes <- x
let[@inline] sizeof_set_dynamic_length (self:sizeof) (x:exp) : unit =
  self.dynamic_length <- Some x
let[@inline] sizeof_set_subtype (self:sizeof) (x:subtype) : unit =
  self.subtype <- Some x
let[@inline] sizeof_set_nullable (self:sizeof) (x:bool) : unit =
  self._presence <- (Pbrt.Bitfield.set self._presence 2); self.nullable <- x

let copy_sizeof (self:sizeof) : sizeof =
  { self with typ = self.typ }

let make_sizeof 
  ?(typ:int32 option)
  ?(nbytes:int64 option)
  ?(dynamic_length:exp option)
  ?(subtype:subtype option)
  ?(nullable:bool option)
  () : sizeof  =
  let _res = default_sizeof () in
  (match typ with
  | None -> ()
  | Some v -> sizeof_set_typ _res v);
  (match nbytes with
  | None -> ()
  | Some v -> sizeof_set_nbytes _res v);
  (match dynamic_length with
  | None -> ()
  | Some v -> sizeof_set_dynamic_length _res v);
  (match subtype with
  | None -> ()
  | Some v -> sizeof_set_subtype _res v);
  (match nullable with
  | None -> ()
  | Some v -> sizeof_set_nullable _res v);
  _res

let[@inline] call_flags_has_cf_assign_last_arg (self:call_flags) : bool = (Pbrt.Bitfield.get self._presence 0)
let[@inline] call_flags_has_cf_injected_destructor (self:call_flags) : bool = (Pbrt.Bitfield.get self._presence 1)
let[@inline] call_flags_has_cf_interface (self:call_flags) : bool = (Pbrt.Bitfield.get self._presence 2)
let[@inline] call_flags_has_cf_is_objc_block (self:call_flags) : bool = (Pbrt.Bitfield.get self._presence 3)
let[@inline] call_flags_has_cf_is_objc_getter_setter (self:call_flags) : bool = (Pbrt.Bitfield.get self._presence 4)
let[@inline] call_flags_has_cf_virtual (self:call_flags) : bool = (Pbrt.Bitfield.get self._presence 5)
let[@inline] call_flags_has_cf_return_null_checked (self:call_flags) : bool = (Pbrt.Bitfield.get self._presence 6)
let[@inline] call_flags_has_cf_caller_ret_annots (self:call_flags) : bool = self.cf_caller_ret_annots != None

let[@inline] call_flags_set_cf_assign_last_arg (self:call_flags) (x:bool) : unit =
  self._presence <- (Pbrt.Bitfield.set self._presence 0); self.cf_assign_last_arg <- x
let[@inline] call_flags_set_cf_injected_destructor (self:call_flags) (x:bool) : unit =
  self._presence <- (Pbrt.Bitfield.set self._presence 1); self.cf_injected_destructor <- x
let[@inline] call_flags_set_cf_interface (self:call_flags) (x:bool) : unit =
  self._presence <- (Pbrt.Bitfield.set self._presence 2); self.cf_interface <- x
let[@inline] call_flags_set_cf_is_objc_block (self:call_flags) (x:bool) : unit =
  self._presence <- (Pbrt.Bitfield.set self._presence 3); self.cf_is_objc_block <- x
let[@inline] call_flags_set_cf_is_objc_getter_setter (self:call_flags) (x:bool) : unit =
  self._presence <- (Pbrt.Bitfield.set self._presence 4); self.cf_is_objc_getter_setter <- x
let[@inline] call_flags_set_cf_virtual (self:call_flags) (x:bool) : unit =
  self._presence <- (Pbrt.Bitfield.set self._presence 5); self.cf_virtual <- x
let[@inline] call_flags_set_cf_return_null_checked (self:call_flags) (x:bool) : unit =
  self._presence <- (Pbrt.Bitfield.set self._presence 6); self.cf_return_null_checked <- x
let[@inline] call_flags_set_cf_caller_ret_annots (self:call_flags) (x:Capture_typ.annot_item) : unit =
  self.cf_caller_ret_annots <- Some x

let copy_call_flags (self:call_flags) : call_flags =
  { self with cf_assign_last_arg = self.cf_assign_last_arg }

let make_call_flags 
  ?(cf_assign_last_arg:bool option)
  ?(cf_injected_destructor:bool option)
  ?(cf_interface:bool option)
  ?(cf_is_objc_block:bool option)
  ?(cf_is_objc_getter_setter:bool option)
  ?(cf_virtual:bool option)
  ?(cf_return_null_checked:bool option)
  ?(cf_caller_ret_annots:Capture_typ.annot_item option)
  () : call_flags  =
  let _res = default_call_flags () in
  (match cf_assign_last_arg with
  | None -> ()
  | Some v -> call_flags_set_cf_assign_last_arg _res v);
  (match cf_injected_destructor with
  | None -> ()
  | Some v -> call_flags_set_cf_injected_destructor _res v);
  (match cf_interface with
  | None -> ()
  | Some v -> call_flags_set_cf_interface _res v);
  (match cf_is_objc_block with
  | None -> ()
  | Some v -> call_flags_set_cf_is_objc_block _res v);
  (match cf_is_objc_getter_setter with
  | None -> ()
  | Some v -> call_flags_set_cf_is_objc_getter_setter _res v);
  (match cf_virtual with
  | None -> ()
  | Some v -> call_flags_set_cf_virtual _res v);
  (match cf_return_null_checked with
  | None -> ()
  | Some v -> call_flags_set_cf_return_null_checked _res v);
  (match cf_caller_ret_annots with
  | None -> ()
  | Some v -> call_flags_set_cf_caller_ret_annots _res v);
  _res

let[@inline] load_has_id (self:load) : bool = self.id != None
let[@inline] load_has_addr (self:load) : bool = self.addr != None
let[@inline] load_has_typ (self:load) : bool = (Pbrt.Bitfield.get self._presence 0)
let[@inline] load_has_loc (self:load) : bool = self.loc != None

let[@inline] load_set_id (self:load) (x:ident) : unit =
  self.id <- Some x
let[@inline] load_set_addr (self:load) (x:exp) : unit =
  self.addr <- Some x
let[@inline] load_set_typ (self:load) (x:int32) : unit =
  self._presence <- (Pbrt.Bitfield.set self._presence 0); self.typ <- x
let[@inline] load_set_loc (self:load) (x:Capture_typ.location) : unit =
  self.loc <- Some x

let copy_load (self:load) : load =
  { self with id = self.id }

let make_load 
  ?(id:ident option)
  ?(addr:exp option)
  ?(typ:int32 option)
  ?(loc:Capture_typ.location option)
  () : load  =
  let _res = default_load () in
  (match id with
  | None -> ()
  | Some v -> load_set_id _res v);
  (match addr with
  | None -> ()
  | Some v -> load_set_addr _res v);
  (match typ with
  | None -> ()
  | Some v -> load_set_typ _res v);
  (match loc with
  | None -> ()
  | Some v -> load_set_loc _res v);
  _res

let[@inline] store_has_lhs (self:store) : bool = self.lhs != None
let[@inline] store_has_typ (self:store) : bool = (Pbrt.Bitfield.get self._presence 0)
let[@inline] store_has_rhs (self:store) : bool = self.rhs != None
let[@inline] store_has_loc (self:store) : bool = self.loc != None

let[@inline] store_set_lhs (self:store) (x:exp) : unit =
  self.lhs <- Some x
let[@inline] store_set_typ (self:store) (x:int32) : unit =
  self._presence <- (Pbrt.Bitfield.set self._presence 0); self.typ <- x
let[@inline] store_set_rhs (self:store) (x:exp) : unit =
  self.rhs <- Some x
let[@inline] store_set_loc (self:store) (x:Capture_typ.location) : unit =
  self.loc <- Some x

let copy_store (self:store) : store =
  { self with lhs = self.lhs }

let make_store 
  ?(lhs:exp option)
  ?(typ:int32 option)
  ?(rhs:exp option)
  ?(loc:Capture_typ.location option)
  () : store  =
  let _res = default_store () in
  (match lhs with
  | None -> ()
  | Some v -> store_set_lhs _res v);
  (match typ with
  | None -> ()
  | Some v -> store_set_typ _res v);
  (match rhs with
  | None -> ()
  | Some v -> store_set_rhs _res v);
  (match loc with
  | None -> ()
  | Some v -> store_set_loc _res v);
  _res

let[@inline] prune_has_cond (self:prune) : bool = self.cond != None
let[@inline] prune_has_loc (self:prune) : bool = self.loc != None
let[@inline] prune_has_is_then_branch (self:prune) : bool = (Pbrt.Bitfield.get self._presence 0)
let[@inline] prune_has_if_kind (self:prune) : bool = (Pbrt.Bitfield.get self._presence 1)

let[@inline] prune_set_cond (self:prune) (x:exp) : unit =
  self.cond <- Some x
let[@inline] prune_set_loc (self:prune) (x:Capture_typ.location) : unit =
  self.loc <- Some x
let[@inline] prune_set_is_then_branch (self:prune) (x:bool) : unit =
  self._presence <- (Pbrt.Bitfield.set self._presence 0); self.is_then_branch <- x
let[@inline] prune_set_if_kind (self:prune) (x:int32) : unit =
  self._presence <- (Pbrt.Bitfield.set self._presence 1); self.if_kind <- x

let copy_prune (self:prune) : prune =
  { self with cond = self.cond }

let make_prune 
  ?(cond:exp option)
  ?(loc:Capture_typ.location option)
  ?(is_then_branch:bool option)
  ?(if_kind:int32 option)
  () : prune  =
  let _res = default_prune () in
  (match cond with
  | None -> ()
  | Some v -> prune_set_cond _res v);
  (match loc with
  | None -> ()
  | Some v -> prune_set_loc _res v);
  (match is_then_branch with
  | None -> ()
  | Some v -> prune_set_is_then_branch _res v);
  (match if_kind with
  | None -> ()
  | Some v -> prune_set_if_kind _res v);
  _res

let[@inline] call_arg_has_exp (self:call_arg) : bool = self.exp != None
let[@inline] call_arg_has_typ (self:call_arg) : bool = (Pbrt.Bitfield.get self._presence 0)

let[@inline] call_arg_set_exp (self:call_arg) (x:exp) : unit =
  self.exp <- Some x
let[@inline] call_arg_set_typ (self:call_arg) (x:int32) : unit =
  self._presence <- (Pbrt.Bitfield.set self._presence 0); self.typ <- x

let copy_call_arg (self:call_arg) : call_arg =
  { self with exp = self.exp }

let make_call_arg 
  ?(exp:exp option)
  ?(typ:int32 option)
  () : call_arg  =
  let _res = default_call_arg () in
  (match exp with
  | None -> ()
  | Some v -> call_arg_set_exp _res v);
  (match typ with
  | None -> ()
  | Some v -> call_arg_set_typ _res v);
  _res

let[@inline] call_has_ret_id (self:call) : bool = self.ret_id != None
let[@inline] call_has_ret_typ (self:call) : bool = (Pbrt.Bitfield.get self._presence 0)
let[@inline] call_has_callee (self:call) : bool = self.callee != None
let[@inline] call_has_loc (self:call) : bool = self.loc != None
let[@inline] call_has_flags (self:call) : bool = self.flags != None

let[@inline] call_set_ret_id (self:call) (x:ident) : unit =
  self.ret_id <- Some x
let[@inline] call_set_ret_typ (self:call) (x:int32) : unit =
  self._presence <- (Pbrt.Bitfield.set self._presence 0); self.ret_typ <- x
let[@inline] call_set_callee (self:call) (x:exp) : unit =
  self.callee <- Some x
let[@inline] call_set_args (self:call) (x:call_arg list) : unit =
  self.args <- x
let[@inline] call_set_loc (self:call) (x:Capture_typ.location) : unit =
  self.loc <- Some x
let[@inline] call_set_flags (self:call) (x:call_flags) : unit =
  self.flags <- Some x

let copy_call (self:call) : call =
  { self with ret_id = self.ret_id }

let make_call 
  ?(ret_id:ident option)
  ?(ret_typ:int32 option)
  ?(callee:exp option)
  ?(args=[])
  ?(loc:Capture_typ.location option)
  ?(flags:call_flags option)
  () : call  =
  let _res = default_call () in
  (match ret_id with
  | None -> ()
  | Some v -> call_set_ret_id _res v);
  (match ret_typ with
  | None -> ()
  | Some v -> call_set_ret_typ _res v);
  (match callee with
  | None -> ()
  | Some v -> call_set_callee _res v);
  call_set_args _res args;
  (match loc with
  | None -> ()
  | Some v -> call_set_loc _res v);
  (match flags with
  | None -> ()
  | Some v -> call_set_flags _res v);
  _res

let[@inline] try_loc_has_try_id (self:try_loc) : bool = (Pbrt.Bitfield.get self._presence 0)
let[@inline] try_loc_has_loc (self:try_loc) : bool = self.loc != None

let[@inline] try_loc_set_try_id (self:try_loc) (x:int64) : unit =
  self._presence <- (Pbrt.Bitfield.set self._presence 0); self.try_id <- x
let[@inline] try_loc_set_loc (self:try_loc) (x:Capture_typ.location) : unit =
  self.loc <- Some x

let copy_try_loc (self:try_loc) : try_loc =
  { self with try_id = self.try_id }

let make_try_loc 
  ?(try_id:int64 option)
  ?(loc:Capture_typ.location option)
  () : try_loc  =
  let _res = default_try_loc () in
  (match try_id with
  | None -> ()
  | Some v -> try_loc_set_try_id _res v);
  (match loc with
  | None -> ()
  | Some v -> try_loc_set_loc _res v);
  _res

let[@inline] exit_scope_has_loc (self:exit_scope) : bool = self.loc != None

let[@inline] exit_scope_set_vars (self:exit_scope) (x:var list) : unit =
  self.vars <- x
let[@inline] exit_scope_set_loc (self:exit_scope) (x:Capture_typ.location) : unit =
  self.loc <- Some x

let copy_exit_scope (self:exit_scope) : exit_scope =
  { self with vars = self.vars }

let make_exit_scope 
  ?(vars=[])
  ?(loc:Capture_typ.location option)
  () : exit_scope  =
  let _res = default_exit_scope () in
  exit_scope_set_vars _res vars;
  (match loc with
  | None -> ()
  | Some v -> exit_scope_set_loc _res v);
  _res

let[@inline] nullify_has_pvar (self:nullify) : bool = self.pvar != None
let[@inline] nullify_has_loc (self:nullify) : bool = self.loc != None

let[@inline] nullify_set_pvar (self:nullify) (x:pvar) : unit =
  self.pvar <- Some x
let[@inline] nullify_set_loc (self:nullify) (x:Capture_typ.location) : unit =
  self.loc <- Some x

let copy_nullify (self:nullify) : nullify =
  { self with pvar = self.pvar }

let make_nullify 
  ?(pvar:pvar option)
  ?(loc:Capture_typ.location option)
  () : nullify  =
  let _res = default_nullify () in
  (match pvar with
  | None -> ()
  | Some v -> nullify_set_pvar _res v);
  (match loc with
  | None -> ()
  | Some v -> nullify_set_loc _res v);
  _res

let[@inline] variable_lifetime_begins_has_pvar (self:variable_lifetime_begins) : bool = self.pvar != None
let[@inline] variable_lifetime_begins_has_typ (self:variable_lifetime_begins) : bool = (Pbrt.Bitfield.get self._presence 0)
let[@inline] variable_lifetime_begins_has_loc (self:variable_lifetime_begins) : bool = self.loc != None
let[@inline] variable_lifetime_begins_has_is_cpp_structured_binding (self:variable_lifetime_begins) : bool = (Pbrt.Bitfield.get self._presence 1)

let[@inline] variable_lifetime_begins_set_pvar (self:variable_lifetime_begins) (x:pvar) : unit =
  self.pvar <- Some x
let[@inline] variable_lifetime_begins_set_typ (self:variable_lifetime_begins) (x:int32) : unit =
  self._presence <- (Pbrt.Bitfield.set self._presence 0); self.typ <- x
let[@inline] variable_lifetime_begins_set_loc (self:variable_lifetime_begins) (x:Capture_typ.location) : unit =
  self.loc <- Some x
let[@inline] variable_lifetime_begins_set_is_cpp_structured_binding (self:variable_lifetime_begins) (x:bool) : unit =
  self._presence <- (Pbrt.Bitfield.set self._presence 1); self.is_cpp_structured_binding <- x

let copy_variable_lifetime_begins (self:variable_lifetime_begins) : variable_lifetime_begins =
  { self with pvar = self.pvar }

let make_variable_lifetime_begins 
  ?(pvar:pvar option)
  ?(typ:int32 option)
  ?(loc:Capture_typ.location option)
  ?(is_cpp_structured_binding:bool option)
  () : variable_lifetime_begins  =
  let _res = default_variable_lifetime_begins () in
  (match pvar with
  | None -> ()
  | Some v -> variable_lifetime_begins_set_pvar _res v);
  (match typ with
  | None -> ()
  | Some v -> variable_lifetime_begins_set_typ _res v);
  (match loc with
  | None -> ()
  | Some v -> variable_lifetime_begins_set_loc _res v);
  (match is_cpp_structured_binding with
  | None -> ()
  | Some v -> variable_lifetime_begins_set_is_cpp_structured_binding _res v);
  _res

let[@inline] struct_field_has_name (self:struct_field) : bool = self.name != None
let[@inline] struct_field_has_typ (self:struct_field) : bool = (Pbrt.Bitfield.get self._presence 0)
let[@inline] struct_field_has_annot (self:struct_field) : bool = self.annot != None

let[@inline] struct_field_set_name (self:struct_field) (x:fieldname) : unit =
  self.name <- Some x
let[@inline] struct_field_set_typ (self:struct_field) (x:int32) : unit =
  self._presence <- (Pbrt.Bitfield.set self._presence 0); self.typ <- x
let[@inline] struct_field_set_annot (self:struct_field) (x:Capture_typ.annot_item) : unit =
  self.annot <- Some x
let[@inline] struct_field_set_objc_property_attributes (self:struct_field) (x:int32 list) : unit =
  self.objc_property_attributes <- x

let copy_struct_field (self:struct_field) : struct_field =
  { self with name = self.name }

let make_struct_field 
  ?(name:fieldname option)
  ?(typ:int32 option)
  ?(annot:Capture_typ.annot_item option)
  ?(objc_property_attributes=[])
  () : struct_field  =
  let _res = default_struct_field () in
  (match name with
  | None -> ()
  | Some v -> struct_field_set_name _res v);
  (match typ with
  | None -> ()
  | Some v -> struct_field_set_typ _res v);
  (match annot with
  | None -> ()
  | Some v -> struct_field_set_annot _res v);
  struct_field_set_objc_property_attributes _res objc_property_attributes;
  _res

let[@inline] cpp_class_info_has_is_trivially_copyable (self:cpp_class_info) : bool = (Pbrt.Bitfield.get self._presence 0)

let[@inline] cpp_class_info_set_is_trivially_copyable (self:cpp_class_info) (x:bool) : unit =
  self._presence <- (Pbrt.Bitfield.set self._presence 0); self.is_trivially_copyable <- x

let copy_cpp_class_info (self:cpp_class_info) : cpp_class_info =
  { self with is_trivially_copyable = self.is_trivially_copyable }

let make_cpp_class_info 
  ?(is_trivially_copyable:bool option)
  () : cpp_class_info  =
  let _res = default_cpp_class_info () in
  (match is_trivially_copyable with
  | None -> ()
  | Some v -> cpp_class_info_set_is_trivially_copyable _res v);
  _res

let[@inline] java_class_info_has_kind (self:java_class_info) : bool = (Pbrt.Bitfield.get self._presence 0)
let[@inline] java_class_info_has_loc (self:java_class_info) : bool = self.loc != None

let[@inline] java_class_info_set_kind (self:java_class_info) (x:int32) : unit =
  self._presence <- (Pbrt.Bitfield.set self._presence 0); self.kind <- x
let[@inline] java_class_info_set_loc (self:java_class_info) (x:Capture_typ.location) : unit =
  self.loc <- Some x

let copy_java_class_info (self:java_class_info) : java_class_info =
  { self with kind = self.kind }

let make_java_class_info 
  ?(kind:int32 option)
  ?(loc:Capture_typ.location option)
  () : java_class_info  =
  let _res = default_java_class_info () in
  (match kind with
  | None -> ()
  | Some v -> java_class_info_set_kind _res v);
  (match loc with
  | None -> ()
  | Some v -> java_class_info_set_loc _res v);
  _res

let[@inline] tenv_method_has_name (self:tenv_method) : bool = (Pbrt.Bitfield.get self._presence 0)
let[@inline] tenv_method_has_llvm_offset (self:tenv_method) : bool = (Pbrt.Bitfield.get self._presence 1)

let[@inline] tenv_method_set_name (self:tenv_method) (x:int32) : unit =
  self._presence <- (Pbrt.Bitfield.set self._presence 0); self.name <- x
let[@inline] tenv_method_set_llvm_offset (self:tenv_method) (x:int64) : unit =
  self._presence <- (Pbrt.Bitfield.set self._presence 1); self.llvm_offset <- x

let copy_tenv_method (self:tenv_method) : tenv_method =
  { self with name = self.name }

let make_tenv_method 
  ?(name:int32 option)
  ?(llvm_offset:int64 option)
  () : tenv_method  =
  let _res = default_tenv_method () in
  (match name with
  | None -> ()
  | Some v -> tenv_method_set_name _res v);
  (match llvm_offset with
  | None -> ()
  | Some v -> tenv_method_set_llvm_offset _res v);
  _res

let[@inline] struct_def_has_annots (self:struct_def) : bool = self.annots != None
let[@inline] struct_def_has_class_info (self:struct_def) : bool = self.class_info != None
let[@inline] struct_def_has_dummy (self:struct_def) : bool = (Pbrt.Bitfield.get self._presence 0)
let[@inline] struct_def_has_source_file (self:struct_def) : bool = (Pbrt.Bitfield.get self._presence 1)

let[@inline] struct_def_set_fields (self:struct_def) (x:struct_field list) : unit =
  self.fields <- x
let[@inline] struct_def_set_statics (self:struct_def) (x:struct_field list) : unit =
  self.statics <- x
let[@inline] struct_def_set_supers (self:struct_def) (x:int32 list) : unit =
  self.supers <- x
let[@inline] struct_def_set_objc_protocols (self:struct_def) (x:int32 list) : unit =
  self.objc_protocols <- x
let[@inline] struct_def_set_methods (self:struct_def) (x:tenv_method list) : unit =
  self.methods <- x
let[@inline] struct_def_set_exported_objc_methods (self:struct_def) (x:int32 list) : unit =
  self.exported_objc_methods <- x
let[@inline] struct_def_set_annots (self:struct_def) (x:Capture_typ.annot_item) : unit =
  self.annots <- Some x
let[@inline] struct_def_set_class_info (self:struct_def) (x:class_info) : unit =
  self.class_info <- Some x
let[@inline] struct_def_set_dummy (self:struct_def) (x:bool) : unit =
  self._presence <- (Pbrt.Bitfield.set self._presence 0); self.dummy <- x
let[@inline] struct_def_set_source_file (self:struct_def) (x:int32) : unit =
  self._presence <- (Pbrt.Bitfield.set self._presence 1); self.source_file <- x

let copy_struct_def (self:struct_def) : struct_def =
  { self with fields = self.fields }

let make_struct_def 
  ?(fields=[])
  ?(statics=[])
  ?(supers=[])
  ?(objc_protocols=[])
  ?(methods=[])
  ?(exported_objc_methods=[])
  ?(annots:Capture_typ.annot_item option)
  ?(class_info:class_info option)
  ?(dummy:bool option)
  ?(source_file:int32 option)
  () : struct_def  =
  let _res = default_struct_def () in
  struct_def_set_fields _res fields;
  struct_def_set_statics _res statics;
  struct_def_set_supers _res supers;
  struct_def_set_objc_protocols _res objc_protocols;
  struct_def_set_methods _res methods;
  struct_def_set_exported_objc_methods _res exported_objc_methods;
  (match annots with
  | None -> ()
  | Some v -> struct_def_set_annots _res v);
  (match class_info with
  | None -> ()
  | Some v -> struct_def_set_class_info _res v);
  (match dummy with
  | None -> ()
  | Some v -> struct_def_set_dummy _res v);
  (match source_file with
  | None -> ()
  | Some v -> struct_def_set_source_file _res v);
  _res

[@@@ocaml.warning "-23-27-30-39"]

(** {2 Protobuf Encoding} *)

let rec encode_pb_ident_name (v:ident_name) encoder = 
  begin match v with
  | Primed x ->
    Pbrt.Encoder.bool x encoder;
    Pbrt.Encoder.key 1 Pbrt.Varint encoder; 
  | Normal x ->
    Pbrt.Encoder.bool x encoder;
    Pbrt.Encoder.key 2 Pbrt.Varint encoder; 
  | Footprint x ->
    Pbrt.Encoder.bool x encoder;
    Pbrt.Encoder.key 3 Pbrt.Varint encoder; 
  | Spec x ->
    Pbrt.Encoder.bool x encoder;
    Pbrt.Encoder.key 4 Pbrt.Varint encoder; 
  | From_string x ->
    Pbrt.Encoder.string x encoder;
    Pbrt.Encoder.key 5 Pbrt.Bytes encoder; 
  end

let rec encode_pb_ident (v:ident) encoder = 
  if ident_has_kind v then (
    Pbrt.Encoder.int32_as_varint v.kind encoder;
    Pbrt.Encoder.key 1 Pbrt.Varint encoder; 
  );
  begin match v.name with
  | Some x -> 
    Pbrt.Encoder.nested encode_pb_ident_name x encoder;
    Pbrt.Encoder.key 2 Pbrt.Bytes encoder; 
  | None -> ();
  end;
  if ident_has_stamp v then (
    Pbrt.Encoder.int64_as_zigzag v.stamp encoder;
    Pbrt.Encoder.key 3 Pbrt.Varint encoder; 
  );
  ()

let rec encode_pb_abduced_retvar (v:abduced_retvar) encoder = 
  if abduced_retvar_has_proc v then (
    Pbrt.Encoder.int32_as_varint v.proc encoder;
    Pbrt.Encoder.key 1 Pbrt.Varint encoder; 
  );
  begin match v.loc with
  | Some x -> 
    Pbrt.Encoder.nested Capture_typ.encode_pb_location x encoder;
    Pbrt.Encoder.key 2 Pbrt.Bytes encoder; 
  | None -> ();
  end;
  ()

let rec encode_pb_abduced_ref_param (v:abduced_ref_param) encoder = 
  if abduced_ref_param_has_proc v then (
    Pbrt.Encoder.int32_as_varint v.proc encoder;
    Pbrt.Encoder.key 1 Pbrt.Varint encoder; 
  );
  if abduced_ref_param_has_index v then (
    Pbrt.Encoder.int64_as_zigzag v.index encoder;
    Pbrt.Encoder.key 2 Pbrt.Varint encoder; 
  );
  begin match v.loc with
  | Some x -> 
    Pbrt.Encoder.nested Capture_typ.encode_pb_location x encoder;
    Pbrt.Encoder.key 3 Pbrt.Bytes encoder; 
  | None -> ();
  end;
  ()

let rec encode_pb_global_var (v:global_var) encoder = 
  if global_var_has_translation_unit v then (
    Pbrt.Encoder.int32_as_varint v.translation_unit encoder;
    Pbrt.Encoder.key 1 Pbrt.Varint encoder; 
  );
  begin match v.template_args with
  | Some x -> 
    Pbrt.Encoder.nested Capture_typ.encode_pb_template_spec x encoder;
    Pbrt.Encoder.key 2 Pbrt.Bytes encoder; 
  | None -> ();
  end;
  if global_var_has_is_constexpr v then (
    Pbrt.Encoder.bool v.is_constexpr encoder;
    Pbrt.Encoder.key 3 Pbrt.Varint encoder; 
  );
  if global_var_has_is_ice v then (
    Pbrt.Encoder.bool v.is_ice encoder;
    Pbrt.Encoder.key 4 Pbrt.Varint encoder; 
  );
  if global_var_has_is_pod v then (
    Pbrt.Encoder.bool v.is_pod encoder;
    Pbrt.Encoder.key 5 Pbrt.Varint encoder; 
  );
  if global_var_has_is_static_local v then (
    Pbrt.Encoder.bool v.is_static_local encoder;
    Pbrt.Encoder.key 6 Pbrt.Varint encoder; 
  );
  if global_var_has_is_static_global v then (
    Pbrt.Encoder.bool v.is_static_global encoder;
    Pbrt.Encoder.key 7 Pbrt.Varint encoder; 
  );
  if global_var_has_is_constant_array v then (
    Pbrt.Encoder.bool v.is_constant_array encoder;
    Pbrt.Encoder.key 8 Pbrt.Varint encoder; 
  );
  if global_var_has_is_const v then (
    Pbrt.Encoder.bool v.is_const encoder;
    Pbrt.Encoder.key 9 Pbrt.Varint encoder; 
  );
  ()

let rec encode_pb_pvar_kind (v:pvar_kind) encoder = 
  begin match v with
  | Local_var x ->
    Pbrt.Encoder.int32_as_varint x encoder;
    Pbrt.Encoder.key 1 Pbrt.Varint encoder; 
  | Callee_var x ->
    Pbrt.Encoder.int32_as_varint x encoder;
    Pbrt.Encoder.key 2 Pbrt.Varint encoder; 
  | Abduced_retvar x ->
    Pbrt.Encoder.nested encode_pb_abduced_retvar x encoder;
    Pbrt.Encoder.key 3 Pbrt.Bytes encoder; 
  | Abduced_ref_param x ->
    Pbrt.Encoder.nested encode_pb_abduced_ref_param x encoder;
    Pbrt.Encoder.key 4 Pbrt.Bytes encoder; 
  | Global_var x ->
    Pbrt.Encoder.nested encode_pb_global_var x encoder;
    Pbrt.Encoder.key 5 Pbrt.Bytes encoder; 
  | Seed_var x ->
    Pbrt.Encoder.bool x encoder;
    Pbrt.Encoder.key 6 Pbrt.Varint encoder; 
  end

let rec encode_pb_pvar (v:pvar) encoder = 
  if pvar_has_pv_hash v then (
    Pbrt.Encoder.int64_as_zigzag v.pv_hash encoder;
    Pbrt.Encoder.key 1 Pbrt.Varint encoder; 
  );
  begin match v.pv_name with
  | Some x -> 
    Pbrt.Encoder.nested Capture_typ.encode_pb_mangled x encoder;
    Pbrt.Encoder.key 2 Pbrt.Bytes encoder; 
  | None -> ();
  end;
  begin match v.pv_kind with
  | Some x -> 
    Pbrt.Encoder.nested encode_pb_pvar_kind x encoder;
    Pbrt.Encoder.key 3 Pbrt.Bytes encoder; 
  | None -> ();
  end;
  begin match v.pv_tmp_id with
  | Some x -> 
    Pbrt.Encoder.nested encode_pb_ident x encoder;
    Pbrt.Encoder.key 4 Pbrt.Bytes encoder; 
  | None -> ();
  end;
  if pvar_has_pv_is_syntactic v then (
    Pbrt.Encoder.bool v.pv_is_syntactic encoder;
    Pbrt.Encoder.key 5 Pbrt.Varint encoder; 
  );
  ()

let rec encode_pb_captured_data (v:captured_data) encoder = 
  if captured_data_has_capture_mode v then (
    Pbrt.Encoder.int32_as_varint v.capture_mode encoder;
    Pbrt.Encoder.key 1 Pbrt.Varint encoder; 
  );
  if captured_data_has_is_function_pointer v then (
    Pbrt.Encoder.bool v.is_function_pointer encoder;
    Pbrt.Encoder.key 2 Pbrt.Varint encoder; 
  );
  ()

let rec encode_pb_fieldname (v:fieldname) encoder = 
  if fieldname_has_class_name v then (
    Pbrt.Encoder.int32_as_varint v.class_name encoder;
    Pbrt.Encoder.key 1 Pbrt.Varint encoder; 
  );
  if fieldname_has_field_name v then (
    Pbrt.Encoder.string v.field_name encoder;
    Pbrt.Encoder.key 2 Pbrt.Bytes encoder; 
  );
  begin match v.captured_data with
  | Some x -> 
    Pbrt.Encoder.nested encode_pb_captured_data x encoder;
    Pbrt.Encoder.key 3 Pbrt.Bytes encoder; 
  | None -> ();
  end;
  if fieldname_has_is_weak v then (
    Pbrt.Encoder.bool v.is_weak encoder;
    Pbrt.Encoder.key 4 Pbrt.Varint encoder; 
  );
  ()

let rec encode_pb_captured_info (v:captured_info) encoder = 
  begin match v.loc with
  | Some x -> 
    Pbrt.Encoder.nested Capture_typ.encode_pb_location x encoder;
    Pbrt.Encoder.key 1 Pbrt.Bytes encoder; 
  | None -> ();
  end;
  if captured_info_has_is_formal v then (
    Pbrt.Encoder.int32_as_varint v.is_formal encoder;
    Pbrt.Encoder.key 2 Pbrt.Varint encoder; 
  );
  ()

let rec encode_pb_context_info (v:context_info) encoder = 
  if context_info_has_is_checked_for_null v then (
    Pbrt.Encoder.bool v.is_checked_for_null encoder;
    Pbrt.Encoder.key 1 Pbrt.Varint encoder; 
  );
  if context_info_has_is_internal_pointer_of v then (
    Pbrt.Encoder.int32_as_varint v.is_internal_pointer_of encoder;
    Pbrt.Encoder.key 2 Pbrt.Varint encoder; 
  );
  ()

let rec encode_pb_captured_var (v:captured_var) encoder = 
  begin match v.pvar with
  | Some x -> 
    Pbrt.Encoder.nested encode_pb_pvar x encoder;
    Pbrt.Encoder.key 1 Pbrt.Bytes encoder; 
  | None -> ();
  end;
  if captured_var_has_typ v then (
    Pbrt.Encoder.int32_as_varint v.typ encoder;
    Pbrt.Encoder.key 2 Pbrt.Varint encoder; 
  );
  if captured_var_has_capture_mode v then (
    Pbrt.Encoder.int32_as_varint v.capture_mode encoder;
    Pbrt.Encoder.key 3 Pbrt.Varint encoder; 
  );
  begin match v.captured_from with
  | Some x -> 
    Pbrt.Encoder.nested encode_pb_captured_info x encoder;
    Pbrt.Encoder.key 4 Pbrt.Bytes encoder; 
  | None -> ();
  end;
  begin match v.context_info with
  | Some x -> 
    Pbrt.Encoder.nested encode_pb_context_info x encoder;
    Pbrt.Encoder.key 5 Pbrt.Bytes encoder; 
  | None -> ();
  end;
  ()

let rec encode_pb_const (v:const) encoder = 
  begin match v with
  | Cint x ->
    Pbrt.Encoder.nested Capture_typ.encode_pb_int_lit x encoder;
    Pbrt.Encoder.key 1 Pbrt.Bytes encoder; 
  | Cfun x ->
    Pbrt.Encoder.int32_as_varint x encoder;
    Pbrt.Encoder.key 2 Pbrt.Varint encoder; 
  | Cstr x ->
    Pbrt.Encoder.string x encoder;
    Pbrt.Encoder.key 3 Pbrt.Bytes encoder; 
  | Cfloat x ->
    Pbrt.Encoder.int64_as_bits64 x encoder;
    Pbrt.Encoder.key 4 Pbrt.Bits64 encoder; 
  | Cclass x ->
    Pbrt.Encoder.nested encode_pb_ident_name x encoder;
    Pbrt.Encoder.key 5 Pbrt.Bytes encoder; 
  end

let rec encode_pb_binop (v:binop) encoder = 
  if binop_has_code v then (
    Pbrt.Encoder.int32_as_varint v.code encoder;
    Pbrt.Encoder.key 1 Pbrt.Varint encoder; 
  );
  if binop_has_ikind v then (
    Pbrt.Encoder.int32_as_varint v.ikind encoder;
    Pbrt.Encoder.key 2 Pbrt.Varint encoder; 
  );
  ()

let rec encode_pb_name_list (v:name_list) encoder = 
  Pbrt.Encoder.nested (fun lst encoder ->
    Pbrt.List_util.rev_iter_with (fun x encoder ->
      Pbrt.Encoder.int32_as_varint x encoder;
    ) lst encoder;
  ) v.names encoder;
  Pbrt.Encoder.key 1 Pbrt.Bytes encoder; 
  ()

let rec encode_pb_subtype_t (v:subtype_t) encoder = 
  begin match v with
  | Exact x ->
    Pbrt.Encoder.bool x encoder;
    Pbrt.Encoder.key 1 Pbrt.Varint encoder; 
  | Subtypes x ->
    Pbrt.Encoder.nested encode_pb_name_list x encoder;
    Pbrt.Encoder.key 2 Pbrt.Bytes encoder; 
  end

let rec encode_pb_subtype (v:subtype) encoder = 
  begin match v.t with
  | Some x -> 
    Pbrt.Encoder.nested encode_pb_subtype_t x encoder;
    Pbrt.Encoder.key 1 Pbrt.Bytes encoder; 
  | None -> ();
  end;
  if subtype_has_kind v then (
    Pbrt.Encoder.int32_as_varint v.kind encoder;
    Pbrt.Encoder.key 2 Pbrt.Varint encoder; 
  );
  ()

let rec encode_pb_exp (v:exp) encoder = 
  begin match v with
  | Var x ->
    Pbrt.Encoder.nested encode_pb_ident x encoder;
    Pbrt.Encoder.key 1 Pbrt.Bytes encoder; 
  | Unop x ->
    Pbrt.Encoder.nested encode_pb_un_op x encoder;
    Pbrt.Encoder.key 2 Pbrt.Bytes encoder; 
  | Binop x ->
    Pbrt.Encoder.nested encode_pb_bin_op x encoder;
    Pbrt.Encoder.key 3 Pbrt.Bytes encoder; 
  | Exn x ->
    Pbrt.Encoder.nested encode_pb_exp x encoder;
    Pbrt.Encoder.key 4 Pbrt.Bytes encoder; 
  | Closure x ->
    Pbrt.Encoder.nested encode_pb_closure x encoder;
    Pbrt.Encoder.key 5 Pbrt.Bytes encoder; 
  | Const x ->
    Pbrt.Encoder.nested encode_pb_const x encoder;
    Pbrt.Encoder.key 6 Pbrt.Bytes encoder; 
  | Cast x ->
    Pbrt.Encoder.nested encode_pb_cast x encoder;
    Pbrt.Encoder.key 7 Pbrt.Bytes encoder; 
  | Lvar x ->
    Pbrt.Encoder.nested encode_pb_pvar x encoder;
    Pbrt.Encoder.key 8 Pbrt.Bytes encoder; 
  | Lfield x ->
    Pbrt.Encoder.nested encode_pb_lfield x encoder;
    Pbrt.Encoder.key 9 Pbrt.Bytes encoder; 
  | Lindex x ->
    Pbrt.Encoder.nested encode_pb_lindex x encoder;
    Pbrt.Encoder.key 10 Pbrt.Bytes encoder; 
  | Sizeof x ->
    Pbrt.Encoder.nested encode_pb_sizeof x encoder;
    Pbrt.Encoder.key 11 Pbrt.Bytes encoder; 
  end

and encode_pb_un_op (v:un_op) encoder = 
  if un_op_has_op v then (
    Pbrt.Encoder.int32_as_varint v.op encoder;
    Pbrt.Encoder.key 1 Pbrt.Varint encoder; 
  );
  begin match v.arg with
  | Some x -> 
    Pbrt.Encoder.nested encode_pb_exp x encoder;
    Pbrt.Encoder.key 2 Pbrt.Bytes encoder; 
  | None -> ();
  end;
  if un_op_has_typ v then (
    Pbrt.Encoder.int32_as_varint v.typ encoder;
    Pbrt.Encoder.key 3 Pbrt.Varint encoder; 
  );
  ()

and encode_pb_bin_op (v:bin_op) encoder = 
  begin match v.op with
  | Some x -> 
    Pbrt.Encoder.nested encode_pb_binop x encoder;
    Pbrt.Encoder.key 1 Pbrt.Bytes encoder; 
  | None -> ();
  end;
  begin match v.lhs with
  | Some x -> 
    Pbrt.Encoder.nested encode_pb_exp x encoder;
    Pbrt.Encoder.key 2 Pbrt.Bytes encoder; 
  | None -> ();
  end;
  begin match v.rhs with
  | Some x -> 
    Pbrt.Encoder.nested encode_pb_exp x encoder;
    Pbrt.Encoder.key 3 Pbrt.Bytes encoder; 
  | None -> ();
  end;
  ()

and encode_pb_closure (v:closure) encoder = 
  if closure_has_name v then (
    Pbrt.Encoder.int32_as_varint v.name encoder;
    Pbrt.Encoder.key 1 Pbrt.Varint encoder; 
  );
  Pbrt.List_util.rev_iter_with (fun x encoder ->
    Pbrt.Encoder.nested encode_pb_closure_capture x encoder;
    Pbrt.Encoder.key 2 Pbrt.Bytes encoder; 
  ) v.captured_vars encoder;
  ()

and encode_pb_closure_capture (v:closure_capture) encoder = 
  begin match v.exp with
  | Some x -> 
    Pbrt.Encoder.nested encode_pb_exp x encoder;
    Pbrt.Encoder.key 1 Pbrt.Bytes encoder; 
  | None -> ();
  end;
  begin match v.var with
  | Some x -> 
    Pbrt.Encoder.nested encode_pb_captured_var x encoder;
    Pbrt.Encoder.key 2 Pbrt.Bytes encoder; 
  | None -> ();
  end;
  ()

and encode_pb_cast (v:cast) encoder = 
  if cast_has_typ v then (
    Pbrt.Encoder.int32_as_varint v.typ encoder;
    Pbrt.Encoder.key 1 Pbrt.Varint encoder; 
  );
  begin match v.arg with
  | Some x -> 
    Pbrt.Encoder.nested encode_pb_exp x encoder;
    Pbrt.Encoder.key 2 Pbrt.Bytes encoder; 
  | None -> ();
  end;
  ()

and encode_pb_lfield (v:lfield) encoder = 
  begin match v.obj with
  | Some x -> 
    Pbrt.Encoder.nested encode_pb_exp x encoder;
    Pbrt.Encoder.key 1 Pbrt.Bytes encoder; 
  | None -> ();
  end;
  if lfield_has_is_implicit v then (
    Pbrt.Encoder.bool v.is_implicit encoder;
    Pbrt.Encoder.key 2 Pbrt.Varint encoder; 
  );
  begin match v.field with
  | Some x -> 
    Pbrt.Encoder.nested encode_pb_fieldname x encoder;
    Pbrt.Encoder.key 3 Pbrt.Bytes encoder; 
  | None -> ();
  end;
  if lfield_has_typ v then (
    Pbrt.Encoder.int32_as_varint v.typ encoder;
    Pbrt.Encoder.key 4 Pbrt.Varint encoder; 
  );
  ()

and encode_pb_lindex (v:lindex) encoder = 
  begin match v.arr with
  | Some x -> 
    Pbrt.Encoder.nested encode_pb_exp x encoder;
    Pbrt.Encoder.key 1 Pbrt.Bytes encoder; 
  | None -> ();
  end;
  begin match v.index with
  | Some x -> 
    Pbrt.Encoder.nested encode_pb_exp x encoder;
    Pbrt.Encoder.key 2 Pbrt.Bytes encoder; 
  | None -> ();
  end;
  ()

and encode_pb_sizeof (v:sizeof) encoder = 
  if sizeof_has_typ v then (
    Pbrt.Encoder.int32_as_varint v.typ encoder;
    Pbrt.Encoder.key 1 Pbrt.Varint encoder; 
  );
  if sizeof_has_nbytes v then (
    Pbrt.Encoder.int64_as_zigzag v.nbytes encoder;
    Pbrt.Encoder.key 2 Pbrt.Varint encoder; 
  );
  begin match v.dynamic_length with
  | Some x -> 
    Pbrt.Encoder.nested encode_pb_exp x encoder;
    Pbrt.Encoder.key 3 Pbrt.Bytes encoder; 
  | None -> ();
  end;
  begin match v.subtype with
  | Some x -> 
    Pbrt.Encoder.nested encode_pb_subtype x encoder;
    Pbrt.Encoder.key 4 Pbrt.Bytes encoder; 
  | None -> ();
  end;
  if sizeof_has_nullable v then (
    Pbrt.Encoder.bool v.nullable encoder;
    Pbrt.Encoder.key 5 Pbrt.Varint encoder; 
  );
  ()

let rec encode_pb_call_flags (v:call_flags) encoder = 
  if call_flags_has_cf_assign_last_arg v then (
    Pbrt.Encoder.bool v.cf_assign_last_arg encoder;
    Pbrt.Encoder.key 1 Pbrt.Varint encoder; 
  );
  if call_flags_has_cf_injected_destructor v then (
    Pbrt.Encoder.bool v.cf_injected_destructor encoder;
    Pbrt.Encoder.key 2 Pbrt.Varint encoder; 
  );
  if call_flags_has_cf_interface v then (
    Pbrt.Encoder.bool v.cf_interface encoder;
    Pbrt.Encoder.key 3 Pbrt.Varint encoder; 
  );
  if call_flags_has_cf_is_objc_block v then (
    Pbrt.Encoder.bool v.cf_is_objc_block encoder;
    Pbrt.Encoder.key 4 Pbrt.Varint encoder; 
  );
  if call_flags_has_cf_is_objc_getter_setter v then (
    Pbrt.Encoder.bool v.cf_is_objc_getter_setter encoder;
    Pbrt.Encoder.key 5 Pbrt.Varint encoder; 
  );
  if call_flags_has_cf_virtual v then (
    Pbrt.Encoder.bool v.cf_virtual encoder;
    Pbrt.Encoder.key 6 Pbrt.Varint encoder; 
  );
  if call_flags_has_cf_return_null_checked v then (
    Pbrt.Encoder.bool v.cf_return_null_checked encoder;
    Pbrt.Encoder.key 7 Pbrt.Varint encoder; 
  );
  begin match v.cf_caller_ret_annots with
  | Some x -> 
    Pbrt.Encoder.nested Capture_typ.encode_pb_annot_item x encoder;
    Pbrt.Encoder.key 8 Pbrt.Bytes encoder; 
  | None -> ();
  end;
  ()

let rec encode_pb_var (v:var) encoder = 
  begin match v with
  | Logical_var x ->
    Pbrt.Encoder.nested encode_pb_ident x encoder;
    Pbrt.Encoder.key 1 Pbrt.Bytes encoder; 
  | Program_var x ->
    Pbrt.Encoder.nested encode_pb_pvar x encoder;
    Pbrt.Encoder.key 2 Pbrt.Bytes encoder; 
  end

let rec encode_pb_load (v:load) encoder = 
  begin match v.id with
  | Some x -> 
    Pbrt.Encoder.nested encode_pb_ident x encoder;
    Pbrt.Encoder.key 1 Pbrt.Bytes encoder; 
  | None -> ();
  end;
  begin match v.addr with
  | Some x -> 
    Pbrt.Encoder.nested encode_pb_exp x encoder;
    Pbrt.Encoder.key 2 Pbrt.Bytes encoder; 
  | None -> ();
  end;
  if load_has_typ v then (
    Pbrt.Encoder.int32_as_varint v.typ encoder;
    Pbrt.Encoder.key 3 Pbrt.Varint encoder; 
  );
  begin match v.loc with
  | Some x -> 
    Pbrt.Encoder.nested Capture_typ.encode_pb_location x encoder;
    Pbrt.Encoder.key 4 Pbrt.Bytes encoder; 
  | None -> ();
  end;
  ()

let rec encode_pb_store (v:store) encoder = 
  begin match v.lhs with
  | Some x -> 
    Pbrt.Encoder.nested encode_pb_exp x encoder;
    Pbrt.Encoder.key 1 Pbrt.Bytes encoder; 
  | None -> ();
  end;
  if store_has_typ v then (
    Pbrt.Encoder.int32_as_varint v.typ encoder;
    Pbrt.Encoder.key 2 Pbrt.Varint encoder; 
  );
  begin match v.rhs with
  | Some x -> 
    Pbrt.Encoder.nested encode_pb_exp x encoder;
    Pbrt.Encoder.key 3 Pbrt.Bytes encoder; 
  | None -> ();
  end;
  begin match v.loc with
  | Some x -> 
    Pbrt.Encoder.nested Capture_typ.encode_pb_location x encoder;
    Pbrt.Encoder.key 4 Pbrt.Bytes encoder; 
  | None -> ();
  end;
  ()

let rec encode_pb_prune (v:prune) encoder = 
  begin match v.cond with
  | Some x -> 
    Pbrt.Encoder.nested encode_pb_exp x encoder;
    Pbrt.Encoder.key 1 Pbrt.Bytes encoder; 
  | None -> ();
  end;
  begin match v.loc with
  | Some x -> 
    Pbrt.Encoder.nested Capture_typ.encode_pb_location x encoder;
    Pbrt.Encoder.key 2 Pbrt.Bytes encoder; 
  | None -> ();
  end;
  if prune_has_is_then_branch v then (
    Pbrt.Encoder.bool v.is_then_branch encoder;
    Pbrt.Encoder.key 3 Pbrt.Varint encoder; 
  );
  if prune_has_if_kind v then (
    Pbrt.Encoder.int32_as_varint v.if_kind encoder;
    Pbrt.Encoder.key 4 Pbrt.Varint encoder; 
  );
  ()

let rec encode_pb_call_arg (v:call_arg) encoder = 
  begin match v.exp with
  | Some x -> 
    Pbrt.Encoder.nested encode_pb_exp x encoder;
    Pbrt.Encoder.key 1 Pbrt.Bytes encoder; 
  | None -> ();
  end;
  if call_arg_has_typ v then (
    Pbrt.Encoder.int32_as_varint v.typ encoder;
    Pbrt.Encoder.key 2 Pbrt.Varint encoder; 
  );
  ()

let rec encode_pb_call (v:call) encoder = 
  begin match v.ret_id with
  | Some x -> 
    Pbrt.Encoder.nested encode_pb_ident x encoder;
    Pbrt.Encoder.key 1 Pbrt.Bytes encoder; 
  | None -> ();
  end;
  if call_has_ret_typ v then (
    Pbrt.Encoder.int32_as_varint v.ret_typ encoder;
    Pbrt.Encoder.key 2 Pbrt.Varint encoder; 
  );
  begin match v.callee with
  | Some x -> 
    Pbrt.Encoder.nested encode_pb_exp x encoder;
    Pbrt.Encoder.key 3 Pbrt.Bytes encoder; 
  | None -> ();
  end;
  Pbrt.List_util.rev_iter_with (fun x encoder ->
    Pbrt.Encoder.nested encode_pb_call_arg x encoder;
    Pbrt.Encoder.key 4 Pbrt.Bytes encoder; 
  ) v.args encoder;
  begin match v.loc with
  | Some x -> 
    Pbrt.Encoder.nested Capture_typ.encode_pb_location x encoder;
    Pbrt.Encoder.key 5 Pbrt.Bytes encoder; 
  | None -> ();
  end;
  begin match v.flags with
  | Some x -> 
    Pbrt.Encoder.nested encode_pb_call_flags x encoder;
    Pbrt.Encoder.key 6 Pbrt.Bytes encoder; 
  | None -> ();
  end;
  ()

let rec encode_pb_try_loc (v:try_loc) encoder = 
  if try_loc_has_try_id v then (
    Pbrt.Encoder.int64_as_zigzag v.try_id encoder;
    Pbrt.Encoder.key 1 Pbrt.Varint encoder; 
  );
  begin match v.loc with
  | Some x -> 
    Pbrt.Encoder.nested Capture_typ.encode_pb_location x encoder;
    Pbrt.Encoder.key 2 Pbrt.Bytes encoder; 
  | None -> ();
  end;
  ()

let rec encode_pb_exit_scope (v:exit_scope) encoder = 
  Pbrt.List_util.rev_iter_with (fun x encoder ->
    Pbrt.Encoder.nested encode_pb_var x encoder;
    Pbrt.Encoder.key 1 Pbrt.Bytes encoder; 
  ) v.vars encoder;
  begin match v.loc with
  | Some x -> 
    Pbrt.Encoder.nested Capture_typ.encode_pb_location x encoder;
    Pbrt.Encoder.key 2 Pbrt.Bytes encoder; 
  | None -> ();
  end;
  ()

let rec encode_pb_nullify (v:nullify) encoder = 
  begin match v.pvar with
  | Some x -> 
    Pbrt.Encoder.nested encode_pb_pvar x encoder;
    Pbrt.Encoder.key 1 Pbrt.Bytes encoder; 
  | None -> ();
  end;
  begin match v.loc with
  | Some x -> 
    Pbrt.Encoder.nested Capture_typ.encode_pb_location x encoder;
    Pbrt.Encoder.key 2 Pbrt.Bytes encoder; 
  | None -> ();
  end;
  ()

let rec encode_pb_variable_lifetime_begins (v:variable_lifetime_begins) encoder = 
  begin match v.pvar with
  | Some x -> 
    Pbrt.Encoder.nested encode_pb_pvar x encoder;
    Pbrt.Encoder.key 1 Pbrt.Bytes encoder; 
  | None -> ();
  end;
  if variable_lifetime_begins_has_typ v then (
    Pbrt.Encoder.int32_as_varint v.typ encoder;
    Pbrt.Encoder.key 2 Pbrt.Varint encoder; 
  );
  begin match v.loc with
  | Some x -> 
    Pbrt.Encoder.nested Capture_typ.encode_pb_location x encoder;
    Pbrt.Encoder.key 3 Pbrt.Bytes encoder; 
  | None -> ();
  end;
  if variable_lifetime_begins_has_is_cpp_structured_binding v then (
    Pbrt.Encoder.bool v.is_cpp_structured_binding encoder;
    Pbrt.Encoder.key 4 Pbrt.Varint encoder; 
  );
  ()

let rec encode_pb_metadata (v:metadata) encoder = 
  begin match v with
  | Abstract x ->
    Pbrt.Encoder.nested Capture_typ.encode_pb_location x encoder;
    Pbrt.Encoder.key 1 Pbrt.Bytes encoder; 
  | Catch_entry x ->
    Pbrt.Encoder.nested encode_pb_try_loc x encoder;
    Pbrt.Encoder.key 2 Pbrt.Bytes encoder; 
  | Exit_scope x ->
    Pbrt.Encoder.nested encode_pb_exit_scope x encoder;
    Pbrt.Encoder.key 3 Pbrt.Bytes encoder; 
  | Nullify x ->
    Pbrt.Encoder.nested encode_pb_nullify x encoder;
    Pbrt.Encoder.key 4 Pbrt.Bytes encoder; 
  | Loop_back_edge x ->
    Pbrt.Encoder.int64_as_zigzag x encoder;
    Pbrt.Encoder.key 5 Pbrt.Varint encoder; 
  | Loop_entry x ->
    Pbrt.Encoder.int64_as_zigzag x encoder;
    Pbrt.Encoder.key 6 Pbrt.Varint encoder; 
  | Loop_exit x ->
    Pbrt.Encoder.int64_as_zigzag x encoder;
    Pbrt.Encoder.key 7 Pbrt.Varint encoder; 
  | Skip x ->
    Pbrt.Encoder.bool x encoder;
    Pbrt.Encoder.key 8 Pbrt.Varint encoder; 
  | Try_entry x ->
    Pbrt.Encoder.nested encode_pb_try_loc x encoder;
    Pbrt.Encoder.key 9 Pbrt.Bytes encoder; 
  | Try_exit x ->
    Pbrt.Encoder.nested encode_pb_try_loc x encoder;
    Pbrt.Encoder.key 10 Pbrt.Bytes encoder; 
  | Variable_lifetime_begins x ->
    Pbrt.Encoder.nested encode_pb_variable_lifetime_begins x encoder;
    Pbrt.Encoder.key 11 Pbrt.Bytes encoder; 
  end

let rec encode_pb_instr (v:instr) encoder = 
  begin match v with
  | Load x ->
    Pbrt.Encoder.nested encode_pb_load x encoder;
    Pbrt.Encoder.key 1 Pbrt.Bytes encoder; 
  | Store x ->
    Pbrt.Encoder.nested encode_pb_store x encoder;
    Pbrt.Encoder.key 2 Pbrt.Bytes encoder; 
  | Prune x ->
    Pbrt.Encoder.nested encode_pb_prune x encoder;
    Pbrt.Encoder.key 3 Pbrt.Bytes encoder; 
  | Call x ->
    Pbrt.Encoder.nested encode_pb_call x encoder;
    Pbrt.Encoder.key 4 Pbrt.Bytes encoder; 
  | Metadata x ->
    Pbrt.Encoder.nested encode_pb_metadata x encoder;
    Pbrt.Encoder.key 5 Pbrt.Bytes encoder; 
  end

let rec encode_pb_struct_field (v:struct_field) encoder = 
  begin match v.name with
  | Some x -> 
    Pbrt.Encoder.nested encode_pb_fieldname x encoder;
    Pbrt.Encoder.key 1 Pbrt.Bytes encoder; 
  | None -> ();
  end;
  if struct_field_has_typ v then (
    Pbrt.Encoder.int32_as_varint v.typ encoder;
    Pbrt.Encoder.key 2 Pbrt.Varint encoder; 
  );
  begin match v.annot with
  | Some x -> 
    Pbrt.Encoder.nested Capture_typ.encode_pb_annot_item x encoder;
    Pbrt.Encoder.key 3 Pbrt.Bytes encoder; 
  | None -> ();
  end;
  Pbrt.Encoder.nested (fun lst encoder ->
    Pbrt.List_util.rev_iter_with (fun x encoder ->
      Pbrt.Encoder.int32_as_varint x encoder;
    ) lst encoder;
  ) v.objc_property_attributes encoder;
  Pbrt.Encoder.key 4 Pbrt.Bytes encoder; 
  ()

let rec encode_pb_cpp_class_info (v:cpp_class_info) encoder = 
  if cpp_class_info_has_is_trivially_copyable v then (
    Pbrt.Encoder.bool v.is_trivially_copyable encoder;
    Pbrt.Encoder.key 1 Pbrt.Varint encoder; 
  );
  ()

let rec encode_pb_java_class_info (v:java_class_info) encoder = 
  if java_class_info_has_kind v then (
    Pbrt.Encoder.int32_as_varint v.kind encoder;
    Pbrt.Encoder.key 1 Pbrt.Varint encoder; 
  );
  begin match v.loc with
  | Some x -> 
    Pbrt.Encoder.nested Capture_typ.encode_pb_location x encoder;
    Pbrt.Encoder.key 2 Pbrt.Bytes encoder; 
  | None -> ();
  end;
  ()

let rec encode_pb_class_info (v:class_info) encoder = 
  begin match v with
  | No_info x ->
    Pbrt.Encoder.bool x encoder;
    Pbrt.Encoder.key 1 Pbrt.Varint encoder; 
  | Cpp_class_info x ->
    Pbrt.Encoder.nested encode_pb_cpp_class_info x encoder;
    Pbrt.Encoder.key 2 Pbrt.Bytes encoder; 
  | Java_class_info x ->
    Pbrt.Encoder.nested encode_pb_java_class_info x encoder;
    Pbrt.Encoder.key 3 Pbrt.Bytes encoder; 
  | Hack_class_info x ->
    Pbrt.Encoder.int32_as_varint x encoder;
    Pbrt.Encoder.key 4 Pbrt.Varint encoder; 
  end

let rec encode_pb_tenv_method (v:tenv_method) encoder = 
  if tenv_method_has_name v then (
    Pbrt.Encoder.int32_as_varint v.name encoder;
    Pbrt.Encoder.key 1 Pbrt.Varint encoder; 
  );
  if tenv_method_has_llvm_offset v then (
    Pbrt.Encoder.int64_as_zigzag v.llvm_offset encoder;
    Pbrt.Encoder.key 2 Pbrt.Varint encoder; 
  );
  ()

let rec encode_pb_struct_def (v:struct_def) encoder = 
  Pbrt.List_util.rev_iter_with (fun x encoder ->
    Pbrt.Encoder.nested encode_pb_struct_field x encoder;
    Pbrt.Encoder.key 1 Pbrt.Bytes encoder; 
  ) v.fields encoder;
  Pbrt.List_util.rev_iter_with (fun x encoder ->
    Pbrt.Encoder.nested encode_pb_struct_field x encoder;
    Pbrt.Encoder.key 2 Pbrt.Bytes encoder; 
  ) v.statics encoder;
  Pbrt.Encoder.nested (fun lst encoder ->
    Pbrt.List_util.rev_iter_with (fun x encoder ->
      Pbrt.Encoder.int32_as_varint x encoder;
    ) lst encoder;
  ) v.supers encoder;
  Pbrt.Encoder.key 3 Pbrt.Bytes encoder; 
  Pbrt.Encoder.nested (fun lst encoder ->
    Pbrt.List_util.rev_iter_with (fun x encoder ->
      Pbrt.Encoder.int32_as_varint x encoder;
    ) lst encoder;
  ) v.objc_protocols encoder;
  Pbrt.Encoder.key 4 Pbrt.Bytes encoder; 
  Pbrt.List_util.rev_iter_with (fun x encoder ->
    Pbrt.Encoder.nested encode_pb_tenv_method x encoder;
    Pbrt.Encoder.key 5 Pbrt.Bytes encoder; 
  ) v.methods encoder;
  Pbrt.Encoder.nested (fun lst encoder ->
    Pbrt.List_util.rev_iter_with (fun x encoder ->
      Pbrt.Encoder.int32_as_varint x encoder;
    ) lst encoder;
  ) v.exported_objc_methods encoder;
  Pbrt.Encoder.key 6 Pbrt.Bytes encoder; 
  begin match v.annots with
  | Some x -> 
    Pbrt.Encoder.nested Capture_typ.encode_pb_annot_item x encoder;
    Pbrt.Encoder.key 7 Pbrt.Bytes encoder; 
  | None -> ();
  end;
  begin match v.class_info with
  | Some x -> 
    Pbrt.Encoder.nested encode_pb_class_info x encoder;
    Pbrt.Encoder.key 8 Pbrt.Bytes encoder; 
  | None -> ();
  end;
  if struct_def_has_dummy v then (
    Pbrt.Encoder.bool v.dummy encoder;
    Pbrt.Encoder.key 9 Pbrt.Varint encoder; 
  );
  if struct_def_has_source_file v then (
    Pbrt.Encoder.int32_as_varint v.source_file encoder;
    Pbrt.Encoder.key 10 Pbrt.Varint encoder; 
  );
  ()

[@@@ocaml.warning "-23-27-30-39"]

(** {2 Protobuf Decoding} *)

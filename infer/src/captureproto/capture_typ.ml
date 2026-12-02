[@@@ocaml.warning "-23-27-30-39-44"]

type int_lit_value =
  | Small of int64
  | Big of string

type int_lit = {
  mutable _presence: Pbrt.Bitfield.t; (** presence for 2 fields *)
  mutable value : int_lit_value option;
  mutable is_unsigned : bool;
  mutable is_pointer : bool;
}

type mangled = {
  mutable _presence: Pbrt.Bitfield.t; (** presence for 2 fields *)
  mutable plain : string;
  mutable mangled : string;
}

type qual_name = {
  mutable parts : string list;
}

type location = {
  mutable _presence: Pbrt.Bitfield.t; (** presence for 5 fields *)
  mutable file : int32;
  mutable line : int64;
  mutable col : int64;
  mutable macro_file : int32;
  mutable macro_line : int64;
}

type type_quals = {
  mutable _presence: Pbrt.Bitfield.t; (** presence for 4 fields *)
  mutable is_const : bool;
  mutable is_reference : bool;
  mutable is_restrict : bool;
  mutable is_volatile : bool;
}

type fun_proto = {
  mutable _presence: Pbrt.Bitfield.t; (** presence for 1 fields *)
  mutable params : int32 list;
  mutable ret : int32;
}

type tptr = {
  mutable _presence: Pbrt.Bitfield.t; (** presence for 2 fields *)
  mutable elt : int32;
  mutable kind : int32;
}

type tarray = {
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

type typ = {
  mutable desc : typ_desc option;
  mutable quals : type_quals option;
}

type template_arg =
  | Ttype of int32
  | Tint of int64
  | Tnull of bool
  | Tnullptr of bool
  | Topaque of bool

type template = {
  mutable _presence: Pbrt.Bitfield.t; (** presence for 1 fields *)
  mutable mangled : string;
  mutable args : template_arg list;
}

type template_spec =
  | No_template of bool
  | Template of template

type cpp_class_name = {
  mutable _presence: Pbrt.Bitfield.t; (** presence for 1 fields *)
  mutable name : qual_name option;
  mutable template_spec_info : template_spec option;
  mutable is_union : bool;
}

type csharp_class_name = {
  mutable _presence: Pbrt.Bitfield.t; (** presence for 2 fields *)
  mutable classname : string;
  mutable namespace : string;
}

type gen_server_pid = {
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

type hack_class_name = {
  mutable _presence: Pbrt.Bitfield.t; (** presence for 2 fields *)
  mutable namespace : string;
  mutable classname : string;
}

type java_class_name = {
  mutable _presence: Pbrt.Bitfield.t; (** presence for 2 fields *)
  mutable classname : string;
  mutable package : string;
}

type py_module_class = {
  mutable _presence: Pbrt.Bitfield.t; (** presence for 2 fields *)
  mutable module_name : string;
  mutable class_name : string;
}

type py_module_attr = {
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

type swift_class_name = {
  mutable _presence: Pbrt.Bitfield.t; (** presence for 2 fields *)
  mutable mangled : string;
  mutable plain_name : string;
  mutable args : swift_class_name list;
}

type objc_block_sig = {
  mutable _presence: Pbrt.Bitfield.t; (** presence for 3 fields *)
  mutable class_name : int32;
  mutable name : string;
  mutable mangled : string;
}

type cfunction_sig = {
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

type annot_enum = {
  mutable _presence: Pbrt.Bitfield.t; (** presence for 2 fields *)
  mutable class_typ : int32;
  mutable value : string;
}

type annot = {
  mutable _presence: Pbrt.Bitfield.t; (** presence for 1 fields *)
  mutable class_name : string;
  mutable parameters : annot_param list;
}

and annot_param = {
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

and annot_array = {
  mutable values : annot_value list;
}

type annot_item = {
  mutable annots : annot list;
}

let default_int_lit_value (): int_lit_value = Small (0L)

let default_int_lit (): int_lit =
{
  _presence=Pbrt.Bitfield.empty;
  value=None;
  is_unsigned=false;
  is_pointer=false;
}

let default_mangled (): mangled =
{
  _presence=Pbrt.Bitfield.empty;
  plain="";
  mangled="";
}

let default_qual_name (): qual_name =
{
  parts=[];
}

let default_location (): location =
{
  _presence=Pbrt.Bitfield.empty;
  file=0l;
  line=0L;
  col=0L;
  macro_file=0l;
  macro_line=0L;
}

let default_type_quals (): type_quals =
{
  _presence=Pbrt.Bitfield.empty;
  is_const=false;
  is_reference=false;
  is_restrict=false;
  is_volatile=false;
}

let default_fun_proto (): fun_proto =
{
  _presence=Pbrt.Bitfield.empty;
  params=[];
  ret=0l;
}

let default_tptr (): tptr =
{
  _presence=Pbrt.Bitfield.empty;
  elt=0l;
  kind=0l;
}

let default_tarray (): tarray =
{
  _presence=Pbrt.Bitfield.empty;
  elt=0l;
  length=None;
  stride=None;
}

let default_typ_desc (): typ_desc = Tint (0l)

let default_typ (): typ =
{
  desc=None;
  quals=None;
}

let default_template_arg (): template_arg = Ttype (0l)

let default_template (): template =
{
  _presence=Pbrt.Bitfield.empty;
  mangled="";
  args=[];
}

let default_template_spec (): template_spec = No_template (false)

let default_cpp_class_name (): cpp_class_name =
{
  _presence=Pbrt.Bitfield.empty;
  name=None;
  template_spec_info=None;
  is_union=false;
}

let default_csharp_class_name (): csharp_class_name =
{
  _presence=Pbrt.Bitfield.empty;
  classname="";
  namespace="";
}

let default_gen_server_pid (): gen_server_pid =
{
  _presence=Pbrt.Bitfield.empty;
  module_name="";
}

let default_erlang_type_name (): erlang_type_name = Any (false)

let default_hack_class_name (): hack_class_name =
{
  _presence=Pbrt.Bitfield.empty;
  namespace="";
  classname="";
}

let default_java_class_name (): java_class_name =
{
  _presence=Pbrt.Bitfield.empty;
  classname="";
  package="";
}

let default_py_module_class (): py_module_class =
{
  _presence=Pbrt.Bitfield.empty;
  module_name="";
  class_name="";
}

let default_py_module_attr (): py_module_attr =
{
  _presence=Pbrt.Bitfield.empty;
  module_name="";
  attr_name="";
}

let default_python_class_name (): python_class_name = Builtin ("")

let default_swift_class_name (): swift_class_name =
{
  _presence=Pbrt.Bitfield.empty;
  mangled="";
  plain_name="";
  args=[];
}

let default_objc_block_sig (): objc_block_sig =
{
  _presence=Pbrt.Bitfield.empty;
  class_name=0l;
  name="";
  mangled="";
}

let default_cfunction_sig (): cfunction_sig =
{
  _presence=Pbrt.Bitfield.empty;
  c_name=None;
  c_mangled="";
  c_template_args=None;
}

let default_typ_name (): typ_name = Cstruct (default_qual_name ())

let default_annot_enum (): annot_enum =
{
  _presence=Pbrt.Bitfield.empty;
  class_typ=0l;
  value="";
}

let default_annot (): annot =
{
  _presence=Pbrt.Bitfield.empty;
  class_name="";
  parameters=[];
}

let default_annot_param (): annot_param =
{
  _presence=Pbrt.Bitfield.empty;
  name="";
  value=None;
}

let default_annot_value (): annot_value = Str ("")

let default_annot_array (): annot_array =
{
  values=[];
}

let default_annot_item (): annot_item =
{
  annots=[];
}


(** {2 Make functions} *)

let[@inline] int_lit_has_value (self:int_lit) : bool = self.value != None
let[@inline] int_lit_has_is_unsigned (self:int_lit) : bool = (Pbrt.Bitfield.get self._presence 0)
let[@inline] int_lit_has_is_pointer (self:int_lit) : bool = (Pbrt.Bitfield.get self._presence 1)

let[@inline] int_lit_set_value (self:int_lit) (x:int_lit_value) : unit =
  self.value <- Some x
let[@inline] int_lit_set_is_unsigned (self:int_lit) (x:bool) : unit =
  self._presence <- (Pbrt.Bitfield.set self._presence 0); self.is_unsigned <- x
let[@inline] int_lit_set_is_pointer (self:int_lit) (x:bool) : unit =
  self._presence <- (Pbrt.Bitfield.set self._presence 1); self.is_pointer <- x

let copy_int_lit (self:int_lit) : int_lit =
  { self with value = self.value }

let make_int_lit 
  ?(value:int_lit_value option)
  ?(is_unsigned:bool option)
  ?(is_pointer:bool option)
  () : int_lit  =
  let _res = default_int_lit () in
  (match value with
  | None -> ()
  | Some v -> int_lit_set_value _res v);
  (match is_unsigned with
  | None -> ()
  | Some v -> int_lit_set_is_unsigned _res v);
  (match is_pointer with
  | None -> ()
  | Some v -> int_lit_set_is_pointer _res v);
  _res

let[@inline] mangled_has_plain (self:mangled) : bool = (Pbrt.Bitfield.get self._presence 0)
let[@inline] mangled_has_mangled (self:mangled) : bool = (Pbrt.Bitfield.get self._presence 1)

let[@inline] mangled_set_plain (self:mangled) (x:string) : unit =
  self._presence <- (Pbrt.Bitfield.set self._presence 0); self.plain <- x
let[@inline] mangled_set_mangled (self:mangled) (x:string) : unit =
  self._presence <- (Pbrt.Bitfield.set self._presence 1); self.mangled <- x

let copy_mangled (self:mangled) : mangled =
  { self with plain = self.plain }

let make_mangled 
  ?(plain:string option)
  ?(mangled:string option)
  () : mangled  =
  let _res = default_mangled () in
  (match plain with
  | None -> ()
  | Some v -> mangled_set_plain _res v);
  (match mangled with
  | None -> ()
  | Some v -> mangled_set_mangled _res v);
  _res


let[@inline] qual_name_set_parts (self:qual_name) (x:string list) : unit =
  self.parts <- x

let copy_qual_name (self:qual_name) : qual_name =
  { self with parts = self.parts }

let make_qual_name 
  ?(parts=[])
  () : qual_name  =
  let _res = default_qual_name () in
  qual_name_set_parts _res parts;
  _res

let[@inline] location_has_file (self:location) : bool = (Pbrt.Bitfield.get self._presence 0)
let[@inline] location_has_line (self:location) : bool = (Pbrt.Bitfield.get self._presence 1)
let[@inline] location_has_col (self:location) : bool = (Pbrt.Bitfield.get self._presence 2)
let[@inline] location_has_macro_file (self:location) : bool = (Pbrt.Bitfield.get self._presence 3)
let[@inline] location_has_macro_line (self:location) : bool = (Pbrt.Bitfield.get self._presence 4)

let[@inline] location_set_file (self:location) (x:int32) : unit =
  self._presence <- (Pbrt.Bitfield.set self._presence 0); self.file <- x
let[@inline] location_set_line (self:location) (x:int64) : unit =
  self._presence <- (Pbrt.Bitfield.set self._presence 1); self.line <- x
let[@inline] location_set_col (self:location) (x:int64) : unit =
  self._presence <- (Pbrt.Bitfield.set self._presence 2); self.col <- x
let[@inline] location_set_macro_file (self:location) (x:int32) : unit =
  self._presence <- (Pbrt.Bitfield.set self._presence 3); self.macro_file <- x
let[@inline] location_set_macro_line (self:location) (x:int64) : unit =
  self._presence <- (Pbrt.Bitfield.set self._presence 4); self.macro_line <- x

let copy_location (self:location) : location =
  { self with file = self.file }

let make_location 
  ?(file:int32 option)
  ?(line:int64 option)
  ?(col:int64 option)
  ?(macro_file:int32 option)
  ?(macro_line:int64 option)
  () : location  =
  let _res = default_location () in
  (match file with
  | None -> ()
  | Some v -> location_set_file _res v);
  (match line with
  | None -> ()
  | Some v -> location_set_line _res v);
  (match col with
  | None -> ()
  | Some v -> location_set_col _res v);
  (match macro_file with
  | None -> ()
  | Some v -> location_set_macro_file _res v);
  (match macro_line with
  | None -> ()
  | Some v -> location_set_macro_line _res v);
  _res

let[@inline] type_quals_has_is_const (self:type_quals) : bool = (Pbrt.Bitfield.get self._presence 0)
let[@inline] type_quals_has_is_reference (self:type_quals) : bool = (Pbrt.Bitfield.get self._presence 1)
let[@inline] type_quals_has_is_restrict (self:type_quals) : bool = (Pbrt.Bitfield.get self._presence 2)
let[@inline] type_quals_has_is_volatile (self:type_quals) : bool = (Pbrt.Bitfield.get self._presence 3)

let[@inline] type_quals_set_is_const (self:type_quals) (x:bool) : unit =
  self._presence <- (Pbrt.Bitfield.set self._presence 0); self.is_const <- x
let[@inline] type_quals_set_is_reference (self:type_quals) (x:bool) : unit =
  self._presence <- (Pbrt.Bitfield.set self._presence 1); self.is_reference <- x
let[@inline] type_quals_set_is_restrict (self:type_quals) (x:bool) : unit =
  self._presence <- (Pbrt.Bitfield.set self._presence 2); self.is_restrict <- x
let[@inline] type_quals_set_is_volatile (self:type_quals) (x:bool) : unit =
  self._presence <- (Pbrt.Bitfield.set self._presence 3); self.is_volatile <- x

let copy_type_quals (self:type_quals) : type_quals =
  { self with is_const = self.is_const }

let make_type_quals 
  ?(is_const:bool option)
  ?(is_reference:bool option)
  ?(is_restrict:bool option)
  ?(is_volatile:bool option)
  () : type_quals  =
  let _res = default_type_quals () in
  (match is_const with
  | None -> ()
  | Some v -> type_quals_set_is_const _res v);
  (match is_reference with
  | None -> ()
  | Some v -> type_quals_set_is_reference _res v);
  (match is_restrict with
  | None -> ()
  | Some v -> type_quals_set_is_restrict _res v);
  (match is_volatile with
  | None -> ()
  | Some v -> type_quals_set_is_volatile _res v);
  _res

let[@inline] fun_proto_has_ret (self:fun_proto) : bool = (Pbrt.Bitfield.get self._presence 0)

let[@inline] fun_proto_set_params (self:fun_proto) (x:int32 list) : unit =
  self.params <- x
let[@inline] fun_proto_set_ret (self:fun_proto) (x:int32) : unit =
  self._presence <- (Pbrt.Bitfield.set self._presence 0); self.ret <- x

let copy_fun_proto (self:fun_proto) : fun_proto =
  { self with params = self.params }

let make_fun_proto 
  ?(params=[])
  ?(ret:int32 option)
  () : fun_proto  =
  let _res = default_fun_proto () in
  fun_proto_set_params _res params;
  (match ret with
  | None -> ()
  | Some v -> fun_proto_set_ret _res v);
  _res

let[@inline] tptr_has_elt (self:tptr) : bool = (Pbrt.Bitfield.get self._presence 0)
let[@inline] tptr_has_kind (self:tptr) : bool = (Pbrt.Bitfield.get self._presence 1)

let[@inline] tptr_set_elt (self:tptr) (x:int32) : unit =
  self._presence <- (Pbrt.Bitfield.set self._presence 0); self.elt <- x
let[@inline] tptr_set_kind (self:tptr) (x:int32) : unit =
  self._presence <- (Pbrt.Bitfield.set self._presence 1); self.kind <- x

let copy_tptr (self:tptr) : tptr =
  { self with elt = self.elt }

let make_tptr 
  ?(elt:int32 option)
  ?(kind:int32 option)
  () : tptr  =
  let _res = default_tptr () in
  (match elt with
  | None -> ()
  | Some v -> tptr_set_elt _res v);
  (match kind with
  | None -> ()
  | Some v -> tptr_set_kind _res v);
  _res

let[@inline] tarray_has_elt (self:tarray) : bool = (Pbrt.Bitfield.get self._presence 0)
let[@inline] tarray_has_length (self:tarray) : bool = self.length != None
let[@inline] tarray_has_stride (self:tarray) : bool = self.stride != None

let[@inline] tarray_set_elt (self:tarray) (x:int32) : unit =
  self._presence <- (Pbrt.Bitfield.set self._presence 0); self.elt <- x
let[@inline] tarray_set_length (self:tarray) (x:int_lit) : unit =
  self.length <- Some x
let[@inline] tarray_set_stride (self:tarray) (x:int_lit) : unit =
  self.stride <- Some x

let copy_tarray (self:tarray) : tarray =
  { self with elt = self.elt }

let make_tarray 
  ?(elt:int32 option)
  ?(length:int_lit option)
  ?(stride:int_lit option)
  () : tarray  =
  let _res = default_tarray () in
  (match elt with
  | None -> ()
  | Some v -> tarray_set_elt _res v);
  (match length with
  | None -> ()
  | Some v -> tarray_set_length _res v);
  (match stride with
  | None -> ()
  | Some v -> tarray_set_stride _res v);
  _res

let[@inline] typ_has_desc (self:typ) : bool = self.desc != None
let[@inline] typ_has_quals (self:typ) : bool = self.quals != None

let[@inline] typ_set_desc (self:typ) (x:typ_desc) : unit =
  self.desc <- Some x
let[@inline] typ_set_quals (self:typ) (x:type_quals) : unit =
  self.quals <- Some x

let copy_typ (self:typ) : typ =
  { self with desc = self.desc }

let make_typ 
  ?(desc:typ_desc option)
  ?(quals:type_quals option)
  () : typ  =
  let _res = default_typ () in
  (match desc with
  | None -> ()
  | Some v -> typ_set_desc _res v);
  (match quals with
  | None -> ()
  | Some v -> typ_set_quals _res v);
  _res

let[@inline] template_has_mangled (self:template) : bool = (Pbrt.Bitfield.get self._presence 0)

let[@inline] template_set_mangled (self:template) (x:string) : unit =
  self._presence <- (Pbrt.Bitfield.set self._presence 0); self.mangled <- x
let[@inline] template_set_args (self:template) (x:template_arg list) : unit =
  self.args <- x

let copy_template (self:template) : template =
  { self with mangled = self.mangled }

let make_template 
  ?(mangled:string option)
  ?(args=[])
  () : template  =
  let _res = default_template () in
  (match mangled with
  | None -> ()
  | Some v -> template_set_mangled _res v);
  template_set_args _res args;
  _res

let[@inline] cpp_class_name_has_name (self:cpp_class_name) : bool = self.name != None
let[@inline] cpp_class_name_has_template_spec_info (self:cpp_class_name) : bool = self.template_spec_info != None
let[@inline] cpp_class_name_has_is_union (self:cpp_class_name) : bool = (Pbrt.Bitfield.get self._presence 0)

let[@inline] cpp_class_name_set_name (self:cpp_class_name) (x:qual_name) : unit =
  self.name <- Some x
let[@inline] cpp_class_name_set_template_spec_info (self:cpp_class_name) (x:template_spec) : unit =
  self.template_spec_info <- Some x
let[@inline] cpp_class_name_set_is_union (self:cpp_class_name) (x:bool) : unit =
  self._presence <- (Pbrt.Bitfield.set self._presence 0); self.is_union <- x

let copy_cpp_class_name (self:cpp_class_name) : cpp_class_name =
  { self with name = self.name }

let make_cpp_class_name 
  ?(name:qual_name option)
  ?(template_spec_info:template_spec option)
  ?(is_union:bool option)
  () : cpp_class_name  =
  let _res = default_cpp_class_name () in
  (match name with
  | None -> ()
  | Some v -> cpp_class_name_set_name _res v);
  (match template_spec_info with
  | None -> ()
  | Some v -> cpp_class_name_set_template_spec_info _res v);
  (match is_union with
  | None -> ()
  | Some v -> cpp_class_name_set_is_union _res v);
  _res

let[@inline] csharp_class_name_has_classname (self:csharp_class_name) : bool = (Pbrt.Bitfield.get self._presence 0)
let[@inline] csharp_class_name_has_namespace (self:csharp_class_name) : bool = (Pbrt.Bitfield.get self._presence 1)

let[@inline] csharp_class_name_set_classname (self:csharp_class_name) (x:string) : unit =
  self._presence <- (Pbrt.Bitfield.set self._presence 0); self.classname <- x
let[@inline] csharp_class_name_set_namespace (self:csharp_class_name) (x:string) : unit =
  self._presence <- (Pbrt.Bitfield.set self._presence 1); self.namespace <- x

let copy_csharp_class_name (self:csharp_class_name) : csharp_class_name =
  { self with classname = self.classname }

let make_csharp_class_name 
  ?(classname:string option)
  ?(namespace:string option)
  () : csharp_class_name  =
  let _res = default_csharp_class_name () in
  (match classname with
  | None -> ()
  | Some v -> csharp_class_name_set_classname _res v);
  (match namespace with
  | None -> ()
  | Some v -> csharp_class_name_set_namespace _res v);
  _res

let[@inline] gen_server_pid_has_module_name (self:gen_server_pid) : bool = (Pbrt.Bitfield.get self._presence 0)

let[@inline] gen_server_pid_set_module_name (self:gen_server_pid) (x:string) : unit =
  self._presence <- (Pbrt.Bitfield.set self._presence 0); self.module_name <- x

let copy_gen_server_pid (self:gen_server_pid) : gen_server_pid =
  { self with module_name = self.module_name }

let make_gen_server_pid 
  ?(module_name:string option)
  () : gen_server_pid  =
  let _res = default_gen_server_pid () in
  (match module_name with
  | None -> ()
  | Some v -> gen_server_pid_set_module_name _res v);
  _res

let[@inline] hack_class_name_has_namespace (self:hack_class_name) : bool = (Pbrt.Bitfield.get self._presence 0)
let[@inline] hack_class_name_has_classname (self:hack_class_name) : bool = (Pbrt.Bitfield.get self._presence 1)

let[@inline] hack_class_name_set_namespace (self:hack_class_name) (x:string) : unit =
  self._presence <- (Pbrt.Bitfield.set self._presence 0); self.namespace <- x
let[@inline] hack_class_name_set_classname (self:hack_class_name) (x:string) : unit =
  self._presence <- (Pbrt.Bitfield.set self._presence 1); self.classname <- x

let copy_hack_class_name (self:hack_class_name) : hack_class_name =
  { self with namespace = self.namespace }

let make_hack_class_name 
  ?(namespace:string option)
  ?(classname:string option)
  () : hack_class_name  =
  let _res = default_hack_class_name () in
  (match namespace with
  | None -> ()
  | Some v -> hack_class_name_set_namespace _res v);
  (match classname with
  | None -> ()
  | Some v -> hack_class_name_set_classname _res v);
  _res

let[@inline] java_class_name_has_classname (self:java_class_name) : bool = (Pbrt.Bitfield.get self._presence 0)
let[@inline] java_class_name_has_package (self:java_class_name) : bool = (Pbrt.Bitfield.get self._presence 1)

let[@inline] java_class_name_set_classname (self:java_class_name) (x:string) : unit =
  self._presence <- (Pbrt.Bitfield.set self._presence 0); self.classname <- x
let[@inline] java_class_name_set_package (self:java_class_name) (x:string) : unit =
  self._presence <- (Pbrt.Bitfield.set self._presence 1); self.package <- x

let copy_java_class_name (self:java_class_name) : java_class_name =
  { self with classname = self.classname }

let make_java_class_name 
  ?(classname:string option)
  ?(package:string option)
  () : java_class_name  =
  let _res = default_java_class_name () in
  (match classname with
  | None -> ()
  | Some v -> java_class_name_set_classname _res v);
  (match package with
  | None -> ()
  | Some v -> java_class_name_set_package _res v);
  _res

let[@inline] py_module_class_has_module_name (self:py_module_class) : bool = (Pbrt.Bitfield.get self._presence 0)
let[@inline] py_module_class_has_class_name (self:py_module_class) : bool = (Pbrt.Bitfield.get self._presence 1)

let[@inline] py_module_class_set_module_name (self:py_module_class) (x:string) : unit =
  self._presence <- (Pbrt.Bitfield.set self._presence 0); self.module_name <- x
let[@inline] py_module_class_set_class_name (self:py_module_class) (x:string) : unit =
  self._presence <- (Pbrt.Bitfield.set self._presence 1); self.class_name <- x

let copy_py_module_class (self:py_module_class) : py_module_class =
  { self with module_name = self.module_name }

let make_py_module_class 
  ?(module_name:string option)
  ?(class_name:string option)
  () : py_module_class  =
  let _res = default_py_module_class () in
  (match module_name with
  | None -> ()
  | Some v -> py_module_class_set_module_name _res v);
  (match class_name with
  | None -> ()
  | Some v -> py_module_class_set_class_name _res v);
  _res

let[@inline] py_module_attr_has_module_name (self:py_module_attr) : bool = (Pbrt.Bitfield.get self._presence 0)
let[@inline] py_module_attr_has_attr_name (self:py_module_attr) : bool = (Pbrt.Bitfield.get self._presence 1)

let[@inline] py_module_attr_set_module_name (self:py_module_attr) (x:string) : unit =
  self._presence <- (Pbrt.Bitfield.set self._presence 0); self.module_name <- x
let[@inline] py_module_attr_set_attr_name (self:py_module_attr) (x:string) : unit =
  self._presence <- (Pbrt.Bitfield.set self._presence 1); self.attr_name <- x

let copy_py_module_attr (self:py_module_attr) : py_module_attr =
  { self with module_name = self.module_name }

let make_py_module_attr 
  ?(module_name:string option)
  ?(attr_name:string option)
  () : py_module_attr  =
  let _res = default_py_module_attr () in
  (match module_name with
  | None -> ()
  | Some v -> py_module_attr_set_module_name _res v);
  (match attr_name with
  | None -> ()
  | Some v -> py_module_attr_set_attr_name _res v);
  _res

let[@inline] swift_class_name_has_mangled (self:swift_class_name) : bool = (Pbrt.Bitfield.get self._presence 0)
let[@inline] swift_class_name_has_plain_name (self:swift_class_name) : bool = (Pbrt.Bitfield.get self._presence 1)

let[@inline] swift_class_name_set_mangled (self:swift_class_name) (x:string) : unit =
  self._presence <- (Pbrt.Bitfield.set self._presence 0); self.mangled <- x
let[@inline] swift_class_name_set_plain_name (self:swift_class_name) (x:string) : unit =
  self._presence <- (Pbrt.Bitfield.set self._presence 1); self.plain_name <- x
let[@inline] swift_class_name_set_args (self:swift_class_name) (x:swift_class_name list) : unit =
  self.args <- x

let copy_swift_class_name (self:swift_class_name) : swift_class_name =
  { self with mangled = self.mangled }

let make_swift_class_name 
  ?(mangled:string option)
  ?(plain_name:string option)
  ?(args=[])
  () : swift_class_name  =
  let _res = default_swift_class_name () in
  (match mangled with
  | None -> ()
  | Some v -> swift_class_name_set_mangled _res v);
  (match plain_name with
  | None -> ()
  | Some v -> swift_class_name_set_plain_name _res v);
  swift_class_name_set_args _res args;
  _res

let[@inline] objc_block_sig_has_class_name (self:objc_block_sig) : bool = (Pbrt.Bitfield.get self._presence 0)
let[@inline] objc_block_sig_has_name (self:objc_block_sig) : bool = (Pbrt.Bitfield.get self._presence 1)
let[@inline] objc_block_sig_has_mangled (self:objc_block_sig) : bool = (Pbrt.Bitfield.get self._presence 2)

let[@inline] objc_block_sig_set_class_name (self:objc_block_sig) (x:int32) : unit =
  self._presence <- (Pbrt.Bitfield.set self._presence 0); self.class_name <- x
let[@inline] objc_block_sig_set_name (self:objc_block_sig) (x:string) : unit =
  self._presence <- (Pbrt.Bitfield.set self._presence 1); self.name <- x
let[@inline] objc_block_sig_set_mangled (self:objc_block_sig) (x:string) : unit =
  self._presence <- (Pbrt.Bitfield.set self._presence 2); self.mangled <- x

let copy_objc_block_sig (self:objc_block_sig) : objc_block_sig =
  { self with class_name = self.class_name }

let make_objc_block_sig 
  ?(class_name:int32 option)
  ?(name:string option)
  ?(mangled:string option)
  () : objc_block_sig  =
  let _res = default_objc_block_sig () in
  (match class_name with
  | None -> ()
  | Some v -> objc_block_sig_set_class_name _res v);
  (match name with
  | None -> ()
  | Some v -> objc_block_sig_set_name _res v);
  (match mangled with
  | None -> ()
  | Some v -> objc_block_sig_set_mangled _res v);
  _res

let[@inline] cfunction_sig_has_c_name (self:cfunction_sig) : bool = self.c_name != None
let[@inline] cfunction_sig_has_c_mangled (self:cfunction_sig) : bool = (Pbrt.Bitfield.get self._presence 0)
let[@inline] cfunction_sig_has_c_template_args (self:cfunction_sig) : bool = self.c_template_args != None

let[@inline] cfunction_sig_set_c_name (self:cfunction_sig) (x:qual_name) : unit =
  self.c_name <- Some x
let[@inline] cfunction_sig_set_c_mangled (self:cfunction_sig) (x:string) : unit =
  self._presence <- (Pbrt.Bitfield.set self._presence 0); self.c_mangled <- x
let[@inline] cfunction_sig_set_c_template_args (self:cfunction_sig) (x:template_spec) : unit =
  self.c_template_args <- Some x

let copy_cfunction_sig (self:cfunction_sig) : cfunction_sig =
  { self with c_name = self.c_name }

let make_cfunction_sig 
  ?(c_name:qual_name option)
  ?(c_mangled:string option)
  ?(c_template_args:template_spec option)
  () : cfunction_sig  =
  let _res = default_cfunction_sig () in
  (match c_name with
  | None -> ()
  | Some v -> cfunction_sig_set_c_name _res v);
  (match c_mangled with
  | None -> ()
  | Some v -> cfunction_sig_set_c_mangled _res v);
  (match c_template_args with
  | None -> ()
  | Some v -> cfunction_sig_set_c_template_args _res v);
  _res

let[@inline] annot_enum_has_class_typ (self:annot_enum) : bool = (Pbrt.Bitfield.get self._presence 0)
let[@inline] annot_enum_has_value (self:annot_enum) : bool = (Pbrt.Bitfield.get self._presence 1)

let[@inline] annot_enum_set_class_typ (self:annot_enum) (x:int32) : unit =
  self._presence <- (Pbrt.Bitfield.set self._presence 0); self.class_typ <- x
let[@inline] annot_enum_set_value (self:annot_enum) (x:string) : unit =
  self._presence <- (Pbrt.Bitfield.set self._presence 1); self.value <- x

let copy_annot_enum (self:annot_enum) : annot_enum =
  { self with class_typ = self.class_typ }

let make_annot_enum 
  ?(class_typ:int32 option)
  ?(value:string option)
  () : annot_enum  =
  let _res = default_annot_enum () in
  (match class_typ with
  | None -> ()
  | Some v -> annot_enum_set_class_typ _res v);
  (match value with
  | None -> ()
  | Some v -> annot_enum_set_value _res v);
  _res

let[@inline] annot_has_class_name (self:annot) : bool = (Pbrt.Bitfield.get self._presence 0)

let[@inline] annot_set_class_name (self:annot) (x:string) : unit =
  self._presence <- (Pbrt.Bitfield.set self._presence 0); self.class_name <- x
let[@inline] annot_set_parameters (self:annot) (x:annot_param list) : unit =
  self.parameters <- x

let copy_annot (self:annot) : annot =
  { self with class_name = self.class_name }

let make_annot 
  ?(class_name:string option)
  ?(parameters=[])
  () : annot  =
  let _res = default_annot () in
  (match class_name with
  | None -> ()
  | Some v -> annot_set_class_name _res v);
  annot_set_parameters _res parameters;
  _res

let[@inline] annot_param_has_name (self:annot_param) : bool = (Pbrt.Bitfield.get self._presence 0)
let[@inline] annot_param_has_value (self:annot_param) : bool = self.value != None

let[@inline] annot_param_set_name (self:annot_param) (x:string) : unit =
  self._presence <- (Pbrt.Bitfield.set self._presence 0); self.name <- x
let[@inline] annot_param_set_value (self:annot_param) (x:annot_value) : unit =
  self.value <- Some x

let copy_annot_param (self:annot_param) : annot_param =
  { self with name = self.name }

let make_annot_param 
  ?(name:string option)
  ?(value:annot_value option)
  () : annot_param  =
  let _res = default_annot_param () in
  (match name with
  | None -> ()
  | Some v -> annot_param_set_name _res v);
  (match value with
  | None -> ()
  | Some v -> annot_param_set_value _res v);
  _res


let[@inline] annot_array_set_values (self:annot_array) (x:annot_value list) : unit =
  self.values <- x

let copy_annot_array (self:annot_array) : annot_array =
  { self with values = self.values }

let make_annot_array 
  ?(values=[])
  () : annot_array  =
  let _res = default_annot_array () in
  annot_array_set_values _res values;
  _res


let[@inline] annot_item_set_annots (self:annot_item) (x:annot list) : unit =
  self.annots <- x

let copy_annot_item (self:annot_item) : annot_item =
  { self with annots = self.annots }

let make_annot_item 
  ?(annots=[])
  () : annot_item  =
  let _res = default_annot_item () in
  annot_item_set_annots _res annots;
  _res

[@@@ocaml.warning "-23-27-30-39"]

(** {2 Protobuf Encoding} *)

let rec encode_pb_int_lit_value (v:int_lit_value) encoder = 
  begin match v with
  | Small x ->
    Pbrt.Encoder.int64_as_zigzag x encoder;
    Pbrt.Encoder.key 1 Pbrt.Varint encoder; 
  | Big x ->
    Pbrt.Encoder.string x encoder;
    Pbrt.Encoder.key 2 Pbrt.Bytes encoder; 
  end

let rec encode_pb_int_lit (v:int_lit) encoder = 
  begin match v.value with
  | Some x -> 
    Pbrt.Encoder.nested encode_pb_int_lit_value x encoder;
    Pbrt.Encoder.key 1 Pbrt.Bytes encoder; 
  | None -> ();
  end;
  if int_lit_has_is_unsigned v then (
    Pbrt.Encoder.bool v.is_unsigned encoder;
    Pbrt.Encoder.key 2 Pbrt.Varint encoder; 
  );
  if int_lit_has_is_pointer v then (
    Pbrt.Encoder.bool v.is_pointer encoder;
    Pbrt.Encoder.key 3 Pbrt.Varint encoder; 
  );
  ()

let rec encode_pb_mangled (v:mangled) encoder = 
  if mangled_has_plain v then (
    Pbrt.Encoder.string v.plain encoder;
    Pbrt.Encoder.key 1 Pbrt.Bytes encoder; 
  );
  if mangled_has_mangled v then (
    Pbrt.Encoder.string v.mangled encoder;
    Pbrt.Encoder.key 2 Pbrt.Bytes encoder; 
  );
  ()

let rec encode_pb_qual_name (v:qual_name) encoder = 
  Pbrt.List_util.rev_iter_with (fun x encoder ->
    Pbrt.Encoder.string x encoder;
    Pbrt.Encoder.key 1 Pbrt.Bytes encoder; 
  ) v.parts encoder;
  ()

let rec encode_pb_location (v:location) encoder = 
  if location_has_file v then (
    Pbrt.Encoder.int32_as_varint v.file encoder;
    Pbrt.Encoder.key 1 Pbrt.Varint encoder; 
  );
  if location_has_line v then (
    Pbrt.Encoder.int64_as_zigzag v.line encoder;
    Pbrt.Encoder.key 2 Pbrt.Varint encoder; 
  );
  if location_has_col v then (
    Pbrt.Encoder.int64_as_zigzag v.col encoder;
    Pbrt.Encoder.key 3 Pbrt.Varint encoder; 
  );
  if location_has_macro_file v then (
    Pbrt.Encoder.int32_as_varint v.macro_file encoder;
    Pbrt.Encoder.key 4 Pbrt.Varint encoder; 
  );
  if location_has_macro_line v then (
    Pbrt.Encoder.int64_as_zigzag v.macro_line encoder;
    Pbrt.Encoder.key 5 Pbrt.Varint encoder; 
  );
  ()

let rec encode_pb_type_quals (v:type_quals) encoder = 
  if type_quals_has_is_const v then (
    Pbrt.Encoder.bool v.is_const encoder;
    Pbrt.Encoder.key 1 Pbrt.Varint encoder; 
  );
  if type_quals_has_is_reference v then (
    Pbrt.Encoder.bool v.is_reference encoder;
    Pbrt.Encoder.key 2 Pbrt.Varint encoder; 
  );
  if type_quals_has_is_restrict v then (
    Pbrt.Encoder.bool v.is_restrict encoder;
    Pbrt.Encoder.key 3 Pbrt.Varint encoder; 
  );
  if type_quals_has_is_volatile v then (
    Pbrt.Encoder.bool v.is_volatile encoder;
    Pbrt.Encoder.key 4 Pbrt.Varint encoder; 
  );
  ()

let rec encode_pb_fun_proto (v:fun_proto) encoder = 
  Pbrt.Encoder.nested (fun lst encoder ->
    Pbrt.List_util.rev_iter_with (fun x encoder ->
      Pbrt.Encoder.int32_as_varint x encoder;
    ) lst encoder;
  ) v.params encoder;
  Pbrt.Encoder.key 1 Pbrt.Bytes encoder; 
  if fun_proto_has_ret v then (
    Pbrt.Encoder.int32_as_varint v.ret encoder;
    Pbrt.Encoder.key 2 Pbrt.Varint encoder; 
  );
  ()

let rec encode_pb_tptr (v:tptr) encoder = 
  if tptr_has_elt v then (
    Pbrt.Encoder.int32_as_varint v.elt encoder;
    Pbrt.Encoder.key 1 Pbrt.Varint encoder; 
  );
  if tptr_has_kind v then (
    Pbrt.Encoder.int32_as_varint v.kind encoder;
    Pbrt.Encoder.key 2 Pbrt.Varint encoder; 
  );
  ()

let rec encode_pb_tarray (v:tarray) encoder = 
  if tarray_has_elt v then (
    Pbrt.Encoder.int32_as_varint v.elt encoder;
    Pbrt.Encoder.key 1 Pbrt.Varint encoder; 
  );
  begin match v.length with
  | Some x -> 
    Pbrt.Encoder.nested encode_pb_int_lit x encoder;
    Pbrt.Encoder.key 2 Pbrt.Bytes encoder; 
  | None -> ();
  end;
  begin match v.stride with
  | Some x -> 
    Pbrt.Encoder.nested encode_pb_int_lit x encoder;
    Pbrt.Encoder.key 3 Pbrt.Bytes encoder; 
  | None -> ();
  end;
  ()

let rec encode_pb_typ_desc (v:typ_desc) encoder = 
  begin match v with
  | Tint x ->
    Pbrt.Encoder.int32_as_varint x encoder;
    Pbrt.Encoder.key 1 Pbrt.Varint encoder; 
  | Tfloat x ->
    Pbrt.Encoder.int32_as_varint x encoder;
    Pbrt.Encoder.key 2 Pbrt.Varint encoder; 
  | Tvoid x ->
    Pbrt.Encoder.bool x encoder;
    Pbrt.Encoder.key 3 Pbrt.Varint encoder; 
  | Tfun x ->
    Pbrt.Encoder.nested encode_pb_fun_proto x encoder;
    Pbrt.Encoder.key 4 Pbrt.Bytes encoder; 
  | Tfun_unknown x ->
    Pbrt.Encoder.bool x encoder;
    Pbrt.Encoder.key 5 Pbrt.Varint encoder; 
  | Tptr x ->
    Pbrt.Encoder.nested encode_pb_tptr x encoder;
    Pbrt.Encoder.key 6 Pbrt.Bytes encoder; 
  | Tstruct x ->
    Pbrt.Encoder.int32_as_varint x encoder;
    Pbrt.Encoder.key 7 Pbrt.Varint encoder; 
  | Tvar x ->
    Pbrt.Encoder.string x encoder;
    Pbrt.Encoder.key 8 Pbrt.Bytes encoder; 
  | Tarray x ->
    Pbrt.Encoder.nested encode_pb_tarray x encoder;
    Pbrt.Encoder.key 9 Pbrt.Bytes encoder; 
  end

let rec encode_pb_typ (v:typ) encoder = 
  begin match v.desc with
  | Some x -> 
    Pbrt.Encoder.nested encode_pb_typ_desc x encoder;
    Pbrt.Encoder.key 1 Pbrt.Bytes encoder; 
  | None -> ();
  end;
  begin match v.quals with
  | Some x -> 
    Pbrt.Encoder.nested encode_pb_type_quals x encoder;
    Pbrt.Encoder.key 2 Pbrt.Bytes encoder; 
  | None -> ();
  end;
  ()

let rec encode_pb_template_arg (v:template_arg) encoder = 
  begin match v with
  | Ttype x ->
    Pbrt.Encoder.int32_as_varint x encoder;
    Pbrt.Encoder.key 1 Pbrt.Varint encoder; 
  | Tint x ->
    Pbrt.Encoder.int64_as_zigzag x encoder;
    Pbrt.Encoder.key 2 Pbrt.Varint encoder; 
  | Tnull x ->
    Pbrt.Encoder.bool x encoder;
    Pbrt.Encoder.key 3 Pbrt.Varint encoder; 
  | Tnullptr x ->
    Pbrt.Encoder.bool x encoder;
    Pbrt.Encoder.key 4 Pbrt.Varint encoder; 
  | Topaque x ->
    Pbrt.Encoder.bool x encoder;
    Pbrt.Encoder.key 5 Pbrt.Varint encoder; 
  end

let rec encode_pb_template (v:template) encoder = 
  if template_has_mangled v then (
    Pbrt.Encoder.string v.mangled encoder;
    Pbrt.Encoder.key 1 Pbrt.Bytes encoder; 
  );
  Pbrt.List_util.rev_iter_with (fun x encoder ->
    Pbrt.Encoder.nested encode_pb_template_arg x encoder;
    Pbrt.Encoder.key 2 Pbrt.Bytes encoder; 
  ) v.args encoder;
  ()

let rec encode_pb_template_spec (v:template_spec) encoder = 
  begin match v with
  | No_template x ->
    Pbrt.Encoder.bool x encoder;
    Pbrt.Encoder.key 1 Pbrt.Varint encoder; 
  | Template x ->
    Pbrt.Encoder.nested encode_pb_template x encoder;
    Pbrt.Encoder.key 2 Pbrt.Bytes encoder; 
  end

let rec encode_pb_cpp_class_name (v:cpp_class_name) encoder = 
  begin match v.name with
  | Some x -> 
    Pbrt.Encoder.nested encode_pb_qual_name x encoder;
    Pbrt.Encoder.key 1 Pbrt.Bytes encoder; 
  | None -> ();
  end;
  begin match v.template_spec_info with
  | Some x -> 
    Pbrt.Encoder.nested encode_pb_template_spec x encoder;
    Pbrt.Encoder.key 2 Pbrt.Bytes encoder; 
  | None -> ();
  end;
  if cpp_class_name_has_is_union v then (
    Pbrt.Encoder.bool v.is_union encoder;
    Pbrt.Encoder.key 3 Pbrt.Varint encoder; 
  );
  ()

let rec encode_pb_csharp_class_name (v:csharp_class_name) encoder = 
  if csharp_class_name_has_classname v then (
    Pbrt.Encoder.string v.classname encoder;
    Pbrt.Encoder.key 1 Pbrt.Bytes encoder; 
  );
  if csharp_class_name_has_namespace v then (
    Pbrt.Encoder.string v.namespace encoder;
    Pbrt.Encoder.key 2 Pbrt.Bytes encoder; 
  );
  ()

let rec encode_pb_gen_server_pid (v:gen_server_pid) encoder = 
  if gen_server_pid_has_module_name v then (
    Pbrt.Encoder.string v.module_name encoder;
    Pbrt.Encoder.key 1 Pbrt.Bytes encoder; 
  );
  ()

let rec encode_pb_erlang_type_name (v:erlang_type_name) encoder = 
  begin match v with
  | Any x ->
    Pbrt.Encoder.bool x encoder;
    Pbrt.Encoder.key 1 Pbrt.Varint encoder; 
  | Atom x ->
    Pbrt.Encoder.bool x encoder;
    Pbrt.Encoder.key 2 Pbrt.Varint encoder; 
  | Integer x ->
    Pbrt.Encoder.bool x encoder;
    Pbrt.Encoder.key 3 Pbrt.Varint encoder; 
  | Cons x ->
    Pbrt.Encoder.bool x encoder;
    Pbrt.Encoder.key 4 Pbrt.Varint encoder; 
  | Nil x ->
    Pbrt.Encoder.bool x encoder;
    Pbrt.Encoder.key 5 Pbrt.Varint encoder; 
  | Tuple x ->
    Pbrt.Encoder.int64_as_zigzag x encoder;
    Pbrt.Encoder.key 6 Pbrt.Varint encoder; 
  | Gen_server_pid x ->
    Pbrt.Encoder.nested encode_pb_gen_server_pid x encoder;
    Pbrt.Encoder.key 7 Pbrt.Bytes encoder; 
  | Map x ->
    Pbrt.Encoder.bool x encoder;
    Pbrt.Encoder.key 8 Pbrt.Varint encoder; 
  | Module_info x ->
    Pbrt.Encoder.bool x encoder;
    Pbrt.Encoder.key 9 Pbrt.Varint encoder; 
  end

let rec encode_pb_hack_class_name (v:hack_class_name) encoder = 
  if hack_class_name_has_namespace v then (
    Pbrt.Encoder.string v.namespace encoder;
    Pbrt.Encoder.key 1 Pbrt.Bytes encoder; 
  );
  if hack_class_name_has_classname v then (
    Pbrt.Encoder.string v.classname encoder;
    Pbrt.Encoder.key 2 Pbrt.Bytes encoder; 
  );
  ()

let rec encode_pb_java_class_name (v:java_class_name) encoder = 
  if java_class_name_has_classname v then (
    Pbrt.Encoder.string v.classname encoder;
    Pbrt.Encoder.key 1 Pbrt.Bytes encoder; 
  );
  if java_class_name_has_package v then (
    Pbrt.Encoder.string v.package encoder;
    Pbrt.Encoder.key 2 Pbrt.Bytes encoder; 
  );
  ()

let rec encode_pb_py_module_class (v:py_module_class) encoder = 
  if py_module_class_has_module_name v then (
    Pbrt.Encoder.string v.module_name encoder;
    Pbrt.Encoder.key 1 Pbrt.Bytes encoder; 
  );
  if py_module_class_has_class_name v then (
    Pbrt.Encoder.string v.class_name encoder;
    Pbrt.Encoder.key 2 Pbrt.Bytes encoder; 
  );
  ()

let rec encode_pb_py_module_attr (v:py_module_attr) encoder = 
  if py_module_attr_has_module_name v then (
    Pbrt.Encoder.string v.module_name encoder;
    Pbrt.Encoder.key 1 Pbrt.Bytes encoder; 
  );
  if py_module_attr_has_attr_name v then (
    Pbrt.Encoder.string v.attr_name encoder;
    Pbrt.Encoder.key 2 Pbrt.Bytes encoder; 
  );
  ()

let rec encode_pb_python_class_name (v:python_class_name) encoder = 
  begin match v with
  | Builtin x ->
    Pbrt.Encoder.string x encoder;
    Pbrt.Encoder.key 1 Pbrt.Bytes encoder; 
  | Globals x ->
    Pbrt.Encoder.string x encoder;
    Pbrt.Encoder.key 2 Pbrt.Bytes encoder; 
  | Closure x ->
    Pbrt.Encoder.string x encoder;
    Pbrt.Encoder.key 3 Pbrt.Bytes encoder; 
  | Builtin_closure x ->
    Pbrt.Encoder.string x encoder;
    Pbrt.Encoder.key 4 Pbrt.Bytes encoder; 
  | Class_companion x ->
    Pbrt.Encoder.nested encode_pb_py_module_class x encoder;
    Pbrt.Encoder.key 5 Pbrt.Bytes encoder; 
  | Class_instance x ->
    Pbrt.Encoder.nested encode_pb_py_module_class x encoder;
    Pbrt.Encoder.key 6 Pbrt.Bytes encoder; 
  | Module_attribute x ->
    Pbrt.Encoder.nested encode_pb_py_module_attr x encoder;
    Pbrt.Encoder.key 7 Pbrt.Bytes encoder; 
  | Filename x ->
    Pbrt.Encoder.string x encoder;
    Pbrt.Encoder.key 8 Pbrt.Bytes encoder; 
  | Package x ->
    Pbrt.Encoder.string x encoder;
    Pbrt.Encoder.key 9 Pbrt.Bytes encoder; 
  | Wildcard x ->
    Pbrt.Encoder.bool x encoder;
    Pbrt.Encoder.key 10 Pbrt.Varint encoder; 
  end

let rec encode_pb_swift_class_name (v:swift_class_name) encoder = 
  if swift_class_name_has_mangled v then (
    Pbrt.Encoder.string v.mangled encoder;
    Pbrt.Encoder.key 1 Pbrt.Bytes encoder; 
  );
  if swift_class_name_has_plain_name v then (
    Pbrt.Encoder.string v.plain_name encoder;
    Pbrt.Encoder.key 2 Pbrt.Bytes encoder; 
  );
  Pbrt.List_util.rev_iter_with (fun x encoder ->
    Pbrt.Encoder.nested encode_pb_swift_class_name x encoder;
    Pbrt.Encoder.key 3 Pbrt.Bytes encoder; 
  ) v.args encoder;
  ()

let rec encode_pb_objc_block_sig (v:objc_block_sig) encoder = 
  if objc_block_sig_has_class_name v then (
    Pbrt.Encoder.int32_as_varint v.class_name encoder;
    Pbrt.Encoder.key 1 Pbrt.Varint encoder; 
  );
  if objc_block_sig_has_name v then (
    Pbrt.Encoder.string v.name encoder;
    Pbrt.Encoder.key 2 Pbrt.Bytes encoder; 
  );
  if objc_block_sig_has_mangled v then (
    Pbrt.Encoder.string v.mangled encoder;
    Pbrt.Encoder.key 3 Pbrt.Bytes encoder; 
  );
  ()

let rec encode_pb_cfunction_sig (v:cfunction_sig) encoder = 
  begin match v.c_name with
  | Some x -> 
    Pbrt.Encoder.nested encode_pb_qual_name x encoder;
    Pbrt.Encoder.key 1 Pbrt.Bytes encoder; 
  | None -> ();
  end;
  if cfunction_sig_has_c_mangled v then (
    Pbrt.Encoder.string v.c_mangled encoder;
    Pbrt.Encoder.key 2 Pbrt.Bytes encoder; 
  );
  begin match v.c_template_args with
  | Some x -> 
    Pbrt.Encoder.nested encode_pb_template_spec x encoder;
    Pbrt.Encoder.key 3 Pbrt.Bytes encoder; 
  | None -> ();
  end;
  ()

let rec encode_pb_typ_name (v:typ_name) encoder = 
  begin match v with
  | Cstruct x ->
    Pbrt.Encoder.nested encode_pb_qual_name x encoder;
    Pbrt.Encoder.key 1 Pbrt.Bytes encoder; 
  | Cunion x ->
    Pbrt.Encoder.nested encode_pb_qual_name x encoder;
    Pbrt.Encoder.key 2 Pbrt.Bytes encoder; 
  | Cpp_class x ->
    Pbrt.Encoder.nested encode_pb_cpp_class_name x encoder;
    Pbrt.Encoder.key 3 Pbrt.Bytes encoder; 
  | Csharp_class x ->
    Pbrt.Encoder.nested encode_pb_csharp_class_name x encoder;
    Pbrt.Encoder.key 4 Pbrt.Bytes encoder; 
  | Erlang_type x ->
    Pbrt.Encoder.nested encode_pb_erlang_type_name x encoder;
    Pbrt.Encoder.key 5 Pbrt.Bytes encoder; 
  | Hack_class x ->
    Pbrt.Encoder.nested encode_pb_hack_class_name x encoder;
    Pbrt.Encoder.key 6 Pbrt.Bytes encoder; 
  | Java_class x ->
    Pbrt.Encoder.nested encode_pb_java_class_name x encoder;
    Pbrt.Encoder.key 7 Pbrt.Bytes encoder; 
  | Objc_class x ->
    Pbrt.Encoder.nested encode_pb_qual_name x encoder;
    Pbrt.Encoder.key 8 Pbrt.Bytes encoder; 
  | Objc_protocol x ->
    Pbrt.Encoder.nested encode_pb_qual_name x encoder;
    Pbrt.Encoder.key 9 Pbrt.Bytes encoder; 
  | Python_class x ->
    Pbrt.Encoder.nested encode_pb_python_class_name x encoder;
    Pbrt.Encoder.key 10 Pbrt.Bytes encoder; 
  | Swift_class x ->
    Pbrt.Encoder.nested encode_pb_swift_class_name x encoder;
    Pbrt.Encoder.key 11 Pbrt.Bytes encoder; 
  | Objc_block x ->
    Pbrt.Encoder.nested encode_pb_objc_block_sig x encoder;
    Pbrt.Encoder.key 12 Pbrt.Bytes encoder; 
  | C_function x ->
    Pbrt.Encoder.nested encode_pb_cfunction_sig x encoder;
    Pbrt.Encoder.key 13 Pbrt.Bytes encoder; 
  | Swift_closure x ->
    Pbrt.Encoder.nested encode_pb_mangled x encoder;
    Pbrt.Encoder.key 14 Pbrt.Bytes encoder; 
  end

let rec encode_pb_annot_enum (v:annot_enum) encoder = 
  if annot_enum_has_class_typ v then (
    Pbrt.Encoder.int32_as_varint v.class_typ encoder;
    Pbrt.Encoder.key 1 Pbrt.Varint encoder; 
  );
  if annot_enum_has_value v then (
    Pbrt.Encoder.string v.value encoder;
    Pbrt.Encoder.key 2 Pbrt.Bytes encoder; 
  );
  ()

let rec encode_pb_annot (v:annot) encoder = 
  if annot_has_class_name v then (
    Pbrt.Encoder.string v.class_name encoder;
    Pbrt.Encoder.key 1 Pbrt.Bytes encoder; 
  );
  Pbrt.List_util.rev_iter_with (fun x encoder ->
    Pbrt.Encoder.nested encode_pb_annot_param x encoder;
    Pbrt.Encoder.key 2 Pbrt.Bytes encoder; 
  ) v.parameters encoder;
  ()

and encode_pb_annot_param (v:annot_param) encoder = 
  if annot_param_has_name v then (
    Pbrt.Encoder.string v.name encoder;
    Pbrt.Encoder.key 1 Pbrt.Bytes encoder; 
  );
  begin match v.value with
  | Some x -> 
    Pbrt.Encoder.nested encode_pb_annot_value x encoder;
    Pbrt.Encoder.key 2 Pbrt.Bytes encoder; 
  | None -> ();
  end;
  ()

and encode_pb_annot_value (v:annot_value) encoder = 
  begin match v with
  | Str x ->
    Pbrt.Encoder.string x encoder;
    Pbrt.Encoder.key 1 Pbrt.Bytes encoder; 
  | Boolean x ->
    Pbrt.Encoder.bool x encoder;
    Pbrt.Encoder.key 2 Pbrt.Varint encoder; 
  | Enum_value x ->
    Pbrt.Encoder.nested encode_pb_annot_enum x encoder;
    Pbrt.Encoder.key 3 Pbrt.Bytes encoder; 
  | Array x ->
    Pbrt.Encoder.nested encode_pb_annot_array x encoder;
    Pbrt.Encoder.key 4 Pbrt.Bytes encoder; 
  | Class_typ x ->
    Pbrt.Encoder.int32_as_varint x encoder;
    Pbrt.Encoder.key 5 Pbrt.Varint encoder; 
  | Annot x ->
    Pbrt.Encoder.nested encode_pb_annot x encoder;
    Pbrt.Encoder.key 6 Pbrt.Bytes encoder; 
  end

and encode_pb_annot_array (v:annot_array) encoder = 
  Pbrt.List_util.rev_iter_with (fun x encoder ->
    Pbrt.Encoder.nested encode_pb_annot_value x encoder;
    Pbrt.Encoder.key 1 Pbrt.Bytes encoder; 
  ) v.values encoder;
  ()

let rec encode_pb_annot_item (v:annot_item) encoder = 
  Pbrt.List_util.rev_iter_with (fun x encoder ->
    Pbrt.Encoder.nested encode_pb_annot x encoder;
    Pbrt.Encoder.key 1 Pbrt.Bytes encoder; 
  ) v.annots encoder;
  ()

[@@@ocaml.warning "-23-27-30-39"]

(** {2 Protobuf Decoding} *)

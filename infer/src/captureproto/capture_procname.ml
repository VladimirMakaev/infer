[@@@ocaml.warning "-23-27-30-39-44"]

type java_like_proc = {
  mutable _presence: Pbrt.Bitfield.t; (** presence for 4 fields *)
  mutable method_name : string;
  mutable parameters : int32 list;
  mutable class_name : int32;
  mutable return_type : int32;
  mutable is_static : bool;
}

type erlang_proc = {
  mutable _presence: Pbrt.Bitfield.t; (** presence for 3 fields *)
  mutable module_name : string;
  mutable function_name : string;
  mutable arity : int64;
}

type hack_proc = {
  mutable _presence: Pbrt.Bitfield.t; (** presence for 2 fields *)
  mutable class_name : Capture_typ.hack_class_name option;
  mutable function_name : string;
  mutable arity : int64;
}

type mangled_opt = {
  mutable _presence: Pbrt.Bitfield.t; (** presence for 1 fields *)
  mutable mangled : string;
}

type objc_cpp_kind =
  | Cpp_method of mangled_opt
  | Cpp_constructor of mangled_opt
  | Cpp_destructor of mangled_opt
  | Objc_class_method of bool
  | Objc_instance_method of bool

type clang_parameter = {
  mutable _presence: Pbrt.Bitfield.t; (** presence for 1 fields *)
  mutable name : int32;
}

type objc_cpp_proc = {
  mutable _presence: Pbrt.Bitfield.t; (** presence for 2 fields *)
  mutable class_name : int32;
  mutable kind : objc_cpp_kind option;
  mutable method_name : string;
  mutable parameters : clang_parameter list;
  mutable template_args : Capture_typ.template_spec option;
}

type python_regular = {
  mutable _presence: Pbrt.Bitfield.t; (** presence for 1 fields *)
  mutable module_name : Capture_typ.python_class_name option;
  mutable function_name : string;
}

type python_proc =
  | Builtin of string
  | Regular of python_regular

type swift_class_method = {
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

let default_java_like_proc (): java_like_proc =
{
  _presence=Pbrt.Bitfield.empty;
  method_name="";
  parameters=[];
  class_name=0l;
  return_type=0l;
  is_static=false;
}

let default_erlang_proc (): erlang_proc =
{
  _presence=Pbrt.Bitfield.empty;
  module_name="";
  function_name="";
  arity=0L;
}

let default_hack_proc (): hack_proc =
{
  _presence=Pbrt.Bitfield.empty;
  class_name=None;
  function_name="";
  arity=0L;
}

let default_mangled_opt (): mangled_opt =
{
  _presence=Pbrt.Bitfield.empty;
  mangled="";
}

let default_objc_cpp_kind (): objc_cpp_kind = Cpp_method (default_mangled_opt ())

let default_clang_parameter (): clang_parameter =
{
  _presence=Pbrt.Bitfield.empty;
  name=0l;
}

let default_objc_cpp_proc (): objc_cpp_proc =
{
  _presence=Pbrt.Bitfield.empty;
  class_name=0l;
  kind=None;
  method_name="";
  parameters=[];
  template_args=None;
}

let default_python_regular (): python_regular =
{
  _presence=Pbrt.Bitfield.empty;
  module_name=None;
  function_name="";
}

let default_python_proc (): python_proc = Builtin ("")

let default_swift_class_method (): swift_class_method =
{
  _presence=Pbrt.Bitfield.empty;
  class_name=0l;
  method_name=None;
}

let default_swift_proc (): swift_proc = Class_method (default_swift_class_method ())

let default_procname (): procname = Block (Capture_typ.default_objc_block_sig ())


(** {2 Make functions} *)

let[@inline] java_like_proc_has_method_name (self:java_like_proc) : bool = (Pbrt.Bitfield.get self._presence 0)
let[@inline] java_like_proc_has_class_name (self:java_like_proc) : bool = (Pbrt.Bitfield.get self._presence 1)
let[@inline] java_like_proc_has_return_type (self:java_like_proc) : bool = (Pbrt.Bitfield.get self._presence 2)
let[@inline] java_like_proc_has_is_static (self:java_like_proc) : bool = (Pbrt.Bitfield.get self._presence 3)

let[@inline] java_like_proc_set_method_name (self:java_like_proc) (x:string) : unit =
  self._presence <- (Pbrt.Bitfield.set self._presence 0); self.method_name <- x
let[@inline] java_like_proc_set_parameters (self:java_like_proc) (x:int32 list) : unit =
  self.parameters <- x
let[@inline] java_like_proc_set_class_name (self:java_like_proc) (x:int32) : unit =
  self._presence <- (Pbrt.Bitfield.set self._presence 1); self.class_name <- x
let[@inline] java_like_proc_set_return_type (self:java_like_proc) (x:int32) : unit =
  self._presence <- (Pbrt.Bitfield.set self._presence 2); self.return_type <- x
let[@inline] java_like_proc_set_is_static (self:java_like_proc) (x:bool) : unit =
  self._presence <- (Pbrt.Bitfield.set self._presence 3); self.is_static <- x

let copy_java_like_proc (self:java_like_proc) : java_like_proc =
  { self with method_name = self.method_name }

let make_java_like_proc 
  ?(method_name:string option)
  ?(parameters=[])
  ?(class_name:int32 option)
  ?(return_type:int32 option)
  ?(is_static:bool option)
  () : java_like_proc  =
  let _res = default_java_like_proc () in
  (match method_name with
  | None -> ()
  | Some v -> java_like_proc_set_method_name _res v);
  java_like_proc_set_parameters _res parameters;
  (match class_name with
  | None -> ()
  | Some v -> java_like_proc_set_class_name _res v);
  (match return_type with
  | None -> ()
  | Some v -> java_like_proc_set_return_type _res v);
  (match is_static with
  | None -> ()
  | Some v -> java_like_proc_set_is_static _res v);
  _res

let[@inline] erlang_proc_has_module_name (self:erlang_proc) : bool = (Pbrt.Bitfield.get self._presence 0)
let[@inline] erlang_proc_has_function_name (self:erlang_proc) : bool = (Pbrt.Bitfield.get self._presence 1)
let[@inline] erlang_proc_has_arity (self:erlang_proc) : bool = (Pbrt.Bitfield.get self._presence 2)

let[@inline] erlang_proc_set_module_name (self:erlang_proc) (x:string) : unit =
  self._presence <- (Pbrt.Bitfield.set self._presence 0); self.module_name <- x
let[@inline] erlang_proc_set_function_name (self:erlang_proc) (x:string) : unit =
  self._presence <- (Pbrt.Bitfield.set self._presence 1); self.function_name <- x
let[@inline] erlang_proc_set_arity (self:erlang_proc) (x:int64) : unit =
  self._presence <- (Pbrt.Bitfield.set self._presence 2); self.arity <- x

let copy_erlang_proc (self:erlang_proc) : erlang_proc =
  { self with module_name = self.module_name }

let make_erlang_proc 
  ?(module_name:string option)
  ?(function_name:string option)
  ?(arity:int64 option)
  () : erlang_proc  =
  let _res = default_erlang_proc () in
  (match module_name with
  | None -> ()
  | Some v -> erlang_proc_set_module_name _res v);
  (match function_name with
  | None -> ()
  | Some v -> erlang_proc_set_function_name _res v);
  (match arity with
  | None -> ()
  | Some v -> erlang_proc_set_arity _res v);
  _res

let[@inline] hack_proc_has_class_name (self:hack_proc) : bool = self.class_name != None
let[@inline] hack_proc_has_function_name (self:hack_proc) : bool = (Pbrt.Bitfield.get self._presence 0)
let[@inline] hack_proc_has_arity (self:hack_proc) : bool = (Pbrt.Bitfield.get self._presence 1)

let[@inline] hack_proc_set_class_name (self:hack_proc) (x:Capture_typ.hack_class_name) : unit =
  self.class_name <- Some x
let[@inline] hack_proc_set_function_name (self:hack_proc) (x:string) : unit =
  self._presence <- (Pbrt.Bitfield.set self._presence 0); self.function_name <- x
let[@inline] hack_proc_set_arity (self:hack_proc) (x:int64) : unit =
  self._presence <- (Pbrt.Bitfield.set self._presence 1); self.arity <- x

let copy_hack_proc (self:hack_proc) : hack_proc =
  { self with class_name = self.class_name }

let make_hack_proc 
  ?(class_name:Capture_typ.hack_class_name option)
  ?(function_name:string option)
  ?(arity:int64 option)
  () : hack_proc  =
  let _res = default_hack_proc () in
  (match class_name with
  | None -> ()
  | Some v -> hack_proc_set_class_name _res v);
  (match function_name with
  | None -> ()
  | Some v -> hack_proc_set_function_name _res v);
  (match arity with
  | None -> ()
  | Some v -> hack_proc_set_arity _res v);
  _res

let[@inline] mangled_opt_has_mangled (self:mangled_opt) : bool = (Pbrt.Bitfield.get self._presence 0)

let[@inline] mangled_opt_set_mangled (self:mangled_opt) (x:string) : unit =
  self._presence <- (Pbrt.Bitfield.set self._presence 0); self.mangled <- x

let copy_mangled_opt (self:mangled_opt) : mangled_opt =
  { self with mangled = self.mangled }

let make_mangled_opt 
  ?(mangled:string option)
  () : mangled_opt  =
  let _res = default_mangled_opt () in
  (match mangled with
  | None -> ()
  | Some v -> mangled_opt_set_mangled _res v);
  _res

let[@inline] clang_parameter_has_name (self:clang_parameter) : bool = (Pbrt.Bitfield.get self._presence 0)

let[@inline] clang_parameter_set_name (self:clang_parameter) (x:int32) : unit =
  self._presence <- (Pbrt.Bitfield.set self._presence 0); self.name <- x

let copy_clang_parameter (self:clang_parameter) : clang_parameter =
  { self with name = self.name }

let make_clang_parameter 
  ?(name:int32 option)
  () : clang_parameter  =
  let _res = default_clang_parameter () in
  (match name with
  | None -> ()
  | Some v -> clang_parameter_set_name _res v);
  _res

let[@inline] objc_cpp_proc_has_class_name (self:objc_cpp_proc) : bool = (Pbrt.Bitfield.get self._presence 0)
let[@inline] objc_cpp_proc_has_kind (self:objc_cpp_proc) : bool = self.kind != None
let[@inline] objc_cpp_proc_has_method_name (self:objc_cpp_proc) : bool = (Pbrt.Bitfield.get self._presence 1)
let[@inline] objc_cpp_proc_has_template_args (self:objc_cpp_proc) : bool = self.template_args != None

let[@inline] objc_cpp_proc_set_class_name (self:objc_cpp_proc) (x:int32) : unit =
  self._presence <- (Pbrt.Bitfield.set self._presence 0); self.class_name <- x
let[@inline] objc_cpp_proc_set_kind (self:objc_cpp_proc) (x:objc_cpp_kind) : unit =
  self.kind <- Some x
let[@inline] objc_cpp_proc_set_method_name (self:objc_cpp_proc) (x:string) : unit =
  self._presence <- (Pbrt.Bitfield.set self._presence 1); self.method_name <- x
let[@inline] objc_cpp_proc_set_parameters (self:objc_cpp_proc) (x:clang_parameter list) : unit =
  self.parameters <- x
let[@inline] objc_cpp_proc_set_template_args (self:objc_cpp_proc) (x:Capture_typ.template_spec) : unit =
  self.template_args <- Some x

let copy_objc_cpp_proc (self:objc_cpp_proc) : objc_cpp_proc =
  { self with class_name = self.class_name }

let make_objc_cpp_proc 
  ?(class_name:int32 option)
  ?(kind:objc_cpp_kind option)
  ?(method_name:string option)
  ?(parameters=[])
  ?(template_args:Capture_typ.template_spec option)
  () : objc_cpp_proc  =
  let _res = default_objc_cpp_proc () in
  (match class_name with
  | None -> ()
  | Some v -> objc_cpp_proc_set_class_name _res v);
  (match kind with
  | None -> ()
  | Some v -> objc_cpp_proc_set_kind _res v);
  (match method_name with
  | None -> ()
  | Some v -> objc_cpp_proc_set_method_name _res v);
  objc_cpp_proc_set_parameters _res parameters;
  (match template_args with
  | None -> ()
  | Some v -> objc_cpp_proc_set_template_args _res v);
  _res

let[@inline] python_regular_has_module_name (self:python_regular) : bool = self.module_name != None
let[@inline] python_regular_has_function_name (self:python_regular) : bool = (Pbrt.Bitfield.get self._presence 0)

let[@inline] python_regular_set_module_name (self:python_regular) (x:Capture_typ.python_class_name) : unit =
  self.module_name <- Some x
let[@inline] python_regular_set_function_name (self:python_regular) (x:string) : unit =
  self._presence <- (Pbrt.Bitfield.set self._presence 0); self.function_name <- x

let copy_python_regular (self:python_regular) : python_regular =
  { self with module_name = self.module_name }

let make_python_regular 
  ?(module_name:Capture_typ.python_class_name option)
  ?(function_name:string option)
  () : python_regular  =
  let _res = default_python_regular () in
  (match module_name with
  | None -> ()
  | Some v -> python_regular_set_module_name _res v);
  (match function_name with
  | None -> ()
  | Some v -> python_regular_set_function_name _res v);
  _res

let[@inline] swift_class_method_has_class_name (self:swift_class_method) : bool = (Pbrt.Bitfield.get self._presence 0)
let[@inline] swift_class_method_has_method_name (self:swift_class_method) : bool = self.method_name != None

let[@inline] swift_class_method_set_class_name (self:swift_class_method) (x:int32) : unit =
  self._presence <- (Pbrt.Bitfield.set self._presence 0); self.class_name <- x
let[@inline] swift_class_method_set_method_name (self:swift_class_method) (x:Capture_typ.mangled) : unit =
  self.method_name <- Some x

let copy_swift_class_method (self:swift_class_method) : swift_class_method =
  { self with class_name = self.class_name }

let make_swift_class_method 
  ?(class_name:int32 option)
  ?(method_name:Capture_typ.mangled option)
  () : swift_class_method  =
  let _res = default_swift_class_method () in
  (match class_name with
  | None -> ()
  | Some v -> swift_class_method_set_class_name _res v);
  (match method_name with
  | None -> ()
  | Some v -> swift_class_method_set_method_name _res v);
  _res

[@@@ocaml.warning "-23-27-30-39"]

(** {2 Protobuf Encoding} *)

let rec encode_pb_java_like_proc (v:java_like_proc) encoder = 
  if java_like_proc_has_method_name v then (
    Pbrt.Encoder.string v.method_name encoder;
    Pbrt.Encoder.key 1 Pbrt.Bytes encoder; 
  );
  Pbrt.Encoder.nested (fun lst encoder ->
    Pbrt.List_util.rev_iter_with (fun x encoder ->
      Pbrt.Encoder.int32_as_varint x encoder;
    ) lst encoder;
  ) v.parameters encoder;
  Pbrt.Encoder.key 2 Pbrt.Bytes encoder; 
  if java_like_proc_has_class_name v then (
    Pbrt.Encoder.int32_as_varint v.class_name encoder;
    Pbrt.Encoder.key 3 Pbrt.Varint encoder; 
  );
  if java_like_proc_has_return_type v then (
    Pbrt.Encoder.int32_as_varint v.return_type encoder;
    Pbrt.Encoder.key 4 Pbrt.Varint encoder; 
  );
  if java_like_proc_has_is_static v then (
    Pbrt.Encoder.bool v.is_static encoder;
    Pbrt.Encoder.key 5 Pbrt.Varint encoder; 
  );
  ()

let rec encode_pb_erlang_proc (v:erlang_proc) encoder = 
  if erlang_proc_has_module_name v then (
    Pbrt.Encoder.string v.module_name encoder;
    Pbrt.Encoder.key 1 Pbrt.Bytes encoder; 
  );
  if erlang_proc_has_function_name v then (
    Pbrt.Encoder.string v.function_name encoder;
    Pbrt.Encoder.key 2 Pbrt.Bytes encoder; 
  );
  if erlang_proc_has_arity v then (
    Pbrt.Encoder.int64_as_zigzag v.arity encoder;
    Pbrt.Encoder.key 3 Pbrt.Varint encoder; 
  );
  ()

let rec encode_pb_hack_proc (v:hack_proc) encoder = 
  begin match v.class_name with
  | Some x -> 
    Pbrt.Encoder.nested Capture_typ.encode_pb_hack_class_name x encoder;
    Pbrt.Encoder.key 1 Pbrt.Bytes encoder; 
  | None -> ();
  end;
  if hack_proc_has_function_name v then (
    Pbrt.Encoder.string v.function_name encoder;
    Pbrt.Encoder.key 2 Pbrt.Bytes encoder; 
  );
  if hack_proc_has_arity v then (
    Pbrt.Encoder.int64_as_zigzag v.arity encoder;
    Pbrt.Encoder.key 3 Pbrt.Varint encoder; 
  );
  ()

let rec encode_pb_mangled_opt (v:mangled_opt) encoder = 
  if mangled_opt_has_mangled v then (
    Pbrt.Encoder.string v.mangled encoder;
    Pbrt.Encoder.key 1 Pbrt.Bytes encoder; 
  );
  ()

let rec encode_pb_objc_cpp_kind (v:objc_cpp_kind) encoder = 
  begin match v with
  | Cpp_method x ->
    Pbrt.Encoder.nested encode_pb_mangled_opt x encoder;
    Pbrt.Encoder.key 1 Pbrt.Bytes encoder; 
  | Cpp_constructor x ->
    Pbrt.Encoder.nested encode_pb_mangled_opt x encoder;
    Pbrt.Encoder.key 2 Pbrt.Bytes encoder; 
  | Cpp_destructor x ->
    Pbrt.Encoder.nested encode_pb_mangled_opt x encoder;
    Pbrt.Encoder.key 3 Pbrt.Bytes encoder; 
  | Objc_class_method x ->
    Pbrt.Encoder.bool x encoder;
    Pbrt.Encoder.key 4 Pbrt.Varint encoder; 
  | Objc_instance_method x ->
    Pbrt.Encoder.bool x encoder;
    Pbrt.Encoder.key 5 Pbrt.Varint encoder; 
  end

let rec encode_pb_clang_parameter (v:clang_parameter) encoder = 
  if clang_parameter_has_name v then (
    Pbrt.Encoder.int32_as_varint v.name encoder;
    Pbrt.Encoder.key 1 Pbrt.Varint encoder; 
  );
  ()

let rec encode_pb_objc_cpp_proc (v:objc_cpp_proc) encoder = 
  if objc_cpp_proc_has_class_name v then (
    Pbrt.Encoder.int32_as_varint v.class_name encoder;
    Pbrt.Encoder.key 1 Pbrt.Varint encoder; 
  );
  begin match v.kind with
  | Some x -> 
    Pbrt.Encoder.nested encode_pb_objc_cpp_kind x encoder;
    Pbrt.Encoder.key 2 Pbrt.Bytes encoder; 
  | None -> ();
  end;
  if objc_cpp_proc_has_method_name v then (
    Pbrt.Encoder.string v.method_name encoder;
    Pbrt.Encoder.key 3 Pbrt.Bytes encoder; 
  );
  Pbrt.List_util.rev_iter_with (fun x encoder ->
    Pbrt.Encoder.nested encode_pb_clang_parameter x encoder;
    Pbrt.Encoder.key 4 Pbrt.Bytes encoder; 
  ) v.parameters encoder;
  begin match v.template_args with
  | Some x -> 
    Pbrt.Encoder.nested Capture_typ.encode_pb_template_spec x encoder;
    Pbrt.Encoder.key 5 Pbrt.Bytes encoder; 
  | None -> ();
  end;
  ()

let rec encode_pb_python_regular (v:python_regular) encoder = 
  begin match v.module_name with
  | Some x -> 
    Pbrt.Encoder.nested Capture_typ.encode_pb_python_class_name x encoder;
    Pbrt.Encoder.key 1 Pbrt.Bytes encoder; 
  | None -> ();
  end;
  if python_regular_has_function_name v then (
    Pbrt.Encoder.string v.function_name encoder;
    Pbrt.Encoder.key 2 Pbrt.Bytes encoder; 
  );
  ()

let rec encode_pb_python_proc (v:python_proc) encoder = 
  begin match v with
  | Builtin x ->
    Pbrt.Encoder.string x encoder;
    Pbrt.Encoder.key 1 Pbrt.Bytes encoder; 
  | Regular x ->
    Pbrt.Encoder.nested encode_pb_python_regular x encoder;
    Pbrt.Encoder.key 2 Pbrt.Bytes encoder; 
  end

let rec encode_pb_swift_class_method (v:swift_class_method) encoder = 
  if swift_class_method_has_class_name v then (
    Pbrt.Encoder.int32_as_varint v.class_name encoder;
    Pbrt.Encoder.key 1 Pbrt.Varint encoder; 
  );
  begin match v.method_name with
  | Some x -> 
    Pbrt.Encoder.nested Capture_typ.encode_pb_mangled x encoder;
    Pbrt.Encoder.key 2 Pbrt.Bytes encoder; 
  | None -> ();
  end;
  ()

let rec encode_pb_swift_proc (v:swift_proc) encoder = 
  begin match v with
  | Class_method x ->
    Pbrt.Encoder.nested encode_pb_swift_class_method x encoder;
    Pbrt.Encoder.key 1 Pbrt.Bytes encoder; 
  | Func x ->
    Pbrt.Encoder.nested Capture_typ.encode_pb_mangled x encoder;
    Pbrt.Encoder.key 2 Pbrt.Bytes encoder; 
  | Builtin x ->
    Pbrt.Encoder.string x encoder;
    Pbrt.Encoder.key 3 Pbrt.Bytes encoder; 
  end

let rec encode_pb_procname (v:procname) encoder = 
  begin match v with
  | Block x ->
    Pbrt.Encoder.nested Capture_typ.encode_pb_objc_block_sig x encoder;
    Pbrt.Encoder.key 1 Pbrt.Bytes encoder; 
  | C x ->
    Pbrt.Encoder.nested Capture_typ.encode_pb_cfunction_sig x encoder;
    Pbrt.Encoder.key 2 Pbrt.Bytes encoder; 
  | Csharp x ->
    Pbrt.Encoder.nested encode_pb_java_like_proc x encoder;
    Pbrt.Encoder.key 3 Pbrt.Bytes encoder; 
  | Erlang x ->
    Pbrt.Encoder.nested encode_pb_erlang_proc x encoder;
    Pbrt.Encoder.key 4 Pbrt.Bytes encoder; 
  | Hack x ->
    Pbrt.Encoder.nested encode_pb_hack_proc x encoder;
    Pbrt.Encoder.key 5 Pbrt.Bytes encoder; 
  | Java x ->
    Pbrt.Encoder.nested encode_pb_java_like_proc x encoder;
    Pbrt.Encoder.key 6 Pbrt.Bytes encoder; 
  | Objc_cpp x ->
    Pbrt.Encoder.nested encode_pb_objc_cpp_proc x encoder;
    Pbrt.Encoder.key 7 Pbrt.Bytes encoder; 
  | Python x ->
    Pbrt.Encoder.nested encode_pb_python_proc x encoder;
    Pbrt.Encoder.key 8 Pbrt.Bytes encoder; 
  | Rust x ->
    Pbrt.Encoder.nested Capture_typ.encode_pb_cfunction_sig x encoder;
    Pbrt.Encoder.key 9 Pbrt.Bytes encoder; 
  | Swift x ->
    Pbrt.Encoder.nested encode_pb_swift_proc x encoder;
    Pbrt.Encoder.key 10 Pbrt.Bytes encoder; 
  end

[@@@ocaml.warning "-23-27-30-39"]

(** {2 Protobuf Decoding} *)

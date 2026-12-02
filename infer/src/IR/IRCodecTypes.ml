(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

open! IStd
module F = Format
module L = Logging
module PT = CaptureProto.Capture_typ
module PP = CaptureProto.Capture_procname
module PS = CaptureProto.Capture_sil
module PR = CaptureProto.Capture_row

exception Malformed of string

let malformed fmt = F.kasprintf (fun s -> raise (Malformed s)) fmt

let get what = function Some x -> x | None -> malformed "missing %s" what

let ix (i : int) = Int32.of_int_exn i

let i64 (i : int) = Int64.of_int i

(** {2 Encoding: per-row intern tables} *)

(** Intern tables. Keys are compared structurally, with physical identity tried first (capture
    hash-conses, so the same type is mostly the same block). Infer's own [equal] and [compare]
    functions are not used: they ignore some fields, such as [is_union] of a C++ class name, so two
    values they call equal may encode differently, and sharing one entry would lose the difference.
    Structural equality agrees with both hashes below. A table starts with the polymorphic
    [Hashtbl.hash], cheap but blind past the first 10 meaningful words; once it holds more than
    [deep_after] entries it switches to a deeper hash, because the deep, similar types and names of
    C++ (big type environments, procedure-name lists) then collide and each lookup walks a long
    bucket. *)
module Intern (K : sig
  type t
end) =
struct
  let equal (a : K.t) b = phys_equal a b || Poly.equal a b

  module Small = Stdlib.Hashtbl.Make (struct
    type t = K.t

    let equal = equal

    let hash = Stdlib.Hashtbl.hash
  end)

  module Deep = Stdlib.Hashtbl.Make (struct
    type t = K.t

    let equal = equal

    let hash = Stdlib.Hashtbl.hash_param 40 400
  end)

  type 'a t = {mutable small: 'a Small.t; mutable deep: 'a Deep.t option}

  let deep_after = 256

  let create n = {small= Small.create n; deep= None}

  let find_opt t k =
    match t.deep with Some d -> Deep.find_opt d k | None -> Small.find_opt t.small k


  let replace t k v =
    match t.deep with
    | Some d ->
        Deep.replace d k v
    | None ->
        Small.replace t.small k v ;
        if Small.length t.small > deep_after then (
          let d = Deep.create (4 * deep_after) in
          Small.iter (Deep.replace d) t.small ;
          t.deep <- Some d ;
          t.small <- Small.create 1 )
end

module TypH = Intern (Typ)
module NameH = Intern (Typ.Name)
module ProcH = Intern (Procname)

module Enc = struct
  type t =
    { types: int32 TypH.t
    ; mutable rev_types: PT.typ list
    ; mutable ntypes: int
    ; names: int32 NameH.t
    ; mutable rev_names: PT.typ_name list
    ; mutable nnames: int
    ; procnames: int32 ProcH.t
    ; mutable rev_procnames: PP.procname list
    ; mutable nprocnames: int
    ; files: (string, int32) Stdlib.Hashtbl.t
    ; mutable rev_files: string list
    ; mutable nfiles: int }

  let create () =
    { types= TypH.create 64
    ; rev_types= []
    ; ntypes= 0
    ; names= NameH.create 16
    ; rev_names= []
    ; nnames= 0
    ; procnames= ProcH.create 16
    ; rev_procnames= []
    ; nprocnames= 0
    ; files= Stdlib.Hashtbl.create 4
    ; rev_files= []
    ; nfiles= 0 }


  let tables t =
    PR.make_tables ~types:(List.rev t.rev_types) ~names:(List.rev t.rev_names)
      ~procnames:(List.rev t.rev_procnames) ~files:(List.rev t.rev_files) ()
end

(** {2 Enumerations: explicit codes, unknown codes are malformed} *)

let ikind_code : Typ.ikind -> int = function
  | IChar ->
      0
  | ISChar ->
      1
  | IUChar ->
      2
  | IBool ->
      3
  | IInt ->
      4
  | IUInt ->
      5
  | IShort ->
      6
  | IUShort ->
      7
  | ILong ->
      8
  | IULong ->
      9
  | ILongLong ->
      10
  | IULongLong ->
      11
  | I128 ->
      12
  | IU128 ->
      13


let ikind_of_code : int -> Typ.ikind = function
  | 0 ->
      IChar
  | 1 ->
      ISChar
  | 2 ->
      IUChar
  | 3 ->
      IBool
  | 4 ->
      IInt
  | 5 ->
      IUInt
  | 6 ->
      IShort
  | 7 ->
      IUShort
  | 8 ->
      ILong
  | 9 ->
      IULong
  | 10 ->
      ILongLong
  | 11 ->
      IULongLong
  | 12 ->
      I128
  | 13 ->
      IU128
  | n ->
      malformed "ikind %d" n


let fkind_code : Typ.fkind -> int = function FFloat -> 0 | FDouble -> 1 | FLongDouble -> 2

let fkind_of_code : int -> Typ.fkind = function
  | 0 ->
      FFloat
  | 1 ->
      FDouble
  | 2 ->
      FLongDouble
  | n ->
      malformed "fkind %d" n


let ptr_kind_code : Typ.ptr_kind -> int = function
  | Pk_pointer ->
      0
  | Pk_lvalue_reference ->
      1
  | Pk_rvalue_reference ->
      2
  | Pk_objc_weak ->
      3
  | Pk_objc_unsafe_unretained ->
      4
  | Pk_objc_autoreleasing ->
      5
  | Pk_objc_nullable_block ->
      6
  | Pk_objc_nonnull_block ->
      7


let ptr_kind_of_code : int -> Typ.ptr_kind = function
  | 0 ->
      Pk_pointer
  | 1 ->
      Pk_lvalue_reference
  | 2 ->
      Pk_rvalue_reference
  | 3 ->
      Pk_objc_weak
  | 4 ->
      Pk_objc_unsafe_unretained
  | 5 ->
      Pk_objc_autoreleasing
  | 6 ->
      Pk_objc_nullable_block
  | 7 ->
      Pk_objc_nonnull_block
  | n ->
      malformed "ptr_kind %d" n


let capture_mode_code : CapturedVar.capture_mode -> int = function ByReference -> 0 | ByValue -> 1

let capture_mode_of_code : int -> CapturedVar.capture_mode = function
  | 0 ->
      ByReference
  | 1 ->
      ByValue
  | n ->
      malformed "capture_mode %d" n


(** name of a constructor of a type deriving sexp, and back *)
let name_of_sexp sexp_of x = Sexp.to_string (sexp_of x)

let of_sexp_name ~what of_sexp s =
  match of_sexp (Sexp.of_string s) with v -> v | exception _ -> malformed "%s %S" what s


(** {2 Scalars and small records} *)

let encode_int_lit (n : IntLit.t) : PT.int_lit =
  let {IntLit.Codec.signedness; i; pointerness} = IntLit.Codec.to_repr n in
  let value : PT.int_lit_value =
    if Z.fits_int64 i && Z.numbits i < 63 then Small (Z.to_int64 i) else Big (Z.to_string i)
  in
  PT.make_int_lit ~value
    ~is_unsigned:(match signedness with Unsigned -> true | Signed -> false)
    ~is_pointer:(match pointerness with Pointer -> true | NotPointer -> false)
    ()


let encode_mangled (m : Mangled.t) : PT.mangled =
  let {Mangled.Codec.plain; mangled} = Mangled.Codec.to_repr m in
  PT.make_mangled ~plain ?mangled ()


let encode_qual_name q = PT.make_qual_name ~parts:(QualifiedCppName.Codec.to_repr q) ()

let file_string sf =
  match SourceFile.SQLite.serialize sf with
  | TEXT s ->
      s
  | _ ->
      L.die InternalError "SourceFile.SQLite.serialize is expected to produce TEXT"


let encode_file (enc : Enc.t) sf =
  let s = file_string sf in
  match Stdlib.Hashtbl.find_opt enc.files s with
  | Some i ->
      i
  | None ->
      let i = ix enc.nfiles in
      enc.nfiles <- enc.nfiles + 1 ;
      enc.rev_files <- s :: enc.rev_files ;
      Stdlib.Hashtbl.replace enc.files s i ;
      i


let encode_location enc
    (({file; line; col; macro_file_opt; macro_line} [@warning "+missing-record-field-pattern"]) : Location.t) =
  PT.make_location ~file:(encode_file enc file) ~line:(i64 line) ~col:(i64 col)
    ?macro_file:(Option.map macro_file_opt ~f:(encode_file enc))
    ~macro_line:(i64 macro_line) ()


(** {2 Types and type names} *)

let rec encode_typ (enc : Enc.t) (({desc; quals} [@warning "+missing-record-field-pattern"] as t) : Typ.t) : int32 =
  match TypH.find_opt enc.types t with
  | Some i ->
      i
  | None ->
      let desc : PT.typ_desc =
        match desc with
        | Tint ik ->
            Tint (ix (ikind_code ik))
        | Tfloat fk ->
            Tfloat (ix (fkind_code fk))
        | Tvoid ->
            Tvoid true
        | Tfun None ->
            Tfun_unknown true
        | Tfun (Some {params_type; return_type}) ->
            let params = List.map params_type ~f:(encode_typ enc) in
            Tfun (PT.make_fun_proto ~params ~ret:(encode_typ enc return_type) ())
        | Tptr (elt, pk) ->
            Tptr (PT.make_tptr ~elt:(encode_typ enc elt) ~kind:(ix (ptr_kind_code pk)) ())
        | Tstruct name ->
            Tstruct (encode_name enc name)
        | TVar s ->
            Tvar s
        | Tarray {elt; length; stride} ->
            let elt = encode_typ enc elt in
            Tarray
              (PT.make_tarray ~elt
                 ?length:(Option.map length ~f:encode_int_lit)
                 ?stride:(Option.map stride ~f:encode_int_lit)
                 () )
      in
      let {Typ.Codec.is_const; is_reference; is_restrict; is_volatile} =
        Typ.Codec.quals_to_repr quals
      in
      let quals = PT.make_type_quals ~is_const ~is_reference ~is_restrict ~is_volatile () in
      let i = ix enc.ntypes in
      enc.ntypes <- enc.ntypes + 1 ;
      enc.rev_types <- PT.make_typ ~desc ~quals () :: enc.rev_types ;
      TypH.replace enc.types t i ;
      i


and encode_name (enc : Enc.t) (n : Typ.Name.t) : int32 =
  match NameH.find_opt enc.names n with
  | Some i ->
      i
  | None ->
      let pb : PT.typ_name =
        match n with
        | CStruct q ->
            Cstruct (encode_qual_name q)
        | CUnion q ->
            Cunion (encode_qual_name q)
        | CppClass {name; template_spec_info; is_union} ->
            Cpp_class
              (PT.make_cpp_class_name ~name:(encode_qual_name name)
                 ~template_spec_info:(encode_template_spec enc template_spec_info)
                 ~is_union () )
        | CSharpClass c ->
            let {CSharpClassName.Codec.classname; namespace} = CSharpClassName.Codec.to_repr c in
            Csharp_class (PT.make_csharp_class_name ~classname ?namespace ())
        | ErlangType e ->
            Erlang_type (encode_erlang_type e)
        | HackClass h ->
            Hack_class (encode_hack_class h)
        | JavaClass j ->
            let {JavaClassName.Codec.classname; package} = JavaClassName.Codec.to_repr j in
            Java_class (PT.make_java_class_name ~classname ?package ())
        | ObjcClass q ->
            Objc_class (encode_qual_name q)
        | ObjcProtocol q ->
            Objc_protocol (encode_qual_name q)
        | PythonClass p ->
            Python_class (encode_python_class p)
        | SwiftClass s ->
            Swift_class (encode_swift_class s)
        | ObjcBlock b ->
            Objc_block (encode_objc_block_sig enc b)
        | CFunction c ->
            C_function (encode_c_function_sig enc c)
        | SwiftClosure m ->
            Swift_closure (encode_mangled m)
      in
      let i = ix enc.nnames in
      enc.nnames <- enc.nnames + 1 ;
      enc.rev_names <- pb :: enc.rev_names ;
      NameH.replace enc.names n i ;
      i


and encode_template_spec enc : Typ.template_spec_info -> PT.template_spec = function
  | NoTemplate ->
      No_template true
  | Template {mangled; args} ->
      let args = List.map args ~f:(encode_template_arg enc) in
      Template (PT.make_template ?mangled ~args ())


and encode_template_arg enc : Typ.template_arg -> PT.template_arg = function
  | TType t ->
      Ttype (encode_typ enc t)
  | TInt i ->
      Tint i
  | TNull ->
      Tnull true
  | TNullPtr ->
      Tnullptr true
  | TOpaque ->
      Topaque true


and encode_objc_block_sig enc ({class_name; name; mangled} : Typ.objc_block_sig) =
  PT.make_objc_block_sig ?class_name:(Option.map class_name ~f:(encode_name enc)) ~name ~mangled ()


and encode_c_function_sig enc ({c_name; c_mangled; c_template_args} : Typ.c_function_sig) =
  PT.make_cfunction_sig ~c_name:(encode_qual_name c_name) ?c_mangled
    ~c_template_args:(encode_template_spec enc c_template_args)
    ()


and encode_erlang_type : ErlangTypeName.t -> PT.erlang_type_name = function
  | Any ->
      Any true
  | Atom ->
      Atom true
  | Integer ->
      Integer true
  | Cons ->
      Cons true
  | Nil ->
      Nil true
  | Tuple n ->
      Tuple (i64 n)
  | Map ->
      Map true
  | GenServerPid {module_name} ->
      Gen_server_pid (PT.make_gen_server_pid ?module_name ())
  | ModuleInfo ->
      Module_info true


and encode_hack_class h =
  let {HackClassName.Codec.namespace; classname} = HackClassName.Codec.to_repr h in
  PT.make_hack_class_name ?namespace ~classname ()


and encode_python_class : PythonClassName.t -> PT.python_class_name = function
  | Builtin b ->
      Builtin (name_of_sexp PythonClassName.sexp_of_builtin_type b)
  | Globals s ->
      Globals s
  | Closure s ->
      Closure s
  | BuiltinClosure b ->
      Builtin_closure (name_of_sexp PythonClassName.sexp_of_builtin_closure b)
  | ClassCompanion {module_name; class_name} ->
      Class_companion (PT.make_py_module_class ~module_name ~class_name ())
  | ClassInstance {module_name; class_name} ->
      Class_instance (PT.make_py_module_class ~module_name ~class_name ())
  | ModuleAttribute {module_name; attr_name} ->
      Module_attribute (PT.make_py_module_attr ~module_name ~attr_name ())
  | Filename s ->
      Filename s
  | Package s ->
      Package s
  | Wildcard ->
      Wildcard true


and encode_swift_class s =
  let {SwiftClassName.Codec.mangled; plain_name; args} = SwiftClassName.Codec.to_repr s in
  PT.make_swift_class_name ~mangled ?plain_name ~args:(List.map args ~f:encode_swift_class) ()


(** {2 Annotations} *)

let rec encode_annot enc (({class_name; parameters} [@warning "+missing-record-field-pattern"]) : Annot.t) : PT.annot =
  PT.make_annot ~class_name
    ~parameters:
      (List.map parameters ~f:(fun ({name; value} : Annot.parameter) ->
           PT.make_annot_param ?name ~value:(encode_annot_value enc value) () ) )
    ()


and encode_annot_value enc : Annot.value -> PT.annot_value = function
  | Str s ->
      Str s
  | Bool b ->
      Boolean b
  | Enum {class_typ; value} ->
      Enum_value (PT.make_annot_enum ~class_typ:(encode_typ enc class_typ) ~value ())
  | Array vs ->
      Array (PT.make_annot_array ~values:(List.map vs ~f:(encode_annot_value enc)) ())
  | Class t ->
      Class_typ (encode_typ enc t)
  | Annot a ->
      Annot (encode_annot enc a)


let encode_annot_item enc (item : Annot.Item.t) =
  PT.make_annot_item ~annots:(List.map item ~f:(encode_annot enc)) ()


(** {2 Procedure names} *)

let encode_java_like enc ~method_name ~parameters ~class_name ~return_type ~is_static =
  PP.make_java_like_proc ~method_name
    ~parameters:(List.map parameters ~f:(encode_typ enc))
    ~class_name:(encode_name enc class_name)
    ?return_type:(Option.map return_type ~f:(encode_typ enc))
    ~is_static ()


let encode_procname (enc : Enc.t) (p : Procname.t) : int32 =
  match ProcH.find_opt enc.procnames p with
  | Some i ->
      i
  | None ->
      let pb : PP.procname =
        match p with
        | Block b ->
            Block (encode_objc_block_sig enc b)
        | C c ->
            C (encode_c_function_sig enc c)
        | CSharp cs ->
            let ({method_name; parameters; class_name; return_type; kind}
                  : Procname.Codec.csharp_repr ) =
              Procname.Codec.csharp_to_repr cs
            in
            Csharp
              (encode_java_like enc ~method_name ~parameters ~class_name ~return_type
                 ~is_static:(match kind with Static -> true | Non_Static -> false) )
        | Erlang e ->
            let {Procname.Codec.module_name; function_name; arity} =
              Procname.Codec.erlang_to_repr e
            in
            Erlang (PP.make_erlang_proc ~module_name ~function_name ~arity:(i64 arity) ())
        | Hack h ->
            let {Procname.Codec.class_name; function_name; arity} = Procname.Codec.hack_to_repr h in
            Hack
              (PP.make_hack_proc
                 ?class_name:(Option.map class_name ~f:encode_hack_class)
                 ~function_name ?arity:(Option.map arity ~f:i64) () )
        | Java j ->
            let ({method_name; parameters; class_name; return_type; kind} : Procname.Codec.java_repr)
                =
              Procname.Codec.java_to_repr j
            in
            Java
              (encode_java_like enc ~method_name ~parameters ~class_name ~return_type
                 ~is_static:(match kind with Static -> true | Non_Static -> false) )
        | ObjC_Cpp {class_name; kind; method_name; parameters; template_args} ->
            let kind : PP.objc_cpp_kind =
              match kind with
              | CPPMethod m ->
                  Cpp_method (PP.make_mangled_opt ?mangled:m ())
              | CPPConstructor m ->
                  Cpp_constructor (PP.make_mangled_opt ?mangled:m ())
              | CPPDestructor m ->
                  Cpp_destructor (PP.make_mangled_opt ?mangled:m ())
              | ObjCClassMethod ->
                  Objc_class_method true
              | ObjCInstanceMethod ->
                  Objc_instance_method true
            in
            Objc_cpp
              (PP.make_objc_cpp_proc ~class_name:(encode_name enc class_name) ~kind ~method_name
                 ~parameters:
                   (List.map parameters ~f:(fun n ->
                        PP.make_clang_parameter ?name:(Option.map n ~f:(encode_name enc)) () ) )
                 ~template_args:(encode_template_spec enc template_args)
                 () )
        | Python (Builtin b) ->
            Python (Builtin (PythonProcname.show_builtin b))
        | Python (Regular {module_name; function_name}) ->
            Python
              (Regular
                 (PP.make_python_regular ~module_name:(encode_python_class module_name)
                    ~function_name () ) )
        | Rust c ->
            Rust (encode_c_function_sig enc c)
        | Swift (ClassMethod {class_name; method_name}) ->
            Swift
              (Class_method
                 (PP.make_swift_class_method ~class_name:(encode_name enc class_name)
                    ~method_name:(encode_mangled method_name) () ) )
        | Swift (Function {function_name}) ->
            Swift (Func (encode_mangled function_name))
        | Swift (Builtin b) ->
            Swift (Builtin (name_of_sexp SwiftProcname.sexp_of_builtin b))
      in
      let i = ix enc.nprocnames in
      enc.nprocnames <- enc.nprocnames + 1 ;
      enc.rev_procnames <- pb :: enc.rev_procnames ;
      ProcH.replace enc.procnames p i ;
      i


let encode_fieldname enc (f : Fieldname.t) : PS.fieldname =
  let {Fieldname.Codec.class_name; field_name; captured_data; is_weak} =
    Fieldname.Codec.to_repr f
  in
  PS.make_fieldname ~class_name:(encode_name enc class_name) ~field_name
    ?captured_data:
      (Option.map captured_data
         ~f:(fun ({capture_mode; is_function_pointer} : Fieldname.captured_data) ->
           PS.make_captured_data
             ~capture_mode:(ix (capture_mode_code capture_mode))
             ~is_function_pointer () ) )
    ?is_weak ()


(** {2 Structs} *)

let objc_property_attribute_code : Struct.objc_property_attribute -> int = function
  | Copy ->
      0
  | Strong ->
      1
  | Weak ->
      2


let objc_property_attribute_of_code : int -> Struct.objc_property_attribute = function
  | 0 ->
      Copy
  | 1 ->
      Strong
  | 2 ->
      Weak
  | n ->
      malformed "objc property attribute %d" n


let java_class_kind_code : Struct.java_class_kind -> int = function
  | Interface ->
      0
  | AbstractClass ->
      1
  | NormalClass ->
      2


let java_class_kind_of_code : int -> Struct.java_class_kind = function
  | 0 ->
      Interface
  | 1 ->
      AbstractClass
  | 2 ->
      NormalClass
  | n ->
      malformed "java class kind %d" n


let hack_class_kind_code : Struct.hack_class_kind -> int = function
  | Class ->
      0
  | AbstractClass ->
      1
  | Interface ->
      2
  | Trait ->
      3
  | Alias ->
      4


let hack_class_kind_of_code : int -> Struct.hack_class_kind = function
  | 0 ->
      Class
  | 1 ->
      AbstractClass
  | 2 ->
      Interface
  | 3 ->
      Trait
  | 4 ->
      Alias
  | n ->
      malformed "hack class kind %d" n


let encode_struct_field enc
    (({name; typ; annot; objc_property_attributes} [@warning "+missing-record-field-pattern"]) : Struct.field) =
  PS.make_struct_field ~name:(encode_fieldname enc name) ~typ:(encode_typ enc typ)
    ~annot:(encode_annot_item enc annot)
    ~objc_property_attributes:
      (List.map objc_property_attributes ~f:(fun a -> ix (objc_property_attribute_code a)))
    ()


let encode_struct enc
    ( ( { fields
        ; statics
        ; supers
        ; objc_protocols
        ; methods
        ; exported_objc_methods
        ; annots
        ; class_info
        ; dummy
        ; source_file }
      [@warning "+missing-record-field-pattern"] ) :
      Struct.t ) : PS.struct_def =
  let class_info : PS.class_info =
    match class_info with
    | NoInfo ->
        No_info true
    | CppClassInfo {is_trivially_copyable} ->
        Cpp_class_info (PS.make_cpp_class_info ~is_trivially_copyable ())
    | JavaClassInfo {kind; loc} ->
        Java_class_info
          (PS.make_java_class_info
             ~kind:(ix (java_class_kind_code kind))
             ?loc:(Option.map loc ~f:(encode_location enc))
             () )
    | HackClassInfo k ->
        Hack_class_info (ix (hack_class_kind_code k))
  in
  PS.make_struct_def
    ~fields:(List.map fields ~f:(encode_struct_field enc))
    ~statics:(List.map statics ~f:(encode_struct_field enc))
    ~supers:(List.map supers ~f:(encode_name enc))
    ~objc_protocols:(List.map objc_protocols ~f:(encode_name enc))
    ~methods:
      (List.map methods ~f:(fun (({name; llvm_offset} [@warning "+missing-record-field-pattern"]) : Struct.tenv_method) ->
           PS.make_tenv_method ~name:(encode_procname enc name)
             ?llvm_offset:(Option.map llvm_offset ~f:i64) () ) )
    ~exported_objc_methods:(List.map exported_objc_methods ~f:(encode_procname enc))
    ~annots:(encode_annot_item enc annots) ~class_info ~dummy:dummy
    ?source_file:(Option.map source_file ~f:(encode_file enc))
    ()


(** {2 Rows} *)

let to_bytes kind encode_pb row =
  let e = Pbrt.Encoder.create () in
  encode_pb row e ;
  CaptureFormat.wrap kind (Pbrt.Encoder.to_string e)


(** whether a value written to [db] is stored in protobuf: the analysis database keeps Marshal,
    whatever [--capture-format] says *)
let write_protobuf_to (db : Database.id) =
  match db with CaptureDatabase -> CaptureFormat.write_protobuf () | AnalysisDatabase -> false


(** [--capture-check-codec]: [marshal value] and [protobuf value] store [value] in each format and
    read it back with the analysis's reader; dies, naming the [column] and its [key], unless both
    give back [value] *)
let check_codec ~column ~key ~equal ~marshal ~protobuf value =
  if Config.capture_check_codec then
    List.iter [("Marshal", marshal); ("protobuf", protobuf)] ~f:(fun (format, roundtrip) ->
        match roundtrip value with
        | decoded ->
            if not (equal value decoded) then
              L.die InternalError
                "--capture-check-codec: the %s of %s does not read back from %s as the value \
                 written"
                column key format
        | exception e ->
            L.die InternalError "--capture-check-codec: the %s of %s does not read back from %s: %s"
              column key format (Exn.to_string e) )


let encode_procname_list (procnames : Procname.t list) =
  let enc = Enc.create () in
  let procnames = List.map procnames ~f:(encode_procname enc) in
  to_bytes ProcnameList PR.encode_pb_procname_list_row
    (PR.make_procname_list_row ~tables:(Enc.tables enc) ~procnames
       () )

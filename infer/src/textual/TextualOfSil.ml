(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

open! IStd

(* a match on a SIL variant names every constructor, so that one added later is a compile error
   here: a catch-all on a Textual type turns the warning off locally *)
[@@@warning "+fragile-match"]

[@@@warnerror "+fragile-match"]

module L = Logging
module BaseLocation = Location
module SilConst = Const
module SilExp = Exp
module SilFieldname = Fieldname
module SilIdent = Ident
module SilProcdesc = Procdesc
module SilProcname = Procname
module SilPvar = Pvar
module SilSourceFile = SourceFile
module SilStruct = Struct
module SilTyp = Typ
open Textual

(** Raised on a SIL construct that Textual cannot express yet. The procedure that contains it is
    printed as a declaration instead of a definition (see [ModuleBridge]): converting a program to
    Textual must never abort the capture that requested it. *)
exception Unsupported of string

(* The destructors and constructors of C++ classes that the clang frontend stores as attributes
   only, without a procdesc, so that the cfg TextualOfSil prints never has them: an implicit one, or
   one the file declares but does not define. The analyses find them from the class: a class's
   destructor (Tenv.find_cpp_destructor: [delete] skips it as an unknown call, [push_back] checks
   that the element's is implicit) and its constructors (Tenv.find_cpp_constructor: [make_shared]
   and a container's element construction resolve the constructor they call among them, and
   [push_back] checks that the element's copy and move constructors are implicit). So a module
   declares those of the classes it declares. The other bodiless methods are left out: declaring
   every one of them more than doubles the size of some exports. *)
let bodiless_members : ProcAttributes.t list ref = ref []

(* the bodiless Objective-C methods, for the one a module calls without a procdesc: the preanalyses add
   calls (CAddImplicitGettersSetters calls [copy]), and the declaration then is the method's own, not
   the call site's *)
let bodiless_objc_methods : ProcAttributes.t list ref = ref []

let record_bodiless_method (attrs : ProcAttributes.t) =
  let is_recorded (objc_cpp : SilProcname.ObjC_Cpp.t) =
    match objc_cpp.kind with
    | CPPConstructor _ ->
        true
    | CPPMethod _ | CPPDestructor _ | ObjCClassMethod | ObjCInstanceMethod ->
        SilProcname.ObjC_Cpp.is_destructor objc_cpp
        && not (SilProcname.ObjC_Cpp.is_inner_destructor objc_cpp)
  in
  ( match attrs.proc_name with
  | ObjC_Cpp {kind= ObjCClassMethod | ObjCInstanceMethod} ->
      bodiless_objc_methods := attrs :: !bodiless_objc_methods
  | ObjC_Cpp {kind= CPPMethod _ | CPPConstructor _ | CPPDestructor _}
  | Block _
  | C _
  | CSharp _
  | Erlang _
  | Hack _
  | Java _
  | Python _
  | Rust _
  | Swift _ ->
      () ) ;
  match attrs.proc_name with
  | ObjC_Cpp objc_cpp when is_recorded objc_cpp ->
      bodiless_members := attrs :: !bodiless_members
  | ObjC_Cpp _ | Block _ | C _ | CSharp _ | Erlang _ | Hack _ | Java _ | Python _ | Rust _ | Swift _
    ->
      ()


let unsupported fmt = F.kasprintf (fun msg -> raise (Unsupported msg)) fmt

module LocationBridge = struct
  open Location

  (* the file of the procedure being converted, which the reader gives the locations of its code *)
  let procedure_file : SilSourceFile.t option ref = ref None

  let with_procedure_file file ~f =
    procedure_file := Some file ;
    Exn.protect ~f ~finally:(fun () -> procedure_file := None)


  (* the files of the macro expansions written so far that are not the file of their procedure,
     in the order they were first written: the module's [.macro_files] *)
  let macro_files : SilSourceFile.t list ref = ref []

  let macro_file_index file =
    match List.findi !macro_files ~f:(fun _ known -> SilSourceFile.equal known file) with
    | Some (index, _) ->
        index
    | None ->
        macro_files := !macro_files @ [file] ;
        List.length !macro_files - 1


  (* A location in a macro expansion keeps the file and line SIL records for the expansion. An
     expansion in the file of the procedure, which the location reads back with, names no file;
     one in another file (a macro of a system header) names its entry in [macro_files]. *)
  let of_sil ({line; col; macro_file_opt; macro_line} : BaseLocation.t) =
    if Int.(line = -1 && col = -1) then Unknown
    else
      match macro_file_opt with
      | Some macro_file when Option.exists !procedure_file ~f:(SilSourceFile.equal macro_file) ->
          Macro {line; col; macro_file= None; macro_line}
      | Some macro_file ->
          Macro {line; col; macro_file= Some (macro_file_index macro_file); macro_line}
      | None ->
          Known {line; col}
end

module VarNameBridge = struct
  open VarName

  (* The formals of the procedure being converted that share their name with an earlier formal, as
     the elements of a C++ parameter pack do: clang tells them apart by the mangled part of the
     name, the parameter index, and so does their Textual name, [ts{1}]. *)
  let repeated_formals : Mangled.t list ref = ref []

  (* The locals of the procedure being converted: clang names a local after the position of its
     declaration, [p{crc}], which tells apart two locals of the same name, and so does their Textual
     name. *)
  let locals : Mangled.t list ref = ref []

  let with_formals formals ~locals:procedure_locals ~f =
    let names = List.map formals ~f:SilPvar.get_name in
    let repeated =
      List.filteri names ~f:(fun i name ->
          List.existsi names ~f:(fun j other ->
              j < i && String.equal (Mangled.to_string name) (Mangled.to_string other) ) )
    in
    repeated_formals := repeated ;
    locals := procedure_locals ;
    Exn.protect ~f ~finally:(fun () ->
        repeated_formals := [] ;
        locals := [] )


  (* the mangled part of the name, [ts{1}] for [Mangled.mangled "ts" "1"] *)
  let mangled_part name =
    let plain = Mangled.to_string name in
    Mangled.to_string_full name
    |> String.chop_prefix ~prefix:(plain ^ "{")
    |> Option.bind ~f:(String.chop_suffix ~suffix:"}")
    |> Option.value ~default:plain


  let of_name (lang : Lang.t) name =
    match lang with
    | C
      when List.mem !repeated_formals name ~equal:Mangled.equal
           || List.mem !locals name ~equal:Mangled.equal ->
        (* as clang makes it for the parameter of index 1, or for a local *)
        mangled_part name |> of_string
    | Java | C ->
        Mangled.to_string name |> of_string
    | Hack | Python | Rust | Swift | ObjectiveC ->
        L.die UserError "of_pvar conversion is not supported in %s mode"
          (Textual.Lang.to_string lang)


  (* a specialization of a C++ variable template is the global of its name AND its template
     arguments, two specializations two globals: its Textual name is its SIL one, as
     [Pvar.to_string] prints it ([pointer<V1>]); the declaration also carries [.plain_name] and
     [.template_args] (GlobalBridge) *)
  let of_pvar (lang : Lang.t) (pvar : SilPvar.t) =
    match SilPvar.get_template_args pvar with
    | Template {args= _ :: _} as template_args when Lang.is_c lang ->
        F.asprintf "%s%a"
          (Mangled.to_string (SilPvar.get_name pvar))
          (SilTyp.pp_template_spec_info Pp.text)
          template_args
        |> of_string
    | Template _ | NoTemplate ->
        of_name lang (SilPvar.get_name pvar)
end

module TypeNameBridge = struct
  open TypeName

  (* the Textual type of a template argument, set once TypBridge is defined *)
  let template_arg_typ_of_sil : (SilTyp.t -> Typ.annotated) ref =
    ref (fun _ -> L.die InternalError "TypeNameBridge.template_arg_typ_of_sil is not set")


  let template_arg_of_sil (arg : SilTyp.template_arg) : TemplateArg.t =
    match arg with
    | TType typ ->
        Type (!template_arg_typ_of_sil typ)
    | TInt i ->
        Int (Z.of_int64 i)
    | TNull ->
        Null
    | TNullPtr ->
        NullPtr
    | TOpaque ->
        Opaque
    | TStructuralValue {typ; value} ->
        Structural (!template_arg_typ_of_sil typ, value)


  (* the SIL name of each C++ class template specialization printed, for the export's own lookups
     of a Textual name in the tenv *)
  let specializations : SilTyp.Name.t TypeName.Hashtbl.t = TypeName.Hashtbl.create 16

  (* the Objective-C classes and protocols printed, and the C++ class template specializations
     without arguments, which the module declares with what they are
     ([ModuleBridge.declare_kinded_names]): their Textual name does not tell them from a C struct *)
  let kinded_names : SilTyp.Name.t TypeName.Hashtbl.t = TypeName.Hashtbl.create 16

  (* a class and a protocol may have the same name, as [NSObject] does: a protocol is named
     [protocol P] *)
  let objc_protocol_prefix = "protocol "

  let objc_of_sil tname name =
    let tname' = of_string_no_dot_escape name in
    TypeName.Hashtbl.replace specializations tname' tname ;
    TypeName.Hashtbl.replace kinded_names tname' tname ;
    tname'


  let of_sil (tname : SilTyp.Name.t) =
    match tname with
    | ObjcClass name ->
        objc_of_sil tname (QualifiedCppName.to_qual_string name)
    | ObjcProtocol name ->
        objc_of_sil tname (objc_protocol_prefix ^ QualifiedCppName.to_qual_string name)
    | JavaClass name ->
        of_string (JavaClassName.to_string name)
    (* the exact C/C++ name, dots included (lambda classes, anonymous types); the printer quotes it
       when needed *)
    | CStruct name | CUnion name ->
        of_string_no_dot_escape (QualifiedCppName.to_qual_string name)
    | CppClass {name; template_spec_info= Template {args= _ :: _ as args}; is_union} ->
        (* a class template specialization: [X<int, 3>]; a union one is declared as a union
           ([StructBridge.union_attribute]) *)
        let tname' =
          { (of_string_no_dot_escape (QualifiedCppName.to_qual_string name)) with
            args= List.map args ~f:(fun arg -> template_arg_of_sil arg |> TemplateArg.to_type_name)
          }
        in
        TypeName.Hashtbl.replace specializations tname' tname ;
        if is_union then TypeName.Hashtbl.replace kinded_names tname' tname ;
        tname'
    | CppClass {name; template_spec_info= Template {args= []}} ->
        (* a specialization without arguments ([S<>] of a variadic template) has a plain Textual
           name; its declaration says it is one ([template_attributes]) *)
        let tname' = of_string_no_dot_escape (QualifiedCppName.to_qual_string name) in
        TypeName.Hashtbl.replace kinded_names tname' tname ;
        tname'
    | CppClass {name; template_spec_info= NoTemplate} ->
        of_string_no_dot_escape (QualifiedCppName.to_qual_string name)
    | CSharpClass _
    | ErlangType _
    | HackClass _
    | PythonClass _
    | SwiftClass _
    | ObjcBlock _
    | CFunction _
    | SwiftClosure _ ->
        unsupported "type name %a" SilTyp.Name.pp tname


  (* the [.mangled] of the declaration of a C++ class template specialization, and the
     [.template_args = "<>"] of one without arguments, the name of which does not say so *)
  let template_attributes (tname : SilTyp.Name.t) =
    match tname with
    | CppClass {template_spec_info= Template {mangled; args}} ->
        ( if List.is_empty args then [Attr.mk_template_args (F.asprintf "%a" TemplateArg.pp_list [])]
          else [] )
        @ Option.to_list (Option.map mangled ~f:Attr.mk_mangled)
    | CppClass {template_spec_info= NoTemplate}
    | CStruct _
    | CUnion _
    | CSharpClass _
    | ErlangType _
    | HackClass _
    | JavaClass _
    | ObjcClass _
    | ObjcProtocol _
    | PythonClass _
    | SwiftClass _
    | ObjcBlock _
    | CFunction _
    | SwiftClosure _ ->
        []


  let of_global_pvar (lang : Lang.t) pvar =
    match lang with
    | Java | C ->
        SilPvar.get_name pvar |> Mangled.to_string |> of_string
    | Hack | Python | Rust | Swift | ObjectiveC ->
        L.die UserError "of_global_pvar conversion is not supported in %s mode"
          (Textual.Lang.to_string lang)


  let java_lang_object = of_string "java.lang.Object"
end

module TypBridge = struct
  open Typ

  let annots_of_ptr_kind (kind : SilTyp.ptr_kind) =
    match kind with
    | Pk_pointer ->
        []
    | Pk_lvalue_reference ->
        [Attr.ptr_lvalue_reference]
    | Pk_rvalue_reference ->
        [Attr.ptr_rvalue_reference]
    | Pk_objc_weak ->
        [Attr.ptr_objc_weak]
    | Pk_objc_unsafe_unretained ->
        [Attr.ptr_unsafe_unretained]
    | Pk_objc_autoreleasing ->
        [Attr.ptr_autoreleasing]
    | Pk_objc_nonnull_block ->
        [Attr.ptr_nonull]
    | Pk_objc_nullable_block ->
        [Attr.ptr_nullable]


  let is_ptr_kind_attr =
    let kind_attrs =
      List.concat_map
        SilTyp.
          [ Pk_lvalue_reference
          ; Pk_rvalue_reference
          ; Pk_objc_weak
          ; Pk_objc_unsafe_unretained
          ; Pk_objc_autoreleasing
          ; Pk_objc_nonnull_block
          ; Pk_objc_nullable_block ]
        ~f:annots_of_ptr_kind
    in
    fun ({name; values} : Attr.t) ->
      List.exists kind_attrs ~f:(fun (attr : Attr.t) ->
          String.equal name attr.name && List.equal String.equal values attr.values )


  (* the qualifiers of [typ] itself that are written before each occurrence of a type, as in
     [*.constant int]: [.constant], [.volatile], [.restrict] and [.reference] *)
  let qualifiers ({quals} : SilTyp.t) =
    let flag cond attr = if cond then [attr] else [] in
    flag (SilTyp.is_const quals) Attr.mk_const
    @ flag (SilTyp.is_volatile quals) Attr.mk_volatile
    @ flag (SilTyp.is_restrict quals) Attr.mk_restrict
    @ flag (SilTyp.is_reference_on_source quals) Attr.mk_reference


  (* a function type is written with its prototype when it has one, [fun (int) -> void], else
     [(fun _ -> _)]. The qualifiers of [typ] itself are left to the caller: a declaration writes them
     as its attributes, see [quals_attributes]; those of the types it is made of are written before
     them. *)
  let rec of_sil ({desc} : SilTyp.t) =
    let of_sil typ = qualified_of_sil typ in
    match desc with
    | Tint ik -> (
      match ik with
      | IInt ->
          Int
      | IChar ->
          IntKind Char
      | ISChar ->
          IntKind SChar
      | IUChar ->
          IntKind UChar
      | IBool ->
          IntKind Bool
      | IShort ->
          IntKind Short
      | IUShort ->
          IntKind UShort
      | IUInt ->
          IntKind UInt
      | ILong ->
          IntKind Long
      | IULong ->
          IntKind ULong
      | ILongLong ->
          IntKind LongLong
      | IULongLong ->
          IntKind ULongLong
      | I128 ->
          IntKind I128
      | IU128 ->
          IntKind U128 )
    | Tfloat FFloat ->
        Float
    | Tfloat FDouble ->
        FloatKind Double
    | Tfloat FLongDouble ->
        FloatKind LongDouble
    | Tvoid ->
        Void
    | Tfun (Some {params_type; return_type}) ->
        Fun (Some {params_type= List.map params_type ~f:of_sil; return_type= of_sil return_type})
    | Tfun None ->
        Fun None
    | Tptr (t, kind) ->
        Typ.Ptr (of_sil t, annots_of_ptr_kind kind)
    | Tstruct name ->
        Struct (TypeNameBridge.of_sil name)
    | TVar _ ->
        unsupported "type variable"
    | Tarray {elt; length; stride} -> (
        let length = Option.bind length ~f:IntLit.to_int |> Option.filter ~f:(fun n -> n >= 0) in
        let elt = of_sil elt in
        let array = Typ.Array (elt, length) in
        (* the reader gives a C array the size of its element type as its stride: the stride is
           written only when the element type does not give it, as for an array of structs *)
        match Option.bind stride ~f:IntLit.to_int with
        | Some stride
          when stride >= 0 && not (Option.equal Int.equal (Some stride) (Typ.c_lp64_size elt)) ->
            Typ.with_attrs [Attr.mk_stride stride] array
        | _ ->
            array )


  (* the type of an occurrence that is not a declaration, as the type of a load, with its own
     qualifiers *)
  and qualified_of_sil typ = Typ.with_attrs (qualifiers typ) (of_sil typ)

  let annotated_of_sil typ = of_sil typ |> mk_without_attributes

  (* the type of a formal or a result in a declaration made from a call: its [.reference], which
     the reader gives the call's argument, as clang gives it the argument's type *)
  let annotated_of_sil_with_reference ({quals} as typ : SilTyp.t) =
    let attributes = if SilTyp.is_reference_on_source quals then [Attr.mk_reference] else [] in
    {Typ.typ= of_sil typ; attributes}


  (* [typ] without [.constant] at any depth, but in the prototype of a function type, whose
     parameters' and result's [const] are part of that type *)
  let rec without_const (typ : Typ.t) : Typ.t =
    let keep = List.filter ~f:(fun attr -> not (Attr.is_const attr)) in
    match typ with
    | Ptr (t, attrs) ->
        Ptr (without_const t, keep attrs)
    | Qualified (t, attrs) ->
        Typ.with_attrs (keep attrs) (without_const t)
    | Array (t, length) ->
        Array (without_const t, length)
    | Int | Float | IntKind _ | FloatKind _ | Null | Void | Fun _ | Struct _ ->
        typ


  (* the type of an argument as a formal of the declaration a call site makes: an actual's
     [const] says nothing about the callee's formal, and Pulse leaves the const pointee of an
     unknown callee's argument untouched *)
  let call_site_formal_of_sil typ =
    {(annotated_of_sil_with_reference typ) with typ= of_sil typ |> without_const}


  (* [typ] without the prototype of any function type in it *)
  let rec without_prototypes (typ : Typ.t) : Typ.t =
    match typ with
    | Ptr (t, attrs) ->
        Ptr (without_prototypes t, attrs)
    | Qualified (t, attrs) ->
        Qualified (without_prototypes t, attrs)
    | Array (t, length) ->
        Array (without_prototypes t, length)
    | Fun (Some _) ->
        Fun None
    | Int | Float | IntKind _ | FloatKind _ | Null | Void | Fun None | Struct _ ->
        typ


  (* a SIL builtin that calls a function value ([__call_objc_block], [__call_c_function_ptr]) is
     called with functions of every prototype: the declaration made from one of its calls takes a
     function type without one, and each call writes its argument's own type *)
  let builtin_call_site_formal_of_sil typ =
    let formal = call_site_formal_of_sil typ in
    {formal with typ= without_prototypes formal.typ}


  (* the qualifiers of [typ] itself, as the attributes of a declaration of that type; TextualSil
     reads them back *)
  let quals_attributes ({quals} : SilTyp.t) =
    let flag cond attr = if cond then [attr] else [] in
    flag (SilTyp.is_const quals) Attr.mk_const
    @ flag (SilTyp.is_volatile quals) Attr.mk_volatile
    @ flag (SilTyp.is_restrict quals) Attr.mk_restrict
    @ flag (SilTyp.is_reference_on_source quals) Attr.mk_reference
end

(* a template argument is the type of a specialization's name: its qualifiers and a function
   type's prototype are part of it *)
let () =
  TypeNameBridge.template_arg_typ_of_sil :=
    fun typ -> {Typ.typ= TypBridge.of_sil typ; attributes= TypBridge.quals_attributes typ}


module IdentBridge = struct
  let of_sil (id : SilIdent.t) =
    let stamp = SilIdent.get_stamp id in
    (* Offset non-normal idents to avoid stamp collisions with normal idents.
       Normal idents use stamps as-is; others are shifted to a high range. *)
    let offset = if SilIdent.is_normal id then 0 else 1_000_000 in
    Ident.of_int (stamp + offset)
end

module ConstBridge = struct
  open Const

  let of_sil (const : SilConst.t) =
    match const with
    | Cint i ->
        Int (IntLit.to_big_int i)
    | Cstr str ->
        Str str
    | Cfloat f ->
        Float f
    | Cfun _ ->
        unsupported "function constant in this position"
    | Cclass _ ->
        unsupported "class constant in this position"
end

let mangle_java_procname jpname =
  let method_name = Procname.Java.get_method jpname in
  match TextualJavaName.to_textual ~method_name (Procname.Java.get_parameters jpname) with
  | Some name ->
      name
  | None ->
      unsupported "Java parameter type in %a" Procname.pp (Procname.Java jpname)


module ProcDeclBridge = struct
  let is_polymorphic_memory_builtin pname =
    List.mem ~equal:SilProcname.equal
      [BuiltinDecl.__new; BuiltinDecl.__delete; BuiltinDecl.__delete_array]
      pname


  open ProcDecl

  (* A C/C++ procedure is named by its unique id, which keeps the mangled part: the C++ mangled
     name, or the file of a static function or of [main]. Without it, overloads and the statics of
     two files have the same name. As in the LLVM frontend, [.plain_name] holds the source name, and
     TextualSil rebuilds the procname from the two. *)
  let c_unique_name (pname : SilProcname.t) =
    match pname with
    | C {c_name; c_mangled= Some _} ->
        Some (SilProcname.to_unique_id pname, QualifiedCppName.to_qual_string c_name)
    | ObjC_Cpp ({kind= CPPMethod _ | CPPConstructor _ | CPPDestructor _} as objc_cpp) ->
        (* the unique id without its class, which is the enclosing class:
           [method_name(parameters)(mangled)], or [{mangled}] for a constructor *)
        let class_prefix = F.asprintf "%a::" SilTyp.Name.pp objc_cpp.class_name in
        String.chop_prefix (SilProcname.to_unique_id pname) ~prefix:class_prefix
        |> Option.map ~f:(fun name -> (name, objc_cpp.method_name))
    | ObjC_Cpp ({kind= ObjCClassMethod | ObjCInstanceMethod} as objc_cpp) ->
        (* likewise an Objective-C method: [method_name(parameters)[instance]], or [[class]] for a
           class method, which may have the name of an instance method *)
        let class_prefix = F.asprintf "%a." SilTyp.Name.pp objc_cpp.class_name in
        String.chop_prefix (SilProcname.to_unique_id pname) ~prefix:class_prefix
        |> Option.map ~f:(fun name -> (name, objc_cpp.method_name))
    | C {c_mangled= None}
    | Block _
    | CSharp _
    | Erlang _
    | Hack _
    | Java _
    | Python _
    | Rust _
    | Swift _ ->
        None


  (* [.template_args = "<arg, ...>"], and [.template_mangled] when the template's mangled name is
     not the procedure's own ([""] for none) *)
  let template_args_attributes (pname : SilProcname.t) =
    let template_info, procname_mangled =
      match pname with
      | C {c_template_args; c_mangled} ->
          (c_template_args, c_mangled)
      | ObjC_Cpp
          {template_args; kind= CPPMethod mangled | CPPConstructor mangled | CPPDestructor mangled}
        ->
          (template_args, mangled)
      | ObjC_Cpp {kind= ObjCClassMethod | ObjCInstanceMethod}
      | Block _
      | CSharp _
      | Erlang _
      | Hack _
      | Java _
      | Python _
      | Rust _
      | Swift _ ->
          (SilTyp.NoTemplate, None)
    in
    match template_info with
    | Template {mangled; args= _ :: _ as args} ->
        let text =
          F.asprintf "%a" TemplateArg.pp_list (List.map args ~f:TypeNameBridge.template_arg_of_sil)
        in
        Attr.mk_template_args text
        ::
        ( if Option.equal String.equal mangled procname_mangled then []
          else [Attr.mk_template_mangled (Option.value mangled ~default:"")] )
    | Template {args= []} | NoTemplate ->
        []


  let name_and_attributes pname ~default =
    match c_unique_name pname with
    | Some (name, plain_name) ->
        (ProcName.of_string name, Attr.mk_plain_name plain_name :: template_args_attributes pname)
    | None ->
        (ProcName.of_string default, [])


  let of_sil ?(call_site = false) (pname : SilProcname.t) ret_typ args_typ =
    let formal_of_sil =
      if call_site && BuiltinDecl.is_declared pname then TypBridge.builtin_call_site_formal_of_sil
      else if call_site then TypBridge.call_site_formal_of_sil
      else TypBridge.annotated_of_sil_with_reference
    in
    let module Procname = SilProcname in
    match pname with
    | Java jpname ->
        let enclosing_class =
          QualifiedProcName.Enclosing (TypeName.of_string (Procname.Java.get_class_name jpname))
        in
        let name = mangle_java_procname jpname |> ProcName.of_string in
        let qualified_name : QualifiedProcName.t = {enclosing_class; name; metadata= None} in
        let formals_types =
          Procname.Java.get_parameters jpname |> List.map ~f:TypBridge.annotated_of_sil
        in
        let formals_types, (attributes : Attr.t list) =
          if Procname.Java.is_static jpname then (formals_types, [Attr.mk_static])
          else
            let typ = Procname.Java.get_class_type_name jpname in
            let this_type =
              Typ.(mk_ptr (Struct (TypeNameBridge.of_sil typ))) |> Typ.mk_without_attributes
            in
            (this_type :: formals_types, [])
        in
        let result_type = Procname.Java.get_return_typ jpname |> TypBridge.annotated_of_sil in
        (* FIXME when adding inheritance *)
        {qualified_name; formals_types= Some formals_types; result_type; attributes}
    | C {c_name} when is_polymorphic_memory_builtin pname ->
        (* C++ [new] and [delete] take and return any type: declaring them from one call site's
           types makes every other call a type error, so their formals are unknown, [delete]
           returns nothing and [new] returns a pointer *)
        let name = QualifiedCppName.to_qual_string c_name |> ProcName.of_string in
        let qualified_name : QualifiedProcName.t =
          {enclosing_class= TopLevel; name; metadata= None}
        in
        let result_type =
          if Procname.equal pname BuiltinDecl.__new then Typ.(mk_ptr Void) else Typ.Void
        in
        { qualified_name
        ; formals_types= None
        ; result_type= Typ.mk_without_attributes result_type
        ; attributes= [] }
    | C {c_name} ->
        let name, attributes =
          name_and_attributes pname ~default:(QualifiedCppName.to_qual_string c_name)
        in
        let qualified_name : QualifiedProcName.t =
          {enclosing_class= TopLevel; name; metadata= None}
        in
        { qualified_name
        ; formals_types= Some (List.map ~f:formal_of_sil args_typ)
        ; result_type= TypBridge.annotated_of_sil_with_reference ret_typ
        ; attributes }
    | ObjC_Cpp objc_cpp ->
        let class_name = Procname.ObjC_Cpp.get_class_type_name objc_cpp |> TypeNameBridge.of_sil in
        let enclosing_class = QualifiedProcName.Enclosing class_name in
        let name, attributes = name_and_attributes pname ~default:objc_cpp.method_name in
        let qualified_name : QualifiedProcName.t = {enclosing_class; name; metadata= None} in
        { qualified_name
        ; formals_types= Some (List.map ~f:formal_of_sil args_typ)
        ; result_type= TypBridge.annotated_of_sil_with_reference ret_typ
        ; attributes }
    | Block {class_name; name; mangled} ->
        (* an Objective-C block is named by its unique id, [name_mangled]; [.block] holds the two
           and [.block_class] the class of the method it is in *)
        let qualified_name : QualifiedProcName.t =
          { enclosing_class= TopLevel
          ; name= ProcName.of_string (Procname.to_unique_id pname)
          ; metadata= None }
        in
        let block_class =
          Option.map class_name ~f:(fun class_name ->
              Attr.mk_block_class
                (F.asprintf "%a" TemplateArg.pp_list
                   [TypeNameBridge.template_arg_of_sil (TType (SilTyp.mk_struct class_name))] ) )
        in
        { qualified_name
        ; formals_types= Some (List.map ~f:formal_of_sil args_typ)
        ; result_type= TypBridge.annotated_of_sil_with_reference ret_typ
        ; attributes= Attr.mk_block ~name ~mangled :: Option.to_list block_class }
    | CSharp _ | Erlang _ | Hack _ | Python _ | Rust _ | Swift _ ->
        unsupported "procedure name %a" Procname.describe pname


  let with_noreturn procdecl =
    if List.exists procdecl.attributes ~f:Attr.is_noreturn then procdecl
    else {procdecl with attributes= procdecl.attributes @ [Attr.mk_noreturn]}


  let with_added_return_param procdecl =
    if List.exists procdecl.attributes ~f:Attr.is_added_return_param then procdecl
    else {procdecl with attributes= procdecl.attributes @ [Attr.mk_added_return_param]}
end

(* the facts of a procedure that differ from the defaults, one attribute each: its access, read by
   RacerD and starvation (they report on no private method, and look for the callers of a protected
   C++ method), the facts clang records on a C++ procedure (Pulse copies the fields of a class
   one by one in its implicit copy and move constructors, liveness reads implicit procedures and
   empty user constructors, and starts the trace of a copy in a template instantiation with where
   it is first instantiated), and that a Java method is synthetic or a bridge (the preanalysis
   inlines the calls to such a method, annotation reachability and lineage skip it) *)
let proc_facts (attrs : ProcAttributes.t) =
  let access =
    match attrs.access with
    | Default ->
        []
    | Public ->
        [Attr.mk_access "public"]
    | Private ->
        [Attr.mk_access "private"]
    | Protected ->
        [Attr.mk_access "protected"]
  in
  let has : Attr.proc_flag -> bool = function
    | Implicit ->
        attrs.is_cpp_implicit
    | Copy_ctor ->
        attrs.is_cpp_copy_ctor
    | Move_ctor ->
        attrs.is_cpp_move_ctor
    | Copy_assignment ->
        attrs.is_cpp_copy_assignment
    | Virtual ->
        attrs.is_cpp_virtual
    | Deleted ->
        attrs.is_cpp_deleted
    | Const_member ->
        attrs.is_cpp_const_member_fun
    | Ret_constexpr ->
        attrs.is_ret_constexpr
    | Empty_user_ctor ->
        attrs.is_cpp_empty_user_ctor
    | Coroutine ->
        attrs.is_cpp_coroutine
    | Synthetic ->
        attrs.is_synthetic_method
    | Bridge ->
        attrs.is_bridge_method
    | Override ->
        attrs.is_override
    | Ret_not_pod ->
        not attrs.is_ret_type_pod
    | Static_ctor ->
        attrs.is_static_ctor
    | Native ->
        attrs.is_native
    | Objc_arc ->
        attrs.is_objc_arc_on
  in
  (* where a template instantiation is first instantiated, and, when that is in a macro expansion,
     the file and line of the macro (no file is written as an empty one) *)
  let instantiated_at =
    Option.to_list attrs.loc_instantiated
    |> List.map ~f:(fun ({file; line; col; macro_file_opt; macro_line} : BaseLocation.t) ->
        let macro =
          if Option.is_none macro_file_opt && Int.equal macro_line (-1) then None
          else
            Some
              (Printf.sprintf "%s:%d"
                 (Option.value_map macro_file_opt ~default:"" ~f:SilSourceFile.to_string)
                 macro_line )
        in
        Attr.mk_instantiated_at ?macro
          (Printf.sprintf "%s:%d:%d" (SilSourceFile.to_string file) line col) )
  in
  (* clang's facts on a C++ constructor that it knows does not throw, or may throw (Pulse models
     the allocation of a new object with them), on a C function with the [sentinel] attribute, and
     on a method returning a reference to an element of the record it indexes (Pulse keeps the
     element type of the cell it returns); the element type is the method's return type without
     its reference, which TextualSil gives back *)
  let nothrow = Option.map attrs.cpp_constructor_is_nothrow ~f:Attr.mk_nothrow |> Option.to_list in
  let sentinel = Option.map attrs.sentinel_attr ~f:Attr.mk_sentinel |> Option.to_list in
  let scalar_indexed_return =
    Option.map attrs.cpp_scalar_indexed_return ~f:(fun (record_name, _element_typ) ->
        Attr.mk_scalar_indexed_return
          (F.asprintf "%a" TemplateArg.pp_list
             [TypeNameBridge.template_arg_of_sil (TType (SilTyp.mk_struct record_name))] ) )
    |> Option.to_list
  in
  (* the classes a Java method's [throws] clause names *)
  let throws = if List.is_empty attrs.exceptions then [] else [Attr.mk_throws attrs.exceptions] in
  (* the field of the Objective-C property a method is the getter or the setter of (Pulse and the
     decompiler read it), and the callee an Objective-C block is passed to (SelfInBlock, taint) *)
  let objc_accessor =
    Option.map attrs.objc_accessor ~f:(fun (accessor : ProcAttributes.objc_accessor_type) ->
        let getter, (field : SilStruct.field) =
          match accessor with
          | Objc_getter field ->
              (true, field)
          | Objc_setter field ->
              (false, field)
        in
        let fieldname = field.name in
        Attr.mk_objc_accessor ~getter
          ~class_name:
            (F.asprintf "%a" TemplateArg.pp_list
               [ TypeNameBridge.template_arg_of_sil
                   (TType (SilTyp.mk_struct (SilFieldname.get_class_name fieldname))) ] )
          ~field:(SilFieldname.get_field_name fieldname) )
    |> Option.to_list
  in
  let block_as_arg =
    match attrs.block_as_arg_attributes with
    | None ->
        []
    | Some {passed_to; passed_as_noescape_block; in_outer_block} ->
        let callee = ProcDeclBridge.of_sil passed_to (SilTyp.mk SilTyp.Tvoid) [] in
        Attr.mk_block_passed_to (F.asprintf "%a" QualifiedProcName.pp callee.qualified_name)
        :: ( (if passed_as_noescape_block then [Attr.mk_noescape] else [])
           @ if in_outer_block then [Attr.mk_in_outer_block] else [] )
  in
  List.filter_map Attr.all_of_proc_flag ~f:(fun flag ->
      Option.some_if (has flag) (Attr.mk_proc_flag flag) )
  @ access @ instantiated_at @ nothrow @ sentinel @ scalar_indexed_return @ throws @ objc_accessor
  @ block_as_arg


(* the declaration of a procedure, from its procdesc: a C variadic procedure is [.variadic] *)
let procdecl_of_procdesc pdesc =
  let procdecl =
    ProcDeclBridge.of_sil (SilProcdesc.get_proc_name pdesc) (SilProcdesc.get_ret_type pdesc)
      (SilProcdesc.get_pvar_formals pdesc |> List.map ~f:snd)
  in
  (* the qualifiers of the procedure's own formals and result *)
  let with_quals (annotated : Typ.annotated) sil_typ =
    let quals =
      List.filter (TypBridge.quals_attributes sil_typ) ~f:(fun (qual : Attr.t) ->
          not
            (List.exists annotated.attributes ~f:(fun (attr : Attr.t) ->
                 String.equal attr.name qual.name ) ) )
    in
    {annotated with attributes= annotated.attributes @ quals}
  in
  let procdecl =
    let formals = SilProcdesc.get_pvar_formals pdesc |> List.map ~f:snd in
    let formals_types =
      Option.map procdecl.ProcDecl.formals_types ~f:(fun formals_types ->
          match List.map2 formals_types formals ~f:with_quals with
          | Ok formals_types ->
              formals_types
          | Unequal_lengths ->
              formals_types )
    in
    { procdecl with
      formals_types
    ; result_type= with_quals procdecl.result_type (SilProcdesc.get_ret_type pdesc) }
  in
  let attrs = SilProcdesc.get_attributes pdesc in
  (* a Java method's [synchronized] flag, read by RacerD and starvation *)
  let flags =
    (if attrs.ProcAttributes.is_java_synchronized_method then [Attr.mk_synchronized] else [])
    @ proc_facts attrs
  in
  let procdecl = {procdecl with ProcDecl.attributes= procdecl.ProcDecl.attributes @ flags} in
  if attrs.ProcAttributes.is_clang_variadic then
    {procdecl with ProcDecl.attributes= Attr.mk_variadic :: procdecl.ProcDecl.attributes}
  else procdecl


module FieldDeclBridge = struct
  open FieldDecl

  let of_sil ?(quals = []) f typ is_final =
    let name = SilFieldname.get_field_name f |> FieldName.of_string in
    let enclosing_class = SilFieldname.get_class_name f |> TypeNameBridge.of_sil in
    let qualified_name : qualified_fieldname = {name; enclosing_class} in
    let attributes = (if is_final then [Attr.mk_final] else []) @ quals in
    {qualified_name; typ; attributes}
end

(* a SIL annotation as an [.annot] attribute, with its parameters: [.annot = "GuardedBy"("mu")]; an
   enum constant is named after its class, and an annotation whose parameter cannot be written (an
   enum of another type than a class, a type Textual does not have) is left out *)
let annot_attribute (annot : Annot.t) =
  let rec value : Annot.value -> annot_value = function
    | Annot.Str str ->
        AnnotStr str
    | Annot.Bool b ->
        AnnotBool b
    | Annot.Enum {class_typ= {SilTyp.desc= SilTyp.Tstruct name}; value} ->
        AnnotEnum (TypeNameBridge.of_sil name, value)
    | Annot.Enum
        { class_typ=
            {SilTyp.desc= SilTyp.Tint _ | Tfloat _ | Tvoid | Tfun _ | Tptr _ | TVar _ | Tarray _} as
            class_typ } ->
        unsupported "an annotation enum of type %a" (SilTyp.pp_full Pp.text) class_typ
    | Annot.Class typ ->
        AnnotClass (TypBridge.of_sil typ)
    | Annot.Array values ->
        AnnotArray (List.map values ~f:value)
    | Annot.Annot {class_name; parameters} ->
        AnnotNested (class_name, params parameters)
  and params parameters =
    List.map parameters ~f:(fun ({name; value= v} : Annot.parameter) ->
        {param_name= name; param_value= value v} )
  in
  match params annot.parameters with
  | params ->
      Some (Attr.mk_annot ~params annot.class_name)
  | exception Unsupported msg ->
      L.debug Capture Medium "Textual conversion: annotation %s is omitted (%s)@\n" annot.class_name
        msg ;
      None


module StructBridge = struct
  open Struct

  let of_hack_class_info class_info =
    match (class_info : SilStruct.ClassInfo.t) with
    | HackClassInfo Trait ->
        Some Textual.Attr.mk_trait
    | HackClassInfo (Class | AbstractClass | Interface | Alias)
    | NoInfo
    | CppClassInfo _
    | JavaClassInfo _ ->
        None


  (* a Java interface or abstract class says so; a normal class says nothing *)
  let of_java_class_info class_info =
    match (class_info : SilStruct.ClassInfo.t) with
    | JavaClassInfo {kind= Interface} ->
        Some Attr.mk_interface
    | JavaClassInfo {kind= AbstractClass} ->
        Some Attr.mk_abstract
    | JavaClassInfo {kind= NormalClass} | NoInfo | CppClassInfo _ | HackClassInfo _ ->
        None


  (* the SIL annotations of a C/C++ struct or field (a C++ class, a thread-safety capability, a
     dense scalar layout, [GuardedBy("mu")]) or of a Java class or field ([ThreadSafe], [UiThread],
     ...), as [.annot] attributes; read back by TextualSil *)
  let annotations lang (item : Annot.Item.t) =
    if Lang.is_c lang || Lang.equal lang Java then List.filter_map item ~f:annot_attribute else []


  (* the file clang declared a C/C++ struct in, which the analyses record for each summary that looks
     the struct up (incremental analysis); a struct declared in the file of the module does not say
     it (see [without_module_source_file]) *)
  let source_file_attribute lang (sil_struct : SilStruct.t) =
    match[@warning "-fragile-match"] (lang : Lang.t) with
    | C ->
        Option.to_list sil_struct.source_file
        |> List.map ~f:(fun file ->
            { Attr.name= "source_file"
            ; values= [SilSourceFile.to_string file]
            ; params= []
            ; loc= Location.Unknown } )
    | _ ->
        []


  (* what clang finds about a C++ class that the analyses read (Pulse tells a cheap copy from an
     expensive one by whether the class is trivially copyable, and whether it has a move to offer
     instead): each fact is written only when it holds *)
  let cpp_class_info_attributes lang (sil_struct : SilStruct.t) =
    match ((lang : Lang.t), sil_struct.class_info) with
    | C, CppClassInfo {is_trivially_copyable; has_no_move_operations} ->
        (if is_trivially_copyable then [Attr.mk_trivially_copyable] else [])
        @ if has_no_move_operations then [Attr.mk_no_move_operations] else []
    | C, (NoInfo | JavaClassInfo _ | HackClassInfo _)
    | ( (Hack | Java | Python | Rust | Swift | ObjectiveC)
      , (NoInfo | CppClassInfo _ | JavaClassInfo _ | HackClassInfo _) ) ->
        []


  let without_module_source_file ~module_source_file ({attributes} as struct_ : Struct.t) =
    let is_module_source_file ({name; values} : Attr.t) =
      String.equal name "source_file"
      && Option.exists module_source_file ~f:(fun file ->
          List.equal String.equal values [SilSourceFile.to_string file] )
    in
    { struct_ with
      attributes= List.filter attributes ~f:(fun attr -> not (is_module_source_file attr)) }


  (* a C union is declared like a struct, with [.kind = "union"]; read back by TextualSil *)
  let union_attribute (sil_name : SilTyp.Name.t option) =
    match sil_name with
    | Some (CUnion _) | Some (CppClass {template_spec_info= Template _; is_union= true}) ->
        (* a C union, or the specialization of a union template (clang names a plain C++ union a
           [CUnion], a specialization a [CppClass] that says it is a union) *)
        [Attr.mk_union]
    | Some
        ( CStruct _
        | CppClass {template_spec_info= NoTemplate | Template _}
        | CSharpClass _
        | ErlangType _
        | HackClass _
        | JavaClass _
        | ObjcClass _
        | ObjcProtocol _
        | PythonClass _
        | SwiftClass _
        | ObjcBlock _
        | CFunction _
        | SwiftClosure _ )
    | None ->
        []


  (* an Objective-C class is [.kind = "objc_class"] and a protocol [.kind = "objc_protocol"] *)
  let objc_kind_attribute (sil_name : SilTyp.Name.t option) =
    match sil_name with
    | Some (ObjcClass _) ->
        [Attr.mk_objc_class]
    | Some (ObjcProtocol _) ->
        [Attr.mk_objc_protocol]
    | Some
        ( CStruct _
        | CUnion _
        | CppClass _
        | CSharpClass _
        | ErlangType _
        | HackClass _
        | JavaClass _
        | PythonClass _
        | SwiftClass _
        | ObjcBlock _
        | CFunction _
        | SwiftClosure _ )
    | None ->
        []


  let type_arg_text sil_tname =
    F.asprintf "%a" TemplateArg.pp_list
      [TypeNameBridge.template_arg_of_sil (TType (SilTyp.mk_struct sil_tname))]


  (* the protocols an Objective-C class adopts, and the methods its interface declares: their kind,
     their name, their class and the class of each parameter (Attr.mk_objc_exported) *)
  let objc_attributes (sil_struct : SilStruct.t) =
    let protocols =
      if List.is_empty sil_struct.objc_protocols then []
      else
        (* the name of an Objective-C class or protocol, which the reader takes as one: the module
           need not declare it (clang names a class's protocols as classes, which the type
           environment does not have) *)
        let protocol_text (name : SilTyp.Name.t) =
          match name with
          | ObjcClass name ->
              QualifiedCppName.to_qual_string name
          | ObjcProtocol name ->
              TypeNameBridge.objc_protocol_prefix ^ QualifiedCppName.to_qual_string name
          | CStruct _
          | CUnion _
          | CppClass _
          | CSharpClass _
          | ErlangType _
          | HackClass _
          | JavaClass _
          | PythonClass _
          | SwiftClass _
          | ObjcBlock _
          | CFunction _
          | SwiftClosure _ ->
              type_arg_text name
        in
        [Attr.mk_objc_protocols (List.map sil_struct.objc_protocols ~f:protocol_text)]
    in
    let exported =
      List.filter_map sil_struct.exported_objc_methods ~f:(fun (pname : SilProcname.t) ->
          let objc_method kind (objc_cpp : SilProcname.ObjC_Cpp.t) =
            let parameters =
              List.map objc_cpp.parameters ~f:(fun parameter ->
                  Option.value_map parameter ~default:"" ~f:type_arg_text )
            in
            Some
              (Attr.mk_objc_exported
                 (kind :: objc_cpp.method_name :: type_arg_text objc_cpp.class_name :: parameters) )
          in
          match pname with
          | ObjC_Cpp ({kind= ObjCClassMethod} as objc_cpp) ->
              objc_method "class" objc_cpp
          | ObjC_Cpp ({kind= ObjCInstanceMethod} as objc_cpp) ->
              objc_method "instance" objc_cpp
          | ObjC_Cpp {kind= CPPMethod _ | CPPConstructor _ | CPPDestructor _}
          | Block _
          | C _
          | CSharp _
          | Erlang _
          | Hack _
          | Java _
          | Python _
          | Rust _
          | Swift _ ->
              L.debug Capture Medium "Textual conversion: exported method %a is omitted@\n"
                SilProcname.pp pname ;
              None )
    in
    protocols @ exported


  (* the attributes of an Objective-C property's field *)
  let objc_property_attributes (attributes : SilStruct.objc_property_attribute list) =
    List.map attributes ~f:(fun (attr : SilStruct.objc_property_attribute) ->
        match attr with
        | Copy ->
            Attr.mk_objc_copy
        | Strong ->
            Attr.mk_objc_strong
        | Weak ->
            Attr.mk_objc_weak )


  let of_sil ~lang ?sil_name name (sil_struct : SilStruct.t) =
    let of_sil_field
        {SilStruct.name= fieldname; typ= sil_typ; annot; objc_property_attributes= props} =
      let typ = TypBridge.of_sil sil_typ in
      (* [final] is written [.final] *)
      let annots =
        annotations lang (List.filter annot ~f:(fun a -> not (Annot.equal Annot.final a)))
      in
      FieldDeclBridge.of_sil
        ~quals:(TypBridge.quals_attributes sil_typ @ annots @ objc_property_attributes props)
        fieldname typ (Annot.Item.is_final annot)
    in
    let supers = sil_struct.supers |> List.map ~f:TypeNameBridge.of_sil in
    (* a Java class's static fields follow its instance fields, each [.static] *)
    let fields =
      List.map ~f:of_sil_field sil_struct.fields
      @ List.map sil_struct.statics ~f:(fun static ->
          let field = of_sil_field static in
          {field with FieldDecl.attributes= Attr.mk_static :: field.FieldDecl.attributes} )
    in
    (* a C++ class that inherits the same non-virtual base through two of its bases lists the
       fields of that base once per path: the same class and name twice, which the verifier rejects
       with the whole file. SIL does not tell them apart either, an access to one is an access to
       the other, so each is written once. *)
    let fields =
      let module Seen = Stdlib.Set.Make (struct
        type t = qualified_fieldname

        let compare = compare_qualified_fieldname
      end) in
      List.fold fields ~init:(Seen.empty, []) ~f:(fun (seen, fields) (field : FieldDecl.t) ->
          if Seen.mem field.qualified_name seen then (seen, fields)
          else (Seen.add field.qualified_name seen, field :: fields) )
      |> snd |> List.rev
    in
    let attributes =
      (of_hack_class_info sil_struct.class_info |> Option.to_list)
      @ (of_java_class_info sil_struct.class_info |> Option.to_list)
      @ Option.value_map sil_name ~default:[] ~f:TypeNameBridge.template_attributes
      @ annotations lang sil_struct.annots
      @ source_file_attribute lang sil_struct
      @ union_attribute sil_name
      @ cpp_class_info_attributes lang sil_struct
      @ objc_kind_attribute sil_name @ objc_attributes sil_struct
    in
    (* a Java class's location is written by the module of its file ([with_java_class_location]) *)
    {name; supers; fields; attributes; loc= Location.Unknown}
end

(* a variable a C++ lambda captures, as a [.captured] attribute (Attr.mk_captured), of the closure
   that builds the lambda and of the lambda's [operator()] *)
let captured_attribute ?described {CapturedVar.pvar; typ; capture_mode; captured_from; context_info}
    =
  let name = SilPvar.get_name pvar in
  let plain = Mangled.to_string name in
  let mangled =
    if String.equal plain (Mangled.to_string_full name) then "" else VarNameBridge.mangled_part name
  in
  let type_text typ =
    F.asprintf "%a" TemplateArg.pp_list [TypeNameBridge.template_arg_of_sil (TType typ)]
  in
  (* what an Objective-C block's capture also records (Attr.get_captured_extras) *)
  let from =
    match captured_from with
    | None ->
        []
    | Some {loc= {line; col; file; macro_file_opt; macro_line}; is_formal} ->
        Printf.sprintf "from=%d:%d" line col
        ::
        ( if Option.exists !LocationBridge.procedure_file ~f:(SilSourceFile.equal file) then []
          else ["from_file=" ^ SilSourceFile.to_string file] )
        @ Option.value_map macro_file_opt ~default:[] ~f:(fun macro_file ->
            [Printf.sprintf "from_macro=%s:%d" (SilSourceFile.to_string macro_file) macro_line] )
        @ Option.value_map is_formal ~default:[] ~f:(fun formal_of ->
            let procdecl = ProcDeclBridge.of_sil formal_of (SilTyp.mk SilTyp.Tvoid) [] in
            [F.asprintf "formal=%a" QualifiedProcName.pp procdecl.qualified_name] )
  in
  let context =
    match context_info with
    | None ->
        []
    | Some {is_checked_for_null; is_internal_pointer_of} ->
        ("context" :: (if is_checked_for_null then ["checked_for_null"] else []))
        @ Option.value_map is_internal_pointer_of ~default:[] ~f:(fun typ ->
            ["internal_pointer_of=" ^ type_text typ] )
  in
  (* the procedure the variable is of, when it is not the procedure described: clang names the
     variables a block captures as those of the procedure that builds it *)
  let owner =
    match (described, SilPvar.get_declaring_function pvar) with
    | Some described, Some owner when not (SilProcname.equal described owner) ->
        let procdecl = ProcDeclBridge.of_sil owner (SilTyp.mk SilTyp.Tvoid) [] in
        [F.asprintf "of=%a" QualifiedProcName.pp procdecl.qualified_name]
    | _ ->
        []
  in
  Attr.mk_captured
    ~extras:(from @ context @ owner)
    ~plain ~mangled
    ~by_ref:(CapturedVar.is_captured_by_ref capture_mode)
    ~typ:(type_text typ) ()


(* the captured variables of a C++ lambda's [operator()] or an Objective-C block, which [.captured]
   attributes describe *)
let cpp_captured lang captured = if Lang.is_c lang then captured else []

module ExpBridge = struct
  open Exp

  (** Convert a Textual TypeName to a SIL type name. Inlined to avoid circular dependency with
      TextualSil.TypeNameBridge.to_sil *)
  let typename_to_sil (lang : Lang.t) (tname : TypeName.t) : SilTyp.Name.t =
    let value = tname.name.value in
    match[@warning "-fragile-match"] lang with
    | Java ->
        JavaClass
          (String.substr_replace_all value ~pattern:"::" ~with_:"." |> JavaClassName.from_string)
    | C -> (
      match TypeName.Hashtbl.find_opt TypeNameBridge.specializations tname with
      | Some sil_tname ->
          sil_tname
      | None ->
          SilTyp.Name.C.from_string value )
    | _ ->
        L.die InternalError "typename_to_sil not supported for %s" (Lang.to_string lang)


  (* the SIL [Global_var] record of a global [pvar], as attributes of its Textual declaration (read
     back by TextualSil.GlobalBridge): its translation unit and the flags that differ from the
     defaults of [Pvar.mk_global] *)
  let global_var_attributes pvar =
    let flag cond f = if cond then [Attr.mk_global_flag f] else [] in
    Option.to_list
      (Option.map (SilPvar.get_translation_unit pvar) ~f:(fun file ->
           Attr.mk_translation_unit (SilSourceFile.to_string file) ) )
    @ flag (SilPvar.is_compile_constant pvar) Attr.Constexpr
    @ flag (SilPvar.is_ice pvar) Attr.Ice
    @ flag (Bool.equal (SilPvar.is_pod pvar) false) Attr.Not_pod
    @ flag (SilPvar.is_static_local pvar) Attr.Static_local
    @ flag (SilPvar.is_static_global pvar) Attr.Static_global
    @ flag (SilPvar.is_constant_array pvar) Attr.Constant_array
    @ flag (SilPvar.is_const pvar) Attr.Const
    @ flag (SilPvar.is_volatile pvar) Attr.Volatile
    @ flag (SilPvar.is_weak pvar) Attr.Weak
    @ flag (SilPvar.is_thread_local pvar) Attr.Thread_local
    @
    (* a variable template specialization: its plain name and its template arguments, as a
       procedure's ([.template_mangled] when the template has a mangled name) *)
    match SilPvar.get_template_args pvar with
    | Template {mangled; args= _ :: _ as args} ->
        Attr.mk_plain_name (Mangled.to_string (SilPvar.get_name pvar))
        :: Attr.mk_template_args
             (F.asprintf "%a" TemplateArg.pp_list
                (List.map args ~f:TypeNameBridge.template_arg_of_sil) )
        :: Option.to_list (Option.map mangled ~f:Attr.mk_template_mangled)
    | Template {args= []} | NoTemplate ->
        []


  (* [sil_tname] is the SIL name of [tname] when the caller has it: rebuilding it from the Textual
     name splits at every [::], including inside template arguments, and misses the struct *)
  let declare_struct_from_tenv ?sil_tname lang decls tenv tname =
    match TextualDecls.get_struct decls tname with
    | Some _ ->
        ()
    | None -> (
        let sil_tname =
          match sil_tname with Some sil_tname -> sil_tname | None -> typename_to_sil lang tname
        in
        match Tenv.lookup tenv sil_tname with
        | None ->
            L.debug Capture Verbose
              "declare_struct_from_tenv: type %a not found in tenv, declaring empty struct for \
               textual conversion@\n"
              SilTyp.Name.pp sil_tname ;
            let empty_struct : Struct.t =
              { name= tname
              ; supers= []
              ; fields= []
              ; attributes=
                  TypeNameBridge.template_attributes sil_tname
                  @ StructBridge.union_attribute (Some sil_tname)
                  @ StructBridge.objc_kind_attribute (Some sil_tname)
              ; loc= Location.Unknown }
            in
            TextualDecls.declare_struct decls empty_struct
        | Some struct_ ->
            StructBridge.of_sil ~lang ~sil_name:sil_tname tname struct_
            |> TextualDecls.declare_struct decls )


  let rec of_sil decls tenv (e : SilExp.t) =
    let lang = TextualDecls.lang decls in
    match e with
    | Var id ->
        Var (IdentBridge.of_sil id)
    | UnOp (o, e, _) ->
        let pname = ProcDecl.of_unop o in
        call_non_virtual pname [of_sil decls tenv e]
    | BinOp (o, e1, e2) ->
        let pname = ProcDecl.of_binop o in
        call_non_virtual pname [of_sil decls tenv e1; of_sil decls tenv e2]
    | Exn e ->
        (* the exception a Java [throw], or the rethrow at the end of a catch, stores into the
           return variable: [__sil_exn(e)], read back by TextualSil *)
        call_non_virtual ProcDecl.exn_name [of_sil decls tenv e]
    | Closure {name; captured_vars} when Lang.is_c lang ->
        (* a C++ lambda or an Objective-C block: [fun () -> operator()(captured, ...)], each
           captured variable described by a [.captured] attribute, in the same order; TextualSil
           reads it back as the SIL closure *)
        let procdecl = ProcDeclBridge.of_sil name (SilTyp.mk SilTyp.Tvoid) [] in
        let already_declared =
          TextualDecls.fold_procdecls decls ~init:false ~f:(fun found (decl : ProcDecl.t) ->
              found || QualifiedProcName.equal decl.qualified_name procdecl.qualified_name )
        in
        if already_declared then () else TextualDecls.declare_proc decls (Decl procdecl) ;
        let captured = List.map captured_vars ~f:(fun (exp, _) -> of_sil decls tenv exp) in
        let attributes = List.map captured_vars ~f:(fun (_, var) -> captured_attribute var) in
        Closure {proc= procdecl.qualified_name; captured; params= []; attributes}
    | Closure {name} ->
        (* TODO: SIL closures and Textual closures have different semantics. A proper translation
           requires understanding the differences. For now, emit the closure's procedure name as a
           string constant so dump-textual doesn't crash. *)
        L.debug Capture Verbose "of_sil: SIL Closure for %a converted to string constant (lossy)@\n"
          SilProcname.describe name ;
        Const (Str (F.asprintf "%a" SilProcname.describe name))
    | Const (SilConst.Cfun pname) ->
        (* Function pointer constants (e.g. &assign_NULL in C): emit as __sil_cfun(procname)
           so the procedure identity is preserved through the textual roundtrip. The constant
           only names the procedure: it declares it when nothing has yet, and a call site's
           declaration, or the procedure's own (see [of_sil] below), replaces that one. *)
        let procdecl = ProcDeclBridge.of_sil pname (SilTyp.mk SilTyp.Tvoid) [] in
        if TextualDecls.is_proc_declared decls procdecl then ()
        else TextualDecls.declare_proc decls (Decl procdecl) ;
        call_non_virtual ProcDecl.cfun_name [Const (Str procdecl.qualified_name.name.value)]
    | Const (SilConst.Cclass name) ->
        (* a Java class literal [C.class]: [__sil_class("C")], read back by TextualSil *)
        call_non_virtual ProcDecl.class_const_name [Const (Str (SilIdent.name_to_string name))]
    | Const (Cint i) when (Lang.equal lang Java || Lang.is_c lang) && IntLit.isnull i ->
        (* Java [null] and a C null pointer constant are zeros that SIL marks as pointers *)
        Const Null
    | Const ((Cint _ | Cstr _ | Cfloat _) as c) ->
        Const (ConstBridge.of_sil c)
    | Cast (typ, e) ->
        cast (TypBridge.qualified_of_sil typ) (of_sil decls tenv e)
    | Lvar pvar ->
        let name = VarNameBridge.of_pvar lang pvar in
        ( if SilPvar.is_global pvar then
            let typ : Typ.t =
              match[@warning "-fragile-match"] lang with
              | Java ->
                  Struct (TypeNameBridge.of_global_pvar lang pvar)
              | C ->
                  Void
              | _ ->
                  L.die InternalError "of_sil Lvar global not supported for %s"
                    (Lang.to_string lang)
            in
            let global : Global.t =
              {name; typ; attributes= global_var_attributes pvar; init_exp= None}
            in
            TextualDecls.declare_global decls global ) ;
        Lvar name
    | Lfield ({exp= e}, f, typ) ->
        let typ = TypBridge.of_sil typ in
        let fielddecl = FieldDeclBridge.of_sil f typ false in
        let () =
          declare_struct_from_tenv ~sil_tname:(SilFieldname.get_class_name f) lang decls tenv
            fielddecl.qualified_name.enclosing_class
        in
        Field {exp= of_sil decls tenv e; field= fielddecl.qualified_name}
    | Lindex (e1, e2) ->
        Index (of_sil decls tenv e1, of_sil decls tenv e2)
    | Sizeof {typ; nbytes; dynamic_length; subtype; nullable}
      when Lang.is_c lang && Subtype.equal subtype Subtype.exact && Stdlib.not nullable ->
        (* [__sil_sizeof(<T>[, nbytes[, dynamic_length]])], with [null] for no [nbytes] when there
           is a dynamic length *)
        let nbytes = Option.map nbytes ~f:(fun n -> Exp.Const (Int (Z.of_int n))) in
        let args =
          match (nbytes, dynamic_length) with
          | None, None ->
              []
          | Some nbytes, None ->
              [nbytes]
          | _, Some length ->
              [Option.value nbytes ~default:(Exp.Const Null); of_sil decls tenv length]
        in
        call_non_virtual ProcDecl.sizeof_name (Typ (TypBridge.qualified_of_sil typ) :: args)
    | Sizeof {typ} ->
        Typ (TypBridge.qualified_of_sil typ)
end

module InstrBridge = struct
  open Instr

  let int_exp i = Exp.Const (Const.Int (Z.of_int i))

  let of_sil_metadata decls (meta : Sil.instr_metadata) =
    let lang = TextualDecls.lang decls in
    let call name loc args =
      Let {id= None; exp= Exp.call_non_virtual (ProcDecl.sil_metadata_name name) args; loc}
    in
    match meta with
    | Abstract loc ->
        call "abstract" (LocationBridge.of_sil loc) []
    | CatchEntry {try_id; loc} ->
        call "catch_entry" (LocationBridge.of_sil loc) [int_exp try_id]
    | ExitScope (vars, loc) ->
        let args =
          List.map vars ~f:(fun (var : Var.t) ->
              match var with
              | ProgramVar pvar ->
                  Exp.Lvar (VarNameBridge.of_pvar lang pvar)
              | LogicalVar id ->
                  Exp.Var (IdentBridge.of_sil id) )
        in
        call "exit_scope" (LocationBridge.of_sil loc) args
    | Nullify (pvar, loc) ->
        call "nullify" (LocationBridge.of_sil loc) [Exp.Lvar (VarNameBridge.of_pvar lang pvar)]
    | LoopBackEdge {header_id} ->
        call "loop_back_edge" Location.Unknown [int_exp header_id]
    | LoopEntry {header_id} ->
        call "loop_entry" Location.Unknown [int_exp header_id]
    | LoopExit {header_id} ->
        call "loop_exit" Location.Unknown [int_exp header_id]
    | Skip ->
        call "skip" Location.Unknown []
    | TryEntry {try_id; loc} ->
        call "try_entry" (LocationBridge.of_sil loc) [int_exp try_id]
    | TryExit {try_id; loc} ->
        call "try_exit" (LocationBridge.of_sil loc) [int_exp try_id]
    | UnevaluatedMention {pvars; loc} ->
        call "unevaluated_mention" (LocationBridge.of_sil loc)
          (List.map pvars ~f:(fun pvar -> Exp.Lvar (VarNameBridge.of_pvar lang pvar)))
    | VariableLifetimeBegins {pvar; typ; loc; is_cpp_structured_binding} ->
        (* a third argument, 1, marks a C++ structured binding, which Pulse does not treat as
           uninitialized *)
        call "variable_lifetime_begins" (LocationBridge.of_sil loc)
          ( [Exp.Lvar (VarNameBridge.of_pvar lang pvar); Exp.Typ (TypBridge.qualified_of_sil typ)]
          @ if is_cpp_structured_binding then [int_exp 1] else [] )


  (** [e], a value of type [typ] that an instruction stores, passes or returns. The clang frontend
      gives the value of a pointer to member, [&C::f], an ident that no instruction assigns: it does
      not model that value (cTrans.ml, [decl_ref_trans]). Textual rejects reading an ident that
      nothing wrote, so such an ident in [unassigned] is written [__sil_unassigned(<typ>, n)], which
      reads back as the same unassigned ident. *)
  let value_of_sil decls tenv ~unassigned (e : SilExp.t) typ =
    match e with
    | Var id when SilIdent.Set.mem id unassigned ->
        let typ = try TypBridge.qualified_of_sil typ with Unsupported _ -> TypBridge.of_sil typ in
        Exp.call_non_virtual ProcDecl.unassigned_name [Typ typ; Var (IdentBridge.of_sil id)]
    | Var _
    | UnOp _
    | BinOp _
    | Exn _
    | Closure _
    | Const _
    | Cast _
    | Lvar _
    | Lfield _
    | Lindex _
    | Sizeof _ ->
        ExpBridge.of_sil decls tenv e


  let of_sil_without_call_flags decls tenv ~unassigned (i : Sil.instr) =
    (* every instruction is named; the [Call] cases recognise builtins by the shape of their
       arguments, and the other shapes of those arguments are generic calls *)
    match[@warning "-fragile-match"] i with
    | Load {id; e; typ; loc} ->
        (* a load into the none identifier ([_=*e]): the frontend dereferences [e] to check that it
           is not null and discards the value *)
        let id = if SilIdent.is_none id then Ident.discarded else IdentBridge.of_sil id in
        let exp = ExpBridge.of_sil decls tenv e in
        let typ = Some (TypBridge.qualified_of_sil typ) in
        let loc = LocationBridge.of_sil loc in
        Load {id; exp; typ; loc}
    | Store {e1; typ= sil_typ; e2; loc} ->
        let exp1 = ExpBridge.of_sil decls tenv e1 in
        let typ = Some (TypBridge.qualified_of_sil sil_typ) in
        let exp2 = value_of_sil decls tenv ~unassigned e2 sil_typ in
        let loc = LocationBridge.of_sil loc in
        Store {exp1; typ; exp2; loc}
    | Prune (e, loc, is_then_branch, if_kind) ->
        Prune
          { exp= ExpBridge.of_sil decls tenv e
          ; attributes= TextualSil.PruneAttributes.of_sil ~is_then_branch if_kind
          ; loc= LocationBridge.of_sil loc }
    | Call ((id, _), Const (Cfun pname), (SilExp.Sizeof {typ= {desc= Tstruct name}}, _) :: _, loc, _)
      when String.equal (SilProcname.to_simplified_string pname) "__new()" ->
        let typ = Typ.Struct (TypeNameBridge.of_sil name) in
        Let
          { id= Some (IdentBridge.of_sil id)
          ; exp= Exp.call_non_virtual ProcDecl.allocate_object_name [Typ typ]
          ; loc= LocationBridge.of_sil loc }
    | Call
        ( (id, _)
        , Const (Cfun pname)
        , (SilExp.Sizeof {typ; dynamic_length= Some exp}, _) :: _
        , loc
        , _ )
      when String.equal (SilProcname.to_simplified_string pname) "__new_array()" ->
        let typ = TypBridge.of_sil typ in
        Let
          { id= Some (IdentBridge.of_sil id)
          ; exp=
              Exp.call_non_virtual ProcDecl.allocate_array_name
                [Typ typ; ExpBridge.of_sil decls tenv exp]
          ; loc= LocationBridge.of_sil loc }
    | Call
        ( (id, _)
        , Const (Cfun pname)
        , [ (target, _)
          ; (SilExp.Sizeof {typ; nbytes= None; dynamic_length= None; subtype; nullable}, _) ]
        , loc
        , _ )
      when Lang.equal (TextualDecls.lang decls) Java
           && SilProcname.equal pname BuiltinDecl.__instanceof
           && (Subtype.equal subtype Subtype.subtypes_instof || Subtype.equal subtype Subtype.exact)
      ->
        (* [__sil_instanceof(e, <T>[, 1])], the third argument when the test accepts [null]; the test
           of a catch's exception type (jTransExn.ml) is [Subtype.exact], which the checkers do not
           read, and reads back as an instanceof *)
        let nullable = if nullable then [Exp.Const (Int Z.one)] else [] in
        Let
          { id= Some (IdentBridge.of_sil id)
          ; exp=
              Exp.call_non_virtual ProcDecl.instanceof_name
                (ExpBridge.of_sil decls tenv target :: Typ (TypBridge.of_sil typ) :: nullable)
          ; loc= LocationBridge.of_sil loc }
    | Call
        ( (id, _)
        , Const (Cfun pname)
        , [ (target, _)
          ; (SilExp.Sizeof {typ; nbytes= None; dynamic_length= None; subtype; nullable= false}, _)
          ]
        , loc
        , _ )
      when Lang.equal (TextualDecls.lang decls) Java
           && SilProcname.equal pname BuiltinDecl.__cast
           && Subtype.equal subtype Subtype.subtypes_cast ->
        (* a Java checkcast, [__sil_checkcast(e, <T>)] *)
        Let
          { id= Some (IdentBridge.of_sil id)
          ; exp=
              Exp.call_non_virtual ProcDecl.checkcast_name
                [ExpBridge.of_sil decls tenv target; Typ (TypBridge.of_sil typ)]
          ; loc= LocationBridge.of_sil loc }
    | Call ((id, ret_typ), Const (Cfun pname), args, loc, call_flags) ->
        let ret_typ, args_typ =
          if
            Lang.equal (TextualDecls.lang decls) Java
            && SilProcname.equal pname BuiltinDecl.__unwrap_exception
          then
            (* the Java frontend types the argument and the result of each handler's
               [__unwrap_exception] with its procedure's result type (jTransExn.ml), which differs
               from one procedure to the next: the declaration takes [void], which accepts them all *)
            (SilTyp.mk SilTyp.Tvoid, List.map args ~f:(fun _ -> SilTyp.mk SilTyp.Tvoid))
          else (ret_typ, List.map ~f:snd args)
        in
        let procdecl = ProcDeclBridge.of_sil ~call_site:true pname ret_typ args_typ in
        let () = TextualDecls.declare_proc decls (Decl procdecl) in
        let proc = procdecl.qualified_name in
        (* in C and Java, each argument keeps its type in the call; [written_arg_types] keeps
           those the reader cannot give back *)
        let arg_types =
          let lang = TextualDecls.lang decls in
          if Lang.is_c lang || Lang.equal lang Java then
            List.map args ~f:(fun (_, typ) ->
                match TypBridge.qualified_of_sil typ with
                | typ ->
                    Some typ
                | exception Unsupported _ ->
                    None )
          else []
        in
        let args = List.map ~f:(fun (e, typ) -> value_of_sil decls tenv ~unassigned e typ) args in
        let loc = LocationBridge.of_sil loc in
        let kind = if call_flags.cf_virtual then Exp.Virtual else Exp.NonVirtual in
        Let
          { id= Some (IdentBridge.of_sil id)
          ; exp= Call {proc; args; kind; attributes= []; arg_types}
          ; loc }
    | Call _ ->
        (* every other callee expression; the cases above recognise builtins by the shape of their
           arguments, whose other shapes are generic calls *)
        unsupported "call with a non-constant callee"
    | Metadata meta ->
        of_sil_metadata decls meta


  (* the call flags of a SIL call are attributes of the Textual call it becomes, also when that is
     a builtin's: [__new] null-checked by a C++ new-expression, for one. The annotations the caller
     gives the call's result ([cf_caller_ret_annots]) are [.annot] attributes there too; one whose
     parameters cannot be written is left out, as elsewhere *)
  let of_sil decls tenv ~unassigned (i : Sil.instr) =
    let instr = of_sil_without_call_flags decls tenv ~unassigned i in
    (* every SIL instruction is named; the Textual instruction it became is only inspected for a
       call *)
    match[@warning "-fragile-match"] (i, instr) with
    | Call (_, _, _, _, call_flags), Let ({exp= Call call} as let_) ->
        let attributes =
          TextualSil.CallFlagAttributes.of_sil call_flags
          @ List.filter_map call_flags.cf_caller_ret_annots ~f:annot_attribute
        in
        if List.is_empty attributes then instr else Let {let_ with exp= Call {call with attributes}}
    | (Load _ | Store _ | Prune _ | Call _ | Metadata _), _ ->
        instr
end

let instr_is_return = function[@warning "-fragile-match"]
  (* a store to any other address is not a return *)
  | Sil.Store {e1= Lvar v} ->
      SilPvar.is_return v
  | Sil.Store _ | Sil.Load _ | Sil.Prune _ | Sil.Call _ | Sil.Metadata _ ->
      false


let instr_mentions_return (instr : Sil.instr) =
  let is_return_var (var : Var.t) =
    match var with ProgramVar pvar -> SilPvar.is_return pvar | LogicalVar _ -> false
  in
  match instr with
  | Metadata (Nullify (pvar, _)) ->
      SilPvar.is_return pvar
  | Metadata (ExitScope (vars, _)) ->
      List.exists vars ~f:is_return_var
  | Metadata (UnevaluatedMention {pvars}) ->
      List.exists pvars ~f:SilPvar.is_return
  | Metadata (VariableLifetimeBegins {pvar}) ->
      SilPvar.is_return pvar
  | Metadata
      ( Abstract _
      | CatchEntry _
      | Skip
      | LoopBackEdge _
      | LoopEntry _
      | LoopExit _
      | TryEntry _
      | TryExit _ )
  | Load _
  | Store _
  | Prune _
  | Call _ ->
      Sil.exps_of_instr instr
      |> List.exists ~f:(fun e -> SilExp.program_vars e |> Sequence.exists ~f:SilPvar.is_return)


(** Split [instrs] around its last store to the return variable when no later instruction mentions
    the return variable, so that the store can become the [ret] terminator of the block. SIL
    expressions are side-effect free and only refer to idents, addresses and constants, so
    evaluating the stored expression after the remaining instructions gives the same value. *)
let split_at_last_return instrs =
  let rec aux rev_after = function
    | [] ->
        None
    | (Sil.Store {e2; typ} as instr) :: rev_before when instr_is_return instr ->
        Some (List.rev rev_before, (e2, typ), rev_after)
    | ((Sil.Load _ | Sil.Store _ | Sil.Prune _ | Sil.Call _ | Sil.Metadata _) as instr)
      :: rev_before ->
        if instr_mentions_return instr then None else aux (instr :: rev_after) rev_before
  in
  aux [] (List.rev instrs)


(* SIL lets an ident be assigned in several nodes: clang and javac load an if condition into the
   same ident in both prune nodes of a branch. Textual assigns each ident once per procedure, so
   every assignment of an ident after its first one takes a fresh ident, and so do the uses that
   follow it in the same node and in the nodes that continue it. An ident assigned once keeps its
   stamp: it may be read in other nodes. *)
module SingleAssignment = struct
  let rec rename_exp f (e : SilExp.t) : SilExp.t =
    match e with
    | Var id ->
        Var (f id)
    | UnOp (op, e, typ) ->
        UnOp (op, rename_exp f e, typ)
    | BinOp (op, e1, e2) ->
        BinOp (op, rename_exp f e1, rename_exp f e2)
    | Exn e ->
        Exn (rename_exp f e)
    | Closure {name; captured_vars} ->
        Closure
          {name; captured_vars= List.map captured_vars ~f:(fun (e, var) -> (rename_exp f e, var))}
    | Const _ | Lvar _ ->
        e
    | Cast (typ, e) ->
        Cast (typ, rename_exp f e)
    | Lfield (obj, field, typ) ->
        Lfield ({obj with exp= rename_exp f obj.exp}, field, typ)
    | Lindex (e1, e2) ->
        Lindex (rename_exp f e1, rename_exp f e2)
    | Sizeof data ->
        Sizeof {data with dynamic_length= Option.map data.dynamic_length ~f:(rename_exp f)}


  let rename_uses f (instr : Sil.instr) : Sil.instr =
    match instr with
    | Load load ->
        Load {load with e= rename_exp f load.e}
    | Store store ->
        Store {store with e1= rename_exp f store.e1; e2= rename_exp f store.e2}
    | Prune (e, loc, is_then, kind) ->
        Prune (rename_exp f e, loc, is_then, kind)
    | Call (ret, callee, args, loc, flags) ->
        Call
          ( ret
          , rename_exp f callee
          , List.map args ~f:(fun (e, t) -> (rename_exp f e, t))
          , loc
          , flags )
    | Metadata (ExitScope (vars, loc)) ->
        let rename_var (var : Var.t) : Var.t =
          match var with LogicalVar id -> Var.of_id (f id) | ProgramVar _ -> var
        in
        Metadata (ExitScope (List.map vars ~f:rename_var, loc))
    | Metadata
        ( Abstract _
        | CatchEntry _
        | Nullify _
        | Skip
        | LoopBackEdge _
        | LoopEntry _
        | LoopExit _
        | TryEntry _
        | TryExit _
        | UnevaluatedMention _
        | VariableLifetimeBegins _ ) ->
        instr


  let assigned (instr : Sil.instr) =
    match instr with
    | Load {id} | Call ((id, _), _, _, _, _) ->
        Some id
    | Store _ | Prune _ | Metadata _ ->
        None


  let with_assigned id (instr : Sil.instr) : Sil.instr =
    match instr with
    | Load load ->
        Load {load with id}
    | Call ((_, typ), callee, args, loc, flags) ->
        Call ((id, typ), callee, args, loc, flags)
    | Store _ | Prune _ | Metadata _ ->
        instr


  (** the instructions of every node of [nodes], with the idents renamed *)
  let rename nodes =
    let instrs =
      List.map nodes ~f:(fun node ->
          (node, SilProcdesc.Node.get_instrs node |> Instrs.get_underlying_not_reversed) )
    in
    let max_stamp =
      List.fold instrs ~init:0 ~f:(fun acc (_, instrs) ->
          Array.fold instrs ~init:acc ~f:(fun acc instr ->
              let ids =
                Option.to_list (assigned instr)
                @ List.concat_map (Sil.exps_of_instr instr) ~f:(fun e ->
                    SilExp.free_vars e |> Sequence.to_list )
              in
              List.fold ids ~init:acc ~f:(fun acc id -> max acc (SilIdent.get_stamp id)) ) )
    in
    let next_stamp = ref max_stamp in
    let seen = ref SilIdent.Set.empty in
    (* the fresh ident each assignment after the first one of its ident takes, in the order of
       [nodes] *)
    let fresh = SilProcdesc.NodeHash.create 16 in
    List.iter instrs ~f:(fun (node, instrs) ->
        Array.map instrs ~f:(fun instr ->
            match assigned instr with
            | Some id
              when SilIdent.is_normal id && (not (SilIdent.is_none id)) && SilIdent.Set.mem id !seen
              ->
                incr next_stamp ;
                Some (id, SilIdent.create SilIdent.knormal !next_stamp)
            | Some id ->
                seen := SilIdent.Set.add id !seen ;
                None
            | None ->
                None )
        |> SilProcdesc.NodeHash.replace fresh node ) ;
    let fresh_of node = SilProcdesc.NodeHash.find_opt fresh node |> Option.value ~default:[||] in
    (* the renaming in force at the start of a node: a node whose only predecessor is another node
       continues it, and reads the idents as that node last assigned them. The Java frontend assigns
       the exception of every handler of a procedure to the same ident, which the prune nodes after
       each handler read. *)
    let out_maps = SilProcdesc.NodeHash.create 16 in
    let rec in_map ~visiting node =
      match SilProcdesc.Node.get_preds node with
      | [pred] when not (List.mem visiting pred ~equal:SilProcdesc.Node.equal) ->
          out_map ~visiting:(node :: visiting) pred
      | _ ->
          SilIdent.Map.empty
    and out_map ~visiting node =
      match SilProcdesc.NodeHash.find_opt out_maps node with
      | Some renaming ->
          renaming
      | None ->
          let renaming =
            Array.fold (fresh_of node) ~init:(in_map ~visiting node) ~f:(fun renaming -> function
              | Some (id, fresh) ->
                  SilIdent.Map.add id fresh renaming
              | None ->
                  renaming )
          in
          SilProcdesc.NodeHash.replace out_maps node renaming ;
          renaming
    in
    List.map instrs ~f:(fun (node, instrs) ->
        let renaming = ref (in_map ~visiting:[node] node) in
        let rename id = SilIdent.Map.find_opt id !renaming |> Option.value ~default:id in
        let fresh = fresh_of node in
        let instrs =
          Array.mapi instrs ~f:(fun i instr ->
              let instr = rename_uses rename instr in
              match fresh.(i) with
              | Some (id, fresh) ->
                  renaming := SilIdent.Map.add id fresh !renaming ;
                  with_assigned fresh instr
              | None ->
                  instr )
        in
        (node, instrs) )
end

(** the idents that the instructions of [nodes_instrs] read and none of them assigns *)
let unassigned_idents nodes_instrs =
  let assigned =
    List.fold nodes_instrs ~init:SilIdent.Set.empty ~f:(fun acc (_, instrs) ->
        Array.fold instrs ~init:acc ~f:(fun acc instr ->
            Option.fold (SingleAssignment.assigned instr) ~init:acc ~f:(fun acc id ->
                SilIdent.Set.add id acc ) ) )
  in
  List.fold nodes_instrs ~init:SilIdent.Set.empty ~f:(fun acc (_, instrs) ->
      Array.fold instrs ~init:acc ~f:(fun acc instr ->
          List.fold (Sil.exps_of_instr instr) ~init:acc ~f:(fun acc e ->
              Sequence.fold (SilExp.free_vars e) ~init:acc ~f:(fun acc id ->
                  if SilIdent.Set.mem id assigned then acc else SilIdent.Set.add id acc ) ) ) )


(* clang stores the value of each branch of a conditional in the conditional's temporary, and gives
   a branch whose value is void, such as the [void(0)] that [assert] expands to, an ident that no
   instruction assigns. Textual rejects reading an ident that nothing wrote, so the procedure was
   captured as a declaration. Nothing reads a void value: the store writes 0 instead. *)
let zero_unassigned_void_stores ~unassigned nodes_instrs =
  let is_unassigned (e : SilExp.t) =
    match e with
    | Var id ->
        SilIdent.Set.mem id unassigned
    | UnOp _
    | BinOp _
    | Exn _
    | Closure _
    | Const _
    | Cast _
    | Lvar _
    | Lfield _
    | Lindex _
    | Sizeof _ ->
        false
  in
  List.map nodes_instrs ~f:(fun (node, instrs) ->
      let instrs =
        Array.map instrs ~f:(fun (instr : Sil.instr) ->
            match instr with
            | Store store when SilTyp.is_void store.typ && is_unassigned store.e2 ->
                Sil.Store {store with e2= SilExp.zero}
            | Load _ | Store _ | Prune _ | Call _ | Metadata _ ->
                instr )
      in
      (node, instrs) )


module NodeBridge = struct
  open Node

  (** [is_exit] recognises the SIL exit node and [is_omitted] the nodes that are not printed (the
      exit node and the exceptions sink): Textual procedures get fresh ones from [TextualSil]. A
      block whose only successor is the exit node is therefore printed with a [ret] terminator
      instead of a jump to a node that would have no successor. *)
  let of_sil decls tenv ~unassigned label_of_node ~instrs ~is_exit ~is_omitted ~ret_is_void node =
    let module Node = SilProcdesc.Node in
    let label = label_of_node node in
    let exn_succs =
      Node.get_exn node |> List.filter ~f:(fun n -> not (is_omitted n)) |> List.map ~f:label_of_node
    in
    let sil_instrs = instrs node |> Array.to_list in
    let succs = Node.get_succs node in
    let to_exit = match succs with [succ] -> is_exit succ | _ -> false in
    (* in C and Java, [return] can be written before the end of the procedure, so a store to it
       becomes the [ret] only in a block that flows into the exit node *)
    let keeps_return_store =
      match[@warning "-fragile-match"] TextualDecls.lang decls with
      | Lang.C | Lang.Java ->
          true
      | _ ->
          false
    in
    let ret, sil_instrs =
      (* a list of instructions: the last one is looked at for a store to [return], every other
         list falls through *)
      match[@warning "-fragile-match"] List.rev sil_instrs with
      | (Sil.Store {e2; typ} as last) :: rev_before
        when instr_is_return last && (to_exit || not keeps_return_store) ->
          (Some (e2, typ), List.rev rev_before)
      | _ when to_exit -> (
        match split_at_last_return sil_instrs with
        | Some (before, ret, after)
          when (not keeps_return_store)
               || List.for_all after ~f:(function
                 | Sil.Metadata _ ->
                     true
                 | Sil.Load _ | Sil.Store _ | Sil.Prune _ | Sil.Call _ ->
                     false ) ->
            (Some ret, before @ after)
        | Some _ | None ->
            (* in C and Java, a store to [return] followed by other instructions than metadata (the
               destructors C++ injects at a return) stays in place, and the block ends with the
               empty [jmp] that falls into the exit node: as a [ret], the store would move after
               them *)
            (None, sil_instrs) )
      | _ ->
          (None, sil_instrs)
    in
    let instrs = List.map sil_instrs ~f:(InstrBridge.of_sil decls tenv ~unassigned) in
    let last : Terminator.t =
      match ret with
      | Some (e2, typ) ->
          Ret (InstrBridge.value_of_sil decls tenv ~unassigned e2 typ)
      | None when to_exit && ret_is_void ->
          Ret (Exp.Const Const.Null)
      | None -> (
        match List.filter succs ~f:(fun n -> not (is_omitted n)) with
        | [] when not to_exit ->
            (* only the exceptions sink follows: a dead end, as before *)
            Unreachable
        | succs ->
            (* a block that falls into the exit node without a return value (after a call that
               does not return, or off the end of a non-void C function) ends with an empty jmp,
               which TextualSil reads back as a jump to the exit node *)
            Jump
              (List.map succs ~f:(fun n : Terminator.node_call ->
                   {label= label_of_node n; ssa_args= []} ) ) )
    in
    let last_loc = Node.get_last_loc node |> LocationBridge.of_sil in
    let label_loc = Node.get_loc node |> LocationBridge.of_sil in
    (* the node that closes the code block this node opens (an Objective-C [@autoreleasepool]) *)
    let code_block_exit =
      (Node.view node).code_block_exit
      |> Option.filter ~f:(fun n -> not (is_omitted n))
      |> Option.map ~f:(fun n -> Attr.mk_code_block_exit (label_of_node n).NodeName.value)
      |> Option.to_list
    in
    let attributes = TextualSil.NodeKindAttributes.of_sil (Node.get_kind node) @ code_block_exit in
    {label; ssa_parameters= []; exn_succs; last; instrs; last_loc; label_loc; attributes}
end

(* the SIL annotations of a C procedure's result and formals, clang's nullability ([Nonnull],
   [Nullable], [NullUnspecified], [NonnullParameter]) and thread-safety capabilities
   ([AcquireCapability("mu")], ...), or of a Java method
   (on its result) and its formals, as [.annot] attributes of their Textual types; read back by
   TextualSil *)
let with_annotations lang (attrs : ProcAttributes.t) (procdecl : ProcDecl.t) =
  let annots (item : Annot.Item.t) = List.filter_map item ~f:annot_attribute in
  let add (typ : Typ.annotated) item = {typ with attributes= typ.attributes @ annots item} in
  if not (Lang.is_c lang || Lang.equal lang Java) then procdecl
  else
    let formals_types =
      Option.map procdecl.formals_types ~f:(fun formals_types ->
          match List.map2 formals_types attrs.formals ~f:(fun typ (_, _, item) -> add typ item) with
          | Ok formals_types ->
              formals_types
          | Unequal_lengths ->
              formals_types )
    in
    {procdecl with result_type= add procdecl.result_type attrs.ret_annots; formals_types}


(* the names of the formals of a C/C++ procedure without a body, as its procdesc gives them: its
   declaration writes them [name: typ]. The annotations of a declared procedure name its formals (a
   thread-safety capability [ACQUIRE(mu)] names the formal [mu]), and the analyses resolve them by
   these names. *)
let with_formal_names lang (attrs : ProcAttributes.t) (procdecl : ProcDecl.t) =
  if not (Lang.is_c lang) then procdecl
  else
    let formals_types =
      Option.map procdecl.formals_types ~f:(fun formals_types ->
          match
            List.map2 formals_types attrs.formals
              ~f:(fun (annotated : Typ.annotated) (name, _, _) ->
                { annotated with
                  attributes= Attr.mk_formal_name (Mangled.to_string name) :: annotated.attributes
                } )
          with
          | Ok named ->
              named
          | Unequal_lengths ->
              formals_types )
    in
    {procdecl with formals_types}


(* the per-formal facts of a C++ procedure that its formal types do not carry: [.by_value] on a
   formal printed with a reference type that is not one of its [reference_formals] (a class passed by
   value, which clang passes as a reference to a copy, or a receiver that a call site types as a
   reference), [.const_pointee] on one of its [const_formals] and [.unused] on one of its
   [unused_formals]. TextualSil derives [reference_formals] from the pointer kinds and
   [.by_value]. *)
let with_formal_flags lang (attrs : ProcAttributes.t) (procdecl : ProcDecl.t) =
  let is_reference_kind (attr : Attr.t) =
    List.exists [Attr.ptr_lvalue_reference; Attr.ptr_rvalue_reference] ~f:(fun (kind : Attr.t) ->
        String.equal kind.name attr.name && List.equal String.equal kind.values attr.values )
  in
  let is_reference ({typ; attributes} : Typ.annotated) =
    List.exists attributes ~f:is_reference_kind
    ||
    match[@warning "-fragile-match"] typ with
    | Typ.Ptr (_, ptr_attrs) ->
        List.exists ptr_attrs ~f:is_reference_kind
    | _ ->
        false
  in
  let with_flags index (annotated : Typ.annotated) =
    let flags =
      ( if is_reference annotated && not (List.mem attrs.reference_formals index ~equal:Int.equal)
        then [Attr.mk_by_value]
        else [] )
      @ (if List.mem attrs.const_formals index ~equal:Int.equal then [Attr.mk_const_pointee] else [])
      @ if List.mem attrs.unused_formals index ~equal:Int.equal then [Attr.mk_unused] else []
    in
    {annotated with attributes= annotated.attributes @ flags}
  in
  if not (Lang.is_c lang) then procdecl
  else
    let formals_types =
      Option.map procdecl.formals_types ~f:(fun formals_types ->
          if Int.equal (List.length formals_types) (List.length attrs.formals) then
            List.mapi formals_types ~f:with_flags
          else formals_types )
    in
    {procdecl with formals_types}


(* [typ] without the pointer kinds of its pointers, at any depth *)
let rec without_ptr_kinds (typ : Typ.t) : Typ.t =
  match[@warning "-fragile-match"] typ with
  | Ptr (t, attrs) ->
      Ptr
        ( without_ptr_kinds t
        , List.filter attrs ~f:(fun attr -> not (TypBridge.is_ptr_kind_attr attr)) )
  | Qualified (t, attrs) ->
      Typ.with_attrs attrs (without_ptr_kinds t)
  | Array (t, length) ->
      Array (without_ptr_kinds t, length)
  | _ ->
      typ


(* a call site declares its callee with the types of its arguments, whose pointer kinds need not be
   those of the callee's formals: the argument of a move constructor is an lvalue reference there.
   A formal that is a reference gets the kind of the procedure's own formal, since TextualSil derives
   [reference_formals] and the formal types from them; so does an Objective-C [__weak] formal, whose
   kind keeps its class out of the procname ([Procname.Parameter.of_typ]), while its calls pass a
   plain pointer; the others keep the call site's type, which
   is the type of the argument in the native calls (a receiver typed as a reference is then
   [.by_value], see [with_formal_flags]). *)
(* the formals of a call site's declaration [site] that are those of the procedure's own declaration
   [own] up to [const] and the pointer kind, with the [const] of [own] where the pointer kinds agree
   or both are references: the call site's pointer kinds stay, as [with_formal_kinds] expects *)
let with_own_const (own : ProcDecl.t) (site : ProcDecl.t) =
  let key = without_ptr_kinds in
  let consts = List.filter ~f:Attr.is_const in
  (* a const pointee through a reference and through a pointer are not alike for Pulse, which leaves
     a const reference argument of an unknown callee untouched: where the call site's pointer kind
     is not the callee's, the call site's type is kept without [const]. An lvalue and an rvalue
     reference are alike here: [with_formal_kinds] gives such a formal the callee's own kind, so it
     takes the callee's [const] too (Pulse copies from a [const T&&] and moves from a [T&&]). *)
  let same_kind own_attrs site_attrs =
    let kinds attrs =
      List.filter_map attrs ~f:(fun attr ->
          Option.some_if (TypBridge.is_ptr_kind_attr attr) attr.Attr.name )
      |> List.sort ~compare:String.compare
    in
    let is_reference = function
      | [kind] ->
          List.exists [Attr.ptr_lvalue_reference; Attr.ptr_rvalue_reference]
            ~f:(fun (reference : Attr.t) -> String.equal kind reference.name )
      | _ ->
          false
    in
    let own_kinds = kinds own_attrs and site_kinds = kinds site_attrs in
    List.equal String.equal own_kinds site_kinds
    || (is_reference own_kinds && is_reference site_kinds)
  in
  let unqualified (typ : Typ.t) =
    match[@warning "-fragile-match"] typ with Qualified (t, attrs) -> (t, attrs) | _ -> (typ, [])
  in
  (* [site] with the [const] of [own], whose shape is the same *)
  let rec with_const_of ~(own : Typ.t) (site : Typ.t) : Typ.t =
    let own_t, own_quals = unqualified own and site_t, site_quals = unqualified site in
    let inner : Typ.t =
      match[@warning "-fragile-match"] (own_t, site_t) with
      | Ptr (o, own_attrs), Ptr (s, site_attrs) when same_kind own_attrs site_attrs ->
          Ptr (with_const_of ~own:o s, consts own_attrs @ site_attrs)
      | Array (o, _), Array (s, length) ->
          Array (with_const_of ~own:o s, length)
      | _ ->
          site_t
    in
    Typ.with_attrs (consts own_quals @ site_quals) inner
  in
  match (own.formals_types, site.formals_types) with
  | Some own_formals, Some site_formals -> (
      let pick (own : Typ.annotated) (site : Typ.annotated) =
        if Typ.equal (key (TypBridge.without_const own.typ)) (key site.typ) then
          {site with typ= with_const_of ~own:own.typ site.typ}
        else site
      in
      match List.map2 own_formals site_formals ~f:pick with
      | Ok formals_types ->
          {site with formals_types= Some formals_types}
      | Unequal_lengths ->
          site )
  | _ ->
      site


(* the declaration [site] a call site makes of the Objective-C instance method [pname], with the
   class of the method's own receiver in [own] where the call passes a strict subclass of it, in
   [tenv]: a message to an inherited method passes the subclass receiver, while the method's own
   receiver points to its class (CType_decl.get_class_param). Each call keeps its receiver's own
   class, which TextualSil gives back from the supertypes the module declares. clang converts the
   other arguments to the classes of their formals. *)
let with_own_receiver_class tenv pname (own : ProcDecl.t) (site : ProcDecl.t) =
  let objc_class tname =
    TypeName.Hashtbl.find_opt TypeNameBridge.kinded_names tname
    |> Option.filter ~f:SilTyp.Name.is_objc_class
  in
  let is_strict_subclass ~sub ~super =
    match (objc_class sub, objc_class super) with
    | Some sub, Some super ->
        (not (SilTyp.Name.equal sub super))
        && Tenv.mem_supers tenv sub ~f:(fun name _ -> SilTyp.Name.equal name super)
    | _ ->
        false
  in
  let rec pointee_class (typ : Typ.t) =
    match[@warning "-fragile-match"] typ with
    | Qualified (t, _) ->
        pointee_class t
    | Struct tname ->
        Some tname
    | _ ->
        None
  in
  let rec with_class tname (typ : Typ.t) : Typ.t =
    match[@warning "-fragile-match"] typ with
    | Qualified (t, attrs) ->
        Qualified (with_class tname t, attrs)
    | Struct _ ->
        Struct tname
    | _ ->
        typ
  in
  let rec own_class ~(own : Typ.t) (site : Typ.t) : Typ.t =
    match[@warning "-fragile-match"] (own, site) with
    | Qualified (own, _), _ ->
        own_class ~own site
    | _, Qualified (site, attrs) ->
        Qualified (own_class ~own site, attrs)
    | Ptr (own_pointee, _), Ptr (site_pointee, attrs) -> (
      match (pointee_class own_pointee, pointee_class site_pointee) with
      | Some super, Some sub when is_strict_subclass ~sub ~super ->
          Ptr (with_class super site_pointee, attrs)
      | _ ->
          site )
    | _ ->
        site
  in
  match (own.formals_types, site.formals_types) with
  | Some (own_receiver :: own_formals), Some (site_receiver :: site_formals)
    when SilProcname.is_objc_instance_method pname
         && Int.equal (List.length own_formals) (List.length site_formals) ->
      let receiver = {site_receiver with typ= own_class ~own:own_receiver.typ site_receiver.typ} in
      {site with formals_types= Some (receiver :: site_formals)}
  | _ ->
      site


(* a call site's declaration [site] with the qualifiers clang gives the formals and the result of the
   procedure's own declaration [own] themselves, [const volatile int g(const int a)]: a call passes
   and gets values, which have none ([.constant], [.volatile], [.restrict] and [.reference], see
   [TypBridge.quals_attributes]). A formal or a result whose type at the call site is not [own]'s up
   to [const] and the pointer kind keeps the call site's. *)
let with_own_quals (own : ProcDecl.t) (site : ProcDecl.t) =
  let is_qual attr =
    Attr.is_const attr || Attr.is_volatile attr || Attr.is_restrict attr || Attr.is_reference attr
  in
  let key typ = without_ptr_kinds (TypBridge.without_const typ) in
  let take (own : Typ.annotated) (site : Typ.annotated) =
    if Typ.equal (key own.typ) (key site.typ) then
      let quals =
        List.filter own.attributes ~f:(fun (qual : Attr.t) ->
            is_qual qual
            && not
                 (List.exists site.attributes ~f:(fun (attr : Attr.t) ->
                      String.equal attr.name qual.name ) ) )
      in
      {site with attributes= site.attributes @ quals}
    else site
  in
  let formals_types =
    match (own.formals_types, site.formals_types) with
    | Some own_formals, Some site_formals -> (
      match List.map2 own_formals site_formals ~f:take with
      | Ok formals_types ->
          Some formals_types
      | Unequal_lengths ->
          site.formals_types )
    | _ ->
        site.formals_types
  in
  {site with formals_types; result_type= take own.result_type site.result_type}


let with_formal_kinds lang (attrs : ProcAttributes.t) (procdecl : ProcDecl.t) =
  let with_kind (annotated : Typ.annotated) (_, (sil_typ : SilTyp.t), _) =
    (* only a reference or [__weak] formal written as another pointer changes, and a class a call
       site gives by value where the formal is a reference to it: clang passes a class by value as a
       reference to a copy (a formal of type [C&]), and gives the argument the class itself; every
       other pair keeps its type *)
    match[@warning "-fragile-match"] (annotated.typ, sil_typ.desc) with
    | ( Typ.Ptr (t, ptr_attrs)
      , Tptr (_, ((Pk_lvalue_reference | Pk_rvalue_reference | Pk_objc_weak) as kind)) ) ->
        let ptr_attrs =
          List.filter ptr_attrs ~f:(fun attr -> not (TypBridge.is_ptr_kind_attr attr))
          @ TypBridge.annots_of_ptr_kind kind
        in
        {annotated with typ= Typ.Ptr (t, ptr_attrs)}
    | Typ.Struct _, Tptr (({desc= Tstruct _} as pointee), (Pk_lvalue_reference as kind))
      when Typ.equal (TypBridge.of_sil pointee) annotated.typ ->
        (* [with_formal_flags] marks it [.by_value] unless it is one of the [reference_formals] *)
        {annotated with typ= Typ.Ptr (annotated.typ, TypBridge.annots_of_ptr_kind kind)}
    | _ ->
        annotated
  in
  if not (Lang.is_c lang) then procdecl
  else
    let formals_types =
      Option.map procdecl.formals_types ~f:(fun formals_types ->
          match List.map2 formals_types attrs.formals ~f:with_kind with
          | Ok formals_types ->
              formals_types
          | Unequal_lengths ->
              formals_types )
    in
    {procdecl with formals_types}


let has_formal_flags (attrs : ProcAttributes.t) =
  (not (List.is_empty attrs.const_formals))
  || (not (List.is_empty attrs.unused_formals))
  || List.exists attrs.formals ~f:(fun (_, (typ : SilTyp.t), _) ->
      match typ.desc with
      | Tptr (_, (Pk_lvalue_reference | Pk_rvalue_reference)) ->
          true
      | Tptr
          ( _
          , ( Pk_pointer
            | Pk_objc_weak
            | Pk_objc_unsafe_unretained
            | Pk_objc_autoreleasing
            | Pk_objc_nullable_block
            | Pk_objc_nonnull_block ) )
      | Tint _
      | Tfloat _
      | Tvoid
      | Tfun _
      | Tstruct _
      | TVar _
      | Tarray _ ->
          false )


let has_annotations (attrs : ProcAttributes.t) =
  List.exists (attrs.ret_annots :: List.map attrs.formals ~f:trd3) ~f:(fun item ->
      List.exists item ~f:(fun annot -> Option.is_some (annot_attribute annot)) )


(* the facts of a SIL local that differ from the defaults, as attributes of its Textual declaration
   (read back by TextualSil) *)
let local_flags (var_data : ProcAttributes.var_data) =
  let flag cond f = if cond then [Attr.mk_local_flag f] else [] in
  flag var_data.modify_in_block Attr.Modify_in_block
  @ flag var_data.is_constexpr Attr.Local_constexpr
  @ flag var_data.is_declared_unused Attr.Declared_unused
  @ flag var_data.is_empty_pod_reference_only Attr.Empty_pod_reference_only
  @ flag var_data.is_structured_binding Attr.Structured_binding
  @ flag var_data.has_cleanup_attribute Attr.Cleanup
  @ Option.to_list (Option.map var_data.tmp_id ~f:(fun id -> Attr.mk_tmp (SilIdent.get_stamp id)))


module ProcDescBridge = struct
  open ProcDesc

  (* a block is labelled with the id of its SIL node: reading the Textual of a C or Java procedure
     back gives each node its id again *)
  let label_of_node node : NodeName.t =
    {value= "node_" ^ Int.to_string (SilProcdesc.Node.get_id node :> int); loc= Location.Unknown}


  let compute_locals_type (nodes : Node.t list) =
    List.fold nodes ~init:VarName.Map.empty ~f:(fun init (node : Node.t) ->
        List.fold node.instrs ~init ~f:(fun map (instr : Instr.t) ->
            match[@warning "-fragile-match"] instr with
            | Store {exp1= Lvar var; typ= Some typ} ->
                VarName.Map.add var typ map
            | Load _ | Store _ | Prune _ | Let _ ->
                map ) )


  (* TextualSil sets the successors of C and Java blocks in block order, and each call adds the
     block in front of its successors' predecessors, so a node's predecessors read back in the
     reverse of the order in which their blocks are printed. The predecessors are the order in
     which the analyses join the states that reach a node: the blocks are printed so that every
     node gets its native predecessors back (the frontend set them by one sequence of calls), the
     first block first, and otherwise in the order the nodes were created ([nodes]) *)
  let order_by_predecessors pdesc ~first nodes =
    let module P = SilProcdesc in
    let index = P.NodeHash.create 32 in
    List.iteri nodes ~f:(fun i node -> P.NodeHash.replace index node i) ;
    let nodes = Array.of_list nodes in
    let before = Array.create ~len:(Array.length nodes) [] in
    List.iter (P.get_nodes pdesc) ~f:(fun node ->
        (* [q1; q2; ...]: q1 was added last, so q2's block comes before q1's *)
        let rec pairs = function
          | q1 :: (q2 :: _ as rest) ->
              if not (Int.equal q1 q2) then before.(q1) <- q2 :: before.(q1) ;
              pairs rest
          | [] | [_] ->
              ()
        in
        P.Node.get_preds node |> List.filter_map ~f:(P.NodeHash.find_opt index) |> pairs ) ;
    let emitted = Array.create ~len:(Array.length nodes) false in
    let order = ref [] in
    let emit i =
      emitted.(i) <- true ;
      order := nodes.(i) :: !order
    in
    Option.iter (P.NodeHash.find_opt index first) ~f:emit ;
    let rec loop () =
      let ready i = (not emitted.(i)) && List.for_all before.(i) ~f:(fun j -> emitted.(j)) in
      match Array.findi nodes ~f:(fun i _ -> ready i) with
      | Some (i, _) ->
          emit i ;
          loop ()
      | None -> (
        (* not expected: the constraints come from one sequence of calls *)
        match Array.findi nodes ~f:(fun i _ -> not emitted.(i)) with
        | Some (i, _) ->
            emit i ;
            loop ()
        | None ->
            () )
    in
    loop () ;
    List.rev !order


  let of_sil_with_formal_names decls tenv pdesc =
    let lang = TextualDecls.lang decls in
    let module P = SilProcdesc in
    let ret_typ = SilProcdesc.get_ret_type pdesc in
    let procdecl = procdecl_of_procdesc pdesc in
    let procdecl =
      (* the variables a C++ lambda's [operator()] captures, which its body reads *)
      match cpp_captured lang (P.get_captured pdesc) with
      | [] ->
          procdecl
      | captured ->
          { procdecl with
            attributes=
              procdecl.attributes
              @ List.map captured ~f:(captured_attribute ~described:(P.get_proc_name pdesc)) }
    in
    let procdecl =
      let procdecl =
        with_annotations lang (P.get_attributes pdesc) procdecl
        |> with_formal_flags lang (P.get_attributes pdesc)
      in
      let procdecl =
        if (P.get_attributes pdesc).ProcAttributes.is_no_return then
          ProcDeclBridge.with_noreturn procdecl
        else procdecl
      in
      if (P.get_attributes pdesc).ProcAttributes.has_added_return_param then
        ProcDeclBridge.with_added_return_param procdecl
      else procdecl
    in
    (* the procedure's location is printed on its [define] line, the exit node's after its closing
       brace *)
    let procdecl =
      let ({name} as qualified_name : QualifiedProcName.t) = procdecl.qualified_name in
      let name = {name with loc= P.get_loc pdesc |> LocationBridge.of_sil} in
      {procdecl with qualified_name= {qualified_name with name}}
    in
    let renamed = SilProcdesc.NodeHash.create 32 in
    (* in the order the nodes are printed, so that the first assignment printed keeps its ident *)
    let nodes_instrs = SingleAssignment.rename (List.rev (P.get_nodes pdesc)) in
    let unassigned = unassigned_idents nodes_instrs in
    zero_unassigned_void_stores ~unassigned nodes_instrs
    |> List.iter ~f:(fun (node, instrs) -> SilProcdesc.NodeHash.replace renamed node instrs) ;
    let instrs node =
      match SilProcdesc.NodeHash.find_opt renamed node with
      | Some instrs ->
          instrs
      | None ->
          SilProcdesc.Node.get_instrs node |> Instrs.get_underlying_not_reversed
    in
    let exit_node = P.get_exit_node pdesc in
    let is_exit n = P.Node.equal n exit_node in
    let is_exit_or_sink n =
      is_exit n
      || P.Node.equal_nodekind (P.Node.get_kind n) P.Node.Exit_node
      || P.Node.equal_nodekind (P.Node.get_kind n) P.Node.exn_sink_kind
    in
    (* TextualSil gives every procedure a fresh start node that flows into the first Textual block.
       So the SIL start node is not printed when it is the usual empty node with one successor:
       that successor is the first block, and the procedure reads back with the same nodes *)
    let sil_start = P.get_start_node pdesc in
    let first_node =
      match P.Node.get_succs sil_start with
      | [succ]
        when Instrs.is_empty (P.Node.get_instrs sil_start)
             && List.is_empty (P.Node.get_preds sil_start)
             && not (is_exit_or_sink succ) ->
          succ
      | _ ->
          sil_start
    in
    let is_omitted n =
      is_exit_or_sink n || ((not (P.Node.equal first_node sil_start)) && P.Node.equal n sil_start)
    in
    let node_of_sil =
      NodeBridge.of_sil decls tenv ~unassigned ~instrs ~is_exit ~is_omitted
        ~ret_is_void:(SilTyp.is_void ret_typ) label_of_node
    in
    let start_node = node_of_sil first_node in
    let nodes =
      List.filter (P.get_nodes pdesc) ~f:(fun n -> not (is_omitted n))
      |> List.rev
      |> order_by_predecessors pdesc ~first:first_node
      |> List.map ~f:node_of_sil
    in
    let nodes =
      match nodes with
      | head :: _ when Node.equal head start_node ->
          nodes
      | _ ->
          let without_start = List.filter nodes ~f:(fun n -> not (Node.equal n start_node)) in
          start_node :: without_start
    in
    let start = start_node.label in
    let params =
      List.map (P.get_pvar_formals pdesc) ~f:(fun (pvar, _) -> VarNameBridge.of_pvar lang pvar)
    in
    let locals_type = compute_locals_type nodes in
    let locals =
      P.get_locals pdesc
      |> List.map ~f:(fun ({name; typ} as var_data : ProcAttributes.var_data) ->
          let var = VarNameBridge.of_name lang name in
          let typ =
            if SilTyp.is_void typ then
              VarName.Map.find_opt var locals_type
              |> Option.value
                   ~default:
                     ( match[@warning "-fragile-match"] lang with
                     | Lang.Java ->
                         Typ.(mk_ptr (Struct TypeNameBridge.java_lang_object))
                     | _ ->
                         Typ.Void )
            else TypBridge.of_sil typ
          in
          ( var
          , {Typ.typ; attributes= local_flags var_data @ TypBridge.quals_attributes var_data.typ} ) )
    in
    let exit_loc = P.Node.get_loc (P.get_exit_node pdesc) |> LocationBridge.of_sil in
    let fresh_ident = None in
    {procdecl; nodes; fresh_ident; start; params; locals; exit_loc}


  (* the variables the C++ lambdas built by [pdesc] capture, other than its formals: an
     init-capture [[b = a + 1]] is a variable of the procedure that is none of its locals *)
  let closure_captured lang pdesc =
    let formals = List.map (SilProcdesc.get_pvar_formals pdesc) ~f:(fun (pvar, _) -> pvar) in
    let rec of_exp acc (e : SilExp.t) =
      match e with
      | Closure {captured_vars} ->
          List.fold captured_vars ~init:acc ~f:(fun acc (e, captured) -> of_exp (captured :: acc) e)
      | UnOp (_, e, _) | Exn e | Cast (_, e) | Lfield ({exp= e}, _, _) ->
          of_exp acc e
      | BinOp (_, e1, e2) | Lindex (e1, e2) ->
          of_exp (of_exp acc e1) e2
      | Var _ | Const _ | Lvar _ | Sizeof _ ->
          acc
    in
    SilProcdesc.fold_instrs pdesc ~init:[] ~f:(fun acc _ (instr : Sil.instr) ->
        match instr with
        | Store {e2} ->
            of_exp acc e2
        | Call (_, _, args, _, _) ->
            List.fold args ~init:acc ~f:(fun acc (e, _) -> of_exp acc e)
        | Load _ | Prune _ | Metadata _ ->
            acc )
    |> cpp_captured lang
    |> List.filter ~f:(fun {CapturedVar.pvar} -> not (List.mem formals pvar ~equal:SilPvar.equal))


  (* the variables of other procedures that [pdesc] names without declaring them: a C++ lambda's
     body reads a constexpr local of its enclosing function without capturing it, and clang names it
     as a variable of the lambda's [operator()] that is none of its locals *)
  let undeclared_clang_locals lang pdesc =
    if Lang.is_c lang then
      let formals = List.map (SilProcdesc.get_pvar_formals pdesc) ~f:(fun (pvar, _) -> pvar) in
      SilProcdesc.fold_instrs pdesc ~init:[] ~f:(fun acc _ instr ->
          List.fold (Sil.exps_of_instr instr) ~init:acc ~f:(fun acc e ->
              Sequence.fold (SilExp.program_vars e) ~init:acc ~f:(fun acc pvar ->
                  let name = SilPvar.get_name pvar in
                  if
                    SilPvar.is_global pvar
                    || List.mem formals pvar ~equal:SilPvar.equal
                    || String.equal (Mangled.to_string name) (Mangled.to_string_full name)
                  then acc
                  else name :: acc ) ) )
    else []


  let of_sil decls tenv pdesc =
    let lang = TextualDecls.lang decls in
    VarNameBridge.with_formals
      (List.map (SilProcdesc.get_pvar_formals pdesc) ~f:fst)
      ~locals:
        ( List.map
            (cpp_captured lang (SilProcdesc.get_captured pdesc) @ closure_captured lang pdesc)
            ~f:(fun {CapturedVar.pvar} -> SilPvar.get_name pvar)
        @ undeclared_clang_locals lang pdesc
        @ List.filter_map (SilProcdesc.get_locals pdesc) ~f:(fun {ProcAttributes.name} ->
            Option.some_if
              (not (String.equal (Mangled.to_string name) (Mangled.to_string_full name)))
              name ) )
      ~f:(fun () ->
        LocationBridge.with_procedure_file (SilProcdesc.get_loc pdesc).BaseLocation.file
          ~f:(fun () -> of_sil_with_formal_names decls tenv pdesc ) )
end

(* The order a module declares its procedures in: by class, and within a class first the members
   its tenv entry lists, in that order ([index_of], the order clang lists them), then the others
   (template members a call instantiates, which clang does not list) by name. This is a total order,
   so the declarations come out the same whatever order they were collected in. *)
let compare_declarations ~index_of (a : ProcDecl.t) (b : ProcDecl.t) =
  let by_name () = QualifiedProcName.compare a.qualified_name b.qualified_name in
  match
    QualifiedProcName.compare_enclosing_class a.qualified_name.enclosing_class
      b.qualified_name.enclosing_class
  with
  | 0 -> (
    match (index_of a, index_of b) with
    | Some i, Some j ->
        let c = Int.compare i j in
        if c <> 0 then c else by_name ()
    | Some _, None ->
        -1
    | None, Some _ ->
        1
    | None, None ->
        by_name () )
  | c ->
      c


module ModuleBridge = struct
  open Module

  (* [.source_file]: the file the module was printed from, so that reading it back gives the
     native locations and translation unit *)
  let source_file_attr file =
    { Attr.name= "source_file"
    ; values= [SilSourceFile.to_string file]
    ; params= []
    ; loc= Location.Unknown }


  let rec c_struct_names_of (typ : SilTyp.t) =
    match typ.desc with
    | Tstruct name ->
        [name]
    | Tptr (t, _) | Tarray {elt= t} ->
        c_struct_names_of t
    | Tint _ | Tfloat _ | Tvoid | Tfun _ | TVar _ ->
        []


  (* declare the C/C++ struct [sil_tname] from the type environment unless the module already
     does; [Some sil_struct] when the module declares it *)
  let declare_c_struct env tenv sil_tname =
    match Tenv.lookup tenv sil_tname with
    | Some sil_struct when not sil_struct.SilStruct.dummy -> (
      match TypeNameBridge.of_sil sil_tname with
      | tname when Option.is_some (TextualDecls.get_struct env tname) ->
          Some sil_struct
      | tname ->
          TextualDecls.declare_struct env
            (StructBridge.of_sil ~lang:C ~sil_name:sil_tname tname sil_struct) ;
          Some sil_struct
      | exception Unsupported msg ->
          L.debug Capture Medium "Textual conversion: type %a is omitted (%s)@\n" SilTyp.Name.pp
            sil_tname msg ;
          None )
    | _ ->
        None


  (* the C/C++ structs a procedure names only by type (a local [std::vector<int> v] whose fields
     are never accessed): the native type environment has them, and the analyses look them up,
     recording the file each is declared in *)
  let declare_c_structs_named_by_type env tenv cfg =
    let declare_typ typ =
      List.iter (c_struct_names_of typ) ~f:(fun sil_tname ->
          ignore (declare_c_struct env tenv sil_tname) )
    in
    Cfg.iter_sorted cfg ~f:(fun pdesc ->
        declare_typ (SilProcdesc.get_ret_type pdesc) ;
        List.iter (SilProcdesc.get_formals pdesc) ~f:(fun (_, typ, _) -> declare_typ typ) ;
        List.iter (SilProcdesc.get_locals pdesc) ~f:(fun {ProcAttributes.typ} -> declare_typ typ) )


  (* the C/C++ structs that the fields of the declared structs have as types, and theirs: the
     analyses type a path through them (Inferbo types [this->_M_t._M_t] by the field [_M_t] of the
     type of [this->_M_t]), and the reader gives a struct the module does not declare no fields. A
     derived class that adds no field of its own, e.g. [std::__uniq_ptr_data] under
     [std::unique_ptr::_M_t], is otherwise declared by none of the rules above: its fields are
     accessed as its base's. [visited] holds the structs whose fields are done. *)
  let declare_c_field_types env tenv visited =
    let rec visit sil_tname =
      if not (SilTyp.Name.Hash.mem visited sil_tname) then
        Option.iter (declare_c_struct env tenv sil_tname) ~f:(fun (sil_struct : SilStruct.t) ->
            SilTyp.Name.Hash.add visited sil_tname () ;
            List.iter sil_struct.fields ~f:(fun ({typ} : SilStruct.field) ->
                List.iter (c_struct_names_of typ) ~f:visit ) )
    in
    let sil_name_of tname =
      match TypeName.Hashtbl.find_opt TypeNameBridge.kinded_names tname with
      | Some sil_tname ->
          sil_tname
      | None ->
          ExpBridge.typename_to_sil C tname
    in
    TextualDecls.fold_structs env ~init:[] ~f:(fun acc tname _ -> sil_name_of tname :: acc)
    |> List.rev |> List.iter ~f:visit


  (* A Java class is declared where one of its fields is accessed, but the analyses also read the
     supertypes of the classes a module only names (instanceof, the collection and resource models)
     and their methods (dynamic dispatch), and the annotations of a class named only by type
     ([final], which Pulse reads, [ThreadConfined], ...). Declare every class the module names, by
     a procedure, an allocation, a type in a procedure or a signature, or the type of a field it
     declares, and their supertypes, without fields: the accesses declare those, and a Java struct
     lists the fields it inherits, so a field that hides an inherited one would be declared
     twice. *)
  let declare_java_classes env tenv cfg =
    let visited = SilTyp.Name.Hash.create 64 in
    let rec declare sil_tname =
      if not (SilTyp.Name.Hash.mem visited sil_tname) then (
        SilTyp.Name.Hash.add visited sil_tname () ;
        match Tenv.lookup tenv sil_tname with
        | Some sil_struct when not sil_struct.SilStruct.dummy ->
            ( match TypeNameBridge.of_sil sil_tname with
            | tname when Option.is_none (TextualDecls.get_struct env tname) ->
                { (StructBridge.of_sil ~lang:Java ~sil_name:sil_tname tname sil_struct) with
                  fields= [] }
                |> TextualDecls.declare_struct env
            | _ ->
                ()
            | exception Unsupported _ ->
                () ) ;
            List.iter sil_struct.SilStruct.supers ~f:declare
        | _ ->
            () )
    in
    let declare_class_of pname = Option.iter (SilProcname.get_class_type_name pname) ~f:declare in
    let rec declare_typ (typ : SilTyp.t) =
      match typ.desc with
      | Tstruct name ->
          declare name
      | Tptr (t, _) | Tarray {elt= t} ->
          declare_typ t
      | Tint _ | Tfloat _ | Tvoid | Tfun _ | TVar _ ->
          ()
    in
    let declare_signature_of (pname : SilProcname.t) =
      match pname with
      | Java java_pname ->
          List.iter (SilProcname.Java.get_parameters java_pname) ~f:declare_typ ;
          declare_typ (SilProcname.Java.get_return_typ java_pname)
      | Block _ | C _ | CSharp _ | Erlang _ | Hack _ | ObjC_Cpp _ | Python _ | Rust _ | Swift _ ->
          ()
    in
    (* the types of the fields of the classes declared with their fields (where one is accessed) *)
    TextualDecls.fold_structs env ~init:[] ~f:(fun names tname (struct_ : Struct.t) ->
        if List.is_empty struct_.fields then names else tname :: names )
    |> List.iter ~f:(fun tname ->
        match Tenv.lookup tenv (ExpBridge.typename_to_sil Java tname) with
        | Some {SilStruct.fields; statics} ->
            List.iter (fields @ statics) ~f:(fun (field : SilStruct.field) -> declare_typ field.typ)
        | None ->
            () ) ;
    Cfg.iter_sorted cfg ~f:(fun pdesc ->
        declare_class_of (SilProcdesc.get_proc_name pdesc) ;
        declare_signature_of (SilProcdesc.get_proc_name pdesc) ;
        List.iter (SilProcdesc.get_locals pdesc) ~f:(fun {ProcAttributes.typ} -> declare_typ typ) ;
        SilProcdesc.iter_instrs
          (fun _ (instr : Sil.instr) ->
            (* every instruction is named; the operands are only looked at for one shape *)
            match[@warning "-fragile-match"] instr with
            | Call ((_, ret_typ), Const (Cfun callee), args, _, _) ->
                declare_class_of callee ;
                declare_signature_of callee ;
                declare_typ ret_typ ;
                (* the class allocated, tested or cast to, and the types of the arguments *)
                List.iter args ~f:(fun (arg, typ) ->
                    declare_typ typ ;
                    match (arg : SilExp.t) with
                    | Sizeof {typ} ->
                        declare_typ typ
                    | Var _
                    | UnOp _
                    | BinOp _
                    | Exn _
                    | Closure _
                    | Const _
                    | Cast _
                    | Lvar _
                    | Lfield _
                    | Lindex _ ->
                        () )
            | Load {typ} | Store {typ} ->
                declare_typ typ
            | Call _ | Prune _ | Metadata _ ->
                (* a call to anything but a function name declares nothing more *)
                () )
          pdesc )


  (* the C functions without a definition in [cfg] whose calls pass different numbers of
     arguments, such as the SIL builtins [__infer_skip], [__builtin_cxx_co_return] or
     [__placement_new] *)
  let callees_of_several_arities cfg =
    let arities = SilProcname.Hash.create 16 in
    Cfg.iter_sorted cfg ~f:(fun pdesc ->
        SilProcdesc.iter_instrs
          (fun _ (instr : Sil.instr) ->
            (* every instruction is named; the operands are only looked at for one shape *)
            match[@warning "-fragile-match"] instr with
            | Call (_, Const (Cfun (C _ as callee)), args, _, _) ->
                let arity = List.length args in
                let seen = SilProcname.Hash.find_opt arities callee |> Option.value ~default:[] in
                if not (List.mem seen arity ~equal:Int.equal) then
                  SilProcname.Hash.replace arities callee (arity :: seen)
            | Call _ | Load _ | Store _ | Prune _ | Metadata _ ->
                (* only calls to C functions by name are counted *)
                () )
          pdesc ) ;
    SilProcname.Hash.fold
      (fun callee seen callees ->
        let is_defined =
          SilProcname.Hash.find_opt cfg callee |> Option.exists ~f:SilProcdesc.is_defined
        in
        if List.length seen > 1 && not is_defined then callee :: callees else callees )
      arities []


  (* the procedures [cfg] calls by name; another procedure it names, such as a function whose
     address is taken or tested, is only named by a constant *)
  let callees_by_name cfg =
    Cfg.fold_sorted cfg ~init:SilProcname.Set.empty ~f:(fun callees pdesc ->
        SilProcdesc.fold_instrs pdesc ~init:callees ~f:(fun callees _ (instr : Sil.instr) ->
            (* every instruction is named; the operands are only looked at for one shape *)
            match[@warning "-fragile-match"] instr with
            | Call (_, Const (Cfun callee), _, _, _) ->
                SilProcname.Set.add callee callees
            | Call _ | Load _ | Store _ | Prune _ | Metadata _ ->
                callees ) )


  (* [typ] and [typ'] are the same type but for their qualifiers or pointer kinds, at some depth *)
  let differ_only_in_qualifiers_or_kinds (typ : SilTyp.t) (typ' : SilTyp.t) =
    let rec unqualified ({desc} : SilTyp.t) : SilTyp.t =
      let desc : SilTyp.desc =
        match desc with
        | Tptr (pointee, _) ->
            Tptr (unqualified pointee, Pk_pointer)
        | Tarray ({elt} as array) ->
            Tarray {array with elt= unqualified elt}
        | Tfun _ ->
            (* the prototype too: a builtin's declaration takes a function type without one *)
            Tfun None
        | (Tint _ | Tfloat _ | Tvoid | Tstruct _ | TVar _) as desc ->
            desc
      in
      SilTyp.mk desc
    in
    (not (SilTyp.equal typ typ')) && SilTyp.equal (unqualified typ) (unqualified typ')


  (* the reader gives an argument of a call the type of its formal, or its own type for a C callee
     with unknown formals (TextualSil.call_arg_types). An argument whose native type differs is
     written with it: a callee with unknown formals for any difference, such as the [void*] that C
     converts [__placement_new]'s storage to; a callee with formals where only the qualifiers or
     the pointer kinds differ, as when a copy constructor's [const T&] formal is given a non-const
     actual, which Pulse would read as a copy from const, or a [T&&] cast. Every other written
     C type is dropped. A Java argument is written with any native type that differs: the Java
     frontend types an argument by its own expression, so a [char] formal is given an [int]
     constant (the JVM has no smaller constants), which the models of [String.replace(char,char)]
     match on. *)
  let written_arg_types env (pdesc : ProcDesc.t) =
    let read_back = lazy (TextualSil.call_arg_types env pdesc) in
    let lang = TextualDecls.lang env in
    let has_unknown_formals proc nb_args =
      match TextualDecls.get_procdecl env (Exp.call_sig proc nb_args lang) nb_args with
      | Some (_, _, {formals_types= None}) ->
          true
      | Some _ | None ->
          false
    in
    let written_types (exp : Exp.t) =
      match[@warning "-fragile-match"] exp with
      | Call ({proc; args; arg_types= _ :: _ as arg_types} as call) ->
          let arg_types =
            match Lazy.force read_back exp with
            | Some read_types when Int.equal (List.length read_types) (List.length arg_types) ->
                let differs =
                  if Lang.equal lang Java || has_unknown_formals proc (List.length args) then
                    fun native read -> not (SilTyp.equal native read)
                  else differ_only_in_qualifiers_or_kinds
                in
                List.mapi (List.zip_exn arg_types read_types) ~f:(fun index (typ, read) ->
                    (* a virtual call's receiver is written without a type *)
                    if Int.equal index 0 && Exp.equal_call_kind call.kind Virtual then None
                    else
                      Option.filter typ ~f:(fun typ ->
                          differs (TextualSil.typ_to_sil lang typ) read ) )
            | Some _ | None ->
                []
          in
          let arg_types = if List.for_all arg_types ~f:Option.is_none then [] else arg_types in
          Exp.Call {call with arg_types}
      | _ ->
          exp
    in
    let nodes =
      List.map pdesc.nodes ~f:(fun (node : Node.t) ->
          let instrs =
            List.map node.instrs ~f:(fun (instr : Instr.t) ->
                match[@warning "-fragile-match"] instr with
                | Let ({exp= Call _ as exp} as let_) ->
                    Instr.Let {let_ with exp= written_types exp}
                | _ ->
                    instr )
          in
          {node with instrs} )
    in
    {pdesc with nodes}


  let of_sil ?sil_source_file ?(load_attributes = fun _ -> None) ~sourcefile ~lang tenv cfg =
    LocationBridge.macro_files := [] ;
    TypeName.Hashtbl.clear TypeNameBridge.kinded_names ;
    let bodiless = List.rev !bodiless_members in
    bodiless_members := [] ;
    let bodiless_objc = List.rev !bodiless_objc_methods in
    bodiless_objc_methods := [] ;
    let env = TextualDecls.init sourcefile lang in
    let origin =
      match sil_source_file with
      | Some file ->
          Some file
      | None ->
          Cfg.fold_sorted cfg ~init:None ~f:(fun acc pdesc ->
              match acc with
              | Some _ ->
                  acc
              | None ->
                  Some (SilProcdesc.get_attributes pdesc).ProcAttributes.translation_unit )
    in
    (* a procedure whose code is in another file than the module's (inline or template code from
       a header) names its own file *)
    let with_own_file pdesc (textual_pdesc : ProcDesc.t) =
      let file = (SilProcdesc.get_loc pdesc).BaseLocation.file in
      match origin with
      | Some origin when not (SilSourceFile.equal file origin) ->
          let procdecl = textual_pdesc.procdecl in
          { textual_pdesc with
            procdecl= {procdecl with attributes= source_file_attr file :: procdecl.attributes} }
      | _ ->
          textual_pdesc
    in
    let declaration_of pdesc =
      let pname = SilProcdesc.get_proc_name pdesc in
      match procdecl_of_procdesc pdesc with
      | procdecl ->
          let attrs = SilProcdesc.get_attributes pdesc in
          Some
            ( with_annotations lang attrs procdecl
            |> with_formal_flags lang attrs |> with_formal_names lang attrs )
      | exception Unsupported msg ->
          L.debug Capture Medium "Textual conversion: %a is omitted (%s)@\n" SilProcname.pp pname
            msg ;
          None
    in
    (* a procedure without a body (an external callee) is a declaration, not an empty [define]:
       read back, it stays undefined, as in the native capture. The declaration a call site makes
       from its arguments is kept when there is one, since the procdesc of an implicitly declared
       function has no formals. *)
    let undefined = ref [] in
    let decls =
      Cfg.fold_sorted cfg ~init:[] ~f:(fun decls pdesc ->
          if not (SilProcdesc.is_defined pdesc) then (
            undefined := pdesc :: !undefined ;
            decls )
          else
            match ProcDescBridge.of_sil env tenv pdesc with
            | textual_pdesc ->
                Proc (with_own_file pdesc textual_pdesc) :: decls
            | exception Unsupported msg ->
                (* keep the procedure visible to callers as a declaration *)
                L.debug Capture Medium "Textual conversion: %a is printed as a declaration (%s)@\n"
                  SilProcname.pp (SilProcdesc.get_proc_name pdesc) msg ;
                Option.iter (declaration_of pdesc) ~f:(fun procdecl ->
                    TextualDecls.declare_proc env (Decl procdecl) ) ;
                decls )
    in
    let name_of (procdecl : ProcDecl.t) =
      Format.asprintf "%a" QualifiedProcName.pp procdecl.qualified_name
    in
    (* see its call below *)
    let declare_java_overridden_members ~load_attributes =
      let known =
        TextualDecls.fold_procdecls env
          ~init:
            (List.fold decls ~init:IString.Map.empty ~f:(fun known decl ->
                 match decl with
                 | Proc (pdesc : ProcDesc.t) ->
                     IString.Map.add (name_of pdesc.procdecl) `Member known
                 | Global _ | Struct _ | Procdecl _ ->
                     known ) )
          ~f:(fun known procdecl ->
            if IString.Map.mem (name_of procdecl) known then known
            else IString.Map.add (name_of procdecl) (`Declared procdecl) known )
        |> ref
      in
      let as_member (procdecl : ProcDecl.t) =
        known := IString.Map.add (name_of procdecl) `Member !known ;
        TextualDecls.declare_proc env
          (Decl {procdecl with attributes= Attr.mk_member :: procdecl.attributes})
      in
      (* the attributes of a method: its procdesc in the module (an abstract method has one), the
         stored ones, or those its name gives *)
      let attributes_of (pname : SilProcname.t) =
        match SilProcname.Hash.find_opt cfg pname with
        | Some pdesc ->
            SilProcdesc.get_attributes pdesc
        | None -> (
          match load_attributes pname with
          | Some attrs ->
              attrs
          | None ->
              let ret_type =
                match pname with
                | Java j ->
                    SilProcname.Java.get_return_typ j
                | Block _
                | C _
                | CSharp _
                | Erlang _
                | Hack _
                | ObjC_Cpp _
                | Python _
                | Rust _
                | Swift _ ->
                    SilTyp.mk SilTyp.Tvoid
              in
              let file = Option.value sil_source_file ~default:(SilSourceFile.invalid __FILE__) in
              {(ProcAttributes.default file pname) with ret_type} )
      in
      let scratch = Cfg.create () in
      let declare_member pname =
        if not (SilProcname.Hash.mem scratch pname) then
          let pdesc = Cfg.create_proc_desc scratch (attributes_of pname) in
          Option.iter (declaration_of pdesc) ~f:(fun (procdecl : ProcDecl.t) ->
              match IString.Map.find_opt (name_of procdecl) !known with
              | Some `Member ->
                  ()
              | Some (`Declared declared) ->
                  as_member declared
              | None ->
                  as_member procdecl )
      in
      let same_signature (a : SilProcname.Java.t) (b : SilProcname.Java.t) =
        String.equal (SilProcname.Java.get_method a) (SilProcname.Java.get_method b)
        && List.equal SilTyp.equal
             (SilProcname.Java.get_parameters a)
             (SilProcname.Java.get_parameters b)
      in
      let rec supertypes visited name =
        match Tenv.lookup tenv name with
        | Some {SilStruct.supers} ->
            List.fold supers ~init:visited ~f:(fun visited super ->
                if List.mem visited super ~equal:SilTyp.Name.equal then visited
                else supertypes (super :: visited) super )
        | None ->
            visited
      in
      let methods_of name ~f =
        match Tenv.lookup tenv name with
        | Some {SilStruct.methods} ->
            List.iter methods ~f:(fun meth ->
                match SilStruct.name_of_tenv_method meth with
                | Java m as pname ->
                    f m pname
                | Block _
                | C _
                | CSharp _
                | Erlang _
                | Hack _
                | ObjC_Cpp _
                | Python _
                | Rust _
                | Swift _ ->
                    () )
        | None ->
            ()
      in
      (* the methods of the supertypes that the module's defined methods override *)
      let members = ref [] in
      Cfg.iter_sorted cfg ~f:(fun pdesc ->
          match SilProcdesc.get_proc_name pdesc with
          | Java jpname
            when SilProcdesc.is_defined pdesc
                 && not
                      ( SilProcname.Java.is_constructor jpname
                      || SilProcname.Java.is_class_initializer jpname ) ->
              let cls = SilProcname.Java.get_class_type_name jpname in
              List.iter (supertypes [cls] cls) ~f:(fun super ->
                  if not (SilTyp.Name.equal super cls) then
                    methods_of super ~f:(fun m pname ->
                        if same_signature jpname m then (
                          members := m :: !members ;
                          declare_member pname ) ) )
          | Java _
          | Block _
          | C _
          | CSharp _
          | Erlang _
          | Hack _
          | ObjC_Cpp _
          | Python _
          | Rust _
          | Swift _ ->
              () ) ;
      (* the methods of the classes the module declares that have a member's signature *)
      let members = !members in
      let declared_structs =
        TextualDecls.fold_structs env ~init:[] ~f:(fun acc tname _ -> tname :: acc)
      in
      if not (List.is_empty members) then
        List.iter declared_structs ~f:(fun tname ->
            methods_of (ExpBridge.typename_to_sil Java tname) ~f:(fun m pname ->
                if List.exists members ~f:(fun member -> same_signature member m) then
                  declare_member pname ) ) ;
      (* a callee the module declares by the class that has the method: the class lists it, as
         natively. Method resolution does not look into an interface, so a method its class does
         not list is resolved to no method at all, for instance [ServerSocket.close], which only
         the interface [Closeable] would list otherwise *)
      List.iter declared_structs ~f:(fun tname ->
          methods_of (ExpBridge.typename_to_sil Java tname) ~f:(fun _ pname ->
              match ProcDeclBridge.of_sil pname (SilTyp.mk SilTyp.Tvoid) [] with
              | procdecl -> (
                match IString.Map.find_opt (name_of procdecl) !known with
                | Some (`Declared declared) ->
                    as_member declared
                | Some `Member | None ->
                    () )
              | exception Unsupported _ ->
                  () ) )
    in
    (* a call site declares its callee with the types of its arguments: a callee called with
       several numbers of arguments is declared with unknown formals instead, which accept every
       call, as are C++ [new] and [delete] *)
    ( if Lang.is_c lang then
        let several =
          callees_of_several_arities cfg
          |> List.filter_map ~f:(fun callee ->
              match ProcDeclBridge.of_sil callee (SilTyp.mk SilTyp.Tvoid) [] with
              | procdecl ->
                  Some (name_of procdecl)
              | exception Unsupported _ ->
                  None )
          |> IString.Set.of_list
        in
        TextualDecls.fold_procdecls env ~init:[] ~f:(fun decls (procdecl : ProcDecl.t) ->
            if
              IString.Set.mem (name_of procdecl) several
              && Option.is_some procdecl.formals_types
              && not (ProcDecl.is_c_variadic procdecl)
            then {procdecl with formals_types= None} :: decls
            else decls )
        |> List.iter ~f:(fun procdecl -> TextualDecls.declare_proc env (Decl procdecl)) ) ;
    let call_site_decls =
      TextualDecls.fold_procdecls env ~init:IString.Map.empty ~f:(fun decls procdecl ->
          IString.Map.add (name_of procdecl) procdecl decls )
    in
    (* a procedure defined in the module and called in it: the declaration its call site made
       takes the [const] of its own formals and the class of its own receiver, as the definition
       has them *)
    Cfg.iter_sorted cfg ~f:(fun pdesc ->
        if SilProcdesc.is_defined pdesc then
          match procdecl_of_procdesc pdesc with
          | own -> (
            match IString.Map.find_opt (name_of own) call_site_decls with
            | Some call_site_decl ->
                let pname = SilProcdesc.get_proc_name pdesc in
                TextualDecls.declare_proc env
                  (Decl (with_own_const own (with_own_receiver_class tenv pname own call_site_decl)))
            | None ->
                () )
          | exception Unsupported _ ->
              () ) ;
    (* a variadic procedure's own declaration accepts every call, and replaces the declaration of
       its first call site; a procedure that is never called by name, only named by a constant
       (a weak function tested before its call, a callback), has its own declaration too *)
    let called = callees_by_name cfg in
    List.iter (List.rev !undefined) ~f:(fun pdesc ->
        Option.iter (declaration_of pdesc) ~f:(fun procdecl ->
            match IString.Map.find_opt (name_of procdecl) call_site_decls with
            | _ when not (SilProcname.Set.mem (SilProcdesc.get_proc_name pdesc) called) ->
                TextualDecls.declare_proc env (Decl procdecl)
            | None ->
                TextualDecls.declare_proc env (Decl procdecl)
            | Some _ when ProcDecl.is_c_variadic procdecl ->
                TextualDecls.declare_proc env (Decl procdecl)
            | Some call_site_decl ->
                (* the call site's declaration is kept, with the annotations and the facts of the
                   procedure and the pointer kinds of its formals; an Objective-C receiver that
                   points to a subclass of its own class takes that class; a formal that is the
                   call site's type up to [const] and the pointer kind takes the procedure's own,
                   with its [const] and the qualifiers of the formal itself, as does the result *)
                let call_site_decl =
                  with_own_const procdecl
                    (with_own_receiver_class tenv (SilProcdesc.get_proc_name pdesc) procdecl
                       call_site_decl )
                  |> with_own_quals procdecl
                in
                let attrs = SilProcdesc.get_attributes pdesc in
                let facts = proc_facts attrs in
                if
                  Lang.is_c lang || has_annotations attrs || has_formal_flags attrs
                  || not (List.is_empty facts)
                then
                  let call_site_decl =
                    { call_site_decl with
                      attributes=
                        call_site_decl.attributes
                        @ List.filter facts ~f:(fun fact ->
                            not
                              (List.exists call_site_decl.attributes ~f:(fun attr ->
                                   String.equal attr.Attr.name fact.Attr.name ) ) ) }
                  in
                  TextualDecls.declare_proc env
                    (Decl
                       ( with_formal_kinds lang attrs call_site_decl
                       |> with_annotations lang attrs |> with_formal_flags lang attrs
                       |> with_formal_names lang attrs ) ) ) ) ;
    (* A SIL variable has no type: a C global is declared with the type its procedures give it. The
       clang frontend records the declared type of a global array or struct in the [globals] of each
       procedure that names it (TextualSil rebuilds them from it), and a global is declared, loaded
       and stored with its own type. A global given two types, or none, is declared [void]. *)
    if Lang.is_c lang then (
      let typs = VarName.Hashtbl.create 16 in
      let record pvar typ =
        if SilPvar.is_global pvar then
          let name = VarNameBridge.of_pvar lang pvar in
          let typ =
            match TypBridge.of_sil typ with typ -> Some typ | exception Unsupported _ -> None
          in
          match (VarName.Hashtbl.find_opt typs name, typ) with
          | None, _ ->
              VarName.Hashtbl.replace typs name typ
          | Some (Some typ'), Some typ when Typ.equal typ typ' ->
              ()
          | Some _, _ ->
              VarName.Hashtbl.replace typs name None
      in
      Cfg.fold_sorted cfg ~init:() ~f:(fun () pdesc ->
          List.iter (SilProcdesc.get_globals pdesc) ~f:(fun (pvar, typ) -> record pvar typ) ;
          SilProcdesc.iter_instrs
            (fun _ (instr : Sil.instr) ->
              (* every instruction is named; the operands are only looked at for one shape *)
              match[@warning "-fragile-match"] instr with
              | Load {e= Lvar pvar; typ}
              | Store {e1= Lvar pvar; typ}
              | Metadata (VariableLifetimeBegins {pvar; typ}) ->
                  record pvar typ
              | Load _ | Store _ | Prune _ | Call _ | Metadata _ ->
                  (* only a global named directly is recorded *)
                  () )
            pdesc ) ;
      VarName.Hashtbl.iter
        (fun name typ ->
          match[@warning "-fragile-match"] (typ, TextualDecls.get_global env name) with
          | Some typ, Some ({typ= Void} as global) ->
              TextualDecls.declare_global env {global with typ}
          | _ ->
              () )
        typs ) ;
    if Lang.equal lang Java then declare_java_classes env tenv cfg ;
    (* A Java declaration is a method of its class only when it says so ([.member]): a call site
       names its callee by the class of the receiver, which need not have the method. The analyses
       look a method's overridden methods up in its supertypes (the annotations of an abstract or
       interface method, an Android lifecycle callback, a [@UiThread] interface), so the supertype
       methods a defined method overrides are declared as members, from their attributes. A class
       the module declares lists its own method of a member's signature too, as natively: a call
       on that class would otherwise resolve to the supertype's member. It also lists the
       declared callees that are its methods. *)
    if Lang.equal lang Java then declare_java_overridden_members ~load_attributes ;
    if Lang.is_c lang then declare_c_structs_named_by_type env tenv cfg ;
    (* Enumerate all structs from the Tenv that haven't been declared yet
       (some structs are only referenced by type but never accessed via Lfield).
       Skip dummy structs and structs not defined in the current source file. *)
    if Lang.is_c lang && Option.is_some sil_source_file then
      Tenv.fold tenv ~init:() ~f:(fun sil_tname sil_struct () ->
          if
            (not sil_struct.SilStruct.dummy)
            && Option.equal SilSourceFile.equal sil_source_file sil_struct.SilStruct.source_file
          then
            match TypeNameBridge.of_sil sil_tname with
            | tname ->
                if Option.is_none (TextualDecls.get_struct env tname) then
                  StructBridge.of_sil ~lang ~sil_name:sil_tname tname sil_struct
                  |> TextualDecls.declare_struct env
            | exception Unsupported msg ->
                L.debug Capture Medium "Textual conversion: type %a is omitted (%s)@\n"
                  SilTyp.Name.pp sil_tname msg ) ;
    (* every Objective-C class and protocol and every C++ specialization without arguments the module
       names is declared, with what it is: a Textual type name does not tell them from a C struct. A
       declaration names more of them (its supertypes, the types of its fields). *)
    ( if Lang.is_c lang then
        (* the Objective-C protocols of the type environment, which clang records whether a
           procedure names them or not, and which have no source file *)
        Tenv.fold tenv ~init:() ~f:(fun sil_tname (sil_struct : SilStruct.t) () ->
            if SilTyp.Name.is_objc_protocol sil_tname && not sil_struct.dummy then
              ignore (TypeNameBridge.of_sil sil_tname) ) ;
      let field_types_done = SilTyp.Name.Hash.create 64 in
      let rec declare_kinded_names () =
        declare_c_field_types env tenv field_types_done ;
        let undeclared =
          TypeName.Hashtbl.fold
            (fun tname sil_tname acc ->
              if Option.is_none (TextualDecls.get_struct env tname) then (tname, sil_tname) :: acc
              else acc )
            TypeNameBridge.kinded_names []
          |> List.sort ~compare:(fun (a, _) (b, _) -> TypeName.compare a b)
        in
        if not (List.is_empty undeclared) then (
          List.iter undeclared ~f:(fun (tname, sil_tname) ->
              ExpBridge.declare_struct_from_tenv ~sil_tname lang env tenv tname ) ;
          declare_kinded_names () )
      in
      declare_kinded_names () ) ;
    (* the procedures the module defines or declares so far *)
    let known_names () =
      TextualDecls.fold_procdecls env
        ~init:
          (List.fold decls ~init:IString.Set.empty ~f:(fun known decl ->
               match[@warning "-fragile-match"] decl with
               | Proc (pdesc : ProcDesc.t) ->
                   IString.Set.add (name_of pdesc.procdecl) known
               | _ ->
                   known ) )
        ~f:(fun known procdecl -> IString.Set.add (name_of procdecl) known)
    in
    (* the bodiless destructors and constructors of a class the module declares and its tenv entry
       lists (see [bodiless_members]), unless the module already declares or defines them *)
    ( if Lang.is_c lang && not (List.is_empty bodiless) then
        let known = ref (known_names ()) in
        let is_listed class_name pname =
          match Tenv.lookup tenv class_name with
          | Some {SilStruct.methods} ->
              List.exists methods ~f:(fun meth ->
                  SilProcname.equal (SilStruct.name_of_tenv_method meth) pname )
          | None ->
              false
        in
        let scratch = Cfg.create () in
        List.iter bodiless ~f:(fun (attrs : ProcAttributes.t) ->
            match attrs.proc_name with
            | ObjC_Cpp objc_cpp -> (
                let class_name = SilProcname.ObjC_Cpp.get_class_type_name objc_cpp in
                match TypeNameBridge.of_sil class_name with
                | tname
                  when Option.is_some (TextualDecls.get_struct env tname)
                       && is_listed class_name attrs.proc_name
                       && not (SilProcname.Hash.mem scratch attrs.proc_name) ->
                    let pdesc = Cfg.create_proc_desc scratch attrs in
                    Option.iter (declaration_of pdesc) ~f:(fun procdecl ->
                        if not (IString.Set.mem (name_of procdecl) !known) then (
                          known := IString.Set.add (name_of procdecl) !known ;
                          TextualDecls.declare_proc env (Decl procdecl) ) )
                | _ ->
                    ()
                | exception Unsupported _ ->
                    () )
            | Block _ | C _ | CSharp _ | Erlang _ | Hack _ | Java _ | Python _ | Rust _ | Swift _ ->
                () ) ) ;
    (* clang lists every method of a class in its tenv entry, but records attributes only for those
       it translates or that are called. The analyses find a class's destructor from the class
       (Tenv.find_cpp_destructor: [delete] and std::optional's destructor call it, and a
       std::unique_ptr's is a model), so a class the module declares lists its destructor too: one
       not declared yet has no attributes, and is declared [.stored = "none"]: the reader lists it among
       the class's methods, as every C++ declaration, and gives it no attributes, as natively. A destructor's only formal is [this]. *)
    ( if Lang.is_c lang then
        let known = ref (known_names ()) in
        let scratch = Cfg.create () in
        (* the class names first: Tenv.find_cpp_destructor looks the tenv up, which [Tenv.fold]
           holds *)
        Tenv.fold tenv ~init:[] ~f:(fun class_name _ classes -> class_name :: classes)
        |> List.sort ~compare:SilTyp.Name.compare
        |> List.iter ~f:(fun class_name ->
            match TypeNameBridge.of_sil class_name with
            | tname when Option.is_some (TextualDecls.get_struct env tname) -> (
              match Tenv.find_cpp_destructor tenv class_name with
              | Some destructor when not (SilProcname.Hash.mem scratch destructor) ->
                  let attrs =
                    { (ProcAttributes.default
                         (Option.value sil_source_file ~default:(SilSourceFile.invalid __FILE__))
                         destructor )
                      with
                      formals=
                        [ ( Mangled.from_string "this"
                          , SilTyp.mk_ptr (SilTyp.mk_struct class_name)
                          , Annot.Item.empty ) ] }
                  in
                  let pdesc = Cfg.create_proc_desc scratch attrs in
                  Option.iter (declaration_of pdesc) ~f:(fun (procdecl : ProcDecl.t) ->
                      if not (IString.Set.mem (name_of procdecl) !known) then (
                        known := IString.Set.add (name_of procdecl) !known ;
                        TextualDecls.declare_proc env
                          (Decl
                             {procdecl with attributes= Attr.mk_stored_none :: procdecl.attributes}
                          ) ) )
              | _ ->
                  () )
            | _ ->
                ()
            | exception Unsupported _ ->
                () ) ) ;
    (* an Objective-C method the module calls without a procdesc (a preanalysis call, see
       [bodiless_objc_methods]): its own declaration replaces the call site's, and the frontend
       stored its attributes only *)
    ( if Lang.is_c lang && not (List.is_empty bodiless_objc) then
        let scratch = Cfg.create () in
        List.iter bodiless_objc ~f:(fun (attrs : ProcAttributes.t) ->
            match attrs.proc_name with
            | ObjC_Cpp objc_cpp -> (
              match
                ( ProcDeclBridge.of_sil attrs.proc_name (SilTyp.mk SilTyp.Tvoid) []
                , TypeNameBridge.of_sil objc_cpp.class_name )
              with
              | called, tname
                when IString.Map.mem (name_of called) call_site_decls
                     && (not (SilProcname.Hash.mem cfg attrs.proc_name))
                     && Option.is_some (TextualDecls.get_struct env tname)
                     && not (SilProcname.Hash.mem scratch attrs.proc_name) ->
                  let pdesc = Cfg.create_proc_desc scratch attrs in
                  Option.iter (declaration_of pdesc) ~f:(fun (procdecl : ProcDecl.t) ->
                      TextualDecls.declare_proc env
                        (Decl
                           { procdecl with
                             attributes= procdecl.attributes @ [Attr.mk_stored_attributes] } ) )
              | _ ->
                  ()
              | exception Unsupported _ ->
                  () )
            | Block _ | C _ | CSharp _ | Erlang _ | Hack _ | Java _ | Python _ | Rust _ | Swift _ ->
                () ) ) ;
    let globals =
      TextualDecls.fold_globals env ~init:[] ~f:(fun acc _ pvar -> Global pvar :: acc)
      |> List.sort ~compare:(fun a b ->
          match[@warning "-fragile-match"] (a, b) with
          | Global a, Global b ->
              VarName.compare a.name b.name
          | _ ->
              0 )
    in
    (* the location of a Java class in its source file ([JavaClassInfo.loc], which the scope
       leakage checker reports), written after its declaration. Textual names no file for it and
       the reader gives it the file of the module, so only the module of the class's own file
       writes it. *)
    let with_java_class_location (struct_ : Struct.t) =
      match[@warning "-fragile-match"] (lang : Lang.t) with
      | Java -> (
        match Tenv.lookup tenv (ExpBridge.typename_to_sil Java struct_.name) with
        | Some {SilStruct.class_info= JavaClassInfo {loc= Some loc}}
          when Option.exists origin ~f:(SilSourceFile.equal loc.BaseLocation.file) ->
            {struct_ with loc= LocationBridge.of_sil loc}
        | _ ->
            struct_ )
      | _ ->
          struct_
    in
    let structs =
      TextualDecls.fold_structs env ~init:[] ~f:(fun acc _ struct_ ->
          Struct
            ( StructBridge.without_module_source_file ~module_source_file:origin struct_
            |> with_java_class_location )
          :: acc )
      |> List.sort ~compare:(fun a b ->
          match[@warning "-fragile-match"] (a, b) with
          | Struct a, Struct b ->
              TypeName.compare a.name b.name
          | _ ->
              0 )
    in
    (* the declaration of a procedure known not to return says so, whichever call site or procdesc
       it was made from; a name shared by procedures that do not all agree is left unmarked *)
    let noreturn =
      Cfg.fold_sorted cfg ~init:IString.Map.empty ~f:(fun noreturn pdesc ->
          match
            ProcDeclBridge.of_sil (SilProcdesc.get_proc_name pdesc) (SilTyp.mk SilTyp.Tvoid) []
          with
          | procdecl ->
              let is_no_return = (SilProcdesc.get_attributes pdesc).ProcAttributes.is_no_return in
              IString.Map.update (name_of procdecl)
                (fun previous -> Some (is_no_return && Option.value previous ~default:true))
                noreturn
          | exception Unsupported _ ->
              noreturn )
    in
    (* likewise, a procedure the clang frontend gave a formal for the struct it returns *)
    let added_return_param =
      Cfg.fold_sorted cfg ~init:IString.Map.empty ~f:(fun added pdesc ->
          match
            ProcDeclBridge.of_sil (SilProcdesc.get_proc_name pdesc) (SilTyp.mk SilTyp.Tvoid) []
          with
          | procdecl ->
              let has_added_return_param =
                (SilProcdesc.get_attributes pdesc).ProcAttributes.has_added_return_param
              in
              IString.Map.update (name_of procdecl)
                (fun previous ->
                  Some (has_added_return_param && Option.value previous ~default:true) )
                added
          | exception Unsupported _ ->
              added )
    in
    let mark_noreturn (procdecl : ProcDecl.t) =
      let procdecl =
        if IString.Map.find_opt (name_of procdecl) noreturn |> Option.value ~default:false then
          ProcDeclBridge.with_noreturn procdecl
        else procdecl
      in
      if IString.Map.find_opt (name_of procdecl) added_return_param |> Option.value ~default:false
      then ProcDeclBridge.with_added_return_param procdecl
      else procdecl
    in
    (* A class read back lists its methods in the order the module first names them: declarations,
       then definitions. Natively a C++ or an Objective-C class lists them in the order clang does,
       its tenv entry's. So a class's members are declared in that order, and when its definitions
       would still put them out of it, its defined members are declared too, ahead of their
       definitions. *)
    let native_index =
      if not (Lang.is_c lang) then IString.Map.empty
      else
        Tenv.fold tenv ~init:IString.Map.empty ~f:(fun sil_tname (sil_struct : SilStruct.t) acc ->
            match sil_tname with
            | (SilTyp.CppClass _ | ObjcClass _ | ObjcProtocol _)
              when not (List.is_empty sil_struct.methods) -> (
              match TypeNameBridge.of_sil sil_tname with
              | tname when Option.is_some (TextualDecls.get_struct env tname) ->
                  List.foldi sil_struct.methods ~init:acc ~f:(fun index acc meth ->
                      match
                        ProcDeclBridge.of_sil
                          (SilStruct.name_of_tenv_method meth)
                          (SilTyp.mk SilTyp.Tvoid) []
                      with
                      | procdecl ->
                          IString.Map.add (name_of procdecl) index acc
                      | exception Unsupported _ ->
                          acc )
              | _ ->
                  acc
              | exception Unsupported _ ->
                  acc )
            | CStruct _
            | CUnion _
            | CppClass _
            | CSharpClass _
            | ErlangType _
            | HackClass _
            | JavaClass _
            | ObjcClass _
            | ObjcProtocol _
            | PythonClass _
            | SwiftClass _
            | ObjcBlock _
            | CFunction _
            | SwiftClosure _ ->
                acc )
    in
    let index_of (procdecl : ProcDecl.t) = IString.Map.find_opt (name_of procdecl) native_index in
    let compare_procdecls = compare_declarations ~index_of in
    ( if not (IString.Map.is_empty native_index) then
        let declared = TextualDecls.fold_procdecls env ~init:[] ~f:(fun acc p -> p :: acc) in
        let declared_names =
          List.fold declared ~init:IString.Set.empty ~f:(fun acc p ->
              IString.Set.add (name_of p) acc )
        in
        (* the definitions are printed in the order of [decls]; a member already declared is named by
           its declaration *)
        let defined =
          List.filter_map decls ~f:(function[@warning "-fragile-match"]
            | Proc (pdesc : ProcDesc.t)
              when not (IString.Set.mem (name_of pdesc.procdecl) declared_names) ->
                Some pdesc.procdecl
            | _ ->
                None )
        in
        let by_class procdecls =
          List.fold procdecls ~init:[] ~f:(fun acc (p : ProcDecl.t) ->
              match[@warning "-fragile-match"] (index_of p, p.qualified_name.enclosing_class) with
              | Some _, Enclosing tname ->
                  (tname, p) :: acc
              | _ ->
                  acc )
          |> List.rev
        in
        let declared = by_class (List.sort declared ~compare:compare_procdecls) in
        let defined = by_class defined in
        let classes =
          List.map (declared @ defined) ~f:fst |> List.dedup_and_sort ~compare:TypeName.compare
        in
        List.iter classes ~f:(fun tname ->
            let members l =
              List.filter_map l ~f:(fun (c, p) -> Option.some_if (TypeName.equal c tname) p)
            in
            let read_back = members declared @ members defined |> List.filter_map ~f:index_of in
            let rec ascending = function
              | x :: (y :: _ as rest) ->
                  x < y && ascending rest
              | _ ->
                  true
            in
            (* the declaration only names the procedure: its definition, which carries its
               annotations, replaces it; a declaration with annotations would be read back as a
               procedure of its own *)
            let without_annots (procdecl : ProcDecl.t) =
              let strip (typ : Typ.annotated) =
                { typ with
                  attributes=
                    List.filter typ.attributes ~f:(fun attr ->
                        Option.is_none (Attr.find_annot attr) ) }
              in
              { procdecl with
                result_type= strip procdecl.result_type
              ; formals_types= Option.map procdecl.formals_types ~f:(List.map ~f:strip) }
            in
            if not (ascending read_back) then
              List.iter (members defined) ~f:(fun procdecl ->
                  TextualDecls.declare_proc env (Decl (without_annots procdecl)) ) ) ) ;
    (* the location of a declared procedure the module has a procdesc for, or the attributes of a
       bodiless member (see [bodiless_members]), where the frontend declares it, and its file when
       it is not the module's: a procedure clang declares has the location of its declaration; one
       the Java frontend declares has none, and is written none. A procedure the module defines
       (clang may record a member as bodiless and then instantiate it) is declared again only to
       order the members of its class, and its definition has its location and file. *)
    let undefined_by_name =
      let defined =
        List.fold decls ~init:IString.Set.empty ~f:(fun known decl ->
            match[@warning "-fragile-match"] decl with
            | Proc (pdesc : ProcDesc.t) ->
                IString.Set.add (name_of pdesc.procdecl) known
            | _ ->
                known )
      in
      let add acc pname (loc : BaseLocation.t) =
        match ProcDeclBridge.of_sil pname (SilTyp.mk SilTyp.Tvoid) [] with
        | procdecl ->
            let name = name_of procdecl in
            if IString.Set.mem name defined || IString.Map.mem name acc then acc
            else IString.Map.add name loc acc
        | exception Unsupported _ ->
            acc
      in
      let acc =
        List.fold !undefined ~init:IString.Map.empty ~f:(fun acc pdesc ->
            add acc (SilProcdesc.get_proc_name pdesc) (SilProcdesc.get_loc pdesc) )
      in
      List.fold bodiless ~init:acc ~f:(fun acc (attrs : ProcAttributes.t) ->
          add acc attrs.proc_name attrs.loc )
    in
    let with_location (procdecl : ProcDecl.t) =
      match IString.Map.find_opt (name_of procdecl) undefined_by_name with
      | None ->
          procdecl
      | Some sil_loc ->
          let loc =
            LocationBridge.with_procedure_file sil_loc.file ~f:(fun () ->
                LocationBridge.of_sil sil_loc )
          in
          let attributes =
            match origin with
            | Some origin
              when Location.is_known loc && not (SilSourceFile.equal sil_loc.file origin) ->
                source_file_attr sil_loc.file :: procdecl.attributes
            | _ ->
                procdecl.attributes
          in
          let ({qualified_name= {name} as qualified_name} : ProcDecl.t) = procdecl in
          {procdecl with qualified_name= {qualified_name with name= {name with loc}}; attributes}
    in
    (* An Objective-C method that its class's tenv entry does not list is [.member = "no"]: the
       reader lists every procedure of a C class among its methods, and the clang frontend
       synthesizes a [dealloc] (CAddImplicitDeallocImpl) that the class does not list. A declared
       Objective-C method the module calls that has neither a procdesc nor stored attributes is
       [.stored = "none"]: a preanalysis call (CAddImplicitGettersSetters calls [copy], which the
       class need not declare). *)
    let objc_marks =
      if not (Lang.is_c lang) then fun ~declared:_ procdecl -> procdecl
      else
        let name_of_pname pname =
          match ProcDeclBridge.of_sil pname (SilTyp.mk SilTyp.Tvoid) [] with
          | procdecl ->
              Some (name_of procdecl)
          | exception Unsupported _ ->
              None
        in
        (* the procedures the frontend stored something for: a procdesc, or attributes only *)
        let stored =
          let add acc pname =
            Option.value_map (name_of_pname pname) ~default:acc ~f:(fun name ->
                IString.Set.add name acc )
          in
          List.fold (bodiless @ bodiless_objc)
            ~init:
              (Cfg.fold_sorted cfg ~init:IString.Set.empty ~f:(fun acc pdesc ->
                   add acc (SilProcdesc.get_proc_name pdesc) ) )
            ~f:(fun acc ({proc_name} : ProcAttributes.t) -> add acc proc_name)
        in
        let members =
          Tenv.fold tenv ~init:IString.Map.empty ~f:(fun sil_tname (sil_struct : SilStruct.t) acc ->
              if SilTyp.Name.is_objc_class sil_tname || SilTyp.Name.is_objc_protocol sil_tname then
                match TypeNameBridge.of_sil sil_tname with
                | tname ->
                    IString.Map.add
                      (F.asprintf "%a" TypeName.pp tname)
                      ( List.filter_map sil_struct.methods ~f:(fun meth ->
                            name_of_pname (SilStruct.name_of_tenv_method meth) )
                      |> IString.Set.of_list )
                      acc
                | exception Unsupported _ ->
                    acc
              else acc )
        in
        fun ~declared (procdecl : ProcDecl.t) ->
          match procdecl.qualified_name.enclosing_class with
          | Enclosing tname -> (
            match IString.Map.find_opt (F.asprintf "%a" TypeName.pp tname) members with
            | Some members ->
                let name = name_of procdecl in
                let has = List.exists procdecl.attributes in
                let member =
                  if IString.Set.mem name members || has ~f:Attr.is_not_member then []
                  else [Attr.mk_not_member]
                in
                let stored =
                  if
                    declared
                    && (not (IString.Set.mem name stored))
                    && not
                         (has ~f:(fun attr ->
                              Attr.is_stored_none attr || Attr.is_stored_attributes attr ) )
                  then [Attr.mk_stored_none]
                  else []
                in
                {procdecl with attributes= procdecl.attributes @ member @ stored}
            | None ->
                procdecl )
          | TopLevel ->
              procdecl
    in
    let procdecls =
      TextualDecls.fold_procdecls env ~init:[] ~f:(fun acc procdecl ->
          Procdecl (mark_noreturn procdecl |> with_location |> objc_marks ~declared:true) :: acc )
      |> List.sort ~compare:(fun a b ->
          match[@warning "-fragile-match"] (a, b) with
          | Procdecl a, Procdecl b ->
              compare_procdecls a b
          | _ ->
              0 )
    in
    let decls =
      List.map decls ~f:(function[@warning "-fragile-match"]
        | Proc pdesc ->
            let pdesc = written_arg_types env pdesc in
            Proc {pdesc with procdecl= objc_marks ~declared:false pdesc.procdecl}
        | decl ->
            decl )
    in
    let decls = procdecls @ structs @ globals @ decls in
    let macro_files =
      match !LocationBridge.macro_files with
      | [] ->
          []
      | files ->
          [ { Attr.name= "macro_files"
            ; values= List.map files ~f:SilSourceFile.to_string
            ; params= []
            ; loc= Location.Unknown } ]
    in
    LocationBridge.macro_files := [] ;
    let attrs =
      (Attr.mk_source_language lang :: Option.to_list (Option.map origin ~f:source_file_attr))
      @ macro_files
    in
    {attrs; decls; sourcefile}
end

let pp_copyright fmt =
  F.fprintf fmt "// \n" ;
  F.fprintf fmt "// Copyright (c) Facebook, Inc. and its affiliates.\n" ;
  F.fprintf fmt "//\n" ;
  F.fprintf fmt "// This source code is licensed under the MIT license found in the\n" ;
  F.fprintf fmt "// LICENSE file in the root directory of this source tree.\n" ;
  F.fprintf fmt "\n"


(** The errors the conversion itself can raise on input it does not handle. Only these are recovered
    from: interrupts, resource exhaustion, timeouts and exits are not conversion errors and must
    keep stopping infer. *)
let is_conversion_error = function Unsupported _ -> true | exn -> Textual.is_error_on_input exn

(** A conversion error must not escape: the caller is a frontend capturing the program, and the
    Textual copy is a by-product of that capture. *)
let to_string_opt ~lang ?sil_source_file ?load_attributes ~show_location ~filename tenv cfg =
  try
    let sourcefile = SourceFile.create ~check_abs_path:false filename in
    let module_ =
      ModuleBridge.of_sil ?sil_source_file ?load_attributes ~sourcefile ~lang tenv cfg
    in
    Some (F.asprintf "%t%a" pp_copyright (Module.pp ~show_location) module_)
  with exn when is_conversion_error exn ->
    L.internal_error "Textual conversion of %s failed, no textual is stored for it: %s@\n" filename
      (Exn.to_string exn) ;
    None


let from_sil ~lang ?sil_source_file ?(show_location = false) ~filename tenv cfg =
  to_string_opt ~lang ?sil_source_file ~show_location ~filename tenv cfg
  |> Option.iter ~f:(fun textual ->
      Utils.with_file_out filename ~f:(fun oc -> Out_channel.output_string oc textual) )


let from_java ~filename tenv cfg = from_sil ~lang:Java ~show_location:true ~filename tenv cfg

let to_string ~lang ?sil_source_file ?load_attributes ~filename tenv cfg =
  to_string_opt ~lang ?sil_source_file ?load_attributes ~show_location:true ~filename tenv cfg

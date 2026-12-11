(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

open! IStd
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

let textual_transformation_error loc msg = raise (TextualTransformError [{msg; loc}])

let seq_fallible_iter ?(errors = []) ~f seq =
  seq_fallible_fold ~errors ~init:() ~f:(fun () x -> f x) seq |> snd


module LocationBridge = struct
  open Location

  (* the file of a macro expansion: the one of the module's [.macro_files] it names, else the file
     of the location *)
  let expansion_file sourcefile ~file macro_file =
    Option.bind macro_file ~f:(SourceFile.macro_file sourcefile) |> Option.value ~default:file


  let to_sil sourcefile loc =
    let file = SourceFile.file sourcefile in
    match loc with
    | Known {line= textual_line} when Option.is_some (SourceFile.annotation sourcefile textual_line)
      -> (
        (* the location the Textual conversion annotated this construct with *)
        let file = SourceFile.file_of_line sourcefile textual_line in
        match SourceFile.annotation sourcefile textual_line with
        | Some (Known {line; col}) ->
            BaseLocation.{line; col; file; macro_file_opt= None; macro_line= -1}
        | Some (Macro {line; col; macro_file; macro_line}) ->
            let macro_file = expansion_file sourcefile ~file macro_file in
            BaseLocation.{line; col; file; macro_file_opt= Some macro_file; macro_line}
        | Some Unknown | None ->
            BaseLocation.none file )
    | Macro {line; col; macro_file; macro_line} ->
        let macro_file = expansion_file sourcefile ~file macro_file in
        BaseLocation.{line; col; file; macro_file_opt= Some macro_file; macro_line}
    | Known {line; col} -> (
      match SourceFile.line_map sourcefile with
      | None ->
          BaseLocation.{line; col; file; macro_file_opt= None; macro_line= -1}
      | Some line_map -> (
          let entry = LineMap.find line_map line in
          match entry with
          | None ->
              BaseLocation.{line; col; file; macro_file_opt= None; macro_line= -1}
          | Some {line= original_line; column= original_column} ->
              BaseLocation.
                { line= original_line
                ; col= original_column
                ; file
                ; macro_file_opt= None
                ; macro_line= -1 } ) )
    | Unknown ->
        BaseLocation.none file
end

(* the qualified name of a C++ function or class: [::] separates its components, except inside the
   template arguments that a name may carry, as in [folly::split<char[10],_std::string,_std::string>]
   or in the class [Mutexed<ns::Payload>::Locked] nested in a specialization *)
let qualified_cpp_name_of_plain_name plain_name =
  let components = ref [] and start = ref 0 and depth = ref 0 in
  let n = String.length plain_name in
  let i = ref 0 in
  while !i < n do
    ( match plain_name.[!i] with
    | '<' | '(' | '[' ->
        incr depth
    | '>' | ')' | ']' ->
        decr depth
    | ':' when Int.equal !depth 0 && !i + 1 < n && Char.equal plain_name.[!i + 1] ':' ->
        components := String.sub plain_name ~pos:!start ~len:(!i - !start) :: !components ;
        start := !i + 2 ;
        incr i
    | _ ->
        () ) ;
    incr i
  done ;
  components := String.sub plain_name ~pos:!start ~len:(n - !start) :: !components ;
  QualifiedCppName.of_list (List.rev !components)


module TypeNameBridge = struct
  open TypeName

  let replace_2colons_with_dot str = String.substr_replace_all str ~pattern:"::" ~with_:"."

  let string_to_java_sil string : SilTyp.Name.t =
    JavaClass (replace_2colons_with_dot string |> JavaClassName.from_string)


  let to_python_class_name value args : PythonClassName.t =
    let to_string {TypeName.name= {BaseTypeName.value}} = value in
    match (value, args) with
    | "PyClosure", [tname] ->
        PythonClassName.Closure (to_string tname)
    | "PyGlobals", [tname] ->
        PythonClassName.Globals (to_string tname)
    | "PyClassCompanion", [module_tname; class_tname] ->
        let module_name = to_string module_tname in
        let class_name = to_string class_tname in
        PythonClassName.ClassCompanion {module_name; class_name}
    | "PyModuleAttr", [module_tname; attr_tname] ->
        let module_name = to_string module_tname in
        let attr_name = to_string attr_tname in
        PythonClassName.ModuleAttribute {module_name; attr_name}
    | value, [] ->
        PythonClassName.Filename value
    | _, _ ->
        L.die InternalError "to_python_class_name failed"


  let rec to_swift_class_name value : SwiftClassName.t =
    match value with
    | {name; args} when Textual.BaseTypeName.equal name Textual.BaseTypeName.swift_type_name ->
        let mangled_name, plain_name =
          match args with
          | [mangled_name] ->
              (mangled_name, None)
          | [mangled_name; plain_name] ->
              (mangled_name, Some plain_name)
          | _ ->
              assert false
        in
        let plain_name =
          Option.bind plain_name ~f:(fun plain_name ->
              let name = Textual.BaseTypeName.to_string plain_name.name in
              if String.is_empty name then None else Some name )
        in
        SwiftClassName.of_string ?plain_name (Textual.BaseTypeName.to_string mangled_name.name)
    | {name; args} when Textual.BaseTypeName.equal name Textual.BaseTypeName.swift_tuple_class_name
      ->
        (* Preserve the tuple-class type arguments so the Tenv carries a distinct entry per
           parameter shape — in particular, weak attributes attached to [__infer_tuple_class<*
           refcounted, *weak>] are not overwritten by a sibling [__infer_tuple_class<*refcounted,
           *int>]'s strong fields. Each arg is recursively converted when it's a Swift class /
           tuple itself; otherwise (primitive / pointer / opaque) we fall back to a singleton
           [SwiftClassName] whose mangled name is the textual rendering of the arg, which is
           enough to make the parent's [SwiftClassName.t] structurally distinct. *)
        let args = List.map args ~f:to_swift_class_name_of_arg in
        SwiftClassName.of_string ~args (Textual.BaseTypeName.to_string name)
    | {name} when TypeName.equal value TypeName.sil_string ->
        SwiftClassName.of_string (Textual.BaseTypeName.to_string name)
    | {name= {loc}} ->
        let msg =
          lazy
            (F.asprintf "TextualSil: to_swift_class_name called with illegal type name %a%a" pp
               value Location.pp loc )
        in
        textual_transformation_error loc msg


  and to_swift_class_name_of_arg (arg : TypeName.t) : SwiftClassName.t =
    if
      Textual.BaseTypeName.equal arg.name Textual.BaseTypeName.swift_type_name
      || Textual.BaseTypeName.equal arg.name Textual.BaseTypeName.swift_tuple_class_name
    then to_swift_class_name arg
    else
      (* Fallback: render the whole arg [TypeName.t] (base name + nested args) as a string and
         wrap it in a leaf SwiftClassName. The textual rendering captures everything needed to
         distinguish [*refcounted] from [*weak] or [*int]. *)
      SwiftClassName.of_string (F.asprintf "%a" TypeName.pp arg)


  (* the C++ template arguments in the text [<arg, ...>], or of the one argument [arg] *)
  let parse_template_args text : TemplateArg.t list option =
    let filebuf = TextualLexer.Lexbuf.from_gen (Gen.of_string text) in
    let lexer = TextualLexer.Lexbuf.with_tokenizer TextualLexer.textual_mainlex filebuf in
    match
      MenhirLib.Convert.Simplified.traditional2revised TextualMenhir.template_args_eof lexer
    with
    | args ->
        Some args
    | exception (TextualMenhir.Error | TextualLexer.LexingError _ | SpecialSyntaxError _) ->
        None


  (* an argument of a C type name: a type name, or the text of another template argument
     (TemplateArg.to_type_name) *)
  let template_arg_of_type_name (arg : TypeName.t) : TemplateArg.t option =
    match TypeName.template_arg_text arg with
    | Some text -> (
      match parse_template_args text with Some [arg] -> Some arg | _ -> None )
    | None when String.equal arg.name.value "nullptr" && List.is_empty arg.args ->
        Some NullPtr
    | None ->
        Some (Type {typ= Struct arg; attributes= []})


  (* the SIL type of a template argument, set once TypBridge is defined *)
  let template_arg_typ_to_sil : (Lang.t -> Typ.annotated -> SilTyp.t) ref =
    ref (fun _ _ -> L.die InternalError "TypeNameBridge.template_arg_typ_to_sil is not set")


  let template_arg_to_sil lang (arg : TemplateArg.t) : SilTyp.template_arg =
    match arg with
    | Type typ ->
        TType (!template_arg_typ_to_sil lang typ)
    | Int i ->
        TInt (Z.to_int64 i)
    | Null ->
        TNull
    | NullPtr ->
        TNullPtr
    | Opaque ->
        TOpaque
    | Structural (typ, value) ->
        TStructuralValue {typ= !template_arg_typ_to_sil lang typ; value}


  (* the mangled names of the C++ class template specializations the module declares
     ([.mangled] on their declaration), set by [module_to_sil] *)
  let specialization_mangled : string TypeName.Map.t ref = ref TypeName.Map.empty

  (* the C++ class template specializations without arguments the module declares
     ([.template_args = "<>"] on their declaration), the Textual name of which has none; set by
     [module_to_sil] *)
  let empty_specializations = ref IString.Set.empty

  (* Textual does not tell a C struct from a C++ class. Clang names every record of a C++
     translation unit a C++ class (unions aside), so a module read as one names its structs so too:
     see [is_cpp_module]. *)
  let cpp_module = ref false

  (* the C/C++ unions the module declares ([.kind = "union"] on their declaration): a Textual type
     name does not tell a struct from a union, its declaration does. Set by [module_to_sil]. *)
  let unions = ref IString.Set.empty

  (* the C++ class template specializations with arguments the module declares as unions
     ([.kind = "union"] on their declaration, which a specialization's type name does not tell);
     set by [module_to_sil] *)
  let union_specializations = ref TypeName.Set.empty

  (* the Objective-C classes and protocols the module declares ([.kind = "objc_class"] and
     [.kind = "objc_protocol"]); a protocol's Textual name is [protocol P]
     (TextualOfSil.TypeNameBridge.objc_protocol_prefix). Set by [module_to_sil]. *)
  let objc_classes = ref IString.Set.empty

  let objc_protocols = ref IString.Set.empty

  let objc_protocol_prefix = "protocol "

  let cpp_class_name (name : SilTyp.Name.t) : SilTyp.Name.t =
    match name with
    | CStruct name ->
        CppClass {name; template_spec_info= NoTemplate; is_union= false}
    | name ->
        name


  let to_sil (lang : Lang.t) ({name= {value}; args} as typ) : SilTyp.Name.t =
    match (lang, args) with
    | Java, [] ->
        string_to_java_sil value
    | Java, _ ->
        L.die InternalError "to_sil conversion failed on Java type name with non-empty args"
    | Hack, [] ->
        HackClass (HackClassName.make value)
    | Hack, _ ->
        L.die InternalError "to_sil conversion failed on Hack type name with non-empty args"
    | Python, _ ->
        PythonClass (to_python_class_name value args)
    | C, [] when IString.Set.mem value !empty_specializations ->
        CppClass
          { name= qualified_cpp_name_of_plain_name value
          ; template_spec_info=
              Template {mangled= TypeName.Map.find_opt typ !specialization_mangled; args= []}
          ; is_union= IString.Set.mem value !unions }
    | C, [] when IString.Set.mem value !unions ->
        SilTyp.Name.C.union_from_qual_name (qualified_cpp_name_of_plain_name value)
    | C, [] when IString.Set.mem value !objc_classes ->
        SilTyp.Name.Objc.from_qual_name (qualified_cpp_name_of_plain_name value)
    | C, [] when IString.Set.mem value !objc_protocols ->
        SilTyp.Name.Objc.protocol_from_qual_name
          (qualified_cpp_name_of_plain_name
             (String.chop_prefix value ~prefix:objc_protocol_prefix |> Option.value ~default:value) )
    | C, [] ->
        let name = SilTyp.Name.C.from_qual_name (qualified_cpp_name_of_plain_name value) in
        if !cpp_module then cpp_class_name name else name
    | C, _ -> (
      (* a C++ class template specialization *)
      match List.map args ~f:template_arg_of_type_name |> Option.all with
      | Some template_args ->
          let mangled = TypeName.Map.find_opt typ !specialization_mangled in
          CppClass
            { name= qualified_cpp_name_of_plain_name value
            ; template_spec_info=
                Template {mangled; args= List.map template_args ~f:(template_arg_to_sil lang)}
            ; is_union= TypeName.Set.mem typ !union_specializations }
      | None ->
          L.die InternalError "to_sil conversion failed on the template arguments of %a" TypeName.pp
            typ )
    | Rust, _ ->
        SilTyp.Name.C.from_string value
    | Swift, _ ->
        SwiftClass (to_swift_class_name typ)
    | ObjectiveC, _ ->
        SilTyp.Name.Objc.from_string value
end

let hack_dict_type_name = SilTyp.HackClass (HackClassName.make "HackDict")

let hack_dict_iter_type_name = SilTyp.HackClass (HackClassName.make "HackDictIterator")

let hack_vec_type_name = SilTyp.HackClass (HackClassName.make "HackVec")

let hack_vec_iter_type_name = SilTyp.HackClass (HackClassName.make "HackVecIterator")

let hack_bool_type_name = SilTyp.HackClass (HackClassName.make "HackBool")

let hack_int_type_name = SilTyp.HackClass (HackClassName.make "HackInt")

let hack_float_type_name = SilTyp.HackClass (HackClassName.make "HackFloat")

let hack_string_type_name = SilTyp.HackClass (HackClassName.make "HackString")

let hack_splated_vec_type_name = SilTyp.HackClass (HackClassName.make "HackSplatedVec")

let hack_mixed_type_name = SilTyp.HackClass (HackClassName.make "HackMixed")

let hack_awaitable_type_name = SilTyp.HackClass (HackClassName.make "HH::Awaitable")

let mk_hack_mixed_type_textual loc = Typ.Struct (TypeName.of_string ~loc "HackMixed")

let hack_mixed_static_companion_type_name = SilTyp.Name.Hack.static_companion hack_mixed_type_name

let hack_builtins_type_name = SilTyp.HackClass (HackClassName.make "$builtins")

(* pseudo-class for top-level functions *)
let hack_root_type_name = SilTyp.HackClass (HackClassName.make "$root")

let python_mixed_type_name = SilTyp.PythonClass (PythonClassName.Builtin PyObject)

let swift_mixed_type_name = SilTyp.SwiftClass (SwiftClassName.of_string "SwiftMixed")

let python_dict_type_name = SilTyp.PythonClass (PythonClassName.Builtin PyDict)

let python_int_type_name = SilTyp.PythonClass (PythonClassName.Builtin PyInt)

let python_bool_type_name = SilTyp.PythonClass (PythonClassName.Builtin PyBool)

let python_none_type_name = SilTyp.PythonClass (PythonClassName.Builtin PyNone)

let python_string_type_name = SilTyp.PythonClass (PythonClassName.Builtin PyString)

let python_tuple_type_name = SilTyp.PythonClass (PythonClassName.Builtin PyTuple)

let mk_python_mixed_type_textual loc =
  Typ.Struct (TypeName.of_string ~loc PythonClassName.(classname (Builtin PyObject)))


let c_mixed_type_textual = Typ.Void

let swift_mixed_type_textual = Typ.Void

let rust_mixed_type_textual = Typ.Void

let parse_template_args = TypeNameBridge.parse_template_args

let default_return_type (lang : Lang.t) loc =
  match lang with
  | Hack ->
      Typ.mk_ptr (mk_hack_mixed_type_textual loc)
  | Python ->
      Typ.mk_ptr (mk_python_mixed_type_textual loc)
  | C ->
      Typ.mk_ptr c_mixed_type_textual
  | Swift ->
      Typ.mk_ptr swift_mixed_type_textual
  | Rust ->
      Typ.mk_ptr rust_mixed_type_textual
  | other ->
      L.die InternalError "Unexpected return type outside of Hack/Python/C/Swift: %s"
        (Lang.to_string other)


let wildcard_sil_fieldname lang name =
  match (lang : Lang.t) with
  | Java | C | ObjectiveC ->
      L.die InternalError "a wildcard fieldname is only supported in Hack, Python or Swift"
  | Hack ->
      SilFieldname.make (HackClass HackClassName.wildcard) name
  | Python ->
      SilFieldname.make (PythonClass PythonClassName.Wildcard) name
  | Swift ->
      (* A field reaching the wildcard fallback is by construction not a declared weak field, so
         default [is_weak:false] rather than [None]. *)
      SilFieldname.make ~is_weak:false (SwiftClass (SwiftClassName.of_string "?")) name
  | Rust ->
      L.die InternalError "<NOT YET SUPPORTED>"


module TypBridge = struct
  open Typ

  (* the C++ reference or ObjC pointer kind that the printer writes as a pointer attribute
     (TextualOfSil.TypBridge.annots_of_ptr_kind) *)
  let ptr_kind_of_attrs attrs : SilTyp.ptr_kind =
    let has (attr : Attr.t) =
      List.exists attrs ~f:(fun ({name; values} : Attr.t) ->
          String.equal name attr.name && List.equal String.equal values attr.values )
    in
    if has Attr.ptr_lvalue_reference then Pk_lvalue_reference
    else if has Attr.ptr_rvalue_reference then Pk_rvalue_reference
    else if has Attr.ptr_objc_weak then Pk_objc_weak
    else if has Attr.ptr_unsafe_unretained then Pk_objc_unsafe_unretained
    else if has Attr.ptr_autoreleasing then Pk_objc_autoreleasing
    else if has Attr.ptr_nonull then Pk_objc_nonnull_block
    else if has Attr.ptr_nullable then Pk_objc_nullable_block
    else Pk_pointer


  (* [attrs]: the attributes of a declaration of [typ], which hold the qualifiers of [typ] itself;
     those of a type it is made of are written before it, in [typ] *)
  let rec to_sil lang ?(attrs = []) (typ : t) : SilTyp.t =
    match typ with
    | Qualified (typ, qualifiers) ->
        to_sil lang ~attrs:(qualifiers @ attrs) typ
    | _ ->
        to_sil_unqualified lang ~attrs typ


  and to_sil_unqualified lang ~attrs (typ : t) : SilTyp.t =
    let ptr_attrs = match typ with Ptr (_, a) -> a | _ -> [] in
    (* a declaration writes the attributes of its outermost pointer as its own ([r: .rust_mut =
       "const" .rust_pointer = "reference" *.rust_mut = "const" ... *int]): they are read for that
       pointer, as they are for its kind below; an inner pointer has its own *)
    let outermost_ptr_attrs = match typ with Ptr _ -> ptr_attrs @ attrs | _ -> ptr_attrs in
    let has_rust_ref = List.exists outermost_ptr_attrs ~f:Textual.Attr.is_rust_reference in
    let has_rust_const = List.exists outermost_ptr_attrs ~f:Textual.Attr.is_rust_const in
    let is_const = List.exists (attrs @ ptr_attrs) ~f:Textual.Attr.is_const || has_rust_const in
    (* [.reference]: a reference in the source, as clang records it; a Rust reference says it
       with its pointer kind *)
    let is_reference =
      has_rust_ref || List.exists (attrs @ ptr_attrs) ~f:Textual.Attr.is_reference
    in
    (* the qualifiers of a pointer itself are also written as its attributes, as in
       [*.restrict *int] *)
    let is_volatile = List.exists (attrs @ ptr_attrs) ~f:Textual.Attr.is_volatile in
    let is_restrict = List.exists (attrs @ ptr_attrs) ~f:Textual.Attr.is_restrict in
    let quals =
      SilTyp.mk_type_quals_exhaustive ~is_const ~is_reference ~is_volatile ~is_restrict ()
    in
    let desc : SilTyp.desc =
      match typ with
      | Qualified (typ, _) ->
          (to_sil lang typ).desc
      | Int ->
          Tint IInt
      | IntKind k ->
          Tint
            ( match k with
            | Char ->
                IChar
            | SChar ->
                ISChar
            | UChar ->
                IUChar
            | Bool ->
                IBool
            | Short ->
                IShort
            | UShort ->
                IUShort
            | UInt ->
                IUInt
            | Long ->
                ILong
            | ULong ->
                IULong
            | LongLong ->
                ILongLong
            | ULongLong ->
                IULongLong
            | I128 ->
                I128
            | U128 ->
                IU128 )
      | Null ->
          Tint IInt
      | Float ->
          Tfloat FFloat
      | FloatKind Double ->
          Tfloat FDouble
      | FloatKind LongDouble ->
          Tfloat FLongDouble
      | Void ->
          Tvoid
      | Fun None ->
          Tfun None
      | Fun (Some {params_type; return_type}) ->
          let params_type = List.map ~f:(to_sil lang) params_type in
          let return_type = to_sil lang return_type in
          Tfun (Some {params_type; return_type})
      | Ptr (t, ptr_attrs) ->
          (* the attributes of an annotated type are those of its outermost pointer *)
          let kind =
            if Lang.is_c lang then ptr_kind_of_attrs (ptr_attrs @ attrs) else SilTyp.Pk_pointer
          in
          Tptr (to_sil lang t, kind)
      | Struct name ->
          SilTyp.Tstruct (TypeNameBridge.to_sil lang name)
      | Array (t, length) ->
          (* the stride written before the array ([.stride = "8" pair[10]]), else a C array gets
             the size of its element type, as the C frontend gives it *)
          let stride =
            match explicit_stride attrs with
            | Some stride ->
                Some (IntLit.of_int stride)
            | None when Lang.is_c lang ->
                Option.map (c_lp64_size t) ~f:IntLit.of_int
            | None ->
                None
          in
          Tarray {elt= to_sil lang t; length= Option.map length ~f:IntLit.of_int; stride}
    in
    {desc; quals}


  let hack_mixed =
    let mixed_struct = SilTyp.mk_struct hack_mixed_type_name in
    SilTyp.mk_ptr mixed_struct


  let python_mixed =
    let mixed_struct = SilTyp.mk_struct python_mixed_type_name in
    SilTyp.mk_ptr mixed_struct


  let c_mixed =
    let void = SilTyp.mk SilTyp.Tvoid in
    SilTyp.mk_ptr void


  let swift_mixed =
    let void = SilTyp.mk SilTyp.Tvoid in
    SilTyp.mk_ptr void


  let rust_mixed =
    let void = SilTyp.mk SilTyp.Tvoid in
    SilTyp.mk_ptr void
end

(* a template argument is the type of a specialization's name, whose pointers keep their kind: the
   writer prints [&] and [&&], and the Objective-C kinds ([__weak], ...), as the attributes of a
   pointer *)
let () =
  let ptr_kind = TypBridge.ptr_kind_of_attrs in
  let rec with_ptr_kinds lang ?(attrs = []) (typ : Typ.t) : SilTyp.t =
    match typ with
    | Ptr (pointee, ptr_attributes) ->
        let sil = TypBridge.to_sil lang ~attrs typ in
        (* the kind of the outer pointer is written before the type, as an attribute of the
           argument *)
        {sil with desc= Tptr (with_ptr_kinds lang pointee, ptr_kind (ptr_attributes @ attrs))}
    | _ ->
        TypBridge.to_sil lang ~attrs typ
  in
  TypeNameBridge.template_arg_typ_to_sil :=
    fun lang ({typ; attributes} : Typ.annotated) -> with_ptr_kinds lang ~attrs:attributes typ


module IdentBridge = struct
  let to_sil id =
    try (SilIdent.create SilIdent.knormal) (Ident.to_int id)
    with Stdlib.Not_found ->
      (* [Ident.NameGenerator.update_name_hash] reads the per-domain name-map
           hashtable. The inlined [Hashtbl.find] in there can raise
           [Stdlib.Not_found] in a way the surrounding [try/with Stdlib.Not_found]
           does not catch in optimised builds. Convert to [TextualTransformError]
           so [Textual.seq_fallible_fold] in [ModuleBridge.to_sil] skips just
           this procedure instead of failing the whole module translation. *)
      let msg =
        lazy
          (F.asprintf "IdentBridge.to_sil: Ident.NameGenerator raised Not_found for stamp %d"
             (Ident.to_int id) )
      in
      textual_transformation_error Location.Unknown msg
end

module ConstBridge = struct
  open Const

  let to_sil lang (const : t) : SilConst.t =
    match const with
    | Int z ->
        Cint (IntLit.of_big_int z)
    | Null when Lang.equal lang Java || Lang.is_c lang ->
        (* as in the Java and clang frontends, [null] is a zero marked as a pointer:
           [Exp.is_null_literal] *)
        Cint IntLit.null
    | Null ->
        Cint IntLit.zero
    | Str s ->
        Cstr s
    | Float f ->
        Cfloat f
end

module GlobalBridge = struct
  open Global

  (* a Java static field is a field of the global named after its class, [a.b.C]: the Textual name
     of that global, like every Textual name, holds [a::b::C]. The clang frontend names a static
     local [f.x], after its function [f] (which may be qualified, [ns::f]): its last [::] is that
     dot, since the local's own name has none, and Pvar.get_simplified_name shows what follows it *)
  let to_sil ~lang {name; attributes} =
    let has flag = List.exists attributes ~f:(Attr.is_global_flag flag) in
    let mangled =
      match (lang : Lang.t) with
      | Java ->
          Mangled.to_string (VarName.to_mangled name)
          |> String.substr_replace_all ~pattern:"::" ~with_:"."
          |> Mangled.from_string
      | _ when Lang.is_c lang && has Attr.Static_local -> (
          let str = Mangled.to_string (VarName.to_mangled name) in
          (* the rightmost [::], overlaps included: in [m:::x] the dot follows [m:] *)
          match List.last (String.substr_index_all str ~may_overlap:true ~pattern:"::") with
          | Some i ->
              Mangled.from_string (String.prefix str i ^ "." ^ String.drop_prefix str (i + 2))
          | None ->
              VarName.to_mangled name )
      | _ ->
          VarName.to_mangled name
    in
    let translation_unit =
      List.find_map attributes ~f:Attr.find_translation_unit
      |> Option.map ~f:(SilSourceFile.create ~check_abs_path:false)
    in
    (* a C++ variable template specialization: its SIL name is its [.plain_name], with the template
       arguments of [.template_args] *)
    let template_args : SilTyp.template_spec_info =
      match List.find_map attributes ~f:Attr.get_template_args with
      | Some text -> (
        match TypeNameBridge.parse_template_args text with
        | Some args ->
            let mangled = List.find_map attributes ~f:Attr.get_template_mangled in
            Template {mangled; args= List.map args ~f:(TypeNameBridge.template_arg_to_sil lang)}
        | None ->
            NoTemplate )
      | None ->
          NoTemplate
    in
    let mangled =
      match (template_args, List.find_map attributes ~f:Attr.get_plain_name) with
      | Template _, Some plain_name ->
          Mangled.from_string plain_name
      | _ ->
          mangled
    in
    SilPvar.mk_global_exhaustive ~template_args ~is_constexpr:(has Attr.Constexpr)
      ~is_ice:(has Attr.Ice)
      ~is_pod:(not (has Attr.Not_pod))
      ~is_static_local:(has Attr.Static_local) ~is_static_global:(has Attr.Static_global)
      ~is_constant_array:(has Attr.Constant_array) ~is_const:(has Attr.Const)
      ~is_volatile:(has Attr.Volatile) ~is_weak:(has Attr.Weak)
      ~is_thread_local:(has Attr.Thread_local) ~translation_unit mangled
end

(* The SIL name of a C global initializer [__infer_globals_initializer_g] is
   [Pvar.get_initializer_pname] of its global [g], which Pulse uses to find it. For a static global,
   the name carries the CRC of the file defining it, which Textual does not print; it is rebuilt
   from the declaration of [g]. *)
let c_global_initializer_procname decls_env name =
  let open IOption.Let_syntax in
  let* global_name = String.chop_prefix name ~prefix:Config.clang_initializer_prefix in
  let* global = TextualDecls.get_global decls_env (VarName.of_string global_name) in
  SilPvar.get_initializer_pname (GlobalBridge.to_sil ~lang:C global)


(* a method of a class in the type environment, with every field named *)
let tenv_method ?llvm_offset name : SilStruct.tenv_method = {name; llvm_offset}

module ProcDeclBridge = struct
  open ProcDecl

  let hack_class_name_to_sil = function
    | QualifiedProcName.TopLevel ->
        None
    | QualifiedProcName.Enclosing {TypeName.name; args= []} ->
        Some (HackClassName.make name.value)
    | _ ->
        L.die InternalError "hack_class_name_to_sil failed"


  let python_class_name_to_sil = function
    | QualifiedProcName.TopLevel ->
        L.die InternalError "Python frontend does not allow toplevel definitions"
    | QualifiedProcName.Enclosing {name= {value}} when String.equal "$builtins" value ->
        `Builtin
    | QualifiedProcName.Enclosing {name= {value}; args} ->
        `Regular (TypeNameBridge.to_python_class_name value args)


  let swift_objc_class_name_to_sil lang = function
    | QualifiedProcName.TopLevel ->
        None
    | QualifiedProcName.Enclosing {name= {value= "$builtins"}} ->
        Some `Builtin
    | QualifiedProcName.Enclosing class_name when Lang.is_swift lang ->
        Some (`Regular (SilTyp.SwiftClass (TypeNameBridge.to_swift_class_name class_name)))
    | QualifiedProcName.Enclosing class_name ->
        Some (`Regular (TypeNameBridge.to_sil lang class_name))


  let get_method_kind qualified_name =
    let method_kind =
      match qualified_name.QualifiedProcName.metadata with
      | Some metadata -> (
        match metadata.method_kind with
        | Some method_kind ->
            method_kind
        | None ->
            L.die InternalError "unknown ObjC method kind for %a" QualifiedProcName.pp
              qualified_name )
      | None ->
          L.die InternalError "unknown ObjC method kind for %a" QualifiedProcName.pp qualified_name
    in
    match method_kind with
    | InstanceMethod ->
        SilProcname.ObjC_Cpp.ObjCInstanceMethod
    | ClassMethod ->
        SilProcname.ObjC_Cpp.ObjCClassMethod


  (* [.template_args = "<arg, ...>"], with [.template_mangled] when the template's mangled name is
     not the procedure's own ([""] for none) *)
  let template_info lang attributes ~procname_mangled : SilTyp.template_spec_info =
    match List.find_map attributes ~f:Attr.get_template_args with
    | Some text -> (
      match TypeNameBridge.parse_template_args text with
      | Some args ->
          let mangled =
            match List.find_map attributes ~f:Attr.get_template_mangled with
            | Some "" ->
                None
            | Some mangled ->
                Some mangled
            | None ->
                procname_mangled
          in
          Template {mangled; args= List.map args ~f:(TypeNameBridge.template_arg_to_sil lang)}
      | None ->
          NoTemplate )
    | None ->
        NoTemplate


  (* the procname parameter of a formal, as [Procname.Parameter.of_typ] makes it of the formal's
     type: its pointer kind, which a declaration writes as its own attribute ([p: .weak *A]), is
     part of it, and only a plain pointer to a class gives the class *)
  let parameter_of_formal lang ({typ; attributes} : Typ.annotated) =
    SilProcname.Parameter.of_typ (TypBridge.to_sil lang ~attrs:attributes typ)


  (* an Objective-C method, [plain(parameters)[instance]] or [plain(parameters)[class]]: its
     parameters are the classes of its formals but [self], the first formal of an instance method;
     take the reading of the formals that prints as [parameters_string] *)
  let objc_procname_of_unique_name lang (t : ProcDecl.t) ~plain_name class_name kind
      parameters_string =
    let class_name = TypeNameBridge.to_sil lang class_name in
    let formals =
      Option.value t.formals_types ~default:[] |> List.map ~f:(parameter_of_formal lang)
    in
    let without_first = match formals with _ :: parameters -> [parameters] | [] -> [] in
    let candidates =
      match (kind : SilProcname.ObjC_Cpp.kind) with
      | ObjCInstanceMethod ->
          without_first @ [formals]
      | _ ->
          formals :: without_first
    in
    (* as Procname.Parameter.pp_parameters prints them in the unique id *)
    let prints_as parameters =
      let names = List.filter_map parameters ~f:(Option.map ~f:SilTyp.Name.to_string) in
      String.equal parameters_string
        (if List.is_empty names then "" else "(" ^ String.concat ~sep:"," names ^ ")")
    in
    let parameters =
      match List.find candidates ~f:prints_as with
      | Some parameters ->
          parameters
      | None ->
          List.hd candidates |> Option.value ~default:[]
    in
    SilProcname.ObjC_Cpp
      (SilProcname.ObjC_Cpp.make class_name plain_name kind SilTyp.NoTemplate parameters)


  (* [unique_name] is [plain{mangled}] for a C function, and [plain(parameters)(mangled)] for a C++
     method, or [plain(parameters){mangled}] for a constructor (TextualOfSil.c_unique_name) *)
  let c_or_cpp_procname_of_unique_name ?(this = `Unknown) lang t ~plain_name unique_name :
      SilProcname.t option =
    let open IOption.Let_syntax in
    (* a Textual procedure name has [::] for each [.] (Textual.Name.of_string), as the name of a
       lambda class does, which is made of its file name: compare the unique name with the plain
       name and the parameters it prints written so *)
    let in_name s = String.substr_replace_all s ~pattern:"." ~with_:"::" in
    match t.qualified_name.enclosing_class with
    | TopLevel ->
        let* rest = String.chop_prefix unique_name ~prefix:(in_name plain_name ^ "{") in
        let+ mangled = String.chop_suffix rest ~suffix:"}" in
        SilProcname.C
          (SilProcname.C.c
             (qualified_cpp_name_of_plain_name plain_name)
             ~mangled
             (template_info lang t.attributes ~procname_mangled:(Some mangled)) )
    | Enclosing class_name ->
        let* rest = String.chop_prefix unique_name ~prefix:(in_name plain_name) in
        let* open_char =
          if String.is_suffix rest ~suffix:"}" then Some '{'
          else if String.is_suffix rest ~suffix:")" then Some '('
          else None
        in
        (* a mangled name has no brackets; the parameters may *)
        let* kind_start = String.rindex rest open_char in
        let parameters_string = String.prefix rest kind_start in
        let mangled =
          match
            String.sub rest ~pos:(kind_start + 1) ~len:(String.length rest - kind_start - 2)
          with
          | "" ->
              None
          | mangled ->
              Some mangled
        in
        let class_name = TypeNameBridge.to_sil lang class_name |> TypeNameBridge.cpp_class_name in
        let kind : SilProcname.ObjC_Cpp.kind =
          let name =
            String.chop_prefix plain_name ~prefix:Config.clang_inner_destructor_prefix
            |> Option.value ~default:plain_name
          in
          if Char.equal open_char '{' then CPPConstructor mangled
          else if String.mem name '~' && not (String.is_prefix name ~prefix:"operator") then
            CPPDestructor mangled
          else CPPMethod mangled
        in
        (* the procname's parameters are its formals but [this], each the class of a pointer to a
           class, or nothing: take the reading of the formals that prints as [parameters_string] *)
        (* [Procname.Parameter.of_typ] takes the class of a plain pointer only: a reference,
           written as an attribute of the formal or of its pointer, is no class parameter *)
        let is_reference ({typ; attributes} : Typ.annotated) =
          let ptr_attributes = match typ with Ptr (_, attributes) -> attributes | _ -> [] in
          List.exists (attributes @ ptr_attributes) ~f:(fun {Attr.name} ->
              String.equal name (Attr.name Attr.ptr_lvalue_reference)
              || String.equal name (Attr.name Attr.ptr_rvalue_reference) )
        in
        let class_of (formal : Typ.annotated) =
          SilProcname.Parameter.of_typ (TypBridge.to_sil lang formal.typ)
          |> Option.map ~f:TypeNameBridge.cpp_class_name
        in
        let formals_types = Option.value t.formals_types ~default:[] in
        let formals =
          List.map formals_types ~f:(fun formal ->
              if is_reference formal then None
              else parameter_of_formal lang formal |> Option.map ~f:TypeNameBridge.cpp_class_name )
        in
        (* the receiver of a call may be a reference, as in [m.find(k)] with [m] a reference: the
           first formal is the receiver by its class, reference or not *)
        let receiver_class = Option.bind (List.hd formals_types) ~f:class_of in
        (* as Procname.Parameter.pp_parameters prints them in the unique id *)
        let prints_as parameters =
          let names = List.filter_map parameters ~f:(Option.map ~f:SilTyp.Name.to_string) in
          String.equal parameters_string
            (in_name (if List.is_empty names then "" else "(" ^ String.concat ~sep:"," names ^ ")"))
        in
        let without_this =
          match (receiver_class, formals) with
          | Some this, _ :: parameters when SilTyp.Name.equal this class_name ->
              Some parameters
          | _ ->
              None
        in
        (* a method declared from a call has the receiver type of the call's argument, which may be
           a subclass of [class_name]: a first formal of another class is the receiver when
           dropping it is what prints as [parameters_string] *)
        let without_first =
          match (receiver_class, formals) with
          | Some _, _ :: parameters ->
              Some parameters
          | _ ->
              None
        in
        (* the formals of a static method are its parameters. A defined procedure says which it is:
           its first formal is [this] or not. So does a constructor or a destructor, which is never
           static, also when the frontend names it as a method: a method named after its class, as
           [__va_list_tag::__va_list_tag] called on a [va_list]. Else a first formal of another
           class that is a reference is the receiver of a call more often than a parameter of a
           static method *)
        let is_constructor_or_destructor =
          match kind with
          | CPPConstructor _ | CPPDestructor _ ->
              true
          | _ ->
              SilTyp.Name.unqualified_name class_name
              |> QualifiedCppName.extract_last
              |> Option.exists ~f:(fun (class_plain_name, _) ->
                  String.equal class_plain_name plain_name )
        in
        let this =
          match this with `Unknown when is_constructor_or_destructor -> `This | this -> this
        in
        (* the receiver of a call may have no class, as the [__va_list_tag( * )[1]] a [va_list]
           decays to: [this] is the first formal whatever its type *)
        let without_receiver =
          match formals with _ :: parameters -> Some parameters | [] -> None
        in
        let first_is_reference = Option.exists (List.hd formals_types) ~f:is_reference in
        let candidates =
          match this with
          | `This ->
              Option.to_list without_this @ Option.to_list without_receiver
          | `Not_this ->
              [formals]
          | `Unknown when first_is_reference ->
              Option.to_list without_this @ Option.to_list without_first @ [formals]
          | `Unknown ->
              Option.to_list without_this @ [formals] @ Option.to_list without_first
        in
        let parameters =
          match List.find candidates ~f:prints_as with
          | Some parameters ->
              parameters
          | None ->
              Option.value without_this ~default:formals
        in
        Some
          (SilProcname.ObjC_Cpp
             (SilProcname.ObjC_Cpp.make class_name plain_name kind
                (template_info lang t.attributes ~procname_mangled:mangled)
                parameters ) )


  (* an Objective-C method is named [plain(parameters)[instance]] or [plain(parameters)[class]] in
     its class (TextualOfSil.c_unique_name) *)
  let c_procname_of_unique_name ?this lang (t : ProcDecl.t) ~plain_name unique_name =
    let objc_kind =
      match t.qualified_name.enclosing_class with
      | TopLevel ->
          None
      | Enclosing class_name ->
          let open IOption.Let_syntax in
          let* rest = String.chop_prefix unique_name ~prefix:plain_name in
          List.find_map
            [ ("[instance]", SilProcname.ObjC_Cpp.ObjCInstanceMethod)
            ; ("[class]", SilProcname.ObjC_Cpp.ObjCClassMethod) ]
            ~f:(fun (suffix, kind) ->
              String.chop_suffix rest ~suffix
              |> Option.map ~f:(fun parameters -> (class_name, kind, parameters)) )
    in
    match objc_kind with
    | Some (class_name, kind, parameters_string) ->
        Some (objc_procname_of_unique_name lang t ~plain_name class_name kind parameters_string)
    | None ->
        c_or_cpp_procname_of_unique_name ?this lang t ~plain_name unique_name


  (* a Java top-level procedure named after a SIL builtin: native Java SIL calls builtins such as
     [__get_array_length] and [__set_file_attribute], which the Textual of a Java module declares at
     the top level; Java SIL has no other top-level procedures *)
  let java_builtin ({qualified_name= {enclosing_class; name}} : ProcDecl.t) =
    match enclosing_class with
    | TopLevel ->
        let pname = SilProcname.from_string_c_fun name.ProcName.value in
        Option.some_if (BuiltinDecl.is_declared pname) pname
    | Enclosing _ ->
        None


  let to_sil_tenv ?decls_env lang sourcefile t : SilStruct.tenv_method =
    let method_name = t.qualified_name.name.ProcName.value in
    match (lang : Lang.t) with
    | Java when Option.is_some (java_builtin t) ->
        Option.value_exn (java_builtin t) |> tenv_method
    | Java ->
        let class_name =
          TypeNameBridge.to_sil lang
            ( match t.qualified_name.enclosing_class with
            | TopLevel ->
                TypeName.of_string "$TOPLEVEL$CLASS$"
            | Enclosing tname ->
                tname )
        in
        let result_type = TypBridge.to_sil lang t.result_type.typ in
        let return_type = Some result_type in
        let formals_types =
          ProcDecl.formals_or_die t ~context:"to_sil: Java formals must be defined"
        in
        let formals_types =
          List.map ~f:(fun ({typ} : Typ.annotated) -> TypBridge.to_sil lang typ) formals_types
        in
        let kind =
          match List.find t.attributes ~f:(fun attr -> Attr.is_static attr) with
          | Some _ ->
              SilProcname.Java.Static
          | None ->
              SilProcname.Java.Non_Static
        in
        (* the receiver of an instance method is its first formal, a pointer to its class: it is
           not a parameter of the Java procname *)
        let parameters =
          match (kind, formals_types) with
          | Non_Static, {desc= Tptr ({desc= Tstruct receiver}, _)} :: parameters
            when SilTyp.Name.equal receiver class_name ->
              parameters
          | _ ->
              formals_types
        in
        let method_name = TextualJavaName.of_textual method_name parameters in
        (* as in the Java frontend, a constructor's procname has no return type *)
        let return_type =
          if String.equal method_name SilProcname.Java.constructor_method_name then None
          else return_type
        in
        SilProcname.make_java ~class_name ~return_type ~method_name ~parameters ~kind |> tenv_method
    | Hack ->
        let class_name = hack_class_name_to_sil t.qualified_name.enclosing_class in
        let arity = Option.map t.formals_types ~f:List.length in
        SilProcname.make_hack ~class_name ~function_name:method_name ~arity |> tenv_method
    | Python -> (
      match python_class_name_to_sil t.qualified_name.enclosing_class with
      | `Regular module_name ->
          SilProcname.make_python ~module_name ~function_name:method_name |> tenv_method
      | `Builtin ->
          let builtin =
            PythonProcname.builtin_from_string method_name
            |> Option.value_or_thunk ~default:(fun () ->
                L.die InternalError "unknown python builtin name %s" method_name )
          in
          SilProcname.make_python_builtin builtin |> tenv_method )
    | C when List.exists t.attributes ~f:(fun attr -> Option.is_some (Attr.find_block attr)) ->
        (* an Objective-C block (TextualOfSil.ProcDeclBridge.of_sil) *)
        let name, mangled = List.find_map_exn t.attributes ~f:Attr.find_block in
        let class_name =
          List.find_map t.attributes ~f:Attr.find_block_class
          |> Option.bind ~f:(fun text ->
              match TypeNameBridge.parse_template_args text with
              | Some [TemplateArg.Type typ] -> (
                match (!TypeNameBridge.template_arg_typ_to_sil lang typ).desc with
                | Tstruct name ->
                    Some name
                | _ ->
                    None )
              | _ ->
                  None )
        in
        SilProcname.Block {class_name; name; mangled} |> tenv_method
    | C ->
        let name = t.qualified_name.name.value in
        let procname =
          match List.find_map ~f:Attr.get_plain_name t.attributes with
          | Some plain_name ->
              let this =
                match
                  Option.bind decls_env ~f:(fun decls_env ->
                      TextualDecls.get_procdesc decls_env (ProcDecl.to_sig t lang) )
                with
                | Some {params= first :: _} when VarName.equal first (VarName.of_string "this") ->
                    `This
                | Some _ ->
                    `Not_this
                | None -> (
                  (* a declaration names its formals when the procedure has attributes, as clang
                     names them: its first formal is [this] or not. A static method may take a
                     class by value, a reference to another class, as its first formal *)
                  match
                    Option.bind t.formals_types ~f:List.hd
                    |> Option.bind ~f:(fun ({attributes} : Typ.annotated) ->
                        List.find_map attributes ~f:Attr.find_formal_name )
                  with
                  | Some name when String.equal name "this" ->
                      `This
                  | Some _ ->
                      `Not_this
                  | None ->
                      `Unknown )
              in
              c_procname_of_unique_name ~this lang t ~plain_name name
          | None ->
              Option.bind decls_env ~f:(fun decls_env ->
                  c_global_initializer_procname decls_env name )
        in
        Option.value_or_thunk procname ~default:(fun () ->
            SilProcname.C (SilProcname.C.from_string name) )
        |> tenv_method
    | Rust ->
        SilProcname.Rust (SilProcname.C.from_string t.qualified_name.name.value) |> tenv_method
    | Swift -> (
        let plain_name = List.find_map ~f:Attr.get_plain_name t.attributes in
        let llvm_offset = List.find_map ~f:Attr.get_method_offset t.attributes in
        let mangled =
          match plain_name with
          | Some plain_name ->
              Mangled.mangled plain_name t.qualified_name.name.value
          | None ->
              Mangled.from_string t.qualified_name.name.value
        in
        let lang =
          match t.qualified_name.metadata with
          | Some metadata ->
              Option.value metadata.lang ~default:lang
          | None ->
              lang
        in
        match t.qualified_name.enclosing_class with
        | TopLevel ->
            let procname =
              if Lang.is_swift lang then SilProcname.Swift (SwiftProcname.mk_function mangled)
              else SilProcname.C (SilProcname.C.from_string (Mangled.to_string mangled))
            in
            tenv_method ?llvm_offset procname
        | Enclosing _ -> (
          match swift_objc_class_name_to_sil lang t.qualified_name.enclosing_class with
          | Some (`Regular class_name) when Lang.is_swift lang ->
              SilProcname.Swift (SwiftProcname.mk_class_method class_name mangled)
              |> tenv_method ?llvm_offset
          | Some (`Regular class_name) ->
              (* Objective-C case *)
              let name = Mangled.to_string mangled in
              let objc_method_kind = get_method_kind t.qualified_name in
              SilProcname.ObjC_Cpp
                (SilProcname.ObjC_Cpp.make class_name name objc_method_kind SilTyp.NoTemplate [])
              |> tenv_method ?llvm_offset
          | Some `Builtin ->
              let builtin =
                SwiftProcname.builtin_from_string method_name
                |> Option.value_or_thunk ~default:(fun () ->
                    L.internal_error "Textual: Swift: unknown builtin %s, using NonDet in %a@\n"
                      method_name Textual.SourceFile.pp sourcefile ;
                    SwiftProcname.NonDet )
              in
              SilProcname.Swift (SwiftProcname.mk_builtin builtin) |> tenv_method ?llvm_offset
          | None ->
              L.die InternalError "unexpected case" ) )
    | ObjectiveC ->
        L.die InternalError "ObjectiveC not supported yet"


  let to_sil ?decls_env lang sourcefile t : Procname.t =
    let m = to_sil_tenv ?decls_env lang sourcefile t in
    m.name


  let call_to_sil ?decls_env (lang : Lang.t) sourcefile (callsig : ProcSig.t) t : SilProcname.t =
    match lang with
    | Java | Python | C | Rust | Swift | ObjectiveC ->
        to_sil ?decls_env lang sourcefile t
    | Hack when Option.is_some t.formals_types ->
        to_sil ?decls_env lang sourcefile t
    | Hack ->
        (* When we translate function calls in Hack, the ProcDecl we get from TextualDecls may have
           unknown args. In such case we need to conjure up a procname with the arity matching that
           of the call site signature. This way we'll be able to match a particular overload of the
           procname with its definition from a different translation unit during the analysis
           phase. *)
        let arity = ProcSig.arity callsig in
        let class_name = hack_class_name_to_sil t.qualified_name.enclosing_class in
        let function_name = t.qualified_name.name.value in
        Procname.make_hack ~class_name ~function_name ~arity
end

module FieldDeclBridge = struct
  open FieldDecl

  (* whether a field is weak: a Swift field says so ([.weak]); clang names every field of an
     Objective-C class weak or not as its property is [weak] or not (cField_decl.ml
     build_sil_field), and an access to it by the field the class has (cTrans.ml, the field of a
     member access); a C/C++ field is neither (CType_decl.ml get_record_fields) *)
  let to_sil lang field =
    let class_name = TypeNameBridge.to_sil lang field.qualified_name.enclosing_class in
    let is_weak =
      if Lang.is_swift lang then Some (List.exists field.attributes ~f:Attr.is_weak)
      else if SilTyp.Name.is_objc_class class_name then
        Some (List.exists field.attributes ~f:Attr.is_objc_weak)
      else None
    in
    SilFieldname.make ?is_weak class_name field.qualified_name.name.value
end

(** the SIL annotations written as [.annot] attributes of a result or formal type, a field or a
    struct, with their parameters: [.annot = "GuardedBy"("mu")] *)
let annotations_of lang attributes : Annot.Item.t =
  let rec value : Textual.annot_value -> Annot.value = function
    | AnnotStr str ->
        Annot.Str str
    | AnnotBool b ->
        Annot.Bool b
    | AnnotEnum (tname, value) ->
        Annot.Enum {class_typ= SilTyp.mk_struct (TypeNameBridge.to_sil lang tname); value}
    | AnnotClass typ ->
        Annot.Class (TypBridge.to_sil lang typ)
    | AnnotArray values ->
        Annot.Array (List.map values ~f:value)
    | AnnotNested (class_name, params) ->
        Annot.Annot (annot class_name params)
  and annot class_name params : Annot.t =
    { class_name
    ; parameters=
        List.map params ~f:(fun ({param_name; param_value} : Textual.annot_param) ->
            {Annot.name= param_name; value= value param_value} ) }
  in
  List.filter_map attributes ~f:Attr.find_annot_with_params
  |> List.map ~f:(fun (class_name, params) -> annot class_name params)


module StructBridge = struct
  open Struct

  let to_hack_class_info decls_env typ =
    TextualDecls.get_struct decls_env typ
    |> Option.value_map ~default:SilStruct.ClassInfo.NoInfo ~f:(fun {Textual.Struct.attributes} ->
        let has ~f = List.find ~f attributes |> Option.is_some in
        let kind =
          if has ~f:Textual.Attr.is_interface then SilStruct.Interface
          else if has ~f:Textual.Attr.is_trait then SilStruct.Trait
          else if has ~f:Textual.Attr.is_abstract then SilStruct.AbstractClass
          else if has ~f:Textual.Attr.is_alias then SilStruct.Alias
          else SilStruct.Class
        in
        SilStruct.ClassInfo.HackClassInfo kind )


  (* the location written after the declaration of a Java class, its position in its source file
     ([JavaClassInfo.loc]); a class without one has none, as a class whose location the Java
     frontend cannot find (the parser keeps a struct's location only when one is written). Textual
     does not carry the kind of a Java class: it reads back as a normal class, which the readers of
     the kind do not tell apart from a class without information. *)
  let to_java_class_info sourcefile attributes (loc : Location.t) =
    (* an interface is [.kind = "interface"] and an abstract class [.abstract] *)
    let kind : SilStruct.java_class_kind =
      if List.exists attributes ~f:Attr.is_interface then Interface
      else if List.exists attributes ~f:Attr.is_abstract then AbstractClass
      else NormalClass
    in
    match (loc, kind) with
    | (Known _ | Macro _), _ ->
        Some
          (SilStruct.ClassInfo.JavaClassInfo {kind; loc= Some (LocationBridge.to_sil sourcefile loc)}
          )
    | Unknown, (Interface | AbstractClass) ->
        Some (SilStruct.ClassInfo.JavaClassInfo {kind; loc= None})
    | Unknown, NormalClass ->
        None


  (** For Hack, [supers] contains the optional parent class but also all used traits. During method
      resolution, we have to look up in a reverse order, and traits always come before the parent
      class. Therefore we keep [supers] as reverse to perform an efficient lookup. *)
  let rev_hack_supers lang supers = match lang with Lang.Hack -> List.rev supers | _ -> supers

  let field_to_sil lang ({FieldDecl.typ; attributes} as fdecl : FieldDecl.t) : SilStruct.field =
    let annot =
      List.filter_map attributes ~f:(fun attr ->
          if Attr.is_abstract attr then Some Annot.abstract
          else if Attr.is_final attr then Some Annot.final
          else None )
      @ annotations_of lang attributes
    in
    (* the attributes of an Objective-C property's field, in the order they are written *)
    let objc_property_attributes =
      List.filter_map attributes ~f:(fun attr : SilStruct.objc_property_attribute option ->
          if Attr.is_objc_copy attr then Some Copy
          else if Attr.is_objc_strong attr then Some Strong
          else if Attr.is_objc_weak attr then Some Weak
          else None )
    in
    { SilStruct.name= FieldDeclBridge.to_sil lang fdecl
    ; typ= TypBridge.to_sil lang ~attrs:attributes typ
    ; annot
    ; objc_property_attributes }


  (* the SIL name of a class written as the text of a type argument *)
  let type_name_of_text lang text =
    match TypeNameBridge.parse_template_args text with
    | Some [TemplateArg.Type typ] -> (
      match (!TypeNameBridge.template_arg_typ_to_sil lang typ).desc with
      | Tstruct name ->
          Some name
      | _ ->
          None )
    | _ ->
        None


  (* a protocol an Objective-C class adopts: the name of a class, or [protocol P], or else the text
     of a type argument (TextualOfSil.StructBridge.objc_attributes) *)
  let objc_protocol_to_sil lang text =
    if String.is_prefix text ~prefix:"<" then type_name_of_text lang text
    else
      match String.chop_prefix text ~prefix:TypeNameBridge.objc_protocol_prefix with
      | Some name ->
          Some (SilTyp.Name.Objc.protocol_from_qual_name (qualified_cpp_name_of_plain_name name))
      | None ->
          Some (SilTyp.Name.Objc.from_qual_name (qualified_cpp_name_of_plain_name text))


  (* a method an Objective-C interface declares (Attr.mk_objc_exported) *)
  let objc_exported_to_sil lang values =
    let open IOption.Let_syntax in
    match values with
    | kind :: method_name :: class_name :: parameters ->
        let* kind : SilProcname.ObjC_Cpp.kind =
          match kind with
          | "instance" ->
              Some SilProcname.ObjC_Cpp.ObjCInstanceMethod
          | "class" ->
              Some SilProcname.ObjC_Cpp.ObjCClassMethod
          | _ ->
              None
        in
        let* class_name = type_name_of_text lang class_name in
        let+ parameters =
          List.map parameters ~f:(fun parameter ->
              if String.is_empty parameter then Some None
              else Option.map (type_name_of_text lang parameter) ~f:Option.some )
          |> Option.all
        in
        SilProcname.ObjC_Cpp
          (SilProcname.ObjC_Cpp.make class_name method_name kind SilTyp.NoTemplate parameters)
    | _ ->
        None


  (* the records clang predefines for [id] and [Class] (CType_decl.add_predefined_objc_types),
     which an Objective-C++ module reads back as C++ classes *)
  let is_builtin_objc_record ({name= {value}; args} : Textual.TypeName.t) =
    List.is_empty args && List.mem ["objc_object"; "objc_class"] value ~equal:String.equal


  let to_sil lang decls_env tenv proc_entries source_file {name; supers; fields; attributes; loc} =
    let textual_name = name in
    let name = TypeNameBridge.to_sil lang name in
    let class_info =
      match lang with
      | Textual.Lang.Hack ->
          Some (to_hack_class_info decls_env textual_name)
      | Textual.Lang.Java ->
          to_java_class_info (TextualDecls.source_file decls_env) attributes loc
      | Textual.Lang.C -> (
          (* what clang found about a class, written only when it holds *)
          let is_trivially_copyable = List.exists attributes ~f:Attr.is_trivially_copyable in
          let has_no_move_operations = List.exists attributes ~f:Attr.is_no_move_operations in
          let cpp_class_info =
            Some (SilStruct.ClassInfo.CppClassInfo {is_trivially_copyable; has_no_move_operations})
          in
          if is_trivially_copyable || has_no_move_operations then cpp_class_info
          else
            (* when neither holds, clang still gives every C struct, union and C++ class it defines
               a class info; Objective-C classes and protocols, and the records it predefines for
               [id] and [Class], get none *)
            match name with
            | (CStruct _ | CUnion _ | CppClass _) when not (is_builtin_objc_record textual_name) ->
                cpp_class_info
            | _ ->
                None )
      | _ ->
          None
    in
    let supers = rev_hack_supers lang supers in
    let supers = List.map supers ~f:(TypeNameBridge.to_sil lang) in
    (* the methods of a class, in the order the module names them. In C++ a declared method is a
       member of its class too (the clang frontend lists the class's declared methods, defined or
       not): a constructor the module only declares is what the Pulse models look up. The
       destructor the clang frontend adds for the members ([__infer_inner_destructor_]) is not one
       of the class's methods. Other languages keep the defined procedures, and in Java the
       declarations that say they are methods of their class ([.member]): a declaration may name
       its callee by the class of the receiver, not by the class that has the method. *)
    let methods =
      List.filter_map proc_entries ~f:(fun proc_entry ->
          match (proc_entry : TextualDecls.ProcEntry.t) with
          | Desc proc ->
              Some proc.procdecl
          | Decl procdecl
            when Lang.is_c lang
                 || (Lang.equal lang Java && List.exists procdecl.attributes ~f:Attr.is_member) ->
              Some procdecl
          | Decl _ ->
              None )
      (* a procedure in a class that is none of its methods ([.member = "no"]) *)
      |> List.filter ~f:(fun (procdecl : ProcDecl.t) ->
          not (List.exists procdecl.attributes ~f:Attr.is_not_member) )
      |> List.map
           ~f:
             (ProcDeclBridge.to_sil_tenv ~decls_env lang
                (Textual.SourceFile.create (SilSourceFile.to_string source_file)) )
      |> List.filter ~f:(fun ({name} : SilStruct.tenv_method) ->
          match name with
          | Procname.ObjC_Cpp cpp_name ->
              not (Procname.ObjC_Cpp.is_inner_destructor cpp_name)
          | _ ->
              true )
      |> List.fold ~init:(Procname.Set.empty, []) ~f:(fun (seen, rev_methods) m ->
          let name = SilStruct.name_of_tenv_method m in
          if Procname.Set.mem name seen then (seen, rev_methods)
          else (Procname.Set.add name seen, m :: rev_methods) )
      |> snd |> List.rev
    in
    (* a Java class's static fields are [.static] *)
    let statics, fields =
      List.partition_tf fields ~f:(fun ({attributes} : FieldDecl.t) ->
          List.exists attributes ~f:Attr.is_static )
    in
    let fields = List.map fields ~f:(field_to_sil lang) in
    let statics = List.map statics ~f:(field_to_sil lang) in
    let annots =
      List.filter_map attributes ~f:(fun attr ->
          if Attr.is_final attr then Some Annot.final else None )
      @ annotations_of lang attributes
    in
    (* the Java frontend records no source file for a class (only clang does, for incremental
       analysis); a Java class read back from Textual must not get one either. A C/C++ struct
       declared in another file than the module's (a header) names that file. *)
    let source_file =
      match lang with
      | Lang.Java ->
          None
      | _ when SilTyp.Name.is_objc_protocol name ->
          (* nor for an Objective-C protocol (objcProtocol_decl.ml protocol_decl) *)
          None
      | _ ->
          List.find_map attributes ~f:(fun ({name; values} : Attr.t) ->
              match values with
              | [path] when String.equal name "source_file" ->
                  Some (SilSourceFile.create ~check_abs_path:false path)
              | _ ->
                  None )
          |> Option.value ~default:source_file |> Option.some
    in
    (* every field named: a field added to [Struct.t] is a compile error here. Tenv.mk_struct takes
       the fields from [~default] (and sorts a Java class's); its class info and source file come
       from their own arguments. *)
    let struct_ : SilStruct.t =
      { fields
      ; statics
      ; supers
      ; objc_protocols=
          List.find_map attributes ~f:Attr.find_objc_protocols
          |> Option.value ~default:[]
          |> List.filter_map ~f:(objc_protocol_to_sil lang)
      ; methods
      ; exported_objc_methods=
          List.filter_map attributes ~f:Attr.find_objc_exported
          |> List.filter_map ~f:(objc_exported_to_sil lang)
      ; annots
      ; class_info= Option.value class_info ~default:SilStruct.ClassInfo.NoInfo
      ; dummy= false
      ; source_file }
    in
    Tenv.mk_struct tenv ~default:struct_ ?class_info ?source_file name |> ignore
end

(* a variable a C++ lambda captures, from its [.captured] attribute: a variable of the procedure
   [pname], as the clang frontend names those of a closure (the procedure that builds it) and of
   the lambda's [operator()] *)
let captured_name ~plain ~mangled =
  match
    String.chop_prefix mangled ~prefix:(plain ^ "{")
    |> Option.bind ~f:(String.chop_suffix ~suffix:"}")
  with
  | Some inner ->
      Mangled.mangled plain inner
  | None ->
      Mangled.from_string plain


(* the procedure a captured variable is of, when it is not the procedure described ([of=]) *)
let captured_owner ~proc_of_name attr =
  List.find_map (Attr.get_captured_extras attr) ~f:(fun (key, value) ->
      if String.equal key "of" then Option.bind value ~f:proc_of_name else None )


let captured_var_of_attribute ~proc_of_name ~file lang pname attr : CapturedVar.t option =
  let open IOption.Let_syntax in
  let* plain, mangled, by_ref, typ = Attr.get_captured attr in
  let pname = Option.value (captured_owner ~proc_of_name attr) ~default:pname in
  (* what an Objective-C block's capture also records (Attr.get_captured_extras) *)
  let extras = Attr.get_captured_extras attr in
  let find key = List.find_map extras ~f:(fun (k, v) -> Option.some_if (String.equal k key) v) in
  let value key = Option.join (find key) in
  let type_of_text text =
    match TypeNameBridge.parse_template_args text with
    | Some [TemplateArg.Type typ] ->
        Some (!TypeNameBridge.template_arg_typ_to_sil lang typ)
    | _ ->
        None
  in
  let captured_from : CapturedVar.captured_info option =
    let* line_col = value "from" in
    let* line, col = String.lsplit2 line_col ~on:':' in
    let* line = Int.of_string_opt line in
    let+ col = Int.of_string_opt col in
    let file =
      Option.value_map (value "from_file") ~default:file
        ~f:(SilSourceFile.create ~check_abs_path:false)
    in
    let macro_file_opt, macro_line =
      match Option.bind (value "from_macro") ~f:(String.rsplit2 ~on:':') with
      | Some (macro_file, macro_line) ->
          ( Some (SilSourceFile.create ~check_abs_path:false macro_file)
          , Int.of_string_opt macro_line |> Option.value ~default:(-1) )
      | None ->
          (None, -1)
    in
    { CapturedVar.loc= {BaseLocation.line; col; file; macro_file_opt; macro_line}
    ; is_formal= Option.bind (value "formal") ~f:proc_of_name }
  in
  let context_info : CapturedVar.context_info option =
    Option.map (find "context") ~f:(fun _ ->
        { CapturedVar.is_checked_for_null= Option.is_some (find "checked_for_null")
        ; is_internal_pointer_of= Option.bind (value "internal_pointer_of") ~f:type_of_text } )
  in
  let name = captured_name ~plain ~mangled in
  match TypeNameBridge.parse_template_args typ with
  | Some [TemplateArg.Type typ] ->
      Some
        { CapturedVar.pvar= SilPvar.mk name pname
        ; typ= !TypeNameBridge.template_arg_typ_to_sil lang typ
        ; capture_mode= (if by_ref then ByReference else ByValue)
        ; captured_from
        ; context_info }
  | _ ->
      None


(* the procedure a module declares or defines of the printed name [name] (an Objective-C block's
   [.block_passed_to], the [formal=] of its capture) *)
let proc_of_name ~decls_env lang sourcefile name =
  TextualDecls.fold_procdecls decls_env ~init:None ~f:(fun found (decl : ProcDecl.t) ->
      match found with
      | Some _ ->
          found
      | None when String.equal (F.asprintf "%a" QualifiedProcName.pp decl.qualified_name) name ->
          Some (ProcDeclBridge.to_sil ~decls_env lang sourcefile decl)
      | None ->
          None )


module ExpBridge = struct
  open Exp

  let to_sil lang sourcefile decls_env procname exp =
    let rec aux e : SilExp.t =
      match e with
      | Var id ->
          Var (IdentBridge.to_sil id)
      | Load _ ->
          L.die InternalError "to_sil conversion on Load expression should never happen"
      | Lvar name ->
          let pvar : SilPvar.t =
            match TextualDecls.get_global decls_env name with
            | Some global ->
                GlobalBridge.to_sil ~lang global
            | None ->
                let mangled = VarName.to_mangled name in
                (* a variable an Objective-C block captures is of the procedure that builds it *)
                let owner =
                  List.find_map procname.ProcDecl.attributes ~f:(fun attr ->
                      match Attr.get_captured attr with
                      | Some (plain, captured_mangled, _, _)
                        when Mangled.equal (captured_name ~plain ~mangled:captured_mangled) mangled
                        ->
                          captured_owner
                            ~proc_of_name:(proc_of_name ~decls_env lang sourcefile)
                            attr
                      | _ ->
                          None )
                in
                let pname =
                  match owner with
                  | Some owner ->
                      owner
                  | None ->
                      ProcDeclBridge.to_sil ~decls_env lang sourcefile procname
                in
                SilPvar.mk mangled pname
          in
          Lvar pvar
      | Field {exp; field} -> (
        match TextualDecls.get_fielddecl decls_env field with
        | None when TypeName.equal field.enclosing_class TypeName.wildcard ->
            Lfield
              ( {exp= aux exp; is_implicit= false}
              , wildcard_sil_fieldname lang field.name.value
              , SilTyp.mk SilTyp.Tvoid )
        | None ->
            L.die InternalError "field %a.%a has not been declared" TypeName.pp
              field.enclosing_class FieldName.pp field.name
        | Some field ->
            (* as in SIL, the type of a field offset is the type of the struct it is a field of *)
            Lfield
              ( {exp= aux exp; is_implicit= false}
              , FieldDeclBridge.to_sil lang field
              , TypBridge.to_sil lang (Typ.Struct field.qualified_name.enclosing_class) ) )
      | Index (exp1, exp2) ->
          Lindex (aux exp1, aux exp2)
      | Const const ->
          Const (ConstBridge.to_sil lang const)
      | If _ ->
          L.die InternalError
            "If expression must have been removed by TextualTransform before generating SIL \
             expression"
      | Call {proc; args= [Typ typ; exp]} when ProcDecl.is_cast_builtin proc ->
          Cast (TypBridge.to_sil lang typ, aux exp)
      | Call {proc; args= Typ typ :: rest} when ProcDecl.is_sizeof_builtin proc ->
          (* the verifier checked the arguments: [__sil_sizeof(<T>[, nbytes[, dynamic_length]])] *)
          let nbytes, dynamic_length =
            match rest with
            | [] ->
                (None, None)
            | [Const (Int n)] ->
                (Some (Z.to_int n), None)
            | [nbytes; length] ->
                ( (match nbytes with Const (Int n) -> Some (Z.to_int n) | _ -> None)
                , Some (aux length) )
            | _ ->
                L.die InternalError "unexpected arguments of __sil_sizeof"
          in
          Sizeof
            { typ= TypBridge.to_sil lang typ
            ; nbytes
            ; dynamic_length
            ; subtype= Subtype.exact
            ; nullable= false }
      | Call {proc; args= [exp]} when ProcDecl.is_exn_builtin proc ->
          Exn (aux exp)
      | Call {proc; args= [Const (Str name)]} when ProcDecl.is_class_const_builtin proc ->
          SilExp.Const (SilConst.Cclass (SilIdent.string_to_name name))
      | Call {proc; args= [Typ _; Var id]} when ProcDecl.is_unassigned_builtin proc ->
          (* the ident that no instruction assigns, as natively *)
          Var (IdentBridge.to_sil id)
      | Call {proc; args= [Const (Str name)]} when ProcDecl.is_cfun_builtin proc ->
          (* the address of a C function: the conversion writes the function's unique name, for a
             static function [plain{crc}], and declares it with its [.plain_name], from which its
             procname is rebuilt *)
          let declared =
            TextualDecls.fold_procdecls decls_env ~init:None
              ~f:(fun found (procdecl : ProcDecl.t) ->
                match (found, procdecl.qualified_name) with
                | None, {enclosing_class= TopLevel; name= {value}}
                  when String.equal value name
                       && List.exists procdecl.attributes ~f:(fun attr ->
                           Option.is_some (Attr.get_plain_name attr) ) ->
                    Some procdecl
                | _ ->
                    found )
          in
          let pname =
            match declared with
            | Some procdecl ->
                ProcDeclBridge.to_sil ~decls_env lang sourcefile procdecl
            | None ->
                SilProcname.C (SilProcname.C.from_string name)
          in
          Const (SilConst.Cfun pname)
      | Call {proc; args} -> (
          let nb_args = List.length args in
          let procsig = Exp.call_sig proc nb_args (TextualDecls.lang decls_env) in
          match
            ( TextualDecls.get_procdecl decls_env procsig nb_args
            , ProcDecl.to_unop proc
            , ProcDecl.to_binop proc
            , args )
          with
          | Some _, None, None, _ ->
              (* TODO(arr): expression locations *)
              let loc = Location.Unknown in
              let msg = lazy (F.asprintf "%a contains a call inside a sub-expression" pp exp) in
              raise (TextualTransformError [{loc; msg}])
          | None, Some unop, None, [exp] ->
              UnOp (unop, aux exp, Some (TypBridge.to_sil lang Int)) (* FIXME: fix the typ *)
          | None, None, Some binop, [exp1; exp2] ->
              BinOp (binop, aux exp1, aux exp2)
          | _, _, _, _ ->
              L.die InternalError "Internal error: procname %a has an unexpected property"
                QualifiedProcName.pp proc
          (* FIXME: transform instruction to put call at head of expressions *) )
      | Typ _ ->
          L.die InternalError
            "Internal error: type expressions should not appear outside builtins, proc: %a, exp: %a"
            ProcDecl.pp procname Exp.pp exp
      | Closure {proc} when Lang.is_swift lang ->
          let name =
            SilProcname.Swift
              (SwiftProcname.mk_function
                 (Mangled.from_string (ProcName.to_string proc.QualifiedProcName.name)) )
          in
          SilExp.Closure {name; captured_vars= []}
      | Closure {proc; captured; attributes} when Lang.is_c lang ->
          (* a C++ lambda: the procedure is the lambda's [operator()], declared or defined in the
             module; each captured value has a [.captured] attribute, in the same order *)
          let name =
            TextualDecls.fold_procdecls decls_env ~init:None ~f:(fun found (decl : ProcDecl.t) ->
                match found with
                | Some (_ : ProcDecl.t) ->
                    found
                | None when QualifiedProcName.equal decl.qualified_name proc ->
                    Some decl
                | None ->
                    None )
            |> Option.value_map
                 ~default:(SilProcname.from_string_c_fun (ProcName.to_string proc.name))
                 ~f:(ProcDeclBridge.to_sil ~decls_env lang sourcefile)
          in
          let caller = ProcDeclBridge.to_sil ~decls_env lang sourcefile procname in
          let captured_var exp attr =
            match
              captured_var_of_attribute
                ~proc_of_name:(proc_of_name ~decls_env lang sourcefile)
                ~file:(SourceFile.file sourcefile) lang caller attr
            with
            | Some captured_var ->
                (aux exp, captured_var)
            | None ->
                L.die InternalError "a captured value of a C++ lambda has no valid [.captured]"
          in
          let captured_attributes =
            List.filter attributes ~f:(fun attr -> Option.is_some (Attr.get_captured attr))
          in
          let captured_vars =
            match List.map2 captured captured_attributes ~f:captured_var with
            | Ok captured_vars ->
                captured_vars
            | Unequal_lengths ->
                L.die InternalError "a C++ lambda has %d captured values and %d [.captured]"
                  (List.length captured) (List.length captured_attributes)
          in
          SilExp.Closure {name; captured_vars}
      | Closure _ | Apply _ ->
          L.die InternalError "Internal error: closures should not appear inside sub-expressions"
    in
    aux exp
end

(* The SIL call flags of a call, other than [cf_virtual] (a virtual call has its own syntax): one
   attribute without values per flag that is set, written before the callee, and one [.annot]
   attribute per annotation of [cf_caller_ret_annots] (written by TextualOfSil, which converts
   annotations). *)
module CallFlagAttributes = struct
  let flags : (string * (CallFlags.t -> bool) * (CallFlags.t -> CallFlags.t)) list =
    [ ("assign_last", (fun f -> f.cf_assign_last_arg), fun f -> {f with cf_assign_last_arg= true})
    ; ( "injected"
      , (fun f -> f.cf_injected_destructor)
      , fun f -> {f with cf_injected_destructor= true} )
    ; ( "return_null_checked"
      , (fun f -> f.cf_return_null_checked)
      , fun f -> {f with cf_return_null_checked= true} )
    ; ( "optional_value_caught"
      , (fun f -> f.cf_optional_value_caught)
      , fun f -> {f with cf_optional_value_caught= true} )
    ; ("interface", (fun f -> f.cf_interface), fun f -> {f with cf_interface= true})
    ; ("objc_block", (fun f -> f.cf_is_objc_block), fun f -> {f with cf_is_objc_block= true})
    ; ( "objc_getter_setter"
      , (fun f -> f.cf_is_objc_getter_setter)
      , fun f -> {f with cf_is_objc_getter_setter= true} ) ]


  let of_sil (call_flags : CallFlags.t) =
    List.filter_map flags ~f:(fun (name, is_set, _) ->
        Option.some_if (is_set call_flags) (Attr.mk name) )


  (** the flags the attributes of a call name, on top of [init], or the attribute that names none *)
  let to_sil lang ~init (attributes : Attr.t list) =
    List.fold_result attributes ~init ~f:(fun (call_flags : CallFlags.t) (attr : Attr.t) ->
        match
          List.find flags ~f:(fun (name, _, _) ->
              String.equal name attr.name && List.is_empty attr.values )
        with
        | Some (_, _, set) ->
            Ok (set call_flags)
        | None when Option.is_some (Attr.find_annot attr) ->
            Ok
              { call_flags with
                cf_caller_ret_annots= call_flags.cf_caller_ret_annots @ annotations_of lang [attr]
              }
        | None ->
            Error attr )
end

(* The attributes of a prune: [.false] on the else-branch of its condition, and the kind of the
   condition by the name of its [Sil.if_kind]. The then-branch of an [if] has none. *)
module PruneAttributes = struct
  let kinds : (string * Sil.if_kind) list =
    [ ("bexp", Ik_bexp)
    ; ("compexch", Ik_compexch)
    ; ("dowhile", Ik_dowhile)
    ; ("for", Ik_for)
    ; ("if", Ik_if)
    ; ("land_lor", Ik_land_lor)
    ; ("while", Ik_while)
    ; ("switch", Ik_switch)
    ; ("switch_exhaustive_fallback", Ik_switch_exhaustive_fallback) ]


  let else_branch = "false"

  let of_sil ~is_then_branch (if_kind : Sil.if_kind) =
    let branch = if is_then_branch then [] else [Attr.mk else_branch] in
    let kind =
      match if_kind with
      | Ik_if ->
          []
      | _ ->
          List.find_map_exn kinds ~f:(fun (name, kind) ->
              Option.some_if (Sil.equal_if_kind kind if_kind) name )
          |> Attr.mk |> List.return
    in
    branch @ kind


  (** the branch and the kind the attributes of a prune name, or the attribute that names neither *)
  let to_sil (attributes : Attr.t list) =
    List.fold_result attributes ~init:(true, Sil.Ik_if)
      ~f:(fun (is_then_branch, if_kind) (attr : Attr.t) ->
        if not (List.is_empty attr.values) then Error attr
        else if String.equal attr.name else_branch then Ok (false, if_kind)
        else
          match List.Assoc.find kinds ~equal:String.equal attr.name with
          | Some if_kind ->
              Ok (is_then_branch, if_kind)
          | None ->
              Error attr )
end

(* The kind of a SIL node, as attributes of its Textual label, when it is neither the default
   [Stmt_node MethodBody] nor a kind the Textual syntax already gives: [#b3 .join:],
   [#b4 .stmt = "ConditionalStmtBranch":], [#b5 .stmt = "Call", "f":],
   [#b6 .stmt = "Destruction", "DestrScope":], [#b7 .skip = "GotoLabel_out":]. A prune node is
   known by its prune instructions, and the start, exit and exceptions-sink nodes are not printed. *)
module NodeKindAttributes = struct
  module N = SilProcdesc.Node

  let destruction_kinds : (string * N.destruction_kind) list =
    [ ("DestrBreakStmt", DestrBreakStmt)
    ; ("DestrContinueStmt", DestrContinueStmt)
    ; ("DestrFields", DestrFields)
    ; ("DestrGotoStmt", DestrGotoStmt)
    ; ("DestrReturnStmt", DestrReturnStmt)
    ; ("DestrScope", DestrScope)
    ; ("DestrTemporariesCleanup", DestrTemporariesCleanup)
    ; ("DestrVirtualBase", DestrVirtualBase) ]


  (* the statement kinds without an argument, by their SIL names *)
  let stmt_kinds : (string * N.stmt_nodekind) list =
    [ ("AssertionFailure", AssertionFailure)
    ; ("AtomicCompareExchangeBranch", AtomicCompareExchangeBranch)
    ; ("AtomicExpr", AtomicExpr)
    ; ("BetweenJoinAndExit", BetweenJoinAndExit)
    ; ("BinaryConditionalStmtInit", BinaryConditionalStmtInit)
    ; ("CallObjCNew", CallObjCNew)
    ; ("CaseStmt", CaseStmt)
    ; ("ClassCastException", ClassCastException)
    ; ("CompoundStmt", CompoundStmt)
    ; ("ConditionalStmtBranch", ConditionalStmtBranch)
    ; ("ConstructorInit", ConstructorInit)
    ; ("CXXDynamicCast", CXXDynamicCast)
    ; ("CXXNewExpr", CXXNewExpr)
    ; ("CXXStdInitializerListExpr", CXXStdInitializerListExpr)
    ; ("CXXTemporaryMarkerSet", CXXTemporaryMarkerSet)
    ; ("CXXTry", CXXTry)
    ; ("CXXTypeidExpr", CXXTypeidExpr)
    ; ("DeclStmt", DeclStmt)
    ; ("DefineBody", DefineBody)
    ; ("Erlang", Erlang)
    ; ("ExceptionHandler", ExceptionHandler)
    ; ("ExceptionsSink", ExceptionsSink)
    ; ("ExprWithCleanups", ExprWithCleanups)
    ; ("FinallyBranch", FinallyBranch)
    ; ("GCCAsmStmt", GCCAsmStmt)
    ; ("GenericSelectionExpr", GenericSelectionExpr)
    ; ("IfStmtBranch", IfStmtBranch)
    ; ("InitializeDynamicArrayLength", InitializeDynamicArrayLength)
    ; ("InitListExp", InitListExp)
    ; ("LoopBody", LoopBody)
    ; ("LoopIterIncr", LoopIterIncr)
    ; ("LoopIterInit", LoopIterInit)
    ; ("MethodBody", MethodBody)
    ; ("MonitorEnter", MonitorEnter)
    ; ("MonitorExit", MonitorExit)
    ; ("ObjCCPPThrow", ObjCCPPThrow)
    ; ("ObjCIndirectCopyRestoreExpr", ObjCIndirectCopyRestoreExpr)
    ; ("OutOfBound", OutOfBound)
    ; ("ReturnStmt", ReturnStmt)
    ; ("Skip", Skip)
    ; ("SwitchStmt", SwitchStmt)
    ; ("ThisNotNull", ThisNotNull)
    ; ("Throw", Throw)
    ; ("ThrowNPE", ThrowNPE)
    ; ("UnaryOperator", UnaryOperator) ]


  (* the names of the statement kinds that take a string *)
  let stmt_kinds_with_string : (string * (string -> N.stmt_nodekind)) list =
    [ ("BinaryOperatorStmt", fun s -> BinaryOperatorStmt s)
    ; ("Call", fun s -> Call s)
    ; ("MessageCall", fun s -> MessageCall s)
    ; ("Scope", fun s -> Scope s) ]


  let join = "join"

  let stmt = "stmt"

  let skip = "skip"

  let mk name values : Attr.t = {name; values; params= []; loc= Location.Unknown}

  let name_of l v ~equal =
    List.find_map_exn l ~f:(fun (name, v') -> Option.some_if (equal v v') name)


  let of_sil (kind : N.nodekind) =
    match kind with
    | Start_node | Exit_node | Prune_node _ | Stmt_node MethodBody ->
        []
    | Join_node ->
        [mk join []]
    | Skip_node reason ->
        [mk skip [reason]]
    | Stmt_node (BinaryOperatorStmt s) ->
        [mk stmt ["BinaryOperatorStmt"; s]]
    | Stmt_node (Call s) ->
        [mk stmt ["Call"; s]]
    | Stmt_node (MessageCall s) ->
        [mk stmt ["MessageCall"; s]]
    | Stmt_node (Scope s) ->
        [mk stmt ["Scope"; s]]
    | Stmt_node (Destruction d) ->
        [ mk stmt
            [ "Destruction"
            ; name_of destruction_kinds d ~equal:(fun a b ->
                  N.equal_nodekind (Stmt_node (Destruction a)) (Stmt_node (Destruction b)) ) ] ]
    | Stmt_node k ->
        [ mk stmt
            [name_of stmt_kinds k ~equal:(fun a b -> N.equal_nodekind (Stmt_node a) (Stmt_node b))]
        ]


  (** the kind the attributes of a label name, [None] when they name none, or the attribute that
      names no kind *)
  let to_sil (attributes : Attr.t list) =
    List.fold_result attributes ~init:None ~f:(fun kind (attr : Attr.t) ->
        let found : N.nodekind option =
          match (attr.name, attr.values) with
          | name, [] when String.equal name join ->
              Some Join_node
          | name, [reason] when String.equal name skip ->
              Some (Skip_node reason)
          | name, [k] when String.equal name stmt ->
              List.Assoc.find stmt_kinds ~equal:String.equal k
              |> Option.map ~f:(fun k -> N.Stmt_node k)
          | name, ["Destruction"; d] when String.equal name stmt ->
              List.Assoc.find destruction_kinds ~equal:String.equal d
              |> Option.map ~f:(fun d -> N.Stmt_node (Destruction d))
          | name, [k; s] when String.equal name stmt ->
              List.Assoc.find stmt_kinds_with_string ~equal:String.equal k
              |> Option.map ~f:(fun mk -> N.Stmt_node (mk s))
          | _ ->
              None
        in
        match (kind, found) with None, Some _ -> Ok found | _ -> Error attr )
end

(* as in the clang frontend: an instance method has [this] as an extra first formal, which is not
   one of its procname's parameters *)
let is_cpp_instance_method (sil_procname : SilProcname.t) (procdecl : ProcDecl.t) =
  match sil_procname with
  | ObjC_Cpp {kind= CPPMethod _ | CPPConstructor _ | CPPDestructor _; parameters} ->
      Int.equal
        (Option.value_map procdecl.formals_types ~default:0 ~f:List.length)
        (List.length parameters + 1)
  | _ ->
      false


module InstrBridge = struct
  open Instr

  (* A call to [__sil_metadata_<kind>] stands for the SIL metadata instruction of that kind (see
     [ProcDecl.sil_metadata_name]); its arguments are the instruction's operands. *)
  let metadata_to_sil lang sourcefile decls_env procname kind args textual_loc : Sil.instr_metadata
      =
    let loc = LocationBridge.to_sil sourcefile textual_loc in
    let bad_arguments () =
      textual_transformation_error textual_loc
        ( lazy
          (F.asprintf "unexpected arguments for the SIL metadata builtin %s: %a"
             (ProcDecl.sil_metadata_name kind).name.value (Pp.comma_seq Exp.pp) args ) )
    in
    let var exp : Var.t =
      match (exp : Exp.t) with
      | Lvar _ | Var _ -> (
        match ExpBridge.to_sil lang sourcefile decls_env procname exp with
        | SilExp.Lvar pvar ->
            Var.of_pvar pvar
        | SilExp.Var id ->
            Var.of_id id
        | _ ->
            bad_arguments () )
      | _ ->
          bad_arguments ()
    in
    let pvar exp =
      match Var.get_pvar (var exp) with Some pvar -> pvar | None -> bad_arguments ()
    in
    let int (exp : Exp.t) =
      match exp with Const (Int z) when Z.fits_int z -> Z.to_int z | _ -> bad_arguments ()
    in
    match (kind, args) with
    | "abstract", [] ->
        Abstract loc
    | "catch_entry", [try_id] ->
        CatchEntry {try_id= int try_id; loc}
    | "exit_scope", vars ->
        ExitScope (List.map vars ~f:var, loc)
    | "nullify", [pv] ->
        Nullify (pvar pv, loc)
    | "loop_back_edge", [header_id] ->
        LoopBackEdge {header_id= int header_id}
    | "loop_entry", [header_id] ->
        LoopEntry {header_id= int header_id}
    | "loop_exit", [header_id] ->
        LoopExit {header_id= int header_id}
    | "skip", [] ->
        Skip
    | "try_entry", [try_id] ->
        TryEntry {try_id= int try_id; loc}
    | "try_exit", [try_id] ->
        TryExit {try_id= int try_id; loc}
    | "unevaluated_mention", pvars ->
        UnevaluatedMention {pvars= List.map pvars ~f:pvar; loc}
    | "variable_lifetime_begins", pv :: Exp.Typ typ :: structured_binding ->
        let is_cpp_structured_binding =
          match structured_binding with
          | [] ->
              false
          | [flag] ->
              int flag <> 0
          | _ :: _ :: _ ->
              bad_arguments ()
        in
        VariableLifetimeBegins
          {pvar= pvar pv; typ= TypBridge.to_sil lang typ; loc; is_cpp_structured_binding}
    | _ ->
        bad_arguments ()


  (* the type an argument has of its own, in Textual: the type of the ident's load or call, of the
     variable whose address it is, or of the constant *)
  let arg_textual_type (ident_types, var_types) (exp : Exp.t) : Typ.t option =
    match exp with
    | Var id ->
        Ident.Map.find_opt id ident_types
    | Lvar var ->
        VarName.Map.find_opt var var_types |> Option.map ~f:Typ.mk_ptr
    | Const (Int _) ->
        Some Typ.Int
    | Const (Float _) ->
        Some Typ.Float
    | Const (Str _) ->
        Some (Typ.mk_ptr Typ.Int)
    | Const Null ->
        Some Typ.Null
    | Call {proc; args= [Typ typ; _]} when ProcDecl.is_cast_builtin proc ->
        Some typ
    | _ ->
        None


  (* the type of an extra argument of a C variadic call, which no formal gives *)
  let arg_type lang types exp : SilTyp.t option =
    arg_textual_type types exp |> Option.map ~f:(TypBridge.to_sil lang)


  (* the class of a C++ argument that points to a strict subclass of the class [formal] its callee
     takes: a receiver, or an argument converted from derived to base. The native call keeps the
     type of the argument's own expression (clang's derived-to-base conversion does not change it),
     but a callee declared from its first call takes the classes of that call's arguments, so every
     other call would read back with them. A class is a subclass by the supertypes the module
     declares; a cast between unrelated structs, which the native call types with the cast's type,
     is left to the formal. *)
  let own_subclass lang decls_env types textual_arg (formal : SilTyp.Name.t) =
    let rec derives visited (tname : TypeName.t) =
      (not (TypeName.Set.mem tname visited))
      && Option.exists (TextualDecls.get_struct decls_env tname) ~f:(fun ({supers} : Struct.t) ->
          List.exists supers ~f:(fun super ->
              SilTyp.Name.equal (TypeNameBridge.to_sil lang super) formal
              || derives (TypeName.Set.add tname visited) super ) )
    in
    let rec pointee_class (typ : Typ.t) =
      match typ with
      | Qualified (typ, _) ->
          pointee_class typ
      | Struct tname ->
          Some tname
      | _ ->
          None
    in
    match arg_textual_type types textual_arg with
    | Some (Ptr (pointee, _)) ->
        Option.filter (pointee_class pointee) ~f:(fun tname ->
            (not (SilTyp.Name.equal (TypeNameBridge.to_sil lang tname) formal))
            && derives TypeName.Set.empty tname )
    | _ ->
        None


  let c_vararg_type lang types exp =
    arg_type lang types exp |> Option.value ~default:TypBridge.c_mixed


  (* the type of an argument of a call to a C callee with unknown formals: its own, and [void*]
     for [null] *)
  let unknown_formal_arg_type lang types (exp : Exp.t) =
    match exp with Const Null -> TypBridge.c_mixed | _ -> c_vararg_type lang types exp


  (* the type the reader gives each argument [textual_args] of a call to [callee_procdecl], as
     [pname], before a type written in the call; [None] when the number of arguments does not fit
     the formals *)
  let call_arg_types lang decls_env ident_types ~pname
      (variadic_status : TextualDecls.variadic_status) procsig
      ({formals_types} as callee_procdecl : ProcDecl.t) (textual_args : Exp.t list) :
      SilTyp.t list option =
    (* a SIL builtin is polymorphic in what its pointer arguments point to, and its declaration
       is that of one of its calls: like the native capture, give such an argument its own
       pointer type. A [void*] formal declared from a call is the C conversion of that call
       ([__placement_new]'s storage), and the native call has it too. *)
    let own_pointer_types formal_types =
      if Lang.is_c lang && BuiltinDecl.is_declared pname then
        List.map2_exn formal_types textual_args ~f:(fun formal_typ textual_arg ->
            match arg_type lang ident_types textual_arg with
            | Some ({desc= Tptr _} as typ)
              when SilTyp.is_pointer formal_typ && not (SilTyp.is_pointer_to_void formal_typ) ->
                typ
            | _ ->
                formal_typ )
      else formal_types
    in
    (* clang passes a class by value as a reference to a copy: the callee's formal is a
       reference marked [.by_value], and the native call gives its argument, the address of the
       copy, the type of the class itself. Not the receiver of a method: [.by_value] also marks a
       receiver that a call site types as a reference, and the native call types it so. *)
    let by_value_record_types (annotated_formals : Typ.annotated list) formal_types =
      let skip_receiver = is_cpp_instance_method pname callee_procdecl in
      if Lang.is_c lang && Int.equal (List.length annotated_formals) (List.length formal_types) then
        List.mapi (List.zip_exn formal_types annotated_formals)
          ~f:(fun index ((formal_typ : SilTyp.t), ({attributes} : Typ.annotated)) ->
            match formal_typ.desc with
            | Tptr (({desc= Tstruct _} as record), (Pk_lvalue_reference | Pk_rvalue_reference))
              when List.exists attributes ~f:Attr.is_by_value
                   && not (Int.equal index 0 && skip_receiver) ->
                record
            | _ ->
                formal_typ )
      else formal_types
    in
    (* clang types an argument by its own expression. A const object passed where the callee
       takes a pointer to its class, as the receiver of a method called on a const object (the
       destructor of a const temporary), is a pointer to the const class in the native call; read
       back it took the callee's formal, a pointer to the class without const *)
    let own_const_class_types formal_types =
      if Lang.is_c lang then
        List.map2_exn formal_types textual_args ~f:(fun (formal_typ : SilTyp.t) textual_arg ->
            match (formal_typ.desc, arg_type lang ident_types textual_arg) with
            | Tptr (formal_class, Pk_pointer), Some ({desc= Tptr (own_class, Pk_pointer)} as own_typ)
              when SilTyp.is_struct formal_class
                   && (not (SilTyp.is_const formal_class.quals))
                   && SilTyp.equal own_class
                        { formal_class with
                          quals=
                            (let q = formal_class.quals in
                             SilTyp.mk_type_quals_exhaustive ~is_const:true
                               ~is_reference:(SilTyp.is_reference_on_source q)
                               ~is_restrict:(SilTyp.is_restrict q)
                               ~is_volatile:(SilTyp.is_volatile q) () ) } ->
                own_typ
            | _ ->
                formal_typ )
      else formal_types
    in
    let own_subclass_types formal_types =
      if Lang.is_c lang && not (BuiltinDecl.is_declared pname) then
        List.map2_exn formal_types textual_args ~f:(fun (formal_typ : SilTyp.t) textual_arg ->
            match formal_typ.desc with
            | Tptr (({desc= Tstruct formal} as pointee), kind) -> (
              match own_subclass lang decls_env ident_types textual_arg formal with
              | Some tname ->
                  let pointee : SilTyp.t =
                    {pointee with desc= Tstruct (TypeNameBridge.to_sil lang tname)}
                  in
                  ({formal_typ with desc= Tptr (pointee, kind)} : SilTyp.t)
              | None ->
                  formal_typ )
            | _ ->
                formal_typ )
      else formal_types
    in
    match formals_types with
    | None when Lang.is_c lang ->
        (* a C callee with unknown formals: each argument has its own type, as in the native
           call, from its ident's load or call, its [&var] or its constant; [void*] when it
           has none, and for [null] *)
        Some (List.map textual_args ~f:(unknown_formal_arg_type lang ident_types))
    | None ->
        let default_typ =
          match lang with
          | Lang.Hack ->
              (* Declarations with unknown formals are expected in Hack. Assume that unknown
                 formal types are *HackMixed. *)
              TypBridge.hack_mixed
          | Lang.Python ->
              (* Declarations with unknown formals are expected in Python. Assume that unknown
                 formal types are *PyObject. *)
              TypBridge.python_mixed
          | Lang.Swift ->
              (* Declarations with unknown formals are expected in Swift. Assume that unknown
                 formal types are *void. *)
              TypBridge.swift_mixed
          | Lang.Rust ->
              (* Declarations with unknown formals are expected in Rust. Assume that unknown
                 formal types are *void. *)
              TypBridge.rust_mixed
          | other ->
              L.die InternalError "Unexpected unknown formals outside of Hack/Python/C/Swift: %s"
                (Lang.to_string other)
        in
        Some (List.map textual_args ~f:(fun _ -> default_typ))
    | Some formals_types ->
        let annotated_formals = formals_types in
        let formals_types =
          List.map formals_types ~f:(fun ({typ; attributes} : Typ.annotated) ->
              TypBridge.to_sil lang ~attrs:attributes typ )
        in
        let formals_types =
          match variadic_status with
          | NotVariadic ->
              if TextualDecls.is_trait_method decls_env procsig then
                List.drop_last_exn formals_types
              else formals_types
          | Variadic variadic_type ->
              (* we may have too much arguments, and we then complete formal_args *)
              (* formals_args = [t1; ...; tn; variadic_type ] *)
              let n = List.length formals_types - 1 in
              let variadic_type = TypBridge.to_sil lang variadic_type in
              List.take formals_types n
              @ List.init (List.length textual_args - n) ~f:(fun _ -> variadic_type)
          | CVariadic ->
              let n = List.length formals_types in
              let pos = TextualDecls.c_vararg_position decls_env procsig n in
              let extras =
                List.sub textual_args ~pos ~len:(List.length textual_args - n)
                |> List.map ~f:(c_vararg_type lang ident_types)
              in
              List.take formals_types pos @ extras @ List.drop formals_types pos
        in
        if Int.equal (List.length formals_types) (List.length textual_args) then
          Some
            ( own_pointer_types formals_types
            |> by_value_record_types annotated_formals
            |> own_subclass_types |> own_const_class_types )
        else None


  let to_sil_without_call_flags ?(ident_types = (Ident.Map.empty, VarName.Map.empty)) lang decls_env
      procname i : Sil.instr =
    let sourcefile = TextualDecls.source_file decls_env in
    match i with
    | Let {exp= Call {proc; args}; loc} when Option.is_some (ProcDecl.sil_metadata_kind proc lang)
      ->
        let kind = Option.value_exn (ProcDecl.sil_metadata_kind proc lang) in
        Metadata (metadata_to_sil lang sourcefile decls_env procname kind args loc)
    | Load {typ= None; loc} ->
        let msg =
          lazy
            (F.asprintf "to_sil should come after type inference: %a in %a"
               (Instr.pp ~show_location:true) i ProcDecl.pp procname )
        in
        textual_transformation_error loc msg
    | Load {id; exp; typ= Some typ; loc} ->
        let typ = TypBridge.to_sil lang typ in
        (* [_ = load e], the dereference a frontend makes to check that [e] is not null, loads into
           the none identifier as natively *)
        let id = if Ident.is_discarded id then SilIdent.create_none () else IdentBridge.to_sil id in
        let e = ExpBridge.to_sil lang sourcefile decls_env procname exp in
        let loc = LocationBridge.to_sil sourcefile loc in
        Load {id; e; typ; loc}
    | Store {typ= None; loc} ->
        let msg =
          lazy
            (F.asprintf "to_sil should come after type inference: %a in %a"
               (Instr.pp ~show_location:true) i ProcDecl.pp procname )
        in
        textual_transformation_error loc msg
    | Store {exp1; typ= Some typ; exp2; loc} ->
        let e1 = ExpBridge.to_sil lang sourcefile decls_env procname exp1 in
        let typ = TypBridge.to_sil lang typ in
        let e2 = ExpBridge.to_sil lang sourcefile decls_env procname exp2 in
        let loc = LocationBridge.to_sil sourcefile loc in
        Store {e1; typ; e2; loc}
    | Prune {exp; attributes; loc= textual_loc} -> (
        let e = ExpBridge.to_sil lang sourcefile decls_env procname exp in
        let loc = LocationBridge.to_sil sourcefile textual_loc in
        match PruneAttributes.to_sil attributes with
        | Ok (is_then_branch, if_kind) ->
            Prune (e, loc, is_then_branch, if_kind)
        | Error attr ->
            textual_transformation_error textual_loc
              (lazy (Format.asprintf "unknown attribute %a on a prune" Attr.pp attr)) )
    | Let {id= None} ->
        L.die InternalError
          "to_sil should come after type transformation remove_effects_in_subexprs: %a in %a"
          (Instr.pp ~show_location:true) i Textual.SourceFile.pp sourcefile
    | Let {id= Some id; exp= Call {proc; args= [Typ typ]}; loc}
      when ProcDecl.is_allocate_object_builtin proc
           || ProcDecl.is_malloc_builtin proc
           || ProcDecl.is_swift_alloc_builtin proc ->
        let typ = TypBridge.to_sil lang typ in
        let sizeof =
          SilExp.Sizeof
            {typ; nbytes= None; dynamic_length= None; subtype= Subtype.exact; nullable= false}
        in
        let class_type = SilTyp.mk_ptr typ in
        let args = [(sizeof, class_type)] in
        let ret = IdentBridge.to_sil id in
        let loc = LocationBridge.to_sil sourcefile loc in
        let builtin_name =
          if ProcDecl.is_allocate_object_builtin proc then
            SilExp.Const (SilConst.Cfun BuiltinDecl.__new)
          else if ProcDecl.is_swift_alloc_builtin proc then
            SilExp.Const
              (SilConst.Cfun (Procname.Swift (SwiftProcname.mk_builtin SwiftProcname.SwiftAlloc)))
          else SilExp.Const (SilConst.Cfun BuiltinDecl.malloc)
        in
        Call ((ret, class_type), builtin_name, args, loc, CallFlags.default)
    | Let {id= Some id; exp= Call {proc; args= [Typ typ; dynamic_class_ptr_exp]}; loc}
      when ProcDecl.is_objc_alloc_builtin proc ->
        let alloc_lang = Lang.ObjectiveC in
        let typ = TypBridge.to_sil alloc_lang typ in
        let sizeof =
          SilExp.Sizeof
            {typ; nbytes= None; dynamic_length= None; subtype= Subtype.exact; nullable= false}
        in
        let class_type = SilTyp.mk_ptr typ in
        let dynamic_class_sil_exp =
          ExpBridge.to_sil lang sourcefile decls_env procname dynamic_class_ptr_exp
        in
        let args = [(sizeof, class_type); (dynamic_class_sil_exp, StdTyp.void_star)] in
        let ret = IdentBridge.to_sil id in
        let loc = LocationBridge.to_sil sourcefile loc in
        let builtin_name =
          SilExp.Const
            (SilConst.Cfun
               (Procname.Swift (SwiftProcname.mk_builtin SwiftProcname.ObjcAllocFromSwift)) )
        in
        Call ((ret, class_type), builtin_name, args, loc, CallFlags.default)
    | Let {id= Some id; exp= Call {proc; args= [exp]}; loc} when ProcDecl.is_free_builtin proc ->
        let ret = IdentBridge.to_sil id in
        let e = ExpBridge.to_sil lang sourcefile decls_env procname exp in
        let loc = LocationBridge.to_sil sourcefile loc in
        let builtin_free = SilExp.Const (SilConst.Cfun BuiltinDecl.free) in
        Call
          ( (ret, SilTyp.mk SilTyp.Tvoid)
          , builtin_free
          , [(e, SilTyp.mk SilTyp.Tvoid)]
          , loc
          , CallFlags.default )
    | Let {id= Some id; exp= Call {proc; args= exp :: _}; loc}
      when ProcDecl.is_assert_fail_builtin proc ->
        let ret = IdentBridge.to_sil id in
        let e = ExpBridge.to_sil lang sourcefile decls_env procname exp in
        let loc = LocationBridge.to_sil sourcefile loc in
        let builtin_assert_fail = SilExp.Const (SilConst.Cfun BuiltinDecl.__assert_fail) in
        Call
          ( (ret, SilTyp.mk SilTyp.Tvoid)
          , builtin_assert_fail
          , [(e, SilTyp.mk SilTyp.Tvoid)]
          , loc
          , CallFlags.default )
    | Let {id= Some id; exp= Call {proc; args= target :: Typ typ :: rest}; loc}
      when ProcDecl.is_instanceof_builtin proc ->
        let typ = TypBridge.to_sil lang typ in
        let nullable =
          match rest with
          | [] ->
              false
          | [Const (Int n)] ->
              Z.equal n Z.one
          | _ ->
              L.die InternalError "non-matching args to instanceof"
        in
        let sizeof =
          SilExp.Sizeof
            {typ; nbytes= None; dynamic_length= None; subtype= Subtype.subtypes_instof; nullable}
        in
        let target = ExpBridge.to_sil lang sourcefile decls_env procname target in
        let args = [(target, StdTyp.void_star); (sizeof, StdTyp.void)] in
        let ret = IdentBridge.to_sil id in
        let loc = LocationBridge.to_sil sourcefile loc in
        let builtin_instanceof = SilExp.Const (SilConst.Cfun BuiltinDecl.__instanceof) in
        Call ((ret, StdTyp.boolean), builtin_instanceof, args, loc, CallFlags.default)
    | Let {id= Some id; exp= Call {proc; args= [target; Typ typ]}; loc}
      when ProcDecl.is_checkcast_builtin proc ->
        (* a Java checkcast is the native [__cast(e, sizeof(T))], whose result type is [bool] *)
        let typ = TypBridge.to_sil lang typ in
        let sizeof =
          SilExp.Sizeof
            { typ
            ; nbytes= None
            ; dynamic_length= None
            ; subtype= Subtype.subtypes_cast
            ; nullable= false }
        in
        let target = ExpBridge.to_sil lang sourcefile decls_env procname target in
        let args = [(target, StdTyp.void_star); (sizeof, StdTyp.void)] in
        let ret = IdentBridge.to_sil id in
        let loc = LocationBridge.to_sil sourcefile loc in
        let builtin_cast = SilExp.Const (SilConst.Cfun BuiltinDecl.__cast) in
        Call ((ret, StdTyp.boolean), builtin_cast, args, loc, CallFlags.default)
    | Let {id= Some id; exp= Call {proc; args= Typ element_typ :: exp :: _}; loc}
      when ProcDecl.is_allocate_array_builtin proc ->
        let element_typ = TypBridge.to_sil lang element_typ in
        let typ = SilTyp.mk_array element_typ in
        let e = ExpBridge.to_sil lang sourcefile decls_env procname exp in
        let sizeof =
          SilExp.Sizeof
            {typ; nbytes= None; dynamic_length= Some e; subtype= Subtype.exact; nullable= false}
        in
        (* TODO(T133560394): check if we need to remove Array constructors in the type typ *)
        let class_type = SilTyp.mk_ptr typ in
        let args = [(sizeof, class_type)] in
        let ret = IdentBridge.to_sil id in
        let loc = LocationBridge.to_sil sourcefile loc in
        let builtin_new = SilExp.Const (SilConst.Cfun BuiltinDecl.__new_array) in
        Call ((ret, class_type), builtin_new, args, loc, CallFlags.default)
    | Let {id= Some id; exp= Call {proc; args= [Typ typ]}; loc}
      when QualifiedProcName.equal ProcDecl.lazy_class_initialize_builtin proc
           || ProcDecl.is_get_lazy_class_builtin proc ->
        let typ = TypBridge.to_sil lang typ in
        let sizeof =
          SilExp.Sizeof
            {typ; nbytes= None; dynamic_length= None; subtype= Subtype.exact; nullable= false}
        in
        let class_type = SilTyp.mk_ptr typ in
        let args = [(sizeof, class_type)] in
        let ret = IdentBridge.to_sil id in
        let loc = LocationBridge.to_sil sourcefile loc in
        let builtin =
          if QualifiedProcName.equal ProcDecl.lazy_class_initialize_builtin proc then
            SilExp.Const (Cfun BuiltinDecl.__lazy_class_initialize)
          else if ProcDecl.is_get_lazy_class_builtin proc then
            SilExp.Const (Cfun BuiltinDecl.__get_lazy_class)
          else L.die InternalError "should not happen because of the pattern-matching test"
        in
        (* TODO: we may want to use the class_of_class type here *)
        Call ((ret, class_type), builtin, args, loc, CallFlags.default)
    | Let {id= Some id; exp= Call {proc; args; kind; arg_types}; loc} ->
        let ret = IdentBridge.to_sil id in
        let procsig = Exp.call_sig proc (List.length args) (TextualDecls.lang decls_env) in
        let variadic_status, (callee_procdecl : ProcDecl.t) =
          match TextualDecls.get_procdecl decls_env procsig (List.length args) with
          | Some (variadic_flag, _, procdecl) ->
              (variadic_flag, procdecl)
          | None
            when QualifiedProcName.contains_wildcard proc
                 || QualifiedProcName.is_python_builtin proc
                 || QualifiedProcName.is_llvm_builtin proc
                 || QualifiedProcName.is_cross_lang proc
                 || ProcDecl.is_builtin proc lang ->
              let textual_ret_typ =
                (* Declarations with unknown formals are expected in Hack/Python/C. Assume that unknown
                   return types are *HackMixed/*PyObject/*void respectively. *)
                default_return_type lang loc
              in
              ( TextualDecls.NotVariadic
              , { ProcDecl.qualified_name= proc
                ; formals_types= None
                ; result_type= Typ.mk_without_attributes textual_ret_typ
                ; attributes= [] } )
          | None ->
              let msg =
                lazy
                  (F.asprintf
                     "no procdecl for %a the expression in %a should start with a regular call"
                     ProcSig.pp procsig (pp ~show_location:false) i )
              in
              raise (TextualTransformError [{loc; msg}])
        in
        let pname = ProcDeclBridge.call_to_sil ~decls_env lang sourcefile procsig callee_procdecl in
        let result_type =
          TypBridge.to_sil lang ~attrs:callee_procdecl.result_type.attributes
            callee_procdecl.result_type.typ
        in
        (* clang types a call by its expression: a call of a non-class type is a value, without
           top-level const, volatile or restrict, so [const int g()] is called as [int]. The
           callee's declared result keeps them. A class result and a reference keep the declared
           type. *)
        let result_type =
          if Lang.is_c lang && not (SilTyp.is_struct result_type || SilTyp.is_reference result_type)
          then
            { result_type with
              quals=
                SilTyp.mk_type_quals_exhaustive ~is_const:false ~is_volatile:false
                  ~is_restrict:false
                  ~is_reference:(SilTyp.is_reference_on_source result_type.quals)
                  () }
          else result_type
        in
        let textual_args = args in
        let args = List.map ~f:(ExpBridge.to_sil lang sourcefile decls_env procname) args in
        let args =
          match
            call_arg_types lang decls_env ident_types ~pname variadic_status procsig callee_procdecl
              textual_args
          with
          | Some types ->
              List.zip_exn args types
          | None ->
              L.die UserError "the call %a has been given a wrong number of arguments"
                (pp ~show_location:false) i
        in
        (* a type written after an argument is its type in the call: the native call's, which
           neither the formal nor the expression gives, such as the [void*] that C converts
           [__placement_new]'s storage to *)
        let args =
          match List.zip args arg_types with
          | Ok typed_args ->
              List.map typed_args ~f:(fun ((arg, typ), written) ->
                  (arg, Option.value_map written ~default:typ ~f:(TypBridge.to_sil lang)) )
          | Unequal_lengths ->
              args
        in
        let loc = LocationBridge.to_sil sourcefile loc in
        let cf_virtual = Exp.equal_call_kind kind Virtual in
        (* every field named; the attributes of the call set the others (CallFlagAttributes) *)
        let cflag =
          let default = CallFlags.default in
          { CallFlags.cf_assign_last_arg= default.cf_assign_last_arg
          ; cf_injected_destructor= default.cf_injected_destructor
          ; cf_interface= default.cf_interface
          ; cf_is_objc_block= default.cf_is_objc_block
          ; cf_is_objc_getter_setter= default.cf_is_objc_getter_setter
          ; cf_virtual
          ; cf_return_null_checked= default.cf_return_null_checked
          ; cf_optional_value_caught= default.cf_optional_value_caught
          ; cf_caller_ret_annots= default.cf_caller_ret_annots }
        in
        Call ((ret, result_type), Const (Cfun pname), args, loc, cflag)
    | Let {exp= Closure _; loc} ->
        let msg = lazy "closure construction should have been transformed before SIL conversion" in
        raise (TextualTransformError [{loc; msg}])
    | Let {exp= Apply _; loc} ->
        let msg = lazy "closure call should have been transformed before SIL conversion" in
        raise (TextualTransformError [{loc; msg}])
    | Let {loc; _} ->
        let msg =
          lazy
            (F.asprintf "the expression in %a should start with a regular call"
               (pp ~show_location:false) i )
        in
        raise (TextualTransformError [{loc; msg}])


  (* the call flags a call's attributes name go on the SIL call it becomes, a builtin's too *)
  let to_sil ?ident_types lang decls_env procname i : Sil.instr =
    let sil_instr = to_sil_without_call_flags ?ident_types lang decls_env procname i in
    match (i, sil_instr) with
    | ( Let {exp= Call {attributes= _ :: _ as attributes}; loc}
      , Call (ret, callee, args, sil_loc, flags) ) -> (
      match CallFlagAttributes.to_sil lang ~init:flags attributes with
      | Ok flags ->
          Call (ret, callee, args, sil_loc, flags)
      | Error attr ->
          textual_transformation_error loc
            (lazy (F.asprintf "unknown attribute %a on a call" Attr.pp attr)) )
    | Let {exp= Call {attributes= attr :: _}; loc}, _ ->
        textual_transformation_error loc
          (lazy (F.asprintf "attribute %a on a call that is not a SIL call" Attr.pp attr))
    | _ ->
        sil_instr
end

module TerminatorBridge = struct
  open Terminator

  let to_sil lang sourcefile decls_env procname pdesc loc (t : t) : Sil.instr list =
    let write_to_ret_var exp =
      let ret_var =
        SilPvar.get_ret_pvar (ProcDeclBridge.to_sil ~decls_env lang sourcefile procname)
      in
      let ret_type = SilProcdesc.get_ret_type pdesc in
      let e2 = ExpBridge.to_sil lang sourcefile decls_env procname exp in
      Sil.Store {e1= SilExp.Lvar ret_var; typ= ret_type; e2; loc}
    in
    match t with
    | If _ ->
        L.die InternalError "to_sil should not be called on If terminator"
    | Ret (Exp.Const Const.Null)
      when (Textual.Lang.is_c lang || Textual.Lang.equal lang Java)
           && SilTyp.is_void (SilProcdesc.get_ret_type pdesc) ->
        (* a C or Java procedure returning void writes no return value, as in the native frontends *)
        []
    | Ret exp ->
        [write_to_ret_var exp]
    | Throw exp ->
        let builtin_throw = SilExp.Const (SilConst.Cfun BuiltinDecl.__hack_throw) in
        let ret = SilIdent.create_fresh SilIdent.kprimed in
        [ write_to_ret_var exp
        ; Call ((ret, SilTyp.mk SilTyp.Tvoid), builtin_throw, [], loc, CallFlags.default) ]
    | Jump _ ->
        []
    | Unreachable ->
        []
end

module NodeBridge = struct
  open Node

  let to_sil ?id ~ident_types lang decls_env procname pdesc node =
    let sourcefile = TextualDecls.source_file decls_env in
    let load_thrown_exception =
      match node.ssa_parameters with
      | [] ->
          []
      | [(id, _typ)] ->
          let sil_param_ident = IdentBridge.to_sil id in
          let ret_var =
            SilPvar.get_ret_pvar (ProcDeclBridge.to_sil ~decls_env lang sourcefile procname)
          in
          let ret_type = SilProcdesc.get_ret_type pdesc in
          let load_param : Sil.instr =
            Sil.Load
              { id= sil_param_ident
              ; e= SilExp.Lvar ret_var
              ; typ= ret_type
              ; loc= LocationBridge.to_sil sourcefile node.label_loc }
          in
          [load_param]
      | _ ->
          let msg =
            lazy
              (F.asprintf "node %a should not have more than one SSA parameter" NodeName.pp
                 node.label )
          in
          raise (TextualTransformError [{loc= node.label_loc; msg}])
    in
    let instrs =
      load_thrown_exception
      @ List.map ~f:(InstrBridge.to_sil ~ident_types lang decls_env procname) node.instrs
    in
    let last_loc = LocationBridge.to_sil sourcefile node.last_loc in
    let last =
      TerminatorBridge.to_sil lang sourcefile decls_env procname pdesc last_loc node.last
    in
    let instrs = match last with [] -> instrs | _ -> instrs @ last in
    (* Use min instr line for node's loc. This makes node placement in a debug HTML a bit more
       predictable and relevant compared to using block labels' locations which can be more detached
       from the actual source code when we're dealing with translated sources
       (e.g. Hack->Textual). *)
    let loc =
      let known_instr_lines =
        List.filter_map instrs ~f:(fun instr ->
            match (Sil.location_of_instr instr).line with -1 -> None | other -> Some other )
      in
      let label_loc = LocationBridge.to_sil sourcefile node.label_loc in
      let first_line = List.fold known_instr_lines ~init:label_loc.line ~f:min in
      {label_loc with line= first_line}
    in
    let nkind =
      match
        List.find_map instrs ~f:(function
          | Sil.Prune (_, _, branch, if_kind) ->
              Some (branch, if_kind)
          | _ ->
              None )
      with
      | Some (branch, if_kind) ->
          (* the clang frontend names the branch in the node kind as well, and the Java frontend
             marks the type tests of its exception handlers, the only Java prunes on a [switch]
             (jTransExn.ml; every other Java prune is an [if], jTrans.ml); it is only described *)
          let prune_node_kind : SilProcdesc.Node.prune_node_kind =
            match (lang, if_kind) with
            | Lang.Java, Sil.Ik_switch ->
                PruneNodeKind_ExceptionHandler
            | _ when not (Lang.is_c lang) ->
                PruneNodeKind_MethodBody
            | _ ->
                if branch then PruneNodeKind_TrueBranch else PruneNodeKind_FalseBranch
          in
          SilProcdesc.Node.Prune_node (branch, if_kind, prune_node_kind)
      | None ->
          SilProcdesc.Node.Stmt_node MethodBody
    in
    (* the kind a label names wins over the one its instructions suggest *)
    let nkind =
      let kind_attributes =
        List.filter node.attributes ~f:(fun attr -> Option.is_none (Attr.find_code_block_exit attr))
      in
      match NodeKindAttributes.to_sil kind_attributes with
      | Ok (Some kind) ->
          kind
      | Ok None ->
          nkind
      | Error attr ->
          textual_transformation_error node.label_loc
            ( lazy
              (F.asprintf "attribute %a on the label %a is not a node kind, or a second one" Attr.pp
                 attr NodeName.pp node.label ) )
    in
    SilProcdesc.create_node ?id pdesc loc nkind instrs
end

(* The clang frontend names each source parameter of a procedure with its position among them
   ([Mangled.mangled "x" "0"]): Pulse orders and identifies program variables by their full name.
   The Textual of a C procedure prints the plain names, so its source parameters (all the formals
   but [this], [self] and the return parameter clang adds) get their position back.

   A local variable is named after its declaration's position ([Mangled.mangled "p" crc]), which
   tells apart two locals of the same name. The Textual of a C procedure prints such a local with
   that part, [p{crc}]: a C or C++ name has no braces. *)
module ClangParameterNames = struct
  let not_source_parameter name =
    List.mem ["this"; "self"; "__return_param"] name ~equal:String.equal


  (* [p{crc}] -> [Mangled.mangled "p" "crc"] *)
  let mangled_local name =
    let open IOption.Let_syntax in
    let* plain, rest = String.lsplit2 name ~on:'{' in
    let* inner = String.chop_suffix rest ~suffix:"}" in
    Option.some_if
      ((not (String.is_empty plain)) && not (String.is_empty inner))
      (Mangled.mangled plain inner)


  let rename ~is_global ({procdecl; params; locals; nodes} as pdesc : ProcDesc.t) : ProcDesc.t =
    (* the variables a C++ lambda's [operator()] captures are named as locals are *)
    let closure_attributes =
      let rec of_exp acc (e : Exp.t) =
        match e with
        | Closure {captured; attributes} ->
            List.fold captured ~init:(attributes @ acc) ~f:of_exp
        | Call {args} ->
            List.fold args ~init:acc ~f:of_exp
        | Load {exp} | Field {exp} ->
            of_exp acc exp
        | Index (e1, e2) ->
            of_exp (of_exp acc e1) e2
        | _ ->
            acc
      in
      List.fold nodes ~init:[] ~f:(fun acc (node : Node.t) ->
          List.fold node.instrs ~init:acc ~f:(fun acc (instr : Instr.t) ->
              match instr with
              | Store {exp2} ->
                  of_exp acc exp2
              | Let {exp} ->
                  of_exp acc exp
              | _ ->
                  acc ) )
    in
    (* and the clang locals the body names without declaring them (see the type verification) *)
    let undeclared =
      let declared =
        List.map params ~f:VarName.to_string
        @ List.map locals ~f:(fun (v, _) -> VarName.to_string v)
      in
      List.fold nodes ~init:[] ~f:(fun acc (node : Node.t) ->
          List.fold node.instrs ~init:acc ~f:(fun acc (instr : Instr.t) ->
              match instr with
              | (Load {exp= Lvar name} | Store {exp1= Lvar name})
                when (not (List.mem declared (VarName.to_string name) ~equal:String.equal))
                     && not (is_global name) ->
                  name :: acc
              | _ ->
                  acc ) )
    in
    let captured =
      List.filter_map (procdecl.attributes @ closure_attributes) ~f:(fun attr ->
          Attr.get_captured attr
          |> Option.bind ~f:(fun (_, mangled, _, _) ->
              Option.some_if (not (String.is_empty mangled)) (VarName.of_string mangled) ) )
    in
    let local_renaming =
      List.fold
        (List.map locals ~f:fst @ captured @ undeclared)
        ~init:VarName.Map.empty
        ~f:(fun renaming local ->
          match mangled_local (VarName.to_string local) with
          | Some mangled ->
              VarName.Map.add local
                (VarName.of_mangled ~loc:(VarName.location local) mangled)
                renaming
          | None ->
              renaming )
    in
    let _, renaming =
      List.fold params ~init:(0, local_renaming) ~f:(fun (index, renaming) param ->
          let name = VarName.to_string param in
          if not_source_parameter name then (index, renaming)
          else
            let index_string = string_of_int index in
            (* a formal that shares its name with an earlier one, as in a C++ parameter pack, is
               printed with its index, [ts{1}]: a C or C++ name has no braces *)
            let plain =
              String.chop_suffix name ~suffix:("{" ^ index_string ^ "}")
              |> Option.value ~default:name
            in
            let mangled = Mangled.mangled plain index_string in
            ( index + 1
            , VarName.Map.add param
                (VarName.of_mangled ~loc:(VarName.location param) mangled)
                renaming ) )
    in
    if VarName.Map.is_empty renaming then pdesc
    else
      let var name = VarName.Map.find_opt name renaming |> Option.value ~default:name in
      let rec exp (e : Exp.t) : Exp.t =
        match e with
        | Var _ | Const _ | Typ _ ->
            e
        | Lvar name ->
            Lvar (var name)
        | Load load ->
            Load {load with exp= exp load.exp}
        | Field field ->
            Field {field with exp= exp field.exp}
        | Index (e1, e2) ->
            Index (exp e1, exp e2)
        | If {cond; then_; else_} ->
            If {cond= bexp cond; then_= exp then_; else_= exp else_}
        | Call call ->
            Call {call with args= List.map call.args ~f:exp}
        | Closure closure ->
            Closure {closure with captured= List.map closure.captured ~f:exp}
        | Apply {closure; args} ->
            Apply {closure= exp closure; args= List.map args ~f:exp}
      and bexp (b : BoolExp.t) : BoolExp.t =
        match b with
        | Exp e ->
            Exp (exp e)
        | Not b ->
            Not (bexp b)
        | And (b1, b2) ->
            And (bexp b1, bexp b2)
        | Or (b1, b2) ->
            Or (bexp b1, bexp b2)
      in
      let instr (i : Instr.t) : Instr.t =
        match i with
        | Load load ->
            Load {load with exp= exp load.exp}
        | Store store ->
            Store {store with exp1= exp store.exp1; exp2= exp store.exp2}
        | Prune prune ->
            Prune {prune with exp= exp prune.exp}
        | Let lt ->
            Let {lt with exp= exp lt.exp}
      in
      let rec terminator (t : Terminator.t) : Terminator.t =
        match t with
        | If {bexp= b; then_; else_} ->
            If {bexp= bexp b; then_= terminator then_; else_= terminator else_}
        | Ret e ->
            Ret (exp e)
        | Throw e ->
            Throw (exp e)
        | Jump calls ->
            Jump
              (List.map calls ~f:(fun (call : Terminator.node_call) ->
                   {call with ssa_args= List.map call.ssa_args ~f:exp} ) )
        | Unreachable ->
            t
      in
      let nodes =
        List.map nodes ~f:(fun (node : Node.t) ->
            {node with instrs= List.map node.instrs ~f:instr; last= terminator node.last} )
      in
      { pdesc with
        params= List.map params ~f:var
      ; locals= List.map locals ~f:(fun (local, typ) -> (var local, typ))
      ; nodes }
end

module ProcDescBridge = struct
  open ProcDesc

  let build_formals lang ({procdecl; params} as procdesc) =
    let mk_formal ({typ; attributes} : Typ.annotated) vname =
      let name = VarName.to_mangled vname in
      let typ = TypBridge.to_sil lang ~attrs:attributes typ in
      let annots =
        (if List.exists ~f:Attr.is_notnull attributes then [Annot.notnull] else Annot.Item.empty)
        @ annotations_of lang attributes
      in
      (name, typ, annots)
    in
    match List.map2 (ProcDesc.formals procdesc) params ~f:mk_formal with
    | Ok l ->
        l
    | Unequal_lengths ->
        L.die InternalError "procname %a has not the same number of arg names and arg types"
          QualifiedProcName.pp procdecl.qualified_name


  let build_locals lang {locals} =
    List.map locals ~f:(fun (var, ({attributes} as annotated_typ : Typ.annotated)) ->
        let has flag = List.exists attributes ~f:(Attr.is_local_flag flag) in
        let name = VarName.to_mangled var in
        let typ = TypBridge.to_sil lang ~attrs:attributes annotated_typ.typ in
        ( { name
          ; typ
          ; modify_in_block= has Attr.Modify_in_block
          ; is_constexpr= has Attr.Local_constexpr
          ; is_declared_unused= has Attr.Declared_unused
          ; is_empty_pod_reference_only= has Attr.Empty_pod_reference_only
          ; is_structured_binding= has Attr.Structured_binding
          ; has_cleanup_attribute= has Attr.Cleanup
          ; tmp_id=
              List.find_map attributes ~f:Attr.find_tmp
              |> Option.map ~f:(SilIdent.create SilIdent.knormal) }
          : ProcAttributes.var_data ) )


  (* a C++ formal of reference type is one of [reference_formals] unless it is [.by_value], a class
     passed by value as a reference to a copy; [.const_pointee] marks [const_formals] and [.unused]
     [unused_formals] *)
  let formal_flags lang (procdecl : ProcDecl.t) =
    if not (Lang.is_c lang) then ([], [], [])
    else
      let formals_types = Option.value procdecl.formals_types ~default:[] in
      let indices ~f =
        List.filter_mapi formals_types ~f:(fun index annotated ->
            Option.some_if (f annotated) index )
      in
      ( indices ~f:(fun ({typ; attributes} : Typ.annotated) ->
            (not (List.exists attributes ~f:Attr.is_by_value))
            &&
            match (TypBridge.to_sil lang ~attrs:attributes typ).desc with
            | Tptr (_, (Pk_lvalue_reference | Pk_rvalue_reference)) ->
                true
            | _ ->
                false )
      , indices ~f:(fun ({attributes} : Typ.annotated) ->
            List.exists attributes ~f:Attr.is_const_pointee )
      , indices ~f:(fun ({attributes} : Typ.annotated) -> List.exists attributes ~f:Attr.is_unused)
      )


  (* the names of the formals of a procedure without a body: those its declaration writes, [name:
     typ], and otherwise the receiver of a C++ instance method is [this], as clang names it, and the
     other formals are positional. The thread-safety capabilities of a declared procedure name its
     formals ([AcquireCapability("mu")] is the formal [mu], or [this->mu]). As for a definition
     (ClangParameterNames), a C/C++ source parameter is named with its index among them, as clang
     does. A Java method without a body has the names the Java frontend gives it from its signature
     (JTrans.formals_from_signature): [this] for the receiver of an instance method, then
     [<method>_arg_<k>] for the k-th other formal. *)
  let declared_formal_names lang decls_env (procdecl : ProcDecl.t) ~unnamed : Mangled.t list =
    let sourcefile = TextualDecls.source_file decls_env in
    let is_instance_method =
      Lang.is_c lang
      && is_cpp_instance_method (ProcDeclBridge.to_sil ~decls_env lang sourcefile procdecl) procdecl
    in
    let java_formal_name =
      if Lang.equal lang Java then
        match ProcDeclBridge.to_sil ~decls_env lang sourcefile procdecl with
        | SilProcname.Java java ->
            let method_name = SilProcname.Java.get_method java in
            let receivers = if SilProcname.Java.is_static java then 0 else 1 in
            Some
              (fun i ->
                if i < receivers then Mangled.from_string "this"
                else Mangled.from_string (F.asprintf "%s_arg_%d" method_name (i - receivers)) )
        | _ ->
            None
      else None
    in
    List.foldi (Option.value procdecl.formals_types ~default:[]) ~init:(0, [])
      ~f:(fun i (index, names) ({attributes} : Typ.annotated) ->
        match List.find_map attributes ~f:Attr.find_formal_name with
        | Some name when Lang.is_c lang && not (ClangParameterNames.not_source_parameter name) ->
            (index + 1, Mangled.mangled name (Int.to_string index) :: names)
        | Some name ->
            (index, Mangled.from_string name :: names)
        | None -> (
          match java_formal_name with
          | Some name ->
              (index + 1, name i :: names)
          | None ->
              if Int.equal i 0 && is_instance_method then
                (index, Mangled.from_string "this" :: names)
              else (index + 1, Mangled.from_string (unnamed i) :: names) ) )
    |> snd |> List.rev


  (* [.instantiated_at = "<file>:<line>:<column>"], the file being what precedes the last two [:],
     then in a macro expansion ["<macro file>:<macro line>"], the macro file being what precedes the
     last [:], none when empty *)
  let loc_instantiated (procdecl : ProcDecl.t) =
    let open IOption.Let_syntax in
    let* value, macro = List.find_map procdecl.attributes ~f:Attr.find_instantiated_at in
    let file_of rev_parts = String.concat ~sep:":" (List.rev rev_parts) in
    let* macro_file_opt, macro_line =
      match macro with
      | None ->
          Some (None, -1)
      | Some macro -> (
        match List.rev (String.split macro ~on:':') with
        | macro_line :: rev_file ->
            let+ macro_line = Int.of_string_opt macro_line in
            let macro_file =
              match file_of rev_file with
              | "" ->
                  None
              | macro_file ->
                  Some (SilSourceFile.create ~check_abs_path:false macro_file)
            in
            (macro_file, macro_line)
        | [] ->
            None )
    in
    match List.rev (String.split value ~on:':') with
    | col :: line :: (_ :: _ as rev_file) ->
        let* line = Int.of_string_opt line in
        let+ col = Int.of_string_opt col in
        let file = SilSourceFile.create ~check_abs_path:false (file_of rev_file) in
        BaseLocation.{line; col; file; macro_file_opt; macro_line}
    | _ ->
        None


  let attributes_of_procdecl lang decls_env ~is_defined ~definition_loc ~formals ~locals
      ~has_added_return_param (procdecl : ProcDecl.t) =
    let sourcefile = TextualDecls.source_file decls_env in
    let sil_procname = ProcDeclBridge.to_sil ~decls_env lang sourcefile procdecl in
    let sil_ret_type =
      TypBridge.to_sil lang ~attrs:procdecl.result_type.attributes procdecl.result_type.typ
    in
    let is_async = List.exists procdecl.attributes ~f:Attr.is_async in
    let is_abstract = List.exists procdecl.attributes ~f:Attr.is_abstract in
    let is_closure_wrapper = List.exists procdecl.attributes ~f:Attr.is_closure_wrapper in
    let swift_captures_self_weakly = List.exists procdecl.attributes ~f:Attr.is_weak_self_capture in
    let is_hack_wrapper = List.exists procdecl.attributes ~f:Attr.is_hack_wrapper in
    let is_no_return = List.exists procdecl.attributes ~f:Attr.is_noreturn in
    let is_java_synchronized_method = List.exists procdecl.attributes ~f:Attr.is_synchronized in
    let access : ProcAttributes.access =
      match List.find_map procdecl.attributes ~f:Attr.find_access with
      | Some "public" ->
          Public
      | Some "private" ->
          Private
      | Some "protected" ->
          Protected
      | _ ->
          Default
    in
    let has flag = List.exists procdecl.attributes ~f:(Attr.is_proc_flag flag) in
    let python_args =
      List.find_map procdecl.attributes ~f:Attr.find_python_args |> Option.value ~default:[]
    in
    let hack_variadic_position =
      Option.value_map ~default:None procdecl.formals_types ~f:(fun formals_types ->
          List.findi formals_types ~f:(fun _ typ -> Typ.is_annotated typ ~f:Attr.is_variadic)
          |> Option.map ~f:fst )
    in
    (* the clang frontend gives an Objective-C method and a block the kind its name says
       (CMethodProperties.get_method_kind, CType_decl.objc_method_procname, cTrans.ml
       get_callee_objc_method, cTrans_utils.ml objc_new_trans) *)
    let clang_method_kind : ClangMethodKind.t =
      match sil_procname with
      | ObjC_Cpp {kind= CPPMethod _ | CPPConstructor _ | CPPDestructor _} ->
          if is_cpp_instance_method sil_procname procdecl then CPP_INSTANCE else CPP_CLASS
      | ObjC_Cpp {kind= ObjCInstanceMethod} ->
          OBJC_INSTANCE
      | ObjC_Cpp {kind= ObjCClassMethod} ->
          OBJC_CLASS
      | Block _ ->
          BLOCK
      | _ ->
          C_FUNCTION
    in
    let proc_of_name = proc_of_name ~decls_env lang sourcefile in
    (* the callee an Objective-C block is passed to *)
    let block_as_arg_attributes : ProcAttributes.block_as_arg_attributes option =
      let open IOption.Let_syntax in
      let* callee = List.find_map procdecl.attributes ~f:Attr.find_block_passed_to in
      let+ passed_to = proc_of_name callee in
      { ProcAttributes.passed_to
      ; passed_as_noescape_block= List.exists procdecl.attributes ~f:Attr.is_noescape
      ; in_outer_block= List.exists procdecl.attributes ~f:Attr.is_in_outer_block }
    in
    (* the field of the Objective-C property a method is the accessor of, as its class declares it
       (the clang frontend takes it from the class's tenv entry: cMethod_trans.ml
       get_objc_property_accessor) *)
    let objc_accessor : ProcAttributes.objc_accessor_type option =
      let open IOption.Let_syntax in
      let* kind, class_text, field_name =
        List.find_map procdecl.attributes ~f:Attr.find_objc_accessor
      in
      let* class_name =
        match TypeNameBridge.parse_template_args class_text with
        | Some [TemplateArg.Type {typ= Struct tname}] ->
            Some tname
        | _ ->
            None
      in
      let* {Struct.fields} = TextualDecls.get_struct decls_env class_name in
      let+ fdecl =
        List.find fields ~f:(fun ({qualified_name} : FieldDecl.t) ->
            String.equal qualified_name.name.value field_name )
      in
      let field = StructBridge.field_to_sil lang fdecl in
      match kind with
      | `Getter ->
          ProcAttributes.Objc_getter field
      | `Setter ->
          ProcAttributes.Objc_setter field
    in
    let reference_formals, const_formals, unused_formals = formal_flags lang procdecl in
    (* the record a method returning a reference to one of its elements indexes; the element type
       is the reference's: the clang frontend takes it from the method's return type
       (cMethod_trans.ml scalar_indexed_return) *)
    let cpp_scalar_indexed_return =
      let open IOption.Let_syntax in
      let* text = List.find_map procdecl.attributes ~f:Attr.find_scalar_indexed_return in
      let* record_name =
        match TypeNameBridge.parse_template_args text with
        | Some [TemplateArg.Type typ] -> (
          match (!TypeNameBridge.template_arg_typ_to_sil lang typ).desc with
          | Tstruct record_name ->
              Some record_name
          | _ ->
              None )
        | _ ->
            None
      in
      match sil_ret_type.desc with
      | Tptr (element_typ, Pk_lvalue_reference) ->
          Some (record_name, element_typ)
      | _ ->
          None
    in
    (* every field named: a field added to [ProcAttributes.t] is a compile error here. A field the
       round trip does not carry keeps the default through [TextualNotCarried.kept] and is listed
       in TextualNotCarried (TextualNotCarriedTest checks both ways). *)
    let default = ProcAttributes.default (SourceFile.file sourcefile) sil_procname in
    { ProcAttributes.access
    ; captured=
        (* the variables a C++ lambda's [operator()] or an Objective-C block captures *)
        List.filter_map procdecl.attributes
          ~f:
            (captured_var_of_attribute ~proc_of_name ~file:definition_loc.BaseLocation.file lang
               sil_procname )
    ; changed= TextualNotCarried.kept default.changed
    ; exceptions=
        (* the classes a Java method's [throws] clause names *)
        List.find_map procdecl.attributes ~f:Attr.find_throws |> Option.value ~default:[]
    ; formals
    ; const_formals
    ; reference_formals
    ; unused_formals
    ; is_abstract
    ; is_bridge_method= has Bridge
    ; is_cpp_const_member_fun= has Const_member
    ; is_cpp_copy_assignment= has Copy_assignment
    ; is_cpp_copy_ctor= has Copy_ctor
    ; is_cpp_coroutine= has Coroutine
    ; cpp_scalar_indexed_return
    ; is_cpp_virtual= has Virtual
    ; is_override= has Override
    ; is_cpp_move_ctor= has Move_ctor
    ; is_cpp_empty_user_ctor= has Empty_user_ctor
    ; is_static_ctor= has Static_ctor
    ; is_cpp_deleted= has Deleted
    ; is_cpp_implicit= has Implicit
    ; is_defined
    ; is_native= has Native
    ; is_java_synchronized_method
    ; is_csharp_synchronized_method= TextualNotCarried.kept default.is_csharp_synchronized_method
    ; is_async
    ; is_closure_wrapper
    ; swift_captures_self_weakly
    ; is_hack_wrapper
    ; block_as_arg_attributes
    ; is_no_return
    ; is_objc_arc_on= has Objc_arc
    ; is_specialized= TextualNotCarried.kept default.is_specialized
    ; is_synthetic_method= has Synthetic
    ; is_clang_variadic= ProcDecl.is_c_variadic procdecl
    ; hack_variadic_position
    ; python_args
    ; sentinel_attr= List.find_map procdecl.attributes ~f:Attr.find_sentinel
    ; clang_method_kind
    ; loc= definition_loc
    ; loc_instantiated= loc_instantiated procdecl
    ; translation_unit= default.translation_unit
    ; locals
    ; globals= (* added by Procdesc.add_global as the body is read *) default.globals
    ; has_added_return_param
    ; objc_accessor
    ; proc_name= default.proc_name
    ; ret_type= sil_ret_type
    ; ret_annots= annotations_of lang procdecl.result_type.attributes
    ; is_ret_type_pod= not (has Ret_not_pod)
    ; is_ret_constexpr= has Ret_constexpr
    ; cpp_constructor_is_nothrow= List.find_map procdecl.attributes ~f:Attr.find_nothrow }


  let attributes lang decls_env ~is_defined ({procdecl; params; exit_loc} as pdesc) =
    let sourcefile = TextualDecls.source_file decls_env in
    let definition_loc =
      let name_loc = procdecl.qualified_name.name.loc in
      let header_annotated =
        match name_loc with
        | Known {line} | Macro {line} ->
            Option.is_some (SourceFile.annotation sourcefile line)
        | Unknown ->
            false
      in
      (* an annotated procedure carries its location on its [define] line; a file printed before
         that carried it after the closing brace, with the exit's *)
      if SourceFile.has_annotations sourcefile && not header_annotated then
        LocationBridge.to_sil sourcefile exit_loc
      else LocationBridge.to_sil sourcefile name_loc
    in
    let formals = build_formals lang pdesc in
    (* the clang frontend returns a struct through a last formal of this name *)
    let has_added_return_param =
      List.exists procdecl.attributes ~f:Attr.is_added_return_param
      || Lang.is_c lang
         && Option.exists (List.last params) ~f:(fun param ->
             Mangled.is_return_param (VarName.to_mangled param) )
    in
    let locals = if is_defined then build_locals lang pdesc else [] in
    attributes_of_procdecl lang decls_env ~is_defined ~definition_loc ~formals ~locals
      ~has_added_return_param procdecl


  (* In a printed module (one with location annotations), a declaration has a location only when
     one is written after it ([declare f(...) : t @[line:col]]); one without has none, as a procedure
     the Java frontend declares ([Location.none] in its file). A hand-written module gives a
     declaration the position of its name. *)
  let is_unwritten_declaration_loc sourcefile (procdecl : ProcDecl.t) =
    SourceFile.has_annotations sourcefile
    &&
    match procdecl.qualified_name.name.loc with
    | Known {line} | Macro {line} -> (
      match SourceFile.annotation sourcefile line with
      | Some (Known _ | Macro _) ->
          false
      | Some Unknown | None ->
          true )
    | Unknown ->
        true


  let declaration_loc sourcefile (procdecl : ProcDecl.t) =
    if is_unwritten_declaration_loc sourcefile procdecl then
      BaseLocation.none (SourceFile.file sourcefile)
    else LocationBridge.to_sil sourcefile procdecl.qualified_name.name.loc


  (* a [declare] that says more about the procedure than a call site can (that it does not return,
     that it returns through an added formal, which of its formals are references or const, or in a C
     module the facts clang records on a C++ procedure) gives it a procdesc without a body, as the
     clang frontend does for the procedures a file calls but does not define; callers' analyses read
     these facts. In a C module so does every other declaration, as clang records every callee, except
     one naming a SIL builtin, which has no procdesc natively. With [attributes_only], one that no
     procedure of the module calls goes there instead (see [ModuleBridge.to_sil]). A declaration
     with [.stored = "none"] gets none, in any language: a method clang lists in its class but records no
     attributes for. *)
  let declaration_to_sil ~called ?attributes_only lang decls_env cfgs (procdecl : ProcDecl.t) =
    let stored_none = List.exists procdecl.attributes ~f:Attr.is_stored_none in
    let reference_formals, const_formals, unused_formals = formal_flags lang procdecl in
    let has_facts () =
      Lang.is_c lang
      && List.exists procdecl.attributes ~f:(fun attr ->
          Option.is_some (Attr.find_access attr)
          || List.exists Attr.all_of_proc_flag ~f:(fun flag -> Attr.is_proc_flag flag attr) )
    in
    (* the Java frontend records the [throws] clause and the [native] flag of the methods it
       declares *)
    let has_java_facts () =
      Lang.equal lang Java
      && List.exists procdecl.attributes ~f:(fun attr ->
          Attr.is_proc_flag Native attr || Option.is_some (Attr.find_throws attr) )
    in
    let has_added_return_param = List.exists procdecl.attributes ~f:Attr.is_added_return_param in
    let says_more =
      has_java_facts ()
      || List.exists procdecl.attributes ~f:Attr.is_noreturn
      || has_added_return_param
      || (not (List.is_empty reference_formals))
      || (not (List.is_empty const_formals))
      || (not (List.is_empty unused_formals))
      || has_facts ()
    in
    if (not stored_none) && (says_more || Lang.is_c lang) then
      let sourcefile = TextualDecls.source_file decls_env in
      let definition_loc = declaration_loc sourcefile procdecl in
      let names =
        declared_formal_names lang decls_env procdecl ~unnamed:(fun i ->
            Pvar.unnamed_param_prefix ^ Int.to_string i )
      in
      let formals =
        List.map2_exn names (Option.value procdecl.formals_types ~default:[])
          ~f:(fun name ({typ; attributes} : Typ.annotated) ->
            (name, TypBridge.to_sil lang ~attrs:attributes typ, Annot.Item.empty) )
      in
      let attributes =
        attributes_of_procdecl lang decls_env ~is_defined:false ~definition_loc ~formals ~locals:[]
          ~has_added_return_param procdecl
      in
      let proc_name = attributes.ProcAttributes.proc_name in
      let is_known cfg = Procname.Hash.mem cfg proc_name in
      (* the attributes only, though the module calls it ([.stored = "attributes"]) *)
      let stored_attributes = List.exists procdecl.attributes ~f:Attr.is_stored_attributes in
      if
        (not (is_known cfgs || Option.exists attributes_only ~f:is_known))
        && (says_more || not (BuiltinDecl.is_declared proc_name))
      then
        let cfg =
          match attributes_only with
          | Some attributes_only when stored_attributes ->
              attributes_only
          | Some attributes_only when not (Procname.HashSet.mem called proc_name) ->
              attributes_only
          | _ ->
              cfgs
        in
        Cfg.create_proc_desc cfg attributes |> ignore


  (* a procedure that is captured as a declaration: its signature, with no body, like the external
     procedures of the clang frontend *)
  let external_to_sil lang decls_env cfgs pdesc =
    let attributes = attributes lang decls_env ~is_defined:false pdesc in
    if not (Procname.Hash.mem cfgs attributes.ProcAttributes.proc_name) then
      Cfg.create_proc_desc cfgs attributes |> ignore


  (* As the clang frontend does, record in [globals] the declared type of each global array or
     struct the procedure names: BufferOverrun reads it to see a global array as an array. The
     initializer of a global does not record that global: the frontend defines it there rather than
     naming it. *)
  let add_globals lang decls_env pdesc =
    let pname = SilProcdesc.get_proc_name pdesc in
    let is_own_initializer pvar =
      Option.exists (SilPvar.get_initializer_pname pvar) ~f:(SilProcname.equal pname)
    in
    let declared =
      TextualDecls.fold_globals decls_env ~init:SilPvar.Map.empty ~f:(fun acc _ global ->
          let typ = TypBridge.to_sil lang global.Global.typ in
          match typ.SilTyp.desc with
          | Tarray _ | Tstruct _ ->
              SilPvar.Map.add (GlobalBridge.to_sil ~lang global) typ acc
          | _ ->
              acc )
    in
    if not (SilPvar.Map.is_empty declared) then
      SilProcdesc.fold_instrs pdesc ~init:SilPvar.Set.empty ~f:(fun seen _ instr ->
          List.fold (Sil.exps_of_instr instr) ~init:seen ~f:(fun seen exp ->
              Sequence.fold (SilExp.program_vars exp) ~init:seen ~f:(fun seen pvar ->
                  match SilPvar.Map.find_opt pvar declared with
                  | Some typ when not (SilPvar.Set.mem pvar seen || is_own_initializer pvar) ->
                      SilProcdesc.add_global pdesc pvar typ ;
                      SilPvar.Set.add pvar seen
                  | _ ->
                      seen ) ) )
      |> ignore


  (* the types of the idents loaded, or returned by a call, in [nodes], and of the locals and formals
     of the procedure *)
  let ident_types lang decls_env ({procdecl; nodes; params; locals} : ProcDesc.t) =
    (* a variable declared const has a const type: [.constant] on the declaration of a variable that
       is not a pointer qualifies its type (a pointer's own const is not read back) *)
    let own_typ ({typ; attributes} : Typ.annotated) =
      match typ with
      | Ptr _ ->
          typ
      | _ ->
          Typ.with_attrs (List.filter attributes ~f:Attr.is_const) typ
    in
    let var_types =
      List.fold locals ~init:VarName.Map.empty ~f:(fun acc (var, annotated_typ) ->
          VarName.Map.add var (own_typ annotated_typ) acc )
    in
    let var_types =
      match procdecl.formals_types with
      | Some formals_types -> (
        match List.zip params formals_types with
        | Ok l ->
            List.fold l ~init:var_types ~f:(fun acc (var, annotated_typ) ->
                VarName.Map.add var (own_typ annotated_typ) acc )
        | Unequal_lengths ->
            var_types )
      | None ->
          var_types
    in
    let idents =
      List.fold nodes ~init:Ident.Map.empty ~f:(fun acc (node : Node.t) ->
          List.fold node.instrs ~init:acc ~f:(fun acc (instr : Instr.t) ->
              match instr with
              | Load {id; typ= Some typ} ->
                  Ident.Map.add id typ acc
              | Let {id= Some id; exp= Call {proc; args}} -> (
                  let nb_args = List.length args in
                  match
                    TextualDecls.get_procdecl decls_env (Exp.call_sig proc nb_args lang) nb_args
                  with
                  | Some (_, _, {result_type= {typ}}) ->
                      Ident.Map.add id typ acc
                  | None ->
                      acc )
              | _ ->
                  acc ) )
    in
    (idents, var_types)


  (* clang stores the attributes of a declared C function, and the Java frontend those of a callee
     it finds on the classpath; the analyses read the annotations of a declared callee from them
     (Pulse its nullability, RacerD and starvation its threading annotations): a declaration with
     [.annot] attributes is read back as an undefined procedure carrying them, unless it has
     [.stored = "none"]. With [.stored = "attributes"] it goes to [attributes_only], as in
     [declaration_to_sil], unless the module defines it. *)
  let annotated_declaration_to_sil ?attributes_only lang decls_env cfgs (procdecl : ProcDecl.t) =
    let formals_types = Option.value procdecl.formals_types ~default:[] in
    if
      (Lang.is_c lang || Lang.equal lang Java)
      && (not (List.exists procdecl.attributes ~f:Attr.is_stored_none))
      && List.exists (procdecl.result_type :: formals_types)
           ~f:(fun ({attributes} : Typ.annotated) ->
             List.exists attributes ~f:(fun attr -> Option.is_some (Attr.find_annot attr)) )
    then
      (* a declaration of a printed module has the location written after it, and none without one
         ([declaration_loc]). In a hand-written module a Java declaration has none either: the Java
         frontend gives the abstract and native methods of a class [Location.none] in their file,
         while the position of the name is one in the .sil file *)
      let sourcefile = TextualDecls.source_file decls_env in
      let procdecl =
        if
          is_unwritten_declaration_loc sourcefile procdecl
          || (Lang.equal lang Java && not (SourceFile.has_annotations sourcefile))
        then
          let {qualified_name= {name} as qualified_name} : ProcDecl.t = procdecl in
          let name = {name with loc= Location.Unknown} in
          {procdecl with qualified_name= {qualified_name with name}}
        else procdecl
      in
      let params =
        declared_formal_names lang decls_env procdecl ~unnamed:(F.sprintf "__arg%d")
        |> List.map ~f:VarName.of_mangled
      in
      let start = NodeName.of_string "entry" in
      let cfg =
        match attributes_only with
        | Some attributes_only
          when List.exists procdecl.attributes ~f:Attr.is_stored_attributes
               && Option.is_none
                    (TextualDecls.get_procdesc decls_env (ProcDecl.to_sig procdecl lang)) ->
            attributes_only
        | _ ->
            cfgs
      in
      external_to_sil lang decls_env cfg
        { procdecl
        ; nodes= []
        ; fresh_ident= None
        ; start
        ; params
        ; locals= []
        ; exit_loc= procdecl.qualified_name.name.loc }


  let to_sil lang decls_env cfgs pdesc =
    let ({procdecl; nodes; start; exit_loc} as pdesc : ProcDesc.t) =
      if Lang.is_c lang then
        ClangParameterNames.rename
          ~is_global:(fun name -> Option.is_some (TextualDecls.get_global decls_env name))
          pdesc
      else pdesc
    in
    let sourcefile = TextualDecls.source_file decls_env in
    let ident_types = ident_types lang decls_env pdesc in
    let pattributes = attributes lang decls_env ~is_defined:true pdesc in
    let definition_loc = pattributes.ProcAttributes.loc in
    let pdesc = Cfg.create_proc_desc cfgs pattributes in
    (* Create standalone start, end, and exn_sink nodes. Note that SIL start node does not correspond to the start node in
       Textual. The latter is more like a _first node_. *)
    let module P = SilProcdesc in
    let exit_loc = LocationBridge.to_sil sourcefile exit_loc in
    (* the clang frontend makes an empty void procedure a start node that flows into the exit node;
       its Textual needs one block, which is not created. That block is the SIL start node printed
       as a block: it has the procedure's location, also printed after its closing brace (an empty
       block at another location is a statement, e.g. [return;]) *)
    let empty_void_body =
      Lang.is_c lang
      && SilTyp.is_void (P.get_ret_type pdesc)
      &&
      match nodes with
      | [ { instrs= []
          ; last= Ret (Exp.Const Const.Null)
          ; exn_succs= []
          ; ssa_parameters= []
          ; label_loc } ] ->
          BaseLocation.equal (LocationBridge.to_sil sourcefile label_loc) exit_loc
      | _ ->
          false
    in
    let nodes = if empty_void_body then [] else nodes in
    (* the clang and Java frontends give the start node of a procedure that begins with a branch (an
       [if] or a loop test) the branch's two prune nodes as successors, and TextualOfSil prints such a
       start node as the first block: empty, jumping to two or more blocks, and jumped to by none, as
       no SIL node jumps to the start node. That block is not created: the start node, which keeps its
       id, jumps where it jumps. [Lang.is_c] covers C, C++ and Objective-C. *)
    let start_jumps =
      match nodes with
      | {label; instrs= []; last= Jump (_ :: _ :: _ as targets); exn_succs= []; ssa_parameters= []}
        :: rest
        when (Lang.is_c lang || Lang.equal lang Java)
             && NodeName.equal label start
             && List.for_all rest ~f:(fun (node : Node.t) ->
                 let succs =
                   ( match node.last with
                     | Jump calls ->
                         List.map calls ~f:(fun ({label} : Terminator.node_call) -> label)
                     | _ ->
                         [] )
                   @ node.exn_succs
                 in
                 not (List.mem succs label ~equal:NodeName.equal) ) ->
          Some targets
      | _ ->
          None
    in
    let nodes = if Option.is_some start_jumps then List.tl_exn nodes else nodes in
    (* In C and Java, a block labelled [node_<n>] is the SIL node [n]: when every label has that form,
       the nodes get these ids back. Other labels give nodes in block order. *)
    let id_of_label =
      if Lang.is_c lang || Lang.equal lang Java then
        let ids =
          List.map nodes ~f:(fun (node : Node.t) ->
              let open IOption.Let_syntax in
              let* digits = String.chop_prefix node.label.value ~prefix:"node_" in
              let* id =
                if String.for_all digits ~f:Char.is_digit then Int.of_string_opt digits else None
              in
              Option.some_if (id > 0) (node.label.value, id) )
        in
        if
          List.for_all ids ~f:Option.is_some
          && not
               (List.contains_dup (List.filter_opt ids) ~compare:(fun (_, a) (_, b) ->
                    Int.compare a b ) )
        then Some (List.filter_opt ids)
        else None
      else None
    in
    (* the frontends create the start, exit and exceptions sink nodes first: they are the nodes 1, 2
       and 3. A block with one of these ids, the start node printed as a block because it branches,
       leaves its special node the smallest id no other node has *)
    let special_ids =
      Option.map id_of_label ~f:(fun ids ->
          let taken = List.map ids ~f:snd in
          let wanted = if Lang.is_c lang then [1; 2] else [1; 2; 3] in
          let firsts =
            List.map wanted ~f:(fun id ->
                Option.some_if (not (List.mem taken id ~equal:Int.equal)) id )
          in
          let rec fill used = function
            | [] ->
                []
            | Some id :: rest ->
                id :: fill used rest
            | None :: rest ->
                let rec next id = if List.mem used id ~equal:Int.equal then next (id + 1) else id in
                let id = next 1 in
                id :: fill (id :: used) rest
          in
          fill (taken @ List.filter_opt firsts) firsts )
    in
    let special_id nth = Option.map special_ids ~f:(fun ids -> List.nth_exn ids nth) in
    let start_node = P.create_node ?id:(special_id 0) pdesc definition_loc P.Node.Start_node [] in
    P.set_start_node pdesc start_node ;
    let exit_node = P.create_node ?id:(special_id 1) pdesc exit_loc P.Node.Exit_node [] in
    P.set_exit_node pdesc exit_node ;
    (* the clang frontend gives C, C++ and Objective-C procedures no exceptions sink: their blocks
       have no exceptional successor unless the Textual names handlers *)
    let exn_sink_node =
      if Lang.is_c lang then None
      else
        let exn_sink_node =
          P.create_node ?id:(special_id 2) pdesc exit_loc P.Node.exn_sink_kind []
        in
        P.node_set_succs pdesc exn_sink_node ~normal:[exit_node] ~exn:[exit_node] ;
        Some exn_sink_node
    in
    let node_map : (string, Node.t * P.Node.t) Hashtbl.t = Hashtbl.create 32 in
    let id_of (node : Node.t) =
      Option.bind id_of_label ~f:(fun ids ->
          List.Assoc.find ids ~equal:String.equal node.label.value )
    in
    (* in the order of their ids, as they were created *)
    let in_creation_order =
      match id_of_label with
      | None ->
          nodes
      | Some _ ->
          List.stable_sort nodes ~compare:(fun a b ->
              Option.compare Int.compare (id_of a) (id_of b) )
    in
    List.iter in_creation_order ~f:(fun node ->
        let data =
          (node, NodeBridge.to_sil ?id:(id_of node) ~ident_types lang decls_env procdecl pdesc node)
        in
        let key = node.Node.label.value in
        Hashtbl.replace node_map key data |> ignore ) ;
    (* the node that closes the code block a node opens, named on the node's label *)
    List.iter nodes ~f:(fun (node : Node.t) ->
        List.find_map node.attributes ~f:Attr.find_code_block_exit
        |> Option.iter ~f:(fun label ->
            match (Hashtbl.find_opt node_map node.label.value, Hashtbl.find_opt node_map label) with
            | Some (_, sil_node), Some (_, code_block_exit) ->
                P.Node.set_code_block_exit sil_node ~code_block_exit
            | _ ->
                textual_transformation_error node.label_loc
                  ( lazy
                    (F.asprintf "no block %s closes the code block of %a" label NodeName.pp
                       node.label ) ) ) ) ;
    (* the Java frontend gives the start node of every procedure the exit node as its exceptional
       successor (JFrontend.add_edges, JTrans.create_empty_cfg) *)
    let start_exn = if Lang.equal lang Java then [exit_node] else [] in
    ( match Hashtbl.find_opt node_map start.value with
    | _ when Option.is_some start_jumps ->
        let targets = Option.value_exn start_jumps in
        P.node_set_succs pdesc start_node
          ~normal:
            (List.map targets ~f:(fun ({label} : Terminator.node_call) ->
                 Hashtbl.find node_map label.value |> snd ) )
          ~exn:start_exn
    | _ when empty_void_body ->
        P.node_set_succs pdesc start_node ~normal:[exit_node] ~exn:start_exn
    | Some (_, first_node) ->
        P.node_set_succs pdesc start_node ~normal:[first_node] ~exn:start_exn
    | None ->
        L.die InternalError "start node %a npt found" NodeName.pp start ) ;
    (* TODO: register this exit node *)
    let normal_succ (term : Terminator.t) =
      match term with
      | If _ ->
          L.die InternalError "to_sil should not be called on If terminator"
      | Ret _ ->
          [exit_node]
      | Jump [] when Textual.Lang.is_c lang || Textual.Lang.equal lang Java ->
          (* the conversion of captured C or Java writes an empty jmp for a block that falls into
             the exit node without a return value *)
          [exit_node]
      | Jump l ->
          List.map
            ~f:(fun ({label} : Terminator.node_call) -> Hashtbl.find node_map label.value |> snd)
            l
      | Throw _ | Unreachable ->
          []
    in
    (* the Java frontend ends the handler of a typed catch whose type does not match with a rethrow,
       [store &return <- __sil_exn(e)], whose successor is the exceptions sink (jTransExn.ml); a
       throw is followed by [__java_throw()] *)
    let ends_with_rethrow (node : Node.t) =
      Textual.Lang.equal lang Java
      &&
      match (node.last, List.last node.instrs) with
      | Unreachable, Some (Store {exp1= Lvar var; exp2= Call {proc}}) ->
          String.equal (VarName.to_string var) "return" && ProcDecl.is_exn_builtin proc
      | _ ->
          false
    in
    let set_succs ((node : Node.t), sil_node) =
      let exn : P.Node.t list =
        List.map ~f:(fun name -> Hashtbl.find node_map name.NodeName.value |> snd) node.exn_succs
      in
      let exn = if List.is_empty exn then Option.to_list exn_sink_node else exn in
      let normal =
        if ends_with_rethrow node then Option.to_list exn_sink_node else normal_succ node.last
      in
      P.node_set_succs pdesc sil_node ~normal ~exn
    in
    (* the order of these calls is the order of each node's predecessors, in which the analyses
       join the states that reach it. The clang and Java frontends set a node's successors when
       they create it, so C and Java procedures follow the block order, which is the order the
       nodes were created in *)
    if Lang.is_c lang || Lang.equal lang Java then
      List.iter nodes ~f:(fun (node : Node.t) -> set_succs (Hashtbl.find node_map node.label.value))
    else Hashtbl.iter (fun _ data -> set_succs data) node_map ;
    if Lang.is_c lang then add_globals lang decls_env pdesc
end

module ModuleBridge = struct
  open Module

  (* with [locate_proc_errors], an internal error while translating one procedure (input the reader
     does not expect, see [Textual.is_error_on_input]) becomes a transformation error located at
     that procedure, so that a caller that captures erroneous procedures as declarations can do so
     for this one too *)
  let proc_to_sil ~locate_proc_errors lang decls_env cfgs (pdesc : ProcDesc.t) =
    if not locate_proc_errors then ProcDescBridge.to_sil lang decls_env cfgs pdesc
    else
      let loc = pdesc.procdecl.qualified_name.name.loc in
      let located (err : transform_error) =
        match err.loc with
        | Location.Unknown ->
            {err with loc}
        | Location.Known _ | Location.Macro _ ->
            err
      in
      match ProcDescBridge.to_sil lang decls_env cfgs pdesc with
      | () ->
          ()
      | exception TextualTransformError errs ->
          raise (TextualTransformError (List.map errs ~f:located))
      | exception exn when is_error_on_input exn ->
          let msg =
            match exn with
            | Die.InferInternalError msg | Die.InferExternalError msg | Die.InferUserError msg ->
                String.strip msg
            | exn ->
                Exn.to_string exn
          in
          raise (TextualTransformError [{loc; msg= lazy msg}])


  (* the procedures the procedures of [cfgs] call, directly or as closures *)
  let callees cfgs =
    let called = Procname.HashSet.create 64 in
    Procname.Hash.iter
      (fun _ pdesc ->
        SilProcdesc.iter_instrs
          (fun _ (instr : Sil.instr) ->
            ( match instr with
            | Call (_, SilExp.Const (SilConst.Cfun callee), _, _, _) ->
                Procname.HashSet.add callee called
            | _ ->
                () ) ;
            List.iter (Sil.exps_of_instr instr) ~f:(fun exp ->
                Sequence.iter (SilExp.closures exp) ~f:(fun ({name} : SilExp.closure) ->
                    Procname.HashSet.add name called ) ) )
          pdesc )
      cfgs ;
    called


  let to_sil ?(locate_proc_errors = false) ?attributes_only ~external_procs lang module_ decls_env =
    let all_proc_entries, types_used_as_enclosing_but_not_defined =
      TextualDecls.get_proc_entries_by_enclosing_class decls_env
    in
    let cfgs = Cfg.create () in
    let tenv = Tenv.create () in
    (* The order a file's procedures are analysed in is the order the cfg's hash table lists them
       (Cfg.get_all_defined_proc_names), which depends on how many procedures the table holds. The
       clang frontend gives a procdesc to the procedures a file calls, and stores the attributes of
       the other methods it declares only. A declaration no procedure of the module calls goes to
       [attributes_only] in a C module, so that declaring it does not reorder the analysis. *)
    let attributes_only = Option.filter attributes_only ~f:(fun _ -> Lang.is_c lang) in
    let errors =
      TypeName.Set.to_seq types_used_as_enclosing_but_not_defined
      |> seq_fallible_iter ~errors:[] ~f:(fun name ->
          TypeNameBridge.to_sil lang name |> Tenv.mk_struct ~dummy:true tenv |> ignore )
    in
    let errors =
      Stdlib.List.to_seq module_.decls
      |> seq_fallible_iter ~errors ~f:(fun decl ->
          match decl with
          | Global _ ->
              ()
          | Struct strct ->
              let proc_entries =
                TypeName.Map.find_opt strct.name all_proc_entries |> Option.value ~default:[]
              in
              let source_file = TextualDecls.source_file decls_env |> SourceFile.file in
              StructBridge.to_sil lang decls_env tenv proc_entries source_file strct
          | Procdecl procdecl ->
              ProcDescBridge.annotated_declaration_to_sil ?attributes_only lang decls_env cfgs
                procdecl
          | Proc pdesc ->
              if not (ProcDesc.is_ready_for_to_sil_conversion pdesc) then
                (* we only run SSA verification if the to_sil conversion needs
                        extra transformation, because some .sil files that are generated by
                        Java examples are not in SSA *)
                SsaVerification.run pdesc ;
              proc_to_sil ~locate_proc_errors lang decls_env cfgs pdesc )
    in
    (* Register undefined types in tenv *)
    let is_undefined_type tname =
      (not (TypeName.Set.mem tname types_used_as_enclosing_but_not_defined))
      && TextualDecls.get_struct decls_env tname |> Option.is_none
    in
    let errors =
      if not (Lang.equal lang Python || Lang.equal lang Swift) then
        TextualDecls.get_undefined_types decls_env
        |> seq_fallible_iter ~errors ~f:(fun tname ->
            if is_undefined_type tname then
              let sil_tname = TypeNameBridge.to_sil lang tname in
              Tenv.mk_struct ~dummy:true tenv sil_tname |> ignore )
      else errors
    in
    let errors =
      Stdlib.List.to_seq external_procs
      |> seq_fallible_iter ~errors ~f:(ProcDescBridge.external_to_sil lang decls_env cfgs)
    in
    let called = callees cfgs in
    let errors =
      Stdlib.List.to_seq module_.decls
      |> seq_fallible_iter ~errors ~f:(function
        | Module.Procdecl procdecl ->
            ProcDescBridge.declaration_to_sil ~called ?attributes_only lang decls_env cfgs procdecl
        | _ ->
            () )
    in
    ((cfgs, tenv), errors)
end

let proc_decl_to_sil lang procdecl = ProcDeclBridge.to_sil lang procdecl

let typ_to_sil lang typ = TypBridge.to_sil lang typ

let call_arg_types decls_env pdesc =
  let lang = TextualDecls.lang decls_env in
  let sourcefile = TextualDecls.source_file decls_env in
  let types = lazy (ProcDescBridge.ident_types lang decls_env pdesc) in
  fun (exp : Exp.t) ->
    match exp with
    | Call {proc; args} -> (
        let nb_args = List.length args in
        let procsig = Exp.call_sig proc nb_args lang in
        match TextualDecls.get_procdecl decls_env procsig nb_args with
        | Some (variadic_status, _, procdecl) ->
            let pname = ProcDeclBridge.call_to_sil ~decls_env lang sourcefile procsig procdecl in
            InstrBridge.call_arg_types lang decls_env (Lazy.force types) ~pname variadic_status
              procsig procdecl args
        | None ->
            None )
    | _ ->
        None


(* a C module printed from a C++ (or Objective-C++) translation unit, whose records clang names C++
   classes (CType_decl.get_record_typename): its [.source_file] (the translation unit, printed by the
   C/C++ export) has a C++ extension, as clang tells the language, or it has a C++ method, which the
   export names by its unique id with a [.plain_name] in its class
   (TextualOfSil.ProcDeclBridge.c_unique_name) *)
let is_cpp_module (lang : Lang.t) (module_ : Module.t) =
  let cpp_source_file () =
    List.exists module_.attrs ~f:(function
      | {Attr.name= "source_file"; values= [path]} ->
          List.exists [".cpp"; ".cc"; ".cxx"; ".c++"; ".C"; ".mm"] ~f:(fun suffix ->
              String.is_suffix path ~suffix )
      | _ ->
          false )
  in
  (* an Objective-C method is also named by its unique id in its class *)
  let is_cpp_method ({qualified_name; attributes} : ProcDecl.t) =
    ( match qualified_name.enclosing_class with
      | QualifiedProcName.Enclosing {name= {value}} ->
          not
            ( IString.Set.mem value !TypeNameBridge.objc_classes
            || IString.Set.mem value !TypeNameBridge.objc_protocols )
      | QualifiedProcName.TopLevel ->
          false )
    && List.exists attributes ~f:(fun attr -> Option.is_some (Attr.get_plain_name attr))
  in
  Lang.equal lang C
  && ( cpp_source_file ()
     || List.exists module_.decls ~f:(function
       | Module.Proc {procdecl} | Module.Procdecl procdecl ->
           is_cpp_method procdecl
       | Module.Global _ | Module.Struct _ ->
           false ) )


(* the [.mangled] of each C++ class template specialization the module declares *)
let specialization_mangled (module_ : Module.t) =
  List.fold module_.decls ~init:TypeName.Map.empty ~f:(fun acc (decl : Module.decl) ->
      match decl with
      | Struct {name; attributes} -> (
        match List.find_map attributes ~f:Attr.get_mangled with
        | Some mangled ->
            TypeName.Map.add name mangled acc
        | None ->
            acc )
      | Global _ | Procdecl _ | Proc _ ->
          acc )


(* the names of the structs a C module declares with an attribute: unions, Objective-C classes,
   Objective-C protocols *)
let declared_with is_kind lang (module_ : Module.t) =
  if Lang.equal lang C then
    List.filter_map module_.decls ~f:(function
      | Module.Struct {name= {name= {value}; args= []}; attributes}
        when List.exists attributes ~f:is_kind ->
          Some value
      | Module.Struct _ | Module.Global _ | Module.Procdecl _ | Module.Proc _ ->
          None )
    |> IString.Set.of_list
  else IString.Set.empty


let unions = declared_with Attr.is_union

let is_empty_template_args attr =
  match Attr.get_template_args attr with
  | Some text ->
      Option.exists (TypeNameBridge.parse_template_args text) ~f:List.is_empty
  | None ->
      false


let empty_specializations = declared_with is_empty_template_args

(* the specializations with template arguments a C module declares as unions *)
let union_specializations lang (module_ : Module.t) =
  if Lang.equal lang C then
    List.filter_map module_.decls ~f:(function
      | Module.Struct {name= {args= _ :: _} as name; attributes}
        when List.exists attributes ~f:Attr.is_union ->
          Some name
      | Module.Struct _ | Module.Global _ | Module.Procdecl _ | Module.Proc _ ->
          None )
    |> TypeName.Set.of_list
  else TypeName.Set.empty


let module_to_sil ?locate_proc_errors ?attributes_only ?(external_procs = []) lang
    (module_ : Module.t) decls_env =
  TypeNameBridge.objc_classes := declared_with Attr.is_objc_class lang module_ ;
  TypeNameBridge.objc_protocols := declared_with Attr.is_objc_protocol lang module_ ;
  TypeNameBridge.cpp_module := is_cpp_module lang module_ ;
  TypeNameBridge.specialization_mangled := specialization_mangled module_ ;
  TypeNameBridge.unions := unions lang module_ ;
  TypeNameBridge.union_specializations := union_specializations lang module_ ;
  TypeNameBridge.empty_specializations := empty_specializations lang module_ ;
  let result =
    Exn.protect
      ~f:(fun () ->
        ModuleBridge.to_sil ?locate_proc_errors ?attributes_only ~external_procs lang module_
          decls_env )
      ~finally:(fun () ->
        TypeNameBridge.cpp_module := false ;
        TypeNameBridge.specialization_mangled := TypeName.Map.empty ;
        TypeNameBridge.unions := IString.Set.empty ;
        TypeNameBridge.union_specializations := TypeName.Set.empty ;
        TypeNameBridge.empty_specializations := IString.Set.empty ;
        TypeNameBridge.objc_classes := IString.Set.empty ;
        TypeNameBridge.objc_protocols := IString.Set.empty )
  in
  match result with
  | (cfgs, tenv), [] ->
      Ok (cfgs, tenv)
  | (cfgs, tenv), errors when Config.textual_sil_keep_going ->
      List.iter errors ~f:(L.internal_error "%a@\n" (Textual.pp_transform_error module_.sourcefile)) ;
      Ok (cfgs, tenv)
  | _, errors ->
      Error errors


let pp_copyright fmt =
  F.fprintf fmt "// \n" ;
  F.fprintf fmt "// Copyright (c) Facebook, Inc. and its affiliates.\n" ;
  F.fprintf fmt "//\n" ;
  F.fprintf fmt "// This source code is licensed under the MIT license found in the\n" ;
  F.fprintf fmt "// LICENSE file in the root directory of this source tree.\n" ;
  F.fprintf fmt "\n"


let dump_module ~show_location ~filename module_ =
  (* the procedure metadata of the names the module uses is written on their declarations, which
     carry what the reader assumes of an undeclared procedure *)
  let module_ =
    let result_type =
      match Module.lang_opt module_ with
      | Some lang ->
          default_return_type lang Location.Unknown
      | None ->
          Typ.mk_ptr Typ.Void
    in
    try Module.declare_proc_metadata ~result_type module_
    with Module.ProcMetadataConflict (loc, msg) ->
      raise (TextualTransformError [{loc; msg= lazy msg}])
  in
  Utils.with_file_out filename ~f:(fun oc ->
      let fmt = F.formatter_of_out_channel oc in
      pp_copyright fmt ;
      Module.pp ~show_location fmt module_ ;
      Format.pp_print_flush fmt () )


let textual_ext = ".sil"

let to_filename path =
  let flat = Utils.flatten_path path in
  let noext, _ = Filename.split_extension flat in
  noext ^ textual_ext

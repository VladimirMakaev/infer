(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

(* The Java and clang frontends list the fields a class inherits with its own fields, each with the
   class that declares it: a Java class whose field hides an inherited one, or a C++ class with two
   bases that each have a field of the same name, lists two fields of the same name. Textual writes
   an inherited field with its class, [Base.f: int], so both survive the round trip, and reads an
   access [n0.Sub.f] as the field [Sub] declares itself. *)

open! IStd
module F = Format

let pp_field fmt fieldname =
  F.fprintf fmt "%a.%s" Typ.Name.pp
    (Fieldname.get_class_name fieldname)
    (Fieldname.get_field_name fieldname)


let print_struct_fields tenv =
  Tenv.fold tenv ~init:[] ~f:(fun name (str : Struct.t) acc ->
      if str.dummy then acc else (name, str) :: acc )
  |> List.sort ~compare:(fun (n1, _) (n2, _) -> Typ.Name.compare n1 n2)
  |> List.iter ~f:(fun (name, (str : Struct.t)) ->
      F.printf "%a fields: %a@\n" Typ.Name.pp name (Pp.seq ~sep:", " pp_field)
        (List.map str.fields ~f:(fun (field : Struct.field) -> field.name)) )


let print_field_loads cfg =
  Cfg.iter_sorted cfg ~f:(fun pdesc ->
      Procdesc.iter_instrs
        (fun _ (instr : Sil.instr) ->
          match instr with
          | Load {e= Lfield (_, fieldname, _)} ->
              F.printf "%a loads %a@\n" Procname.pp (Procdesc.get_proc_name pdesc) pp_field
                fieldname
          | _ ->
              () )
        pdesc )


let read_back ?(print_structs = false) text =
  let sourcefile = Textual.SourceFile.create "fields.sil" in
  match
    let open IResult.Let_syntax in
    let* (module_ : Textual.Module.t) = TextualParser.parse_string sourcefile text in
    if print_structs then
      List.iter module_.decls ~f:(function
        | Textual.Module.Struct struct_ ->
            F.printf "%a@\n" Textual.Struct.pp struct_
        | _ ->
            () ) ;
    let* module_ = TextualParser.TextualFile.verify sourcefile module_ |> Result.map_error ~f:snd in
    TextualParser.TextualFile.textual_to_sil sourcefile module_ |> Result.map_error ~f:snd
  with
  | Error errs ->
      List.iter errs ~f:(fun err ->
          F.printf "%s@\n" (String.strip (TextualParser.error_to_string sourcefile err)) )
  | Ok ({tenv; cfg}, _) ->
      print_struct_fields tenv ;
      print_field_loads cfg


let%expect_test "a Java field that hides an inherited one" =
  read_back ~print_structs:true
    {|
.source_language = "java"

type SuperFld = {f: int; g: int}

type SubFld extends SuperFld = {SuperFld.f: int; f: int; SuperFld.g: int}

define SubFld.get(this: *SubFld) : int {
  #b0:
      n0:*SubFld = load &this
      n1:int = load n0.SubFld.f
      n2:int = load n0.SuperFld.f
      n3:int = load n0.SubFld.g
      ret n1
}
|} ;
  [%expect
    {|
    SuperFld = {f: int; g: int}
    SubFld extends SuperFld = {SuperFld.f: int; f: int; SuperFld.g: int}
    class SubFld fields: class SubFld.f, class SuperFld.f, class SuperFld.g
    class SuperFld fields: class SuperFld.f, class SuperFld.g
    int SubFld.get() loads class SubFld.f
    int SubFld.get() loads class SuperFld.f
    int SubFld.get() loads class SuperFld.g
    |}]


let%expect_test "a field declared twice by the same class is still an error" =
  read_back
    {|
.source_language = "java"

type SuperFld = {f: int}

type SubFld extends SuperFld = {f: int; f: int}

type Other extends SuperFld = {SuperFld.f: int; SuperFld.f: int}
|} ;
  [%expect
    {|
    SIL: Consistency Error: field SuperFld.f is declared twice in type Other in fields.sil at line 8, column 57
    SIL: Consistency Error: field f is declared twice in type SubFld in fields.sil at line 6, column 40
    |}]


let cpp_file = SourceFile.create ~check_abs_path:false "fields.cpp"

let cpp_class name =
  Typ.Name.Cpp.from_qual_name NoTemplate ~is_union:false (QualifiedCppName.of_qual_string name)


let mk_cpp_class tenv ?(supers = []) name fields =
  Tenv.mk_struct tenv ~supers
    ~fields:(List.map fields ~f:(fun f -> Struct.mk_field f StdTyp.int))
    ~source_file:cpp_file name
  |> ignore


(* exports [use], whose local [o] of class [cls] is read through each of [fields], prints the
   declaration of [cls], and reads the file back *)
let export_loads_and_read_back tenv cls fields =
  let file = cpp_file in
  let cfg = Cfg.create () in
  let pname = Procname.from_string_c_fun "use" in
  let local = Mangled.from_string "o" in
  let load field =
    Sil.Load
      { id= Ident.create_fresh Ident.knormal
      ; e=
          Exp.Lfield
            ({exp= Exp.Lvar (Pvar.mk local pname); is_implicit= false}, field, Typ.mk_struct cls)
      ; typ= StdTyp.int
      ; loc= Location.none file }
  in
  let attrs =
    { (ProcAttributes.default file pname) with
      is_defined= true
    ; ret_type= StdTyp.void
    ; loc= Location.none file
    ; locals=
        [ { ProcAttributes.name= local
          ; typ= Typ.mk_struct cls
          ; modify_in_block= false
          ; is_constexpr= false
          ; is_declared_unused= false
          ; is_empty_pod_reference_only= false
          ; is_structured_binding= false
          ; has_cleanup_attribute= false
          ; tmp_id= None } ] }
  in
  let pdesc = Cfg.create_proc_desc cfg attrs in
  let node kind instrs = Procdesc.create_node pdesc (Location.none file) kind instrs in
  let start = node Start_node [] in
  let exit = node Exit_node [] in
  let body = node (Stmt_node MethodBody) (List.map fields ~f:load) in
  Procdesc.set_start_node pdesc start ;
  Procdesc.set_exit_node pdesc exit ;
  Procdesc.node_set_succs pdesc start ~normal:[body] ~exn:[] ;
  Procdesc.node_set_succs pdesc body ~normal:[exit] ~exn:[] ;
  let text =
    TextualOfSil.to_string ~lang:C ~sil_source_file:file ~filename:"fields.sil" tenv cfg
    |> Option.value_exn
  in
  let prefix = "type " ^ Typ.Name.name cls ^ " " in
  String.split_lines text
  |> List.iter ~f:(fun line -> if String.is_prefix line ~prefix then F.printf "%s@\n" line) ;
  read_back text


(* A C++ class with two bases that each have a field [x], as the class of an overloaded set of
   lambdas inherits each lambda's captured field, read through each base. (A struct declared only
   from the type of a local is in TextualStructSourceFileTest.) *)
let%expect_test "a C++ struct with two bases with a field of the same name" =
  let tenv = Tenv.create () in
  let a = cpp_class "A" and b = cpp_class "B" and both = cpp_class "Both" in
  let field cls = Fieldname.make cls "x" in
  mk_cpp_class tenv a [field a] ;
  mk_cpp_class tenv b [field b] ;
  mk_cpp_class tenv ~supers:[a; b] both [field a; field b] ;
  export_loads_and_read_back tenv both [field a; field b] ;
  [%expect
    {|
    type Both extends A, B = {A.x: int; B.x: int}
    class A fields: class A.x
    class B fields: class B.x
    class Both fields: class A.x, class B.x
    use loads class A.x
    use loads class B.x
    |}]


(* A C++ class that inherits the same base twice, through two bases, as [struct Entry : Tag0, Tag1]
   with [Tag0] and [Tag1] both deriving from [Tag]: clang lists [Tag]'s field once per path, the
   same class and name twice. The export writes it once, and the file reads back. *)
let%expect_test "a C++ struct that inherits the same base twice declares its field once" =
  let tenv = Tenv.create () in
  let tag = cpp_class "Tag" and entry = cpp_class "Entry" in
  let tag0 = cpp_class "Tag0" and tag1 = cpp_class "Tag1" in
  let kind = Fieldname.make tag "kind" and number = Fieldname.make entry "number" in
  mk_cpp_class tenv tag [kind] ;
  mk_cpp_class tenv ~supers:[tag] tag0 [kind] ;
  mk_cpp_class tenv ~supers:[tag] tag1 [kind] ;
  mk_cpp_class tenv ~supers:[tag0; tag1] entry [kind; kind; number] ;
  export_loads_and_read_back tenv entry [kind; number] ;
  [%expect
    {|
    type Entry extends Tag0, Tag1 = {Tag.kind: int; number: int}
    class Entry fields: class Tag.kind, class Entry.number
    class Tag fields: class Tag.kind
    class Tag0 fields: class Tag.kind
    class Tag1 fields: class Tag.kind
    use loads class Tag.kind
    use loads class Entry.number
    |}]

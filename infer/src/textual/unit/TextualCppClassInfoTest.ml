(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

(* Pulse tells a cheap copy of a C++ object from an expensive one by whether its class is trivially
   copyable, and whether the class has a move to offer instead (Tenv.is_trivially_copyable,
   Tenv.has_no_move_operations). The clang frontend records both in the class's [CppClassInfo]. Each
   is written on the class's declaration when it holds, [.trivially_copyable] and
   [.no_move_operations], and read back. *)

open! IStd
module F = Format

let printf fmt = F.kasprintf print_string fmt

let sourcefile = SourceFile.invalid __FILE__

let textual_sourcefile = Textual.SourceFile.create "classes.sil"

let loc = Location.dummy

let cpp_class name : Typ.Name.t =
  CppClass
    {name= QualifiedCppName.of_qual_string name; template_spec_info= NoTemplate; is_union= false}


(* a class, and what clang found about it *)
let classes =
  [ ("Copyable", true, false)
  ; ("Pinned", false, true)
  ; ("Plain", true, true)
  ; ("Owner", false, false) ]


(* every class has an [int f] field and a method [get], so that the module declares it *)
let sil_program () =
  let tenv = Tenv.create () in
  let cfg = Cfg.create () in
  List.iter classes ~f:(fun (name, is_trivially_copyable, has_no_move_operations) ->
      let cls = cpp_class name in
      Tenv.mk_struct tenv ~source_file:sourcefile
        ~fields:[Struct.mk_field (Fieldname.make cls "f") StdTyp.int]
        ~class_info:(CppClassInfo {is_trivially_copyable; has_no_move_operations})
        cls
      |> ignore ;
      let pname =
        Procname.ObjC_Cpp
          (Procname.ObjC_Cpp.make cls "get"
             (CPPMethod (Some ("_ZN" ^ name ^ "3getEv")))
             NoTemplate [] )
      in
      let this_typ = Typ.mk_ptr (Typ.mk_struct cls) in
      let attrs =
        { (ProcAttributes.default sourcefile pname) with
          is_defined= true
        ; formals= [(Mangled.from_string "this", this_typ, Annot.Item.empty)]
        ; ret_type= StdTyp.void }
      in
      let pdesc = Cfg.create_proc_desc cfg attrs in
      let node kind instrs = Procdesc.create_node pdesc loc kind instrs in
      let start = node Start_node [] in
      let this = Ident.create Ident.knormal 0 in
      let body =
        node (Stmt_node MethodBody)
          [ Sil.Load
              { id= this
              ; e= Exp.Lvar (Pvar.mk (Mangled.from_string "this") pname)
              ; typ= this_typ
              ; loc }
          ; Sil.Store
              { e1=
                  Exp.Lfield
                    ( {exp= Exp.Var this; is_implicit= false}
                    , Fieldname.make cls "f"
                    , Typ.mk_struct cls )
              ; typ= StdTyp.int
              ; e2= Exp.one
              ; loc } ]
      in
      let exit = node Exit_node [] in
      Procdesc.set_start_node pdesc start ;
      Procdesc.set_exit_node pdesc exit ;
      Procdesc.node_set_succs pdesc start ~normal:[body] ~exn:[] ;
      Procdesc.node_set_succs pdesc body ~normal:[exit] ~exn:[] ) ;
  (tenv, cfg)


let facts tenv name =
  let typ = Typ.mk_struct (cpp_class name) in
  (Tenv.is_trivially_copyable tenv typ, Tenv.has_no_move_operations tenv typ)


let pp_facts fmt (trivially_copyable, no_move_operations) =
  F.fprintf fmt "%s, %s"
    (if trivially_copyable then "trivially copyable" else "not trivially copyable")
    (if no_move_operations then "no move operations" else "has move operations")


let%expect_test "what clang found about a C++ class is written and read back" =
  let tenv, cfg = sil_program () in
  let text = TextualOfSil.to_string ~lang:C ~filename:"classes.sil" tenv cfg |> Option.value_exn in
  ignore ([%expect.output] : string) ;
  String.split_lines text
  |> List.filter ~f:(fun line -> String.is_prefix line ~prefix:"type ")
  |> List.iter ~f:print_endline ;
  match
    let open IResult.Let_syntax in
    let* module_ = TextualParser.parse_string textual_sourcefile text in
    let* module_ =
      TextualParser.TextualFile.verify textual_sourcefile module_ |> Result.map_error ~f:snd
    in
    TextualParser.TextualFile.textual_to_sil textual_sourcefile module_ |> Result.map_error ~f:snd
  with
  | Error errs ->
      List.iter errs ~f:(fun err -> printf "%a@\n" (TextualParser.pp_error textual_sourcefile) err)
  | Ok (({tenv= tenv_back} : TextualParser.TextualFile.sil), _) ->
      List.iter classes ~f:(fun (name, _, _) ->
          let before = facts tenv name and after = facts tenv_back name in
          printf "%s: %a%s@\n" name pp_facts after
            (if Poly.equal before after then "" else F.asprintf " (captured %a)" pp_facts before) ) ;
      [%expect
        {|
        type Copyable = .trivially_copyable {f: int}
        type Owner = {f: int}
        type Pinned = .no_move_operations {f: int}
        type Plain = .trivially_copyable .no_move_operations {f: int}
        Copyable: trivially copyable, has move operations
        Pinned: not trivially copyable, no move operations
        Plain: trivially copyable, no move operations
        Owner: not trivially copyable, has move operations
        |}]


(* clang gives every C struct, union and C++ class it defines a [CppClassInfo], also when neither
   fact holds, and an Objective-C class none. Nothing is written for a class whose facts are both
   false, so the reader tells the two apart by the kind of the type's name. Each type below is used
   by a C function of its own, so that the module declares it. *)
let all_false =
  Struct.ClassInfo.CppClassInfo {is_trivially_copyable= false; has_no_move_operations= false}


let kinds =
  [ ("C++ class, no fact", cpp_class "Owner", all_false)
  ; ( "C++ class, trivially copyable"
    , cpp_class "Copyable"
    , Struct.ClassInfo.CppClassInfo {is_trivially_copyable= true; has_no_move_operations= false} )
  ; ("C struct, no fact", Typ.Name.C.from_string "s", all_false)
  ; ( "C union, no fact"
    , Typ.Name.C.union_from_qual_name (QualifiedCppName.of_qual_string "u")
    , all_false )
  ; ("Objective-C class", Typ.Name.Objc.from_string "Obj", Struct.ClassInfo.NoInfo) ]


let kinds_program () =
  let tenv = Tenv.create () in
  let cfg = Cfg.create () in
  List.iteri kinds ~f:(fun i (_, name, class_info) ->
      Tenv.mk_struct tenv ~source_file:sourcefile
        ~fields:[Struct.mk_field (Fieldname.make name "f") StdTyp.int]
        ~class_info name
      |> ignore ;
      let pname = Procname.from_string_c_fun (F.sprintf "use%d" i) in
      let typ = Typ.mk_ptr (Typ.mk_struct name) in
      let p = Pvar.mk (Mangled.from_string "p") pname in
      let attrs =
        { (ProcAttributes.default sourcefile pname) with
          is_defined= true
        ; formals= [(Mangled.from_string "p", typ, Annot.Item.empty)]
        ; ret_type= StdTyp.void }
      in
      let pdesc = Cfg.create_proc_desc cfg attrs in
      let node kind instrs = Procdesc.create_node pdesc loc kind instrs in
      let start = node Start_node [] in
      let id = Ident.create Ident.knormal 0 in
      let body =
        node (Stmt_node MethodBody)
          [ Sil.Load {id; e= Exp.Lvar p; typ; loc}
          ; Sil.Store
              { e1=
                  Exp.Lfield
                    ( {exp= Exp.Var id; is_implicit= false}
                    , Fieldname.make name "f"
                    , Typ.mk_struct name )
              ; typ= StdTyp.int
              ; e2= Exp.one
              ; loc } ]
      in
      let exit = node Exit_node [] in
      Procdesc.set_start_node pdesc start ;
      Procdesc.set_exit_node pdesc exit ;
      Procdesc.node_set_succs pdesc start ~normal:[body] ~exn:[] ;
      Procdesc.node_set_succs pdesc body ~normal:[exit] ~exn:[] ) ;
  (tenv, cfg)


let pp_class_info fmt (class_info : Struct.ClassInfo.t) =
  match class_info with
  | CppClassInfo {is_trivially_copyable; has_no_move_operations} ->
      F.fprintf fmt "CppClassInfo {trivially copyable %b, no move operations %b}"
        is_trivially_copyable has_no_move_operations
  | NoInfo ->
      F.pp_print_string fmt "NoInfo"
  | JavaClassInfo _ | HackClassInfo _ ->
      F.pp_print_string fmt "other"


let export tenv cfg =
  TextualOfSil.to_string ~lang:C ~filename:"classes.sil" tenv cfg |> Option.value_exn


(* prints the type declarations of [text] when [types] holds, reads [text] back and prints the class
   info of each type of [kinds] *)
let round_trip ?(types = false) kinds text =
  if types then
    String.split_lines text
    |> List.filter ~f:(fun line -> String.is_prefix line ~prefix:"type ")
    |> List.iter ~f:print_endline ;
  match
    let open IResult.Let_syntax in
    let* module_ = TextualParser.parse_string textual_sourcefile text in
    let* module_ =
      TextualParser.TextualFile.verify textual_sourcefile module_ |> Result.map_error ~f:snd
    in
    TextualParser.TextualFile.textual_to_sil textual_sourcefile module_ |> Result.map_error ~f:snd
  with
  | Error errs ->
      List.iter errs ~f:(fun err -> printf "%a@\n" (TextualParser.pp_error textual_sourcefile) err)
  | Ok (({tenv= tenv_back} : TextualParser.TextualFile.sil), _) ->
      List.iter kinds ~f:(fun (what, name, class_info) ->
          match Tenv.lookup tenv_back name with
          | None ->
              printf "%s: not read back@\n" what
          | Some {class_info= back} ->
              printf "%s: %a%s@\n" what pp_class_info back
                ( if Struct.ClassInfo.equal back class_info then ""
                  else F.asprintf " (captured %a)" pp_class_info class_info ) )


let%expect_test "a class whose facts are both false reads back with the class info clang gives it" =
  let tenv, cfg = kinds_program () in
  let text = export tenv cfg in
  ignore ([%expect.output] : string) ;
  round_trip kinds text ;
  [%expect
    {|
    C++ class, no fact: CppClassInfo {trivially copyable false, no move operations false}
    C++ class, trivially copyable: CppClassInfo {trivially copyable true, no move operations false}
    C struct, no fact: CppClassInfo {trivially copyable false, no move operations false}
    C union, no fact: CppClassInfo {trivially copyable false, no move operations false}
    Objective-C class: NoInfo
    |}]


(* clang predefines the C structs [objc_object] and [objc_class], the records behind [id] and
   [Class], without class information and without fields, in Objective-C and Objective-C++. A
   function whose formal is an [id] or a [Class] has the module declare them. Records whose name
   only resembles theirs, or is theirs with template arguments, keep the class info clang gives
   them. *)
let builtins =
  [ ("id", Typ.Name.C.from_string "objc_object", Struct.ClassInfo.NoInfo)
  ; ("Class", Typ.Name.C.from_string "objc_class", Struct.ClassInfo.NoInfo)
  ; ("C struct objc_objects", Typ.Name.C.from_string "objc_objects", all_false)
  ; ("C++ class ns::objc_class", cpp_class "ns::objc_class", all_false)
  ; ( "C++ class objc_object<int>"
    , Typ.CppClass
        { name= QualifiedCppName.of_qual_string "objc_object"
        ; template_spec_info= Typ.Template {mangled= None; args= [Typ.TType StdTyp.int]}
        ; is_union= false }
    , all_false ) ]


(* an empty procedure [pname] with formal [p] of type [formal] *)
let empty_proc cfg pname formal =
  let attrs =
    { (ProcAttributes.default sourcefile pname) with
      is_defined= true
    ; formals= [(Mangled.from_string "p", formal, Annot.Item.empty)]
    ; ret_type= StdTyp.void }
  in
  let pdesc = Cfg.create_proc_desc cfg attrs in
  let start = Procdesc.create_node pdesc loc Start_node [] in
  let exit = Procdesc.create_node pdesc loc Exit_node [] in
  Procdesc.set_start_node pdesc start ;
  Procdesc.set_exit_node pdesc exit ;
  Procdesc.node_set_succs pdesc start ~normal:[exit] ~exn:[]


(* each record of [records] is used by a C function of its own; with [cpp], a class [Cpp] with a C++
   method makes the module an Objective-C++ one *)
let records_program ~cpp records =
  let tenv = Tenv.create () in
  let cfg = Cfg.create () in
  List.iteri records ~f:(fun i (_, name, class_info) ->
      Tenv.mk_struct tenv ~class_info name |> ignore ;
      empty_proc cfg
        (Procname.from_string_c_fun (F.sprintf "identity%d" i))
        (Typ.mk_ptr (Typ.mk_struct name)) ) ;
  if cpp then (
    let cls = cpp_class "Cpp" in
    Tenv.mk_struct tenv ~class_info:all_false cls |> ignore ;
    empty_proc cfg
      (Procname.ObjC_Cpp
         (Procname.ObjC_Cpp.make cls "get" (CPPMethod (Some "_ZN3Cpp3getEv")) NoTemplate []) )
      (Typ.mk_ptr (Typ.mk_struct cls)) ) ;
  (tenv, cfg)


(* the names an Objective-C++ module reads the C structs back with *)
let read_in_cpp_module (what, (name : Typ.Name.t), class_info) =
  match name with
  | CStruct name ->
      (what, Typ.CppClass {name; template_spec_info= NoTemplate; is_union= false}, class_info)
  | _ ->
      (what, name, class_info)


let%expect_test "the records clang predefines for id and Class read back without class info" =
  let tenv, cfg = records_program ~cpp:false builtins in
  let text = export tenv cfg in
  ignore ([%expect.output] : string) ;
  round_trip ~types:true builtins text ;
  [%expect
    {|
    type ns::objc_class = {}
    type objc_class = {}
    type objc_object = {}
    type objc_object<int> = {}
    type objc_objects = {}
    id: NoInfo
    Class: NoInfo
    C struct objc_objects: CppClassInfo {trivially copyable false, no move operations false}
    C++ class ns::objc_class: CppClassInfo {trivially copyable false, no move operations false}
    C++ class objc_object<int>: CppClassInfo {trivially copyable false, no move operations false}
    |}] ;
  let tenv, cfg = records_program ~cpp:true builtins in
  let text = export tenv cfg in
  ignore ([%expect.output] : string) ;
  print_endline "Objective-C++:" ;
  round_trip (List.map builtins ~f:read_in_cpp_module) text ;
  [%expect
    {|
    Objective-C++:
    id: NoInfo
    Class: NoInfo
    C struct objc_objects: CppClassInfo {trivially copyable false, no move operations false}
    C++ class ns::objc_class: CppClassInfo {trivially copyable false, no move operations false}
    C++ class objc_object<int>: CppClassInfo {trivially copyable false, no move operations false}
    |}]


(* a fact written on [objc_object] or [objc_class] is read back as written, as for any other type:
   only the class info derived when no fact holds leaves them out *)
let builtins_with_facts =
  [ ( "objc_object, trivially copyable"
    , Typ.Name.C.from_string "objc_object"
    , Struct.ClassInfo.CppClassInfo {is_trivially_copyable= true; has_no_move_operations= false} )
  ; ( "objc_class, both facts"
    , Typ.Name.C.from_string "objc_class"
    , Struct.ClassInfo.CppClassInfo {is_trivially_copyable= true; has_no_move_operations= true} ) ]


let%expect_test "a fact written on objc_object or objc_class is read back" =
  let tenv, cfg = records_program ~cpp:false builtins_with_facts in
  let text = export tenv cfg in
  ignore ([%expect.output] : string) ;
  round_trip ~types:true builtins_with_facts text ;
  [%expect
    {|
    type objc_class = .trivially_copyable .no_move_operations {}
    type objc_object = .trivially_copyable {}
    objc_object, trivially copyable: CppClassInfo {trivially copyable true, no move operations false}
    objc_class, both facts: CppClassInfo {trivially copyable true, no move operations true}
    |}] ;
  let tenv, cfg = records_program ~cpp:true builtins_with_facts in
  let text = export tenv cfg in
  ignore ([%expect.output] : string) ;
  print_endline "Objective-C++:" ;
  round_trip ~types:true (List.map builtins_with_facts ~f:read_in_cpp_module) text ;
  [%expect
    {|
    Objective-C++:
    type Cpp = {}
    type objc_class = .trivially_copyable .no_move_operations {}
    type objc_object = .trivially_copyable {}
    objc_object, trivially copyable: CppClassInfo {trivially copyable true, no move operations false}
    objc_class, both facts: CppClassInfo {trivially copyable true, no move operations true}
    |}]

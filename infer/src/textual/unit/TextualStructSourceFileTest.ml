(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

(* The source file a type records, as the native frontends set it: clang records the file of a
   struct, the Java frontend records none for a class. A type read back from Textual must do the
   same: the analysis records the source files of the types it looks up in each summary, for
   incremental analysis, and taint matchers can exclude classes by file. *)

open! IStd
module F = Format

let types_with_source_file lang_name =
  let sourcefile = Textual.SourceFile.create "types.sil" in
  let text =
    Printf.sprintf
      {|
.source_language = "%s"

type Box = {size: int}

define Box.get(this: *Box) : int {
  #b0:
      n0:*Box = load &this
      n1:int = load n0.Box.size
      ret n1
}
|}
      lang_name
  in
  match
    let open IResult.Let_syntax in
    let* module_ = TextualParser.parse_string sourcefile text in
    let* module_ = TextualParser.TextualFile.verify sourcefile module_ |> Result.map_error ~f:snd in
    TextualParser.TextualFile.textual_to_sil sourcefile module_ |> Result.map_error ~f:snd
  with
  | Error errs ->
      List.iter errs ~f:(fun err ->
          F.printf "%s@\n" (String.strip (TextualParser.error_to_string sourcefile err)) )
  | Ok ({tenv}, _) ->
      Tenv.fold tenv ~init:() ~f:(fun name (str : Struct.t) () ->
          if not str.dummy then
            F.printf "%s: %a, source file %s@\n" lang_name Typ.Name.pp name
              (Option.value_map str.source_file ~default:"none" ~f:SourceFile.to_string) )


let%expect_test "a Java class records no source file, a C struct its file" =
  types_with_source_file "Java" ;
  types_with_source_file "C" ;
  [%expect {|
    Java: class Box, source file none
    C: struct Box, source file types.sil
    |}]


(* A struct declared in a header records the header, the file clang read its declaration from, not
   the file of the procedures that use it: so must the struct read back from the Textual of that
   file. *)
let%expect_test "a C struct declared in a header keeps the header" =
  let c_file = SourceFile.create ~check_abs_path:false "structs.c" in
  let header = SourceFile.create ~check_abs_path:false "/nonexistent-include/box.h" in
  let tenv = Tenv.create () in
  let cfg = Cfg.create () in
  let pname = Procname.from_string_c_fun "get" in
  let struct_ name source_file =
    let tname = Typ.Name.C.from_string name in
    let field = Fieldname.make tname "size" in
    Tenv.mk_struct tenv ~fields:[Struct.mk_field field StdTyp.int] ~source_file tname |> ignore ;
    (Typ.mk_struct tname, field)
  in
  let vars =
    List.mapi
      [struct_ "Box" header; struct_ "Local" c_file]
      ~f:(fun i (typ, field) -> (Mangled.from_string (Printf.sprintf "v%d" i), typ, field))
  in
  let loads =
    List.map vars ~f:(fun (name, typ, field) ->
        Sil.Load
          { id= Ident.create_fresh Ident.knormal
          ; e= Exp.Lfield ({exp= Exp.Lvar (Pvar.mk name pname); is_implicit= false}, field, typ)
          ; typ= StdTyp.int
          ; loc= Location.none c_file } )
  in
  let attrs =
    { (ProcAttributes.default c_file pname) with
      is_defined= true
    ; ret_type= StdTyp.void
    ; loc= Location.none c_file
    ; locals=
        List.map vars ~f:(fun (name, typ, _) ->
            { ProcAttributes.name
            ; typ
            ; modify_in_block= false
            ; is_constexpr= false
            ; is_declared_unused= false
            ; is_empty_pod_reference_only= false
            ; is_structured_binding= false
            ; has_cleanup_attribute= false
            ; tmp_id= None } ) }
  in
  let pdesc = Cfg.create_proc_desc cfg attrs in
  let node kind instrs = Procdesc.create_node pdesc (Location.none c_file) kind instrs in
  let start = node Start_node [] in
  let exit = node Exit_node [] in
  let body = node (Stmt_node MethodBody) loads in
  Procdesc.set_start_node pdesc start ;
  Procdesc.set_exit_node pdesc exit ;
  Procdesc.node_set_succs pdesc start ~normal:[body] ~exn:[] ;
  Procdesc.node_set_succs pdesc body ~normal:[exit] ~exn:[] ;
  let text =
    TextualOfSil.to_string ~lang:C ~sil_source_file:c_file ~filename:"structs.sil" tenv cfg
    |> Option.value_exn
  in
  let sourcefile = Textual.SourceFile.create "structs.sil" in
  ( match
      let open IResult.Let_syntax in
      let* module_ = TextualParser.parse_string sourcefile text in
      let* module_ =
        TextualParser.TextualFile.verify sourcefile module_ |> Result.map_error ~f:snd
      in
      TextualParser.TextualFile.textual_to_sil sourcefile module_ |> Result.map_error ~f:snd
    with
  | Error errs ->
      List.iter errs ~f:(fun err ->
          F.printf "%s@\n" (String.strip (TextualParser.error_to_string sourcefile err)) )
  | Ok ({tenv}, _) ->
      Tenv.fold tenv ~init:() ~f:(fun name (str : Struct.t) () ->
          if not str.dummy then
            F.printf "%a: source file %s@\n" Typ.Name.pp name
              (Option.value_map str.source_file ~default:"none" ~f:SourceFile.to_string) ) ) ;
  [%expect
    {|
    struct Box: source file /nonexistent-include/box.h
    struct Local: source file structs.c
    |}]


(* A struct a procedure names only by type, as the type of a local whose fields it never accesses,
   is in the type environment natively, and so must it be after the round trip; so is a union,
   which reads back as a union. A struct that gets two fields of the same name from two bases is
   declared, each field with the base that declares it, and so is a struct that gets the same field
   twice from one base it inherits through two paths, with that field once. *)
let%expect_test "a C struct named only by the type of a local is declared" =
  let c_file = SourceFile.create ~check_abs_path:false "vec.c" in
  let header = SourceFile.create ~check_abs_path:false "/nonexistent-include/vec.h" in
  let tenv = Tenv.create () in
  let cfg = Cfg.create () in
  let pname = Procname.from_string_c_fun "make" in
  let vec = Typ.Name.C.from_string "Vec" in
  Tenv.mk_struct tenv
    ~fields:[Struct.mk_field (Fieldname.make vec "len") StdTyp.int]
    ~source_file:header vec
  |> ignore ;
  let union = Typ.Name.C.union_from_qual_name (QualifiedCppName.of_list ["Lock"]) in
  Tenv.mk_struct tenv
    ~fields:[Struct.mk_field (Fieldname.make union "word") StdTyp.int]
    ~source_file:header union
  |> ignore ;
  let pair = Typ.Name.C.from_string "Pair" in
  let leaf index = Typ.Name.C.from_string ("Leaf" ^ index) in
  Tenv.mk_struct tenv
    ~fields:
      [ Struct.mk_field (Fieldname.make (leaf "0") "value") StdTyp.int
      ; Struct.mk_field (Fieldname.make (leaf "1") "value") StdTyp.int ]
    ~supers:[leaf "0"; leaf "1"]
    ~source_file:header pair
  |> ignore ;
  let twice = Typ.Name.C.from_string "Twice" in
  Tenv.mk_struct tenv
    ~fields:
      [ Struct.mk_field (Fieldname.make (leaf "0") "value") StdTyp.int
      ; Struct.mk_field (Fieldname.make (leaf "0") "value") StdTyp.int ]
    ~source_file:header twice
  |> ignore ;
  let local name typ =
    { ProcAttributes.name= Mangled.from_string name
    ; typ
    ; modify_in_block= false
    ; is_constexpr= false
    ; is_declared_unused= false
    ; is_empty_pod_reference_only= false
    ; is_structured_binding= false
    ; has_cleanup_attribute= false
    ; tmp_id= None }
  in
  let attrs =
    { (ProcAttributes.default c_file pname) with
      is_defined= true
    ; ret_type= StdTyp.void
    ; loc= Location.none c_file
    ; locals=
        [ local "v" (Typ.mk_struct vec)
        ; local "l" (Typ.mk_struct union)
        ; local "p" (Typ.mk_struct pair)
        ; local "t" (Typ.mk_struct twice) ] }
  in
  let pdesc = Cfg.create_proc_desc cfg attrs in
  let node kind = Procdesc.create_node pdesc (Location.none c_file) kind [] in
  let start = node Start_node in
  let exit = node Exit_node in
  Procdesc.set_start_node pdesc start ;
  Procdesc.set_exit_node pdesc exit ;
  Procdesc.node_set_succs pdesc start ~normal:[exit] ~exn:[] ;
  let text =
    TextualOfSil.to_string ~lang:C ~sil_source_file:c_file ~filename:"vec.sil" tenv cfg
    |> Option.value_exn
  in
  let sourcefile = Textual.SourceFile.create "vec.sil" in
  ( match
      let open IResult.Let_syntax in
      let* module_ = TextualParser.parse_string sourcefile text in
      let* module_ =
        TextualParser.TextualFile.verify sourcefile module_ |> Result.map_error ~f:snd
      in
      TextualParser.TextualFile.textual_to_sil sourcefile module_ |> Result.map_error ~f:snd
    with
  | Error errs ->
      List.iter errs ~f:(fun err ->
          F.printf "%s@\n" (String.strip (TextualParser.error_to_string sourcefile err)) )
  | Ok ({tenv}, _) ->
      Tenv.fold tenv ~init:() ~f:(fun name (str : Struct.t) () ->
          if not str.dummy then
            F.printf "%a: source file %s@\n" Typ.Name.pp name
              (Option.value_map str.source_file ~default:"none" ~f:SourceFile.to_string) ) ) ;
  [%expect
    {|
    union Lock: source file /nonexistent-include/vec.h
    struct Pair: source file /nonexistent-include/vec.h
    struct Vec: source file /nonexistent-include/vec.h
    struct Twice: source file /nonexistent-include/vec.h
    |}]

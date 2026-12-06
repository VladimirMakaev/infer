(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

(* A struct defined in another file (a header) is declared in the Textual export when one of its
   fields is accessed, with the fields the type environment gives it. The export finds it by the
   SIL name of the field's class: rebuilt from the Textual name, a name with [::] inside its
   template arguments ([Box<ns::T>::Inner]) is split there and not found, so the struct was
   declared without fields and every access to one of them was rejected. *)

open! IStd
module F = Format

let printf fmt = F.kasprintf print_string fmt

let sourcefile = SourceFile.invalid __FILE__

let header = SourceFile.create "box.h"

let textual_sourcefile = Textual.SourceFile.create "access.sil"

let loc = Location.dummy

let cpp_class parts =
  Typ.CppClass
    {name= QualifiedCppName.of_list parts; template_spec_info= NoTemplate; is_union= false}


(* class Box<ns::T>::Inner, nested in a specialization whose argument has a [::]; class Plain; and
   union U, as clang names a C++ union: looked up by its own name too, and declared as a union *)
let classes = [("inner", cpp_class ["Box<ns::T>"; "Inner"]); ("plain", cpp_class ["Plain"])]

let union = [("u", Typ.CUnion (QualifiedCppName.of_list ["U"]))]

let f = Procname.from_string_c_fun "f"

let sil_program structs =
  let tenv = Tenv.create () in
  List.iter structs ~f:(fun (_, name) ->
      Tenv.mk_struct tenv ~source_file:header
        ~fields:[Struct.mk_field (Fieldname.make name "x") StdTyp.int]
        name
      |> ignore ) ;
  let cfg = Cfg.create () in
  let locals =
    List.map structs ~f:(fun (var, name) ->
        { ProcAttributes.name= Mangled.from_string var
        ; typ= Typ.mk_struct name
        ; modify_in_block= false
        ; is_constexpr= false
        ; is_declared_unused= false
        ; is_empty_pod_reference_only= false
        ; is_structured_binding= false
        ; has_cleanup_attribute= false
        ; tmp_id= None } )
  in
  let attrs =
    {(ProcAttributes.default sourcefile f) with is_defined= true; locals; ret_type= StdTyp.void}
  in
  let pdesc = Cfg.create_proc_desc cfg attrs in
  let node kind instrs = Procdesc.create_node pdesc loc kind instrs in
  let start = node Start_node [] in
  let body =
    node (Stmt_node MethodBody)
      (List.map structs ~f:(fun (var, name) ->
           Sil.Store
             { e1=
                 Exp.Lfield
                   ( {exp= Lvar (Pvar.mk (Mangled.from_string var) f); is_implicit= false}
                   , Fieldname.make name "x"
                   , Typ.mk_struct name )
             ; typ= StdTyp.int
             ; e2= Exp.zero
             ; loc } ) )
  in
  let exit = node Exit_node [] in
  Procdesc.set_start_node pdesc start ;
  Procdesc.set_exit_node pdesc exit ;
  Procdesc.node_set_succs pdesc start ~normal:[body] ~exn:[] ;
  Procdesc.node_set_succs pdesc body ~normal:[exit] ~exn:[] ;
  (tenv, cfg)


(* parse, verify and convert to SIL, as [--capture-textual] does *)
let capture text =
  let open IResult.Let_syntax in
  let* module_ = TextualParser.parse_string textual_sourcefile text in
  let* module_ =
    TextualParser.TextualFile.verify textual_sourcefile module_ |> Result.map_error ~f:snd
  in
  TextualParser.TextualFile.textual_to_sil textual_sourcefile module_ |> Result.map_error ~f:snd


let export structs =
  let tenv, cfg = sil_program structs in
  TextualOfSil.to_string ~lang:C ~filename:"access.sil" tenv cfg |> Option.value_exn


let print_types text =
  String.split_lines text
  |> List.filter ~f:(String.is_prefix ~prefix:"type ")
  |> List.iter ~f:print_endline


let%expect_test "a header struct is declared with its fields, whatever its name" =
  let text = export classes in
  ignore ([%expect.output] : string) ;
  print_types text ;
  ( match capture text with
  | Error errs ->
      List.iter errs ~f:(fun err -> printf "%a@\n" (TextualParser.pp_error textual_sourcefile) err)
  | Ok _ ->
      print_endline "captured" ) ;
  [%expect
    {|
    type `Box<ns::T>::Inner` = .source_file = "box.h" {x: int}
    type Plain = .source_file = "box.h" {x: int}
    captured
    |}]


let%expect_test "a union is declared with its fields, as a union" =
  let text = export union in
  ignore ([%expect.output] : string) ;
  print_types text ;
  [%expect {| type U = .source_file = "box.h" .kind = "union" {x: int} |}]

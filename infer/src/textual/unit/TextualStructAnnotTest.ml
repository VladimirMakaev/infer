(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

(* clang annotates a struct or a C++ class: [Cpp-Class], a thread-safety capability, and
   [__infer_dense_scalar_layout] for a struct of scalars that Pulse may index by element. Pulse
   and the concurrency analyses read these annotations from the type environment. Each
   annotation without parameters is written as an [.annot] attribute of the struct declaration
   and read back. *)

open! IStd
module F = Format

let printf fmt = F.kasprintf print_string fmt

let sourcefile = SourceFile.invalid __FILE__

let textual_sourcefile = Textual.SourceFile.create "structs.sil"

let loc = Location.dummy

let annot class_name = {Annot.class_name; parameters= []}

(* struct IntPair { int x; int y; } with a dense scalar layout; class Mutex, a capability; struct
   Plain, without annotations *)
let int_pair = Typ.CStruct (QualifiedCppName.of_list ["IntPair"])

let mutex =
  Typ.CppClass
    {name= QualifiedCppName.of_list ["Mutex"]; template_spec_info= NoTemplate; is_union= false}


let plain = Typ.CStruct (QualifiedCppName.of_list ["Plain"])

let structs =
  [ (int_pair, [Struct.dense_scalar_layout])
  ; (mutex, Annot.Class.cpp @ [annot "Capability" (* the name Annotations.capability gives it *)])
  ; (plain, []) ]


let f = Procname.from_string_c_fun "f"

let sil_program () =
  let tenv = Tenv.create () in
  List.iter structs ~f:(fun (name, annots) ->
      Tenv.mk_struct tenv ~source_file:sourcefile
        ~fields:[Struct.mk_field (Fieldname.make name "x") StdTyp.int]
        ~annots name
      |> ignore ) ;
  let cfg = Cfg.create () in
  let locals =
    List.mapi structs ~f:(fun i (name, _) ->
        { ProcAttributes.name= Mangled.from_string (F.sprintf "s%d" i)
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
      (List.mapi structs ~f:(fun i (name, _) ->
           Sil.Store
             { e1=
                 Exp.Lfield
                   ( { exp= Lvar (Pvar.mk (Mangled.from_string (F.sprintf "s%d" i)) f)
                     ; is_implicit= false }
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


let pp_errors errors =
  List.iter errors ~f:(fun err -> printf "%a@\n" (TextualParser.pp_error textual_sourcefile) err)


let capture text =
  let open IResult.Let_syntax in
  let* module_ = TextualParser.parse_string textual_sourcefile text in
  let* module_ =
    TextualParser.TextualFile.verify textual_sourcefile module_ |> Result.map_error ~f:snd
  in
  TextualParser.TextualFile.textual_to_sil textual_sourcefile module_
  |> Result.map ~f:(fun (({tenv} : TextualParser.TextualFile.sil), _) -> tenv)
  |> Result.map_error ~f:snd


let annots_of tenv name =
  Tenv.lookup tenv name |> Option.value_map ~default:[] ~f:(fun ({annots} : Struct.t) -> annots)


let%expect_test "the annotations of a struct are written on its declaration and read back" =
  let tenv, cfg = sil_program () in
  let text = TextualOfSil.to_string ~lang:C ~filename:"structs.sil" tenv cfg |> Option.value_exn in
  ignore ([%expect.output] : string) ;
  String.split_lines text
  |> List.filter ~f:(String.is_prefix ~prefix:"type ")
  |> List.iter ~f:print_endline ;
  ( match capture text with
  | Error errs ->
      pp_errors errs
  | Ok back ->
      List.iter structs ~f:(fun (name, annots) ->
          printf "%a: [%a] same as captured: %b@\n" Typ.Name.pp name (Pp.seq ~sep:"; " Annot.pp)
            (annots_of back name)
            (Annot.Item.equal annots (annots_of back name)) ) ) ;
  [%expect
    {|
    type IntPair = .annot = "__infer_dense_scalar_layout" {x: int}
    type Mutex = .annot = "Cpp-Class" .annot = "Capability" {x: int}
    type Plain = {x: int}
    struct IntPair: [___infer_dense_scalar_layout] same as captured: true
    class Mutex: [_Cpp-Class; _Capability] same as captured: true
    struct Plain: [] same as captured: true
    |}]


let%expect_test "a struct declared without annotations has none" =
  ( match
      capture
        {|
.source_language = "C"

type IntPair = {x: int; y: int}

define f() : void {
  local s: IntPair
  #entry:
      store &s.IntPair.x <- 0:int
      ret null
}
|}
    with
  | Error errs ->
      pp_errors errs
  | Ok back ->
      printf "IntPair: [%a]@\n" (Pp.seq ~sep:"; " Annot.pp) (annots_of back int_pair) ) ;
  [%expect {| IntPair: [] |}]

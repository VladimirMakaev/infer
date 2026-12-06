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

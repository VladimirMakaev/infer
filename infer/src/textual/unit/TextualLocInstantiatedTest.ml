(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

(* The clang frontend records where a template instantiation is first instantiated
   ([ProcAttributes.loc_instantiated]), often in another file than the template, and Pulse starts
   the trace of a copy it finds in the instantiation with that location. It is written as
   [.instantiated_at = "<file>:<line>:<column>"] on the procedure, only when it is set, and read
   back. *)

open! IStd
module F = Format

let printf fmt = F.kasprintf print_string fmt

let sourcefile = SourceFile.create ~check_abs_path:false "A.h"

let loc = Location.none sourcefile

(* class A *)
let class_a =
  Typ.CppClass
    {name= QualifiedCppName.of_list ["A"]; template_spec_info= NoTemplate; is_union= false}


let this_typ = Typ.mk_ptr (Typ.mk_struct class_a)

let cpp_method name =
  Procname.ObjC_Cpp
    (Procname.ObjC_Cpp.make class_a name
       (CPPMethod (Some (F.sprintf "_ZN1A%d%sEv" (String.length name) name)))
       NoTemplate [] )


let at file line col =
  let file = SourceFile.create ~check_abs_path:false file in
  Some Location.{line; col; file; macro_file_opt= None; macro_line= -1}


(* defined methods: instantiated in the file that includes the template's header, in a file whose
   name has a [:], at an unknown column, and a method that is no instantiation *)
let defined =
  [ ("get", at "main.cpp" 12 3)
  ; ("colon", at "dir:x/B.cpp" 7 5)
  ; ("nocol", at "main.cpp" 30 (-1))
  ; ("plain", None) ]


(* a method without a body, called by [plain], that is an instantiation; it is implicit, a fact that
   gives it a procedure when it is read back *)
let declared = [("ext", at "main.cpp" 40 9)]

let add_proc cfg ~is_defined (name, loc_instantiated) =
  let pname = cpp_method name in
  let attrs =
    { (ProcAttributes.default sourcefile pname) with
      is_defined
    ; loc
    ; loc_instantiated
    ; is_cpp_implicit= not is_defined
    ; clang_method_kind= CPP_INSTANCE
    ; formals=
        (if is_defined then [(Mangled.from_string "this", this_typ, Annot.Item.empty)] else [])
    ; ret_type= StdTyp.void }
  in
  let pdesc = Cfg.create_proc_desc cfg attrs in
  if is_defined then (
    let calls =
      if String.equal name "plain" then
        List.map declared ~f:(fun (callee, _) ->
            Sil.Call
              ( (Ident.create_fresh Ident.knormal, StdTyp.void)
              , Exp.Const (Cfun (cpp_method callee))
              , []
              , loc
              , CallFlags.default ) )
      else []
    in
    let node kind instrs = Procdesc.create_node pdesc loc kind instrs in
    let start = node Start_node [] in
    let body = node (Stmt_node MethodBody) calls in
    let exit = node Exit_node [] in
    Procdesc.set_start_node pdesc start ;
    Procdesc.set_exit_node pdesc exit ;
    Procdesc.node_set_succs pdesc start ~normal:[body] ~exn:[] ;
    Procdesc.node_set_succs pdesc body ~normal:[exit] ~exn:[] )


let capture textual_file text =
  let open IResult.Let_syntax in
  let* module_ = TextualParser.parse_string textual_file text in
  let* module_ = TextualParser.TextualFile.verify textual_file module_ |> Result.map_error ~f:snd in
  TextualParser.TextualFile.textual_to_sil textual_file module_
  |> Result.map ~f:(fun (({cfg} : TextualParser.TextualFile.sil), _) -> cfg)
  |> Result.map_error ~f:snd


let pp_loc_instantiated fmt = function
  | None ->
      F.pp_print_string fmt "(none)"
  | Some ({file; line; col} : Location.t) ->
      F.fprintf fmt "file %a, line %d, column %d" SourceFile.pp file line col


let%expect_test "where a template instantiation is first instantiated is written and read back" =
  let cfg = Cfg.create () in
  List.iter defined ~f:(add_proc cfg ~is_defined:true) ;
  List.iter declared ~f:(add_proc cfg ~is_defined:false) ;
  let text =
    TextualOfSil.to_string ~lang:C ~filename:"A.sil" (Tenv.create ()) cfg |> Option.value_exn
  in
  ignore ([%expect.output] : string) ;
  String.split_lines text
  |> List.filter ~f:(fun line ->
      String.is_prefix line ~prefix:"define" || String.is_prefix line ~prefix:"declare" )
  |> List.iter ~f:print_endline ;
  let textual_file = Textual.SourceFile.create "A.sil" in
  ( match capture textual_file text with
  | Error errs ->
      List.iter errs ~f:(fun err -> printf "%a@\n" (TextualParser.pp_error textual_file) err)
  | Ok back ->
      List.iter (defined @ declared) ~f:(fun (name, loc_instantiated) ->
          match Procname.Hash.find_opt back (cpp_method name) with
          | None ->
              printf "%s: no procedure read back@\n" name
          | Some pdesc ->
              let read = (Procdesc.get_attributes pdesc).loc_instantiated in
              printf "%s: %a%s@\n" name pp_loc_instantiated read
                ( if Option.equal Location.equal read loc_instantiated then ""
                  else " (differs from the capture)" ) ) ) ;
  [%expect
    {|
    declare .plain_name = "ext" .implicit .instantiated_at = "main.cpp:40:9" A.`ext(_ZN1A3extEv)`() : void
    define .plain_name = "plain" A.`plain(_ZN1A5plainEv)`(this: *A) : void {
    define .plain_name = "nocol" .instantiated_at = "main.cpp:30:-1" A.`nocol(_ZN1A5nocolEv)`(this: *A) : void {
    define .plain_name = "colon" .instantiated_at = "dir:x/B.cpp:7:5" A.`colon(_ZN1A5colonEv)`(this: *A) : void {
    define .plain_name = "get" .instantiated_at = "main.cpp:12:3" A.`get(_ZN1A3getEv)`(this: *A) : void {
    get: file main.cpp, line 12, column 3
    colon: file dir:x/B.cpp, line 7, column 5
    nocol: file main.cpp, line 30, column -1
    plain: (none)
    ext: file main.cpp, line 40, column 9
    |}]

(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

(* The clang frontend records where a template instantiation is first instantiated
   ([ProcAttributes.loc_instantiated]), often in another file than the template, and Pulse starts
   the trace of a copy it finds in the instantiation with that location. It is written as
   [.instantiated_at = "<file>:<line>:<column>"] on the procedure, only when it is set, with a
   second value ["<macro file>:<macro line>"] when it is in a macro expansion, and read back. *)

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


let source_file = SourceFile.create ~check_abs_path:false

let at ?macro_file ?(macro_line = -1) file line col =
  let macro_file_opt = Option.map macro_file ~f:source_file in
  Some Location.{line; col; file= source_file file; macro_file_opt; macro_line}


(* defined methods: instantiated in the file that includes the template's header, in a file whose
   name has a [:], at an unknown column, and a method that is no instantiation; then instantiated in
   a macro expansion (clang records the file and line of the macro too, and the report adds them to
   the trace): a macro of a header, of the file itself, of a file whose name has a [:], and a macro
   line with no macro file *)
let defined =
  [ ("get", at "main.cpp" 12 3)
  ; ("colon", at "dir:x/B.cpp" 7 5)
  ; ("nocol", at "main.cpp" 30 (-1))
  ; ("plain", None)
  ; ("header_macro", at "main.cpp" 14 64 ~macro_file:"gen_macros.h" ~macro_line:3)
  ; ("local_macro", at "main.cpp" 16 20 ~macro_file:"main.cpp" ~macro_line:8)
  ; ("colon_macro", at "main.cpp" 18 5 ~macro_file:"dir:x/M.h" ~macro_line:2)
  ; ("macro_line_only", at "main.cpp" 20 7 ~macro_line:4) ]


(* methods without a body, called by [plain], that are instantiations, one of them in a macro
   expansion; they are implicit, a fact that gives them a procedure when they are read back *)
let declared =
  [ ("ext", at "main.cpp" 40 9)
  ; ("ext_macro", at "main.cpp" 42 9 ~macro_file:"gen_macros.h" ~macro_line:6) ]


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
  | Some ({file; line; col; macro_file_opt; macro_line} : Location.t) ->
      F.fprintf fmt "file %a, line %d, column %d" SourceFile.pp file line col ;
      Option.iter macro_file_opt ~f:(F.fprintf fmt ", macro file %a" SourceFile.pp) ;
      if not (Int.equal macro_line (-1)) then F.fprintf fmt ", macro line %d" macro_line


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
    declare .plain_name = "ext_macro" .implicit .instantiated_at = "main.cpp:42:9", "gen_macros.h:6" A.`ext_macro(_ZN1A9ext_macroEv)`() : void
    define .plain_name = "plain" A.`plain(_ZN1A5plainEv)`(this: *A) : void {
    define .plain_name = "nocol" .instantiated_at = "main.cpp:30:-1" A.`nocol(_ZN1A5nocolEv)`(this: *A) : void {
    define .plain_name = "colon" .instantiated_at = "dir:x/B.cpp:7:5" A.`colon(_ZN1A5colonEv)`(this: *A) : void {
    define .plain_name = "get" .instantiated_at = "main.cpp:12:3" A.`get(_ZN1A3getEv)`(this: *A) : void {
    define .plain_name = "macro_line_only" .instantiated_at = "main.cpp:20:7", ":4" A.`macro_line_only(_ZN1A15macro_line_onlyEv)`(this: *A) : void {
    define .plain_name = "header_macro" .instantiated_at = "main.cpp:14:64", "gen_macros.h:3" A.`header_macro(_ZN1A12header_macroEv)`(this: *A) : void {
    define .plain_name = "local_macro" .instantiated_at = "main.cpp:16:20", "main.cpp:8" A.`local_macro(_ZN1A11local_macroEv)`(this: *A) : void {
    define .plain_name = "colon_macro" .instantiated_at = "main.cpp:18:5", "dir:x/M.h:2" A.`colon_macro(_ZN1A11colon_macroEv)`(this: *A) : void {
    get: file main.cpp, line 12, column 3
    colon: file dir:x/B.cpp, line 7, column 5
    nocol: file main.cpp, line 30, column -1
    plain: (none)
    header_macro: file main.cpp, line 14, column 64, macro file gen_macros.h, macro line 3
    local_macro: file main.cpp, line 16, column 20, macro file main.cpp, macro line 8
    colon_macro: file main.cpp, line 18, column 5, macro file dir:x/M.h, macro line 2
    macro_line_only: file main.cpp, line 20, column 7, macro line 4
    ext: file main.cpp, line 40, column 9
    ext_macro: file main.cpp, line 42, column 9, macro file gen_macros.h, macro line 6
    |}]

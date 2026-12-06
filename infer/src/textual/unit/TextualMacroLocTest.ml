(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

(* A location in a macro expansion keeps the file and line SIL records for the expansion: the
   location annotation is [@[line:col@macro_line]] ([@line@macro_line] without a column), so a trace
   through the expansion ("macro expanded here") reads back as captured. An expansion in the file of
   the procedure, which the location reads back with, names no file; one in another file, such as a
   macro of a system header, names its index in the module's [.macro_files]:
   [@[line:col@index:macro_line]]. Annotations without [@] read as before. *)

open! IStd
module F = Format

let printf fmt = F.kasprintf print_string fmt

let source = SourceFile.create ~check_abs_path:false "macro.c"

let textual_sourcefile = Textual.SourceFile.create "macro.sil"

let header = SourceFile.create ~check_abs_path:false "macro.h"

let system_header = SourceFile.create ~check_abs_path:false "/usr/include/stdio.h"

let loc ?(macro_file = source) ?macro_line line col =
  { Location.file= source
  ; line
  ; col
  ; macro_file_opt= Option.map macro_line ~f:(fun _ -> macro_file)
  ; macro_line= Option.value macro_line ~default:(-1) }


(* void f(int* p) {
     n0 = *p;     -- line 20, col 3, in the expansion of a macro used on line 20
     *p = n0;     -- line 21, no column, in the expansion of a macro used on line 21
     n1 = *p;     -- line 22, col 5, no macro
     n2 = *p;     -- line 23, col 1, a macro expansion clang gives no line for
     n3 = *p;     -- line 24, col 2, an expansion SIL records in macro.h, another file than f's
     n4 = *p;     -- line 25, no column, an expansion in /usr/include/stdio.h
     n5 = *p;     -- line 26, col 4, macro.h again: the same entry of the file table
   } *)
let sil_program () =
  let cfg = Cfg.create () in
  let pname = Procname.from_string_c_fun "f" in
  let pdesc =
    Cfg.create_proc_desc cfg
      { (ProcAttributes.default source pname) with
        is_defined= true
      ; loc= loc 19 1
      ; formals= [(Mangled.from_string "p", Typ.mk_ptr StdTyp.int, Annot.Item.empty)]
      ; ret_type= StdTyp.void }
  in
  let id n = Ident.create Ident.knormal n in
  let p = Exp.Lvar (Pvar.mk (Mangled.from_string "p") pname) in
  let load i loc = Sil.Load {id= id i; e= p; typ= Typ.mk_ptr StdTyp.int; loc} in
  let instrs =
    [ load 0 (loc ~macro_line:20 20 3)
    ; Sil.Store
        {e1= p; typ= Typ.mk_ptr StdTyp.int; e2= Exp.Var (id 0); loc= loc ~macro_line:21 21 (-1)}
    ; load 1 (loc 22 5)
    ; load 2 (loc ~macro_line:(-1) 23 1)
    ; load 3 (loc ~macro_file:header ~macro_line:7 24 2)
    ; load 4 (loc ~macro_file:system_header ~macro_line:143 25 (-1))
    ; load 5 (loc ~macro_file:header ~macro_line:9 26 4) ]
  in
  let node kind instrs = Procdesc.create_node pdesc (loc 19 1) kind instrs in
  let start = node Start_node [] in
  let body = node (Stmt_node MethodBody) instrs in
  let exit = node Exit_node [] in
  Procdesc.set_start_node pdesc start ;
  Procdesc.set_exit_node pdesc exit ;
  Procdesc.node_set_succs pdesc start ~normal:[body] ~exn:[] ;
  Procdesc.node_set_succs pdesc body ~normal:[exit] ~exn:[] ;
  cfg


let pp_errors errors =
  List.iter errors ~f:(fun err -> printf "%a@\n" (TextualParser.pp_error textual_sourcefile) err)


let capture text =
  let open IResult.Let_syntax in
  let* module_ = TextualParser.parse_string textual_sourcefile text in
  let* module_ =
    TextualParser.TextualFile.verify textual_sourcefile module_ |> Result.map_error ~f:snd
  in
  TextualParser.TextualFile.textual_to_sil textual_sourcefile module_
  |> Result.map ~f:(fun (({cfg} : TextualParser.TextualFile.sil), _) -> cfg)
  |> Result.map_error ~f:snd


let pp_loc fmt ({line; col; file; macro_file_opt; macro_line} : Location.t) =
  F.fprintf fmt "%a %d:%d" SourceFile.pp file line col ;
  Option.iter macro_file_opt ~f:(fun macro_file ->
      F.fprintf fmt ", macro expanded from %a line %d" SourceFile.pp macro_file macro_line )


(* the location of each load and store *)
let locations cfg =
  Cfg.fold_sorted cfg ~init:[] ~f:(fun acc pdesc ->
      Procdesc.fold_instrs pdesc ~init:acc ~f:(fun acc _ (instr : Sil.instr) ->
          match instr with
          | Load {loc} | Store {loc} ->
              F.asprintf "%a" pp_loc loc :: acc
          | _ ->
              acc ) )
  |> List.rev


let%expect_test "a location in a macro expansion keeps the line of the expansion" =
  let cfg = sil_program () in
  let text =
    TextualOfSil.to_string ~lang:C ~filename:"macro.sil" (Tenv.create ()) cfg |> Option.value_exn
  in
  ignore ([%expect.output] : string) ;
  String.split_lines text
  |> List.filter ~f:(fun line ->
      String.is_substring line ~substring:"load"
      || String.is_substring line ~substring:"store"
      || String.is_prefix line ~prefix:".macro_files" )
  |> List.iter ~f:(fun line -> print_endline (String.strip line)) ;
  ( match capture text with
  | Error errs ->
      pp_errors errs
  | Ok back ->
      List.iter2_exn (locations cfg) (locations back) ~f:(fun native back ->
          if String.equal native back then printf "%s@\n" back
          else printf "%s, captured: %s@\n" back native ) ) ;
  [%expect
    {|
    .macro_files = "macro.h", "/usr/include/stdio.h" @?
    n0:*int = load &p @[20:3@20]
    store &p <- n0:*int @21@21
    n1:*int = load &p @[22:5]
    n2:*int = load &p @[23:1@-1]
    n3:*int = load &p @[24:2@0:7]
    n4:*int = load &p @25@1:143
    n5:*int = load &p @[26:4@0:9]
    macro.c 20:3, macro expanded from macro.c line 20
    macro.c 21:-1, macro expanded from macro.c line 21
    macro.c 22:5
    macro.c 23:1, macro expanded from macro.c line -1
    macro.c 24:2, macro expanded from macro.h line 7
    macro.c 25:-1, macro expanded from /usr/include/stdio.h line 143
    macro.c 26:4, macro expanded from macro.h line 9
    |}]


(* the annotations of a file printed before, without [@], read as they did *)
let%expect_test "location annotations with and without a macro expansion" =
  let text =
    {|
.source_language = "C" @?

.source_file = "macro.c" @?

define g(p: *int) : void { @[10:1]
  #entry: @[11:3]
      n0:*int = load &p @[11:3@11]
      n1:*int = load &p @12@12
      n2:*int = load &p @[13:7]
      n3:*int = load &p @14
      n4:*int = load &p @?
      ret null @[15:3]

} @[16:1]
|}
  in
  ( match capture text with
  | Error errs ->
      pp_errors errs
  | Ok cfg ->
      List.iter (locations cfg) ~f:print_endline ) ;
  [%expect
    {|
    macro.c 11:3, macro expanded from macro.c line 11
    macro.c 12:-1, macro expanded from macro.c line 12
    macro.c 13:7
    macro.c 14:-1
    macro.c -1:-1
    |}]


(* an index outside [.macro_files] names no file *)
let%expect_test "a macro location names an entry of the file table" =
  let text index =
    Printf.sprintf
      {|
.source_language = "C" @?

.source_file = "macro.c" @?

.macro_files = "macro.h", "/usr/include/stdio.h" @?

define g(p: *int) : void { @[10:1]
  #entry: @[11:3]
      n0:*int = load &p @[11:3@1:143]
      n1:*int = load &p @12@0:-1
      n2:*int = load &p @[13:7@%d:5]
      ret null @[15:3]

} @[16:1]
|}
      index
  in
  List.iter [0; 2] ~f:(fun index ->
      match capture (text index) with
      | Error errs ->
          pp_errors errs
      | Ok cfg ->
          List.iter (locations cfg) ~f:print_endline ) ;
  [%expect
    {|
    macro.c 11:3, macro expanded from /usr/include/stdio.h line 143
    macro.c 12:-1, macro expanded from macro.h line -1
    macro.c 13:7, macro expanded from macro.h line 5
    macro.sil, line 12, column -1: SIL syntax error: the macro location names entry 2 of .macro_files, which has 2
    |}]

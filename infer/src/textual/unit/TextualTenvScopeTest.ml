(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

(* --capture-textual merged the types of every file into one global type environment. The clang
   frontend gives each C file its own: two files may define different structs under the same name,
   and a struct incomplete in one file must not be completed by another. A C module keeps its own
   type environment; the other languages still share the global one. *)

open! IStd

let textual_sourcefile = Textual.SourceFile.create "tenv_scope.sil"

let scope header =
  let text = header ^ "\ntype S = {buf: int[4]}\n" in
  match TextualParser.parse_string textual_sourcefile text with
  | Ok module_ ->
      Printf.printf "%-36s %s\n"
        (if String.is_empty header then "(no source language)" else header)
        (if TextualParser.TextualFile.uses_global_tenv module_ then "global" else "own")
  | Error errs ->
      List.iter errs ~f:(fun err ->
          print_endline (TextualParser.error_to_string textual_sourcefile err) )


let%expect_test "a C module keeps its own type environment" =
  List.iter ~f:scope
    [ {|.source_language = "C"|}
    ; {|.source_language = "java"|}
    ; {|.source_language = "hack"|}
    ; {|.source_language = "python"|}
    ; {|.source_language = "Rust"|}
    ; {|.source_language = "Swift"|}
    ; "" ] ;
  [%expect
    {|
    .source_language = "C"               own
    .source_language = "java"            global
    .source_language = "hack"            global
    .source_language = "python"          global
    .source_language = "Rust"            global
    .source_language = "Swift"           global
    (no source language)                 global
    |}]

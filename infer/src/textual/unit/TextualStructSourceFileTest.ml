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

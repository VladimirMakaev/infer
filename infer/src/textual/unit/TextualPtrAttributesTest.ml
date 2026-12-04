(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

(* A pointer type keeps its attributes (C++ references, ObjC pointer kinds) when it is written as a
   type expression, `<...>`: the printer writes them before the star, as in declarations, loads and
   stores, and the parser reads them back. *)

open! IStd
module F = Format
open Textual

let sourcefile = SourceFile.create "ptr_attributes.sil"

let parse text =
  match TextualParser.parse_string sourcefile text with
  | Ok module_ ->
      Some module_
  | Error errs ->
      List.iter errs ~f:(fun err ->
          F.printf "%s@\n" (String.strip (TextualParser.error_to_string sourcefile err)) ) ;
      None


let print module_ = F.asprintf "%a" (Module.pp ~show_location:false) module_

let string_ptr attr = Typ.Ptr (Typ.Struct (TypeName.of_string "std::string"), [attr])

let%expect_test "a type expression prints its pointer attributes" =
  F.printf "%a@\n%a@\n" Exp.pp
    (Exp.Typ (string_ptr Attr.ptr_rvalue_reference))
    Exp.pp
    (Exp.Typ (string_ptr Attr.ptr_lvalue_reference)) ;
  [%expect {|
    <.rvalue_reference *std::string>
    <.lvalue_reference *std::string>
    |}]


let text =
  {|
.source_language = "C++"

type std::string = {size: int}

define f(s: .rvalue_reference *std::string, t: .lvalue_reference *std::string) : int {
  local r: .lvalue_reference *std::string
  #b0:
      _ = __sil_metadata_variable_lifetime_begins(&r, <.lvalue_reference *std::string>)
      n0:.rvalue_reference *std::string = load &s
      n1 = __sil_cast(<.rvalue_reference *std::string>, n0)
      n2:int = load __sil_cast(<.rvalue_reference *std::string>, n0).std::string.size
      ret n2
}
|}


let%expect_test "a cast to a reference type reads back with its attribute" =
  Option.iter (parse text) ~f:(fun module_ -> print_endline (print module_)) ;
  [%expect
    {|
    .source_language = "C++"

    type std::string = {size: int}

    define f(s: .rvalue_reference *std::string, t: .lvalue_reference *std::string) : int {
      local r: .lvalue_reference *std::string
      #b0:
          _ = __sil_metadata_variable_lifetime_begins(&r, <.lvalue_reference *std::string>)
          n0:.rvalue_reference *std::string = load &s
          n1 = __sil_cast(<.rvalue_reference *std::string>, n0)
          n2:int = load __sil_cast(<.rvalue_reference *std::string>, n0).std::string.size
          ret n2

    }
    |}]

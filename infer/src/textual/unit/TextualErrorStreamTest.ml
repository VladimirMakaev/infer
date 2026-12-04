(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

(* Verification errors are printed like the other Textual errors, through the logger (not on
   stdout), and each one names its location, declared-twice errors included. *)

open! IStd
module F = Format

let sourcefile = Textual.SourceFile.create "e.sil"

let errors text =
  match TextualParser.parse_string sourcefile text with
  | Error _ ->
      ["syntax error"]
  | Ok module_ -> (
    match TextualParser.TextualFile.verify sourcefile module_ with
    | Ok _ ->
        ["verified"]
    | Error (_, errs) ->
        List.map errs ~f:(fun err -> String.strip (TextualParser.error_to_string sourcefile err)) )


let print ~stdout errs =
  F.printf "on stdout: %S@\n" stdout ;
  List.iter errs ~f:(F.printf "error: %s@\n")


let%expect_test "a verification error is the error's text, not stdout" =
  let errs =
    errors {|
.source_language = "C"
define f() : void {
  #b0:
      n0 = g()
      ret null
}
|}
  in
  print ~stdout:[%expect.output] errs ;
  [%expect
    {|
    on stdout: ""
    error: SIL: Consistency Error: function g which can be called with 0 arguments is not declared in e.sil at line 5, column 11
    |}]


let%expect_test "declared-twice errors name the second declaration" =
  let errs =
    errors
      {|
.source_language = "C"

global G: int

global G: int

type S = {f: int; f: int}

type T = {}

type T = {}

define f(x: int, x: int) : int {
  #b0:
      ret 0
  #b0:
      ret 1
}

define f(x: int) : int {
  #b0:
      ret 0
}
|}
  in
  print ~stdout:[%expect.output] errs ;
  [%expect
    {|
    on stdout: ""
    error: SIL: Consistency Error: function f is implemented twice in the same file in e.sil at line 21, column 7
    SIL: Consistency Error: node b0 is implemented twice in the same function f in e.sil at line 17, column 2
    SIL: Consistency Error: parameter x is declared twice in the same function f in e.sil at line 14, column 17
    SIL: Consistency Error: type T is declared twice in the same file in e.sil at line 12, column 5
    SIL: Consistency Error: field f is declared twice in type S in e.sil at line 8, column 18
    SIL: Consistency Error: global G is declared twice in the same file in e.sil at line 6, column 7
    |}]

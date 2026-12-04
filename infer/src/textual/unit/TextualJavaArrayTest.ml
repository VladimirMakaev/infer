(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

(* In Java an array is an Object, a Cloneable and a Serializable: the type verification accepts
   an array where one of these is expected, and nothing wider. *)

open! IStd
module F = Format

let sourcefile = Textual.SourceFile.create "a.sil"

let verify text =
  match TextualParser.parse_string sourcefile text with
  | Error _ ->
      print_endline "syntax error"
  | Ok module_ -> (
    match TextualVerification.verify_strict module_ with
    | Ok _ ->
        print_endline "verified"
    | Error errs ->
        List.iter errs ~f:(fun err ->
            F.printf "%a@\n" (TextualVerification.pp_error_with_sourcefile sourcefile) err ) ;
        F.print_flush () )


(* [lang] module where [T.f] passes a String array to [callee], whose parameter is [param] *)
let pass_array ~lang param =
  F.asprintf
    {|
.source_language = "%s"

type java::lang::Object = {}
type java::lang::String = {}
type java::lang::Cloneable = {}
type java::io::Serializable = {}

declare .static T.callee(%s) : void

define .static T.f(a: *(*java::lang::String)[]) : void {
  #b0:
      n0:*(*java::lang::String)[] = load &a
      n1 = T.callee(n0)
      ret null
}
|}
    lang param


let%expect_test "a Java array is an Object, a Cloneable and a Serializable" =
  verify (pass_array ~lang:"java" "*java::lang::Object") ;
  verify (pass_array ~lang:"java" "*java::lang::Cloneable") ;
  verify (pass_array ~lang:"java" "*java::io::Serializable") ;
  [%expect {|
    verified
    verified
    verified
    |}]


let%expect_test "a Java array is not another class, and a C array is not a struct" =
  verify (pass_array ~lang:"java" "*java::lang::String") ;
  verify (pass_array ~lang:"C" "*java::lang::Object") ;
  [%expect
    {|
    Textual: Type Error: expression n0 has type *(*java::lang::String)[], while a subtype of *java::lang::String was expected in a.sil at line 14, column 6
    Textual: Type Error: expression n0 has type *(*java::lang::String)[], while a subtype of *java::lang::Object was expected in a.sil at line 14, column 6
    |}]

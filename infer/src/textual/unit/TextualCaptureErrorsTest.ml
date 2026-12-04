(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

(* An internal error that the Textual reader runs into on one file's input must reject that file
   with an error, not raise: --capture-textual captures each file in turn and a raised exception
   stops the whole run. *)

open! IStd
module F = Format

let sourcefile = Textual.SourceFile.create "f.sil"

type outcome = Captured | Rejected of string list | Raised of string

let capture text =
  let open TextualParser in
  match parse_string sourcefile text with
  | exception exn ->
      Raised (Exn.to_string exn)
  | Error errs ->
      Rejected (List.map errs ~f:(error_to_string sourcefile))
  | Ok module_ -> (
    match
      let open IResult.Let_syntax in
      let* module_ = TextualFile.verify sourcefile module_ in
      TextualFile.textual_to_sil sourcefile module_
    with
    | exception exn ->
        Raised (Exn.to_string exn)
    | Ok _ ->
        Captured
    | Error (_, errs) ->
        Rejected (List.map errs ~f:(error_to_string sourcefile)) )


let show name text =
  let outcome = capture text in
  (name, outcome)


let print (name, outcome) =
  match outcome with
  | Captured ->
      F.printf "%s: captured@\n" name
  | Rejected errs ->
      List.iter errs ~f:(fun err -> F.printf "%s: rejected: %s@\n" name (String.strip err))
  | Raised exn ->
      F.printf "%s: RAISED %s@\n" name exn


let%expect_test "internal errors on one file's input are that file's errors" =
  let results =
    [ show "no source language" {|
define f() : void {
  #b0:
      ret null
}
|}
    ; show "wildcard field in C"
        {|
.source_language = "C"

type S = {f: int}

define f(p: *S) : int {
  #b0:
      n0:*S = load &p
      n1:int = load n0.?.f
      ret n1
}
|}
    ; show "toplevel define in Python"
        {|
.source_language = "python"

define f0(ret: int) : int {
  local l0: int
  #b0:
      n0 = load &ret
      ret &ret
}
|}
    ; show "C type in a Java procedure"
        {|
.source_language = "java"

define f(p: **int) : *int {
  #b0:
      ret null
}
|}
    ; show "a good file still captures"
        {|
.source_language = "C"

define g() : int {
  #b0:
      ret 0
}
|} ]
  in
  (* the reader logs each internal error, with a backtrace, before it is caught; that output
     depends on line numbers and is not what is tested *)
  ignore ([%expect.output] : string) ;
  List.iter results ~f:print ;
  [%expect
    {|
    no source language: rejected: Textual: Transformation Error: source_language attribute is either missing or has no value in f.sil at <unknown location>
    wildcard field in C: rejected: Textual: Transformation Error: a wildcard fieldname is only supported in Hack, Python or Swift in f.sil at <unknown location>
    toplevel define in Python: rejected: Textual: Transformation Error: Python frontend does not allow toplevel definitions in f.sil at <unknown location>
    C type in a Java procedure: rejected: Textual: Transformation Error: Expected java type but got int* in f.sil at <unknown location>
    a good file still captures: captured
    |}]

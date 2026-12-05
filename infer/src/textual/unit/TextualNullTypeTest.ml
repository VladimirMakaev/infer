(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

(* The type verification annotates an untyped [store] or [load] with the type it infers. The type of
   [null] is not a type of the Textual syntax, so that annotation is left out when the verified
   module is printed: the printed module parses back, and the verification infers the same type. *)

open! IStd
module F = Format

let sourcefile = Textual.SourceFile.create "null_type.sil"

let print module_ = F.asprintf "%a" (Textual.Module.pp ~show_location:false) module_

let parse_and_verify text =
  match TextualParser.parse_string sourcefile text with
  | Error errs ->
      List.iter errs ~f:(fun err ->
          F.printf "%s@\n" (String.strip (TextualParser.error_to_string sourcefile err)) ) ;
      None
  | Ok module_ -> (
    match TextualVerification.verify_strict module_ with
    | Ok verified ->
        Some verified
    | Error errs ->
        List.iter errs
          ~f:(F.printf "%a@\n" (TextualVerification.pp_error_with_sourcefile sourcefile)) ;
        None )


let%expect_test "a store of null prints without the type of null, and verifies back the same" =
  Option.iter
    (parse_and_verify
       {|
.source_language = "java"

type list = { header: *list }

define without_types.f(l: *list) : void {
  local x: *list
  #entry:
    store &l <- null
    store &x <- null:*list
    n0 = load &l
    n1 = load n0.list.header
    ret null
}
|} )
    ~f:(fun verified ->
      let printed = print verified in
      print_endline printed ;
      match parse_and_verify printed with
      | Some reverified ->
          F.printf "-- the printed module verifies back, %s@."
            ( if String.equal (print reverified) printed then "and prints the same"
              else "DIFFERENTLY" )
      | None ->
          print_endline "-- the printed module does NOT verify back" ) ;
  [%expect
    {|
    .source_language = "java"

    type list = {header: *list}

    define without_types.f(l: *list) : void {
      local x: *list
      #entry:
          store &l <- null
          store &x <- null:*list
          n0:*list = load &l
          n1:*list = load n0.list.header
          ret null

    }


    -- the printed module verifies back, and prints the same
    |}]

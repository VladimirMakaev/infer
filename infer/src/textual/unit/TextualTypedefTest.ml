(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

(* A typedef [type T equals T1, T2] is read as a struct without fields whose supers are the aliased
   types; it is printed back as a typedef. *)

open! IStd
module F = Format

let sourcefile = Textual.SourceFile.create "typedef.sil"

let parse text =
  match TextualParser.parse_string sourcefile text with
  | Ok module_ ->
      Some module_
  | Error errs ->
      List.iter errs ~f:(fun err ->
          F.printf "%s@\n" (String.strip (TextualParser.error_to_string sourcefile err)) ) ;
      None


let print module_ = F.asprintf "%a" (Textual.Module.pp ~show_location:false) module_

let%expect_test "a typedef prints back as a typedef and parses back" =
  Option.iter
    (parse
       {|
.source_language = "hack"

type HH::Capabilities::AccessGlobals equals void

type Num equals int_t, float_t .doc = "a number"

type C extends D = {x: int}
|} )
    ~f:(fun module_ ->
      let printed = print module_ in
      print_endline printed ;
      match parse printed with
      | Some reparsed ->
          F.printf "-- the printed module parses back, %s@."
            (if String.equal (print reparsed) printed then "and prints the same" else "DIFFERENTLY")
      | None ->
          print_endline "-- the printed module does NOT parse back" ) ;
  [%expect
    {|
    .source_language = "hack"

    type HH::Capabilities::AccessGlobals equals void

    type Num equals int_t, float_t .doc = "a number"

    type C extends D = {x: int}


    -- the printed module parses back, and prints the same
    |}]

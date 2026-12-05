(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

(* The Rust frontend names an enum's discriminant [@discriminant], a variant [E@Variant], a static
   [GLOBAL@crate::X], a tuple field [0] and an inherent method [crate::{crate::T}::m]. None of them is
   a plain identifier, so a Rust module is printed with them between backquotes, which reads back as
   the exact name. *)

open! IStd
module F = Format

let sourcefile = Textual.SourceFile.create "rust_names.sil"

let parse text =
  match TextualParser.parse_string sourcefile text with
  | Ok module_ ->
      Some module_
  | Error errs ->
      List.iter errs ~f:(fun err ->
          F.printf "%s@\n" (String.strip (TextualParser.error_to_string sourcefile err)) ) ;
      None


let print module_ = F.asprintf "%a" (Textual.Module.pp ~show_location:false) module_

let print_and_parse_back text =
  Option.iter (parse text) ~f:(fun module_ ->
      let printed = print module_ in
      print_endline printed ;
      match parse printed with
      | Some reparsed ->
          F.printf "-- the printed module parses back, %s@."
            (if String.equal (print reparsed) printed then "and prints the same" else "DIFFERENTLY")
      | None ->
          print_endline "-- the printed module does NOT parse back" )


let%expect_test "Rust names that are not identifiers are printed between backquotes" =
  print_and_parse_back
    {|
.source_language = "Rust"

type enums::Types = {`@discriminant`: int}

type `enums::Types@Named` extends enums::Types = {`@discriminant`: int; id: int}

type tuples::Pair = {`0`: int; `1`: int}

global `GLOBAL@global_place::X`: int

declare `empty_struct::{empty_struct::Adder}::add`(int, int) : int

define main(p: *tuples::Pair, t: *enums::Types) : int {
  #node_0:
      n0:int = load p.tuples::Pair.`0`
      n1:int = load t.enums::Types.`@discriminant`
      n2:int = load &`GLOBAL@global_place::X`
      n3 = `empty_struct::{empty_struct::Adder}::add`(n0, n1)
      ret n2
}
|} ;
  [%expect
    {|
    .source_language = "Rust"

    type enums::Types = {`@discriminant`: int}

    type `enums::Types@Named` extends enums::Types = {`@discriminant`: int;
                                                      id: int}

    type tuples::Pair = {`0`: int; `1`: int}

    global `GLOBAL@global_place::X`: int

    declare `empty_struct::{empty_struct::Adder}::add`(int, int) : int

    define main(p: *tuples::Pair, t: *enums::Types) : int {
      #node_0:
          n0:int = load p.tuples::Pair.`0`
          n1:int = load t.enums::Types.`@discriminant`
          n2:int = load &`GLOBAL@global_place::X`
          n3 = `empty_struct::{empty_struct::Adder}::add`(n0, n1)
          ret n2

    }


    -- the printed module parses back, and prints the same
    |}]


(* control: the other frontends that print their own dumps (Hack, Python, Swift) still print names
   as they are *)
let%expect_test "a Hack module still prints its names without backquotes" =
  Option.iter (parse {|
.source_language = "hack"

type `C@D` = {`@x`: int}
|} ) ~f:(fun module_ ->
      print_endline (print module_) ) ;
  [%expect {|
    .source_language = "hack"

    type C@D = {@x: int}
    |}]

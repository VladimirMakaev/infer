(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

(* With --store-textual, the capture of a Textual file stores the module it translated, for a later
   export. A module with block parameters must be stored as verified, not as transformed for the
   conversion to SIL: [out_of_ssa] turns block parameters into a variable it does not declare, so
   the stored text would not read back. *)

open! IStd
module F = Format

let sourcefile = Textual.SourceFile.create "stored.sil"

let pp_errors errs =
  List.iter errs ~f:(fun err ->
      F.printf "%s@\n" (String.strip (TextualParser.error_to_string sourcefile err)) )


(* the text the capture stores for [text] *)
let stored text =
  match TextualParser.parse_string sourcefile text with
  | Error errs ->
      pp_errors errs ;
      None
  | Ok module_ -> (
    match TextualParser.TextualFile.translate_keeping_procs sourcefile module_ with
    | Ok {textual_module; declared} ->
        List.iter declared ~f:(fun (_, errs) -> pp_errors errs) ;
        Some (F.asprintf "%a" (Textual.Module.pp ~show_location:false) textual_module)
    | Error (_, errs) ->
        pp_errors errs ;
        None )


let store_and_read_back text =
  Option.iter (stored text) ~f:(fun first ->
      print_endline first ;
      match stored first with
      | Some second ->
          F.printf "-- the stored text is captured again, and stored %s@."
            (if String.equal first second then "the same" else "DIFFERENTLY")
      | None ->
          print_endline "-- the stored text is NOT captured again" )


let%expect_test "a Java module with a block parameter is stored as verified" =
  store_and_read_back
    {|
.source_language = "java"

define f(x: int, y: int) : int {
  #entry:
    n0:int = load &y
    n1:int = load &x
    jmp lab1, lab2
  #lab1:
    n2 = __sil_plusa(n0, n1)
    jmp lab3(n2)
  #lab2:
    n3 = __sil_mult(n0, n1)
    jmp lab3(n3)
  #lab3(n4: int):
    ret n4
}
|} ;
  [%expect
    {|
    .source_language = "java"

    define f(x: int, y: int) : int {
      #entry:
          n0:int = load &y
          n1:int = load &x
          jmp lab1, lab2

      #lab1:
          n2 = __sil_plusa(n0, n1)
          jmp lab3(n2)

      #lab2:
          n3 = __sil_mult(n0, n1)
          jmp lab3(n3)

      #lab3(n4: int):
          ret n4

    }


    -- the stored text is captured again, and stored the same
    |}]


let%expect_test "a Hack module with a block parameter is stored as verified" =
  store_and_read_back
    {|
.source_language = "hack"

define f(x: int, y: int) : *int {
  #entry:
    n0 = &y
    n1 = &x
    jmp lab1, lab2(n0)
  #lab1:
    ret null
  #lab2(n4: *int):
    ret n4
}
|} ;
  [%expect
    {|
    .source_language = "hack"

    define f(x: int, y: int) : *int {
      #entry:
          n0 = &y
          n1 = &x
          jmp lab1, lab2(n0)

      #lab1:
          ret null

      #lab2(n4: *int):
          ret n4

    }


    -- the stored text is captured again, and stored the same
    |}]

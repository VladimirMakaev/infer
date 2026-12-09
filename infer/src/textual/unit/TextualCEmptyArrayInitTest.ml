(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

(* clang translates an empty initializer of an array, [static int a[] = {};], as the zero
   initialization of a primitive type: the integer 0 stored at the array type,
   [store &a <- 0:int[0]]. As Textual writes it, the store is verified and read back with the same
   constant and type. Any other value stored at an array type is still a type error. *)

open! IStd
module F = Format

let printf fmt = F.kasprintf print_string fmt

let check name text =
  let sourcefile = Textual.SourceFile.create name in
  match
    let open IResult.Let_syntax in
    let* module_ = TextualParser.parse_string sourcefile text in
    let* module_ = TextualParser.TextualFile.verify sourcefile module_ |> Result.map_error ~f:snd in
    TextualParser.TextualFile.textual_to_sil sourcefile module_ |> Result.map_error ~f:snd
  with
  | Error errs ->
      List.iter errs ~f:(fun err -> printf "%a@\n" (TextualParser.pp_error sourcefile) err)
  | Ok (({cfg} : TextualParser.TextualFile.sil), _) ->
      Cfg.iter_sorted cfg ~f:(fun pdesc ->
          printf "%a (%s)@\n" Procname.pp (Procdesc.get_proc_name pdesc)
            (if Procdesc.is_defined pdesc then "defined" else "declared only") ;
          Procdesc.iter_instrs
            (fun _ (instr : Sil.instr) ->
              match instr with
              | Store {e1; e2; typ} ->
                  printf "  store %a <- %a : %a@\n" Exp.pp e1 Exp.pp e2 (Typ.pp_full Pp.text) typ
              | _ ->
                  () )
            pdesc )


let%expect_test "an empty array initializer is verified and read back as the same store" =
  (* the export of [static int array2[] = {};] and, as a control, [static int array1[] = {1, 2}] *)
  check "empty_array.sil"
    {|
.source_language = "C"

global array1: .static_global .constant_array int[2]

global array2: .static_global .constant_array int[0]

define init_array2_ok() : void {
  #entry:
      store &array2 <- 0:int[0]
      ret null
}

define init_array1_ok() : void {
  #entry:
      store &array1[0] <- 1:int
      store &array1[1] <- 2:int
      ret null
}
|} ;
  [%expect
    {|
    init_array1_ok (defined)
      store &#GB<>$array1[0] <- 1 : int
      store &#GB<>$array1[1] <- 2 : int
    init_array2_ok (defined)
      store &#GB<>$array2 <- 0 : int[0*4]
    |}]


let%expect_test "another value stored at an array type is still a type error" =
  check "array_bad.sil"
    {|
.source_language = "C"

global array1: int[2]

define store_one_bad() : void {
  #entry:
      store &array1 <- 1:int[2]
      ret null
}
|} ;
  [%expect
    {| Textual: Type Error: expression 1 has type int, while a subtype of int[2] was expected in array_bad.sil at line 8, column 6 |}]

(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

(* The clang frontend returns a struct through a last formal named [__return_param] and records
   [has_added_return_param]; a C procedure read back from Textual with that formal records it too *)

open! IStd
module F = Format

let sourcefile = Textual.SourceFile.create "return_param.sil"

let%expect_test "a C procedure with a last __return_param formal has an added return parameter" =
  ( match
      TextualParser.parse_string sourcefile
        {|
.source_language = "C"

type big = {a: int}

define make(n: int, __return_param: *big) : void {
  #b0:
      ret null
}

define plain(n: int, p: *big) : void {
  #b0:
      ret null
}
|}
    with
  | Error errs ->
      List.iter errs ~f:(fun err ->
          F.printf "%s@\n" (String.strip (TextualParser.error_to_string sourcefile err)) )
  | Ok module_ -> (
    match TextualParser.TextualFile.translate_keeping_procs sourcefile module_ with
    | Error (_, errs) ->
        List.iter errs ~f:(fun err ->
            F.printf "%s@\n" (String.strip (TextualParser.error_to_string sourcefile err)) )
    | Ok {sil= {cfg}} ->
        Cfg.fold_sorted cfg ~init:() ~f:(fun () pdesc ->
            F.printf "%a: has_added_return_param=%b@\n" Procname.pp (Procdesc.get_proc_name pdesc)
              (Procdesc.get_attributes pdesc).has_added_return_param ) ) ) ;
  [%expect {|
    make: has_added_return_param=true
    plain: has_added_return_param=false
    |}]

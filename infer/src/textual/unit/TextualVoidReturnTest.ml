(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

(* A C or Java procedure returning void writes no return value: [ret null] in such a procedure
   becomes no SIL instruction, as in the native frontends. A procedure returning a value, and the
   other languages, store the ret expression in the return variable as before. *)

open! IStd
module F = Format

let sourcefile = Textual.SourceFile.create "v.sil"

(* the SIL instructions of each procedure of [text], in node order *)
let print_sil text =
  match TextualParser.parse_string sourcefile text with
  | Error _ ->
      print_endline "syntax error"
  | Ok module_ -> (
    match TextualParser.TextualFile.translate_keeping_procs sourcefile module_ with
    | Error (_, errs) ->
        List.iter errs ~f:(fun err ->
            print_endline
              ("rejected: " ^ String.strip (TextualParser.error_to_string sourcefile err)) )
    | Ok {sil= {cfg}} ->
        Cfg.iter_sorted cfg ~f:(fun pdesc ->
            F.printf "%a:@\n" Procname.pp (Procdesc.get_proc_name pdesc) ;
            Procdesc.iter_instrs
              (fun _ instr -> F.printf "  %a@\n" (Sil.pp_instr ~print_types:false Pp.text) instr)
              pdesc ) ;
        F.print_flush () )


let%expect_test "ret null in a void C procedure writes no return value" =
  print_sil
    {|
.source_language = "C"

declare g() : void

define f() : void {
  #b0:
      n0 = g()
      ret null
}

define h() : int {
  #b0:
      ret 1
}
|} ;
  [%expect
    {|
    f:
      n$0=_fun_g() [line 8, column 6]
    g:
    h:
      *&return:=1 [line 14, column 6]
    |}]


let%expect_test "ret null in a void Java method writes no return value" =
  print_sil
    {|
.source_language = "java"

define T.f() : void {
  #b0:
      ret null
}

define T.g() : *T {
  #b0:
      ret null
}
|} ;
  [%expect {|
    void T.f():
    T T.g():
      *&return:=null [line 11, column 6]
    |}]


let%expect_test "ret null in a void Hack function still stores the return value" =
  print_sil {|
.source_language = "hack"

define f() : void {
  #b0:
      ret null
}
|} ;
  [%expect {|
    f:
      *&return:=0 [line 6, column 6]
    |}]

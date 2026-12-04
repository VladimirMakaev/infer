(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

(* The basic verification reports an undeclared field once, rewrites it to the wildcard class and
   verifies again. A field in a terminator ([ret], [throw], the condition of an [if]) is rewritten
   like a field in an instruction, so the verification terminates. *)

open! IStd
module F = Format

let sourcefile = Textual.SourceFile.create "f.sil"

let parse text =
  match TextualParser.parse_string sourcefile text with
  | Ok module_ ->
      module_
  | Error errs ->
      List.iter errs ~f:(fun err ->
          F.printf "%s@\n" (String.strip (TextualParser.error_to_string sourcefile err)) ) ;
      Stdlib.failwith "parse error"


let with_buffer f =
  let buf = Buffer.create 256 in
  let fmt = F.formatter_of_buffer buf in
  f fmt ;
  F.pp_print_flush fmt () ;
  (* the logged errors go to the test output now, before [%expect.output] collects them *)
  Logging.flush_formatters () ;
  Buffer.contents buf


(* the basic verification alone: the errors left and the rewritten procedures *)
let basic_verification text =
  with_buffer (fun fmt ->
      let module_ = parse text in
      let errors, decls_env = TextualDecls.make_decls module_ in
      assert (List.is_empty errors) ;
      let module_, errors = TextualBasicVerification.run module_ decls_env in
      List.iter errors ~f:(fun err ->
          F.fprintf fmt "error: %a@\n" TextualBasicVerification.pp_error err ) ;
      List.iter module_.decls ~f:(function
        | Textual.Module.Proc pdesc ->
            F.fprintf fmt "%a@\n" (Textual.ProcDesc.pp ~show_location:false) pdesc
        | _ ->
            () ) )


let translate text =
  with_buffer (fun fmt ->
      let module_ = parse text in
      match TextualParser.TextualFile.translate_keeping_procs sourcefile module_ with
      | Ok {declared} ->
          F.fprintf fmt "captured@\n" ;
          List.iter declared ~f:(fun ((pdesc : Textual.ProcDesc.t), errs) ->
              List.iter errs ~f:(fun err ->
                  F.fprintf fmt "declared %a because of: %s@\n" Textual.QualifiedProcName.pp
                    pdesc.procdecl.qualified_name
                    (String.strip (TextualParser.error_to_string sourcefile err)) ) )
      | Error (_, errs) ->
          List.iter errs ~f:(fun err ->
              F.fprintf fmt "rejected: %s@\n"
                (String.strip (TextualParser.error_to_string sourcefile err)) ) )


(* each undeclared field is logged once: print the logged consistency errors, sorted *)
let print_logged logs =
  String.split_lines logs
  |> List.filter ~f:(String.is_prefix ~prefix:"SIL: Consistency Error")
  |> List.sort ~compare:String.compare
  |> List.iter ~f:(fun line -> print_endline ("logged: " ^ line))


let%expect_test "an undeclared field in a ret is rewritten" =
  let out =
    basic_verification
      {|
.source_language = "hack"

type S = {}

define get(p: *S) : int {
  #b0:
      n0:*S = load &p
      ret n0.S.f
}
|}
  in
  print_logged [%expect.output] ;
  print_string out ;
  [%expect
    {|
    logged: SIL: Consistency Error: field S.f is not declared in f.sil at line 9, column 13
    define get(p: *S) : int {
      #b0:
          n0:*S = load &p
          ret n0.?.f

    }
    |}]


let%expect_test "an undeclared field in an if condition and a throw is rewritten, not in a jmp" =
  (* the arguments of a jmp are neither verified nor rewritten *)
  let out =
    basic_verification
      {|
.source_language = "hack"

type S = {}

define f(p: *S) : *S {
  #b0:
      n0:*S = load &p
      if n0.S.c then jmp b1 else jmp b2
  #b1:
      throw n0.S.e
  #b2:
      jmp b3(n0.S.c)
  #b3(n1: *S):
      ret n1
}
|}
  in
  print_logged [%expect.output] ;
  print_string out ;
  [%expect
    {|
    logged: SIL: Consistency Error: field S.c is not declared in f.sil at line 9, column 12
    logged: SIL: Consistency Error: field S.e is not declared in f.sil at line 11, column 15
    define f(p: *S) : *S {
      #b0:
          n0:*S = load &p
          if n0.?.c then jmp b1 else jmp b2

      #b1:
          throw n0.?.e

      #b2:
          jmp b3(n0.S.c)

      #b3(n1: *S):
          ret n1

    }
    |}]


let%expect_test "a declared field in a ret is kept" =
  let out =
    basic_verification
      {|
.source_language = "hack"

type S = {f: int}

define get(p: *S) : int {
  #b0:
      n0:*S = load &p
      ret n0.S.f
}
|}
  in
  print_logged [%expect.output] ;
  print_string out ;
  [%expect
    {|
    define get(p: *S) : int {
      #b0:
          n0:*S = load &p
          ret n0.S.f

    }
    |}]


let%expect_test "in C, an undeclared field gets the same errors in a ret as in a load" =
  let in_ret =
    translate
      {|
.source_language = "C"

type S = {}

define get(p: *S) : int {
  #b0:
      n0:*S = load &p
      ret n0.S.f
}
|}
  in
  let logged_in_ret = [%expect.output] in
  let in_load =
    translate
      {|
.source_language = "C"

type S = {}

define get(p: *S) : int {
  #b0:
      n0:*S = load &p
      n1:int = load n0.S.f
      ret n1
}
|}
  in
  let logged_in_load = [%expect.output] in
  print_logged logged_in_ret ;
  print_string in_ret ;
  print_logged logged_in_load ;
  print_string in_load ;
  [%expect
    {|
    logged: SIL: Consistency Error: field S.f is not declared in f.sil at line 9, column 13
    captured
    declared get because of: Textual: Transformation Error: a wildcard fieldname is only supported in Hack, Python or Swift in f.sil at line 6, column 7
    logged: SIL: Consistency Error: field S.f is not declared in f.sil at line 9, column 23
    captured
    declared get because of: Textual: Transformation Error: a wildcard fieldname is only supported in Hack, Python or Swift in f.sil at line 6, column 7
    |}]

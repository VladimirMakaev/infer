(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

(* Like the clang frontend with a method it cannot translate, --capture-textual captures a
   procedure with an error as a declaration (its signature, no body) and the rest of the file as
   usual. An error outside any procedure rejects the file. *)

open! IStd
module F = Format

let sourcefile = Textual.SourceFile.create "p.sil"

let translate_to_string text =
  let buf = Buffer.create 256 in
  let fmt = F.formatter_of_buffer buf in
  let open TextualParser in
  ( match parse_string sourcefile text with
  | Error errs ->
      List.iter errs ~f:(fun err ->
          F.fprintf fmt "syntax: %s@\n" (String.strip (error_to_string sourcefile err)) )
  | Ok module_ -> (
    match TextualFile.translate_keeping_procs sourcefile module_ with
    | Error (_, errs) ->
        List.iter errs ~f:(fun err ->
            F.fprintf fmt "rejected: %s@\n" (String.strip (error_to_string sourcefile err)) )
    | Ok {sil= {cfg}; declared} ->
        List.iter declared ~f:(fun ((pdesc : Textual.ProcDesc.t), errs) ->
            F.fprintf fmt "declared %a because of:@\n" Textual.QualifiedProcName.pp
              pdesc.procdecl.qualified_name ;
            List.iter errs ~f:(fun err ->
                F.fprintf fmt "  %s@\n" (String.strip (error_to_string sourcefile err)) ) ) ;
        Cfg.fold_sorted cfg ~init:() ~f:(fun () pdesc ->
            let attrs = Procdesc.get_attributes pdesc in
            F.fprintf fmt "%a(%a) : %a %s@\n" Procname.pp (Procdesc.get_proc_name pdesc)
              (Pp.comma_seq (fun fmt (name, typ, _) ->
                   F.fprintf fmt "%a: %a" Mangled.pp name (Typ.pp_full Pp.text) typ ) )
              attrs.formals (Typ.pp_full Pp.text) attrs.ret_type
              (if attrs.is_defined then "defined" else "declared") ) ) ) ;
  F.pp_print_flush fmt () ;
  Buffer.contents buf


let translate text = print_string (translate_to_string text)

let%expect_test "a procedure with an error is captured as a declaration" =
  translate
    {|
.source_language = "C"

define good(p: *int) : int {
  #b0:
      n0:*int = load &p
      n1:int = load n0
      ret n1
}

define bad(x: int, p: *int) : int {
  #b0:
      n0 = undeclared(x)
      ret n0
}

define calls_bad(p: *int) : int {
  #b0:
      n0 = bad(1, null)
      ret n0
}
|} ;
  [%expect
    {|
    declared bad because of:
      SIL: Consistency Error: function undeclared which can be called with 1 arguments is not declared in p.sil at line 13, column 11
    bad(x: int,p: int*) : int declared
    calls_bad(p: int*) : int defined
    good(p: int*) : int defined
    |}]


let%expect_test "procedures are declared stage by stage" =
  (* the consistency check runs before the type check: [bad_type] is only found once [bad_call]
     is a declaration *)
  translate
    {|
.source_language = "C"

define bad_type(x: float) : *int {
  #b0:
      n0:float = load &x
      ret n0
}

define bad_call() : void {
  #b0:
      n0 = missing()
      ret null
}

define good() : int {
  #b0:
      ret 0
}
|} ;
  [%expect
    {|
    declared bad_call because of:
      SIL: Consistency Error: function missing which can be called with 0 arguments is not declared in p.sil at line 12, column 11
    declared bad_type because of:
      Textual: Type Error: expression n0 has type float, while a subtype of *int was expected in p.sil at line 7, column 6
    bad_call() : void declared
    bad_type(x: float) : int* declared
    good() : int defined
    |}]


let%expect_test "an error outside any procedure rejects the file, with its location" =
  translate
    {|
.source_language = "C"

type S = {f: int}

type S = {g: int}

define good() : int {
  #b0:
      ret 0
}
|} ;
  [%expect
    {| rejected: SIL: Consistency Error: type S is declared twice in the same file in p.sil at line 6, column 5 |}]


let%expect_test "a second implementation is captured as a declaration, with its location" =
  translate
    {|
.source_language = "C"

define f(x: int) : int {
  #b0:
      ret x
}

define f(x: int) : int {
  #b0:
      ret 0
}
|} ;
  [%expect
    {|
    declared f because of:
      SIL: Consistency Error: function f is implemented twice in the same file in p.sil at line 9, column 7
    f(x: int) : int defined
    |}]


let%expect_test "a file rejected after a procedure is declared reports every error" =
  (* [bad] becomes a declaration; then the translation to SIL rejects the file with an error outside
     any procedure (a Java type name with arguments; a C type name may have template arguments) *)
  let out =
    translate_to_string
      {|
.source_language = "java"

type S<T> = {f: int}

define bad() : void {
  #b0:
      n0 = missing()
      ret null
}
|}
  in
  ignore ([%expect.output] : string) ;
  print_string out ;
  [%expect
    {|
    rejected: SIL: Consistency Error: function missing which can be called with 0 arguments is not declared in p.sil at line 8, column 11
    rejected: Textual: Transformation Error: to_sil conversion failed on Java type name with non-empty args in p.sil at <unknown location>
    |}]


let%expect_test "an internal error while translating a procedure declares that procedure" =
  (* type expressions where values are expected, passed to a callee ([alloc]) or to an arithmetic
     builtin ([iterate_arraysize], sizeof(a) / sizeof(a[0])): verification accepts them, the
     translation to SIL cannot represent them *)
  let out =
    translate_to_string
      {|
.source_language = "C"

type node = {next: *node}

declare malloc(node) : *void

define alloc() : *void {
  #b0:
      n0 = malloc(<node>)
      ret n0
}

define iterate_arraysize(n: int) : int {
  #b0:
      n0:int = load &n
      jmp b1, b2
  #b1:
      prune __sil_lt(n0, __sil_divi(<int>, <int>))
      ret 1
  #b2:
      prune __sil_lnot(__sil_lt(n0, __sil_divi(<int>, <int>)))
      ret 0
}

define good(p: *int) : int {
  #b0:
      n0:*int = load &p
      n1:int = load n0
      ret n1
}
|}
  in
  ignore ([%expect.output] : string) ;
  print_string out ;
  [%expect
    {|
    declared alloc because of:
      Textual: Transformation Error: Internal error: type expressions should not appear outside builtins, proc: alloc() : *void, exp: <node> in p.sil at line 8, column 7
    declared iterate_arraysize because of:
      Textual: Transformation Error: Internal error: type expressions should not appear outside builtins, proc: iterate_arraysize(int) : int, exp: __sil_lt(n0, __sil_divi(<int>, <int>)) in p.sil at line 14, column 7
    alloc() : void* declared
    good(p: int*) : int defined
    iterate_arraysize(n: int) : int declared
    |}]

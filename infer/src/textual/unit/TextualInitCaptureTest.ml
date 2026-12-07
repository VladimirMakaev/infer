(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

(* A C++ lambda's init-capture, [[self = shared_from_this()]], is a variable of the procedure that
   builds the lambda, which that procedure does not declare. The variable holds the class: the call
   initialising it writes into it through its return formal, and its destructor runs on it. Clang
   captures it by value at a reference to the class, so the closure's [.captured] attribute has the
   type [.lvalue_reference *T], and its value is read at that type. *)

open! IStd
module F = Format

let printf fmt = F.kasprintf print_string fmt

let textual_sourcefile = Textual.SourceFile.create "init_capture.sil"

let pp_errors errors =
  List.iter errors ~f:(fun err -> printf "%a@\n" (TextualParser.pp_error textual_sourcefile) err)


let verify text =
  match
    let open IResult.Let_syntax in
    let* module_ = TextualParser.parse_string textual_sourcefile text in
    let* module_ =
      TextualParser.TextualFile.verify textual_sourcefile module_ |> Result.map_error ~f:snd
    in
    TextualParser.TextualFile.textual_to_sil textual_sourcefile module_ |> Result.map_error ~f:snd
  with
  | Ok _ ->
      print_endline "ACCEPTED"
  | Error errs ->
      pp_errors errs


(* the module of [void M::run() { auto later = [self = shared_from_this()]() { self->go(); };
   later(); }], with [CAPTURE] the closure's [.captured] attribute and [READ] the instruction that
   reads the captured value *)
let module_ ~capture ~read =
  Printf.sprintf
    {|
.source_language = "C"

type M = .annot = "Cpp-Class" {}

type Other = .annot = "Cpp-Class" {}

type L = .annot = "Cpp-Class" {}

declare .added_return_param M.shared_from_this(this: *M, __return_param: *std::shared_ptr<M>) : void

declare std::shared_ptr<M>.`~shared_ptr`(this: *std::shared_ptr<M>) : void

declare .captured = "self,self{1},by_value,<.lvalue_reference *std::shared_ptr<M>>" L.`operator()`(this: *L) : void

type std::shared_ptr<M> = .annot = "Cpp-Class" {}

define M.run(this: *M) : void {
  local `later{2}`: L
  #entry:
      n0:*M = load &this
      n1 = .assign_last M.shared_from_this(n0, &`self{1}`)
      %s
      store &`later{2}` <- %s fun () -> L.`operator()`(n2) : L
      n3 = std::shared_ptr<M>.`~shared_ptr`(&`self{1}`)
      ret null
}
|}
    read capture


let by_value = {|.captured = "self,self{1},by_value,<.lvalue_reference *std::shared_ptr<M>>"|}

let%expect_test "a class init-capture is a variable of the class, read at a reference to capture it"
    =
  verify
    (module_ ~capture:by_value ~read:"n2:.lvalue_reference *std::shared_ptr<M> = load &`self{1}`") ;
  [%expect {| ACCEPTED |}]


(* the controls: what the variable holds is still checked *)
let%expect_test "an init-capture read at a reference to another class is rejected" =
  verify (module_ ~capture:by_value ~read:"n2:.lvalue_reference *Other = load &`self{1}`") ;
  [%expect
    {| Textual: Type Error: expression &self{1} has type *std::shared_ptr<M>, while a subtype of *.lvalue_reference *Other was expected in init_capture.sil at line 23, column 42 |}]


let%expect_test "a class init-capture read at a plain pointer is rejected" =
  verify (module_ ~capture:by_value ~read:"n2:*std::shared_ptr<M> = load &`self{1}`") ;
  [%expect
    {| Textual: Type Error: expression &self{1} has type *std::shared_ptr<M>, while a subtype of **std::shared_ptr<M> was expected in init_capture.sil at line 23, column 37 |}]


(* a by-reference init-capture, [[&self = ...]], is a reference variable: it keeps the reference
   type, so the uses that need the class itself are rejected *)
let%expect_test "a by-reference init-capture holds a reference" =
  verify
    (module_ ~capture:{|.captured = "self,self{1},by_ref,<.lvalue_reference *std::shared_ptr<M>>"|}
       ~read:"n2:.lvalue_reference *std::shared_ptr<M> = load &`self{1}`" ) ;
  [%expect
    {|
    Textual: Type Error: expression &self{1} has type **std::shared_ptr<M>, while a subtype of *std::shared_ptr<M> was expected in init_capture.sil at line 22, column 48
    Textual: Type Error: expression &self{1} has type **std::shared_ptr<M>, while a subtype of *std::shared_ptr<M> was expected in init_capture.sil at line 25, column 45
    |}]


(* through a reference to a class, a load is of the class: a class reached through a reference is
   not read at a reference again *)
let%expect_test "a class read through a reference at a reference is rejected" =
  verify
    {|
.source_language = "C"

type std::shared_ptr<M> = .annot = "Cpp-Class" {}

define keep(r: .lvalue_reference *std::shared_ptr<M>) : void {
  #entry:
      n0:.lvalue_reference *std::shared_ptr<M> = load &r
      n1:.lvalue_reference *std::shared_ptr<M> = load n0
      ret null
}
|} ;
  [%expect
    {| Textual: Type Error: expression n0 has type .lvalue_reference *std::shared_ptr<M>, while a subtype of *.lvalue_reference *std::shared_ptr<M> was expected in init_capture.sil at line 9, column 6 |}]

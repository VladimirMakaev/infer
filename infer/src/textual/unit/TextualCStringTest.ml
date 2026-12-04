(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

(* A C string literal is an array of [char]: [puts("hello")] passes it where a [char*] is
   expected, and [char s[] = "..."] or an array formal takes it by address. The Textual file must
   verify and read back as the same call. *)

open! IStd
module F = Format

let printf fmt = F.kasprintf print_string fmt

let sourcefile = SourceFile.invalid __FILE__

let textual_sourcefile = Textual.SourceFile.create "string.sil"

let loc = Location.dummy

let f = Procname.from_string_c_fun "f"

let puts = Procname.from_string_c_fun "puts"

let id n = Ident.create Ident.knormal n

let char_ptr = Typ.mk_ptr StdTyp.char

(* int f() { return puts("hello"); } as clang captures it *)
let captured_call =
  Sil.Call
    ( (id 0, StdTyp.int)
    , Exp.Const (Cfun puts)
    , [(Exp.Const (Cstr "hello"), char_ptr)]
    , loc
    , CallFlags.default )


let sil_program () =
  let cfg = Cfg.create () in
  let attrs = {(ProcAttributes.default sourcefile f) with is_defined= true; ret_type= StdTyp.int} in
  let pdesc = Cfg.create_proc_desc cfg attrs in
  let instrs =
    [ captured_call
    ; Sil.Store {e1= Exp.Lvar (Pvar.get_ret_pvar f); typ= StdTyp.int; e2= Exp.Var (id 0); loc} ]
  in
  let node kind instrs = Procdesc.create_node pdesc loc kind instrs in
  let start = node Start_node [] in
  let body = node (Stmt_node MethodBody) instrs in
  let exit = node Exit_node [] in
  Procdesc.set_start_node pdesc start ;
  Procdesc.set_exit_node pdesc exit ;
  Procdesc.node_set_succs pdesc start ~normal:[body] ~exn:[] ;
  Procdesc.node_set_succs pdesc body ~normal:[exit] ~exn:[] ;
  cfg


let pp_errors errors =
  List.iter errors ~f:(fun err -> printf "%a@\n" (TextualParser.pp_error textual_sourcefile) err)


let capture text =
  let open IResult.Let_syntax in
  let* module_ = TextualParser.parse_string textual_sourcefile text in
  let* module_ =
    TextualParser.TextualFile.verify textual_sourcefile module_ |> Result.map_error ~f:snd
  in
  TextualParser.TextualFile.textual_to_sil textual_sourcefile module_
  |> Result.map ~f:(fun (({cfg} : TextualParser.TextualFile.sil), _) -> cfg)
  |> Result.map_error ~f:snd


let calls cfg =
  Cfg.fold_sorted cfg ~init:[] ~f:(fun acc pdesc ->
      Procdesc.fold_instrs pdesc ~init:acc ~f:(fun acc _node instr ->
          match instr with Sil.Call _ -> instr :: acc | _ -> acc ) )


(* the same call, locations aside: return ident and type, callee, each argument and its type, flags *)
let same_call (a : Sil.instr) (b : Sil.instr) =
  match (a, b) with
  | Call ((ra, ta), ca, argsa, _, fa), Call ((rb, tb), cb, argsb, _, fb) ->
      Ident.equal ra rb && Typ.equal ta tb && Exp.equal ca cb && CallFlags.equal fa fb
      && List.equal (fun (ea, ta) (eb, tb) -> Exp.equal ea eb && Typ.equal ta tb) argsa argsb
  | _ ->
      false


let%expect_test "a C string literal passed for a char pointer reads back as the same call" =
  let text =
    TextualOfSil.to_string ~lang:C ~filename:"string.sil" (Tenv.create ()) (sil_program ())
    |> Option.value_exn
  in
  ignore ([%expect.output] : string) ;
  String.split_lines text
  |> List.filter ~f:(String.is_substring ~substring:"puts")
  |> List.iter ~f:(fun line -> print_endline (String.strip line)) ;
  ( match capture text with
  | Error errs ->
      pp_errors errs
  | Ok cfg ->
      List.iter (calls cfg) ~f:(fun back ->
          printf "read back: %a@\n" (Sil.pp_instr ~print_types:true Pp.text) back ;
          printf "same call as captured: %b@\n" (same_call back captured_call) ) ) ;
  [%expect
    {|
    declare puts(*int<char>) : int
    n0 = puts("hello") @?
    read back: n$0=_fun_puts("hello":char*) [line -1]
    same call as captured: true
    |}]


let verify text =
  match capture text with Error errs -> pp_errors errs | Ok _ -> print_endline "ACCEPTED"


let%expect_test "a C string literal is taken by address for a char array formal" =
  verify
    {|
.source_language = "C"

declare g(int<char>[]) : int

define f() : int {
  #entry:
      n0 = g("abc")
      ret n0
}
|} ;
  [%expect {| ACCEPTED |}]


let%expect_test "a C string literal is stored into a char pointer" =
  verify
    {|
.source_language = "C"

define f() : void {
  local p: *int<char>
  #entry:
      store &p <- "abc":*int<char>
      ret null
}
|} ;
  [%expect {| ACCEPTED |}]


let%expect_test "a C++ string literal is passed where an overload is declared with a struct pointer"
    =
  (* C++ overloads come back under one name: [s.assign("string")] calls [assign(const char* )], and
     the declaration comes from [assign(const basic_string&)]; a literal was accepted there before,
     typed [*String], and SIL accepts it *)
  verify
    {|
.source_language = "C"

type std::basic_string = {}

declare std::basic_string.assign(.lvalue_reference *std::basic_string, .lvalue_reference *std::basic_string) : .lvalue_reference *std::basic_string

define f(source: *std::basic_string) : void {
  #entry:
      n0:*std::basic_string = load &source
      n1 = std::basic_string.assign(n0, "string")
      ret null
}
|} ;
  [%expect {| ACCEPTED |}]


let%expect_test "a C string literal is not a pointer to float" =
  verify
    {|
.source_language = "C"

declare g(*float) : int

define f() : int {
  #entry:
      n0 = g("abc")
      ret n0
}
|} ;
  [%expect
    {| Textual: Type Error: expression "abc" has type *int<char>[], while a subtype of *float was expected in string.sil at line 8, column 6 |}]


let%expect_test "outside C, a string literal stays a String" =
  verify
    {|
.source_language = "java"

declare T.g(*int<char>) : int

define T.f() : int {
  #entry:
      n0 = T.g("abc")
      ret n0
}
|} ;
  [%expect
    {| Textual: Type Error: expression "abc" has type *String, while a subtype of *int<char> was expected in string.sil at line 8, column 6 |}]

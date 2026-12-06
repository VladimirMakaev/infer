(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

(* A pointer type keeps its attributes (C++ references, ObjC pointer kinds) when it is written as a
   type expression, `<...>`: the printer writes them before the star, as in declarations, loads and
   stores, and the parser reads them back. *)

open! IStd
module F = Format
open Textual

let sourcefile = SourceFile.create "ptr_attributes.sil"

let parse text =
  match TextualParser.parse_string sourcefile text with
  | Ok module_ ->
      Some module_
  | Error errs ->
      List.iter errs ~f:(fun err ->
          F.printf "%s@\n" (String.strip (TextualParser.error_to_string sourcefile err)) ) ;
      None


let print module_ = F.asprintf "%a" (Module.pp ~show_location:false) module_

let string_ptr attr = Typ.Ptr (Typ.Struct (TypeName.of_string "std::string"), [attr])

let%expect_test "a type expression prints its pointer attributes" =
  F.printf "%a@\n%a@\n" Exp.pp
    (Exp.Typ (string_ptr Attr.ptr_rvalue_reference))
    Exp.pp
    (Exp.Typ (string_ptr Attr.ptr_lvalue_reference)) ;
  [%expect {|
    <.rvalue_reference *std::string>
    <.lvalue_reference *std::string>
    |}]


let text =
  {|
.source_language = "C++"

type std::string = {size: int}

define f(s: .rvalue_reference *std::string, t: .lvalue_reference *std::string) : int {
  local r: .lvalue_reference *std::string
  #b0:
      _ = __sil_metadata_variable_lifetime_begins(&r, <.lvalue_reference *std::string>)
      n0:.rvalue_reference *std::string = load &s
      n1 = __sil_cast(<.rvalue_reference *std::string>, n0)
      n2:int = load __sil_cast(<.rvalue_reference *std::string>, n0).std::string.size
      ret n2
}
|}


let%expect_test "a cast to a reference type reads back with its attribute" =
  Option.iter (parse text) ~f:(fun module_ -> print_endline (print module_)) ;
  [%expect
    {|
    .source_language = "C++"

    type std::string = {size: int}

    define f(s: .rvalue_reference *std::string, t: .lvalue_reference *std::string) : int {
      local r: .lvalue_reference *std::string
      #b0:
          _ = __sil_metadata_variable_lifetime_begins(&r, <.lvalue_reference *std::string>)
          n0:.rvalue_reference *std::string = load &s
          n1 = __sil_cast(<.rvalue_reference *std::string>, n0)
          n2:int = load __sil_cast(<.rvalue_reference *std::string>, n0).std::string.size
          ret n2

    }
    |}]


let c_text =
  {|
.source_language = "C"

type S = {f: int}

declare g(.lvalue_reference *int, .rvalue_reference *S, **S) : void

define f(s: .rvalue_reference *S, t: .lvalue_reference *S, p: *S) : void {
  local r: .lvalue_reference *S
  #b0:
      n0:.rvalue_reference *S = load &s
      n1:.lvalue_reference *int = load __sil_cast(<.lvalue_reference *int>, n0)
      n2 = g(n1, n0, &p)
      ret null
}
|}


let%expect_test "C++ references read back as references in formals, locals, loads and calls" =
  let pp_typ = IR.Typ.pp_full Pp.text in
  Option.iter (parse c_text) ~f:(fun module_ ->
      match TextualParser.TextualFile.translate_keeping_procs sourcefile module_ with
      | Error (_, errs) ->
          List.iter errs ~f:(fun err ->
              F.printf "%s@\n" (String.strip (TextualParser.error_to_string sourcefile err)) )
      | Ok {sil= {cfg}} ->
          Cfg.fold_sorted cfg ~init:() ~f:(fun () pdesc ->
              let attrs = Procdesc.get_attributes pdesc in
              F.printf "%a: formals %a; locals %a@\n" Procname.pp (Procdesc.get_proc_name pdesc)
                (Pp.comma_seq (fun fmt (_, typ, _) -> pp_typ fmt typ))
                attrs.formals
                (Pp.comma_seq (fun fmt ({typ} : ProcAttributes.var_data) -> pp_typ fmt typ))
                attrs.locals ;
              Procdesc.iter_instrs
                (fun _ (instr : Sil.instr) ->
                  match instr with
                  | Load {typ} ->
                      F.printf "  load %a@\n" pp_typ typ
                  | Call (_, IR.Exp.Const (IR.Const.Cfun callee), args, _, _) ->
                      F.printf "  call %a(%a)@\n" Procname.pp callee
                        (Pp.comma_seq (fun fmt (_, typ) -> pp_typ fmt typ))
                        args
                  | _ ->
                      () )
                pdesc ) ) ;
  [%expect
    {|
    f: formals S&&,S&,S*; locals S&
      load S&&
      load int&
      call g(int&,S&&,S**)
    g: formals int&,S&&,S**; locals
    |}]

(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

(* The clang frontend types a call's argument by its own expression. A const object passed where the
   callee takes a pointer to its class (the receiver of the destructor of a const temporary) is a
   pointer to the const class in the native call, and Pulse names the temporary by that type ("a C++
   temporary of type `T const *`"). Read back from Textual, the argument took the callee's formal,
   [T*]. It now keeps its own type when that type only adds const to the formal's class. A reference
   formal, another class and a variable that is not const keep the formal's type. *)

open! IStd
module F = Format

let text =
  {|
.source_language = "c"

type T = {v: int}

type U = {w: int}

declare destroy(*T) : void

declare by_ref(.lvalue_reference *T) : void

declare other(*U) : void

define f() : void {
  local ctmp: .constant T, tmp: T
  #entry:
    n0 = destroy(&ctmp)
    n1 = destroy(&tmp)
    n2 = by_ref(&ctmp)
    n3 = other(&ctmp)
    ret null
}
|}


let capture sourcefile text =
  let open IResult.Let_syntax in
  let* module_ = TextualParser.parse_string sourcefile text in
  let* module_ = TextualParser.TextualFile.verify sourcefile module_ |> Result.map_error ~f:snd in
  TextualParser.TextualFile.textual_to_sil sourcefile module_
  |> Result.map ~f:(fun (({cfg} : TextualParser.TextualFile.sil), _) -> cfg)
  |> Result.map_error ~f:snd


let%expect_test "a const object passed to a pointer to its class keeps its const class" =
  let sourcefile = Textual.SourceFile.create "args.sil" in
  ( match capture sourcefile text with
  | Error errs ->
      List.iter errs ~f:(fun err -> F.printf "%a@\n" (TextualParser.pp_error sourcefile) err)
  | Ok cfg ->
      Cfg.fold_sorted cfg ~init:() ~f:(fun () pdesc ->
          Procdesc.iter_instrs
            (fun _ (instr : Sil.instr) ->
              match instr with
              | Call (_, Const (Cfun callee), args, _, _) ->
                  F.printf "%a(%a)@\n" Procname.pp callee
                    (Pp.comma_seq (fun fmt (exp, typ) ->
                         F.fprintf fmt "%a: %a" Exp.pp exp (Typ.pp_full Pp.text) typ ) )
                    args
              | _ ->
                  () )
            pdesc ) ) ;
  F.print_flush () ;
  [%expect
    {|
    destroy(&ctmp: T const *)
    destroy(&tmp: T*)
    by_ref(&ctmp: T&)
    other(&ctmp: U*)
    |}]

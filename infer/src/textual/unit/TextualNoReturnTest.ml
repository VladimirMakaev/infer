(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

(* A procedure known not to return ([noreturn] in C) keeps that fact through Textual, whether the
   file defines it or only calls it: the analyses stop a path at a call to it. *)

open! IStd
module F = Format

let sourcefile = SourceFile.create ~check_abs_path:false "noreturn.c"

let textual_sourcefile = Textual.SourceFile.create "noreturn.sil"

let loc = Location.none sourcefile

let c_fun = Procname.from_string_c_fun

let call callee args =
  Sil.Call
    ( (Ident.create_fresh Ident.knormal, StdTyp.void)
    , Exp.Const (Cfun callee)
    , args
    , loc
    , CallFlags.default )


(* a void procedure; with [body], defined as one node making these calls *)
let add_proc cfg ?body ?(is_no_return = false) ?(formals = []) pname =
  let attrs =
    { (ProcAttributes.default sourcefile pname) with
      is_defined= Option.is_some body
    ; is_no_return
    ; formals=
        List.map formals ~f:(fun (name, typ) -> (Mangled.from_string name, typ, Annot.Item.empty))
    ; ret_type= StdTyp.void
    ; loc }
  in
  let pdesc = Cfg.create_proc_desc cfg attrs in
  Option.iter body ~f:(fun instrs ->
      let node kind instrs = Procdesc.create_node pdesc loc kind instrs in
      let start = node Start_node [] in
      let exit = node Exit_node [] in
      let block = node (Stmt_node MethodBody) instrs in
      Procdesc.set_start_node pdesc start ;
      Procdesc.set_exit_node pdesc exit ;
      Procdesc.node_set_succs pdesc start ~normal:[block] ~exn:[] ;
      Procdesc.node_set_succs pdesc block ~normal:[exit] ~exn:[] )


let print_procs cfg =
  Cfg.iter_sorted cfg ~f:(fun pdesc ->
      let {ProcAttributes.is_defined; is_no_return; formals} = Procdesc.get_attributes pdesc in
      F.printf "%a: %s%s, %d formals@\n" Procname.pp (Procdesc.get_proc_name pdesc)
        (if is_defined then "defined" else "declared")
        (if is_no_return then ", noreturn" else "")
        (List.length formals) )


let read_back text =
  match TextualParser.parse_string textual_sourcefile text with
  | Error _ ->
      F.printf "syntax error@\n"
  | Ok module_ -> (
    match TextualParser.TextualFile.translate_keeping_procs textual_sourcefile module_ with
    | Error _ ->
        F.printf "rejected@\n"
    | Ok {sil= {cfg}} ->
        print_procs cfg )


let%expect_test "noreturn procedures keep their attribute through the round trip" =
  Ident.NameGenerator.reset () ;
  let cfg = Cfg.create () in
  let fatal = c_fun "fatal" and ext = c_fun "ext" and die = c_fun "die" and f = c_fun "f" in
  (* declared [noreturn] and only called, as [void __attribute__((noreturn)) fatal(int);] *)
  add_proc cfg fatal ~is_no_return:true ~formals:[("code", StdTyp.int)] ;
  (* an ordinary callee that the file only calls *)
  add_proc cfg ext ;
  (* defined [noreturn] *)
  add_proc cfg die ~is_no_return:true ~body:[call fatal [(Exp.one, StdTyp.int)]] ;
  add_proc cfg f ~body:[call ext []; call fatal [(Exp.zero, StdTyp.int)]] ;
  F.printf "native:@\n" ;
  print_procs cfg ;
  ( match TextualOfSil.to_string ~lang:C ~filename:"noreturn.sil" (Tenv.create ()) cfg with
  | None ->
      F.printf "no textual@\n"
  | Some text ->
      String.split_lines text
      |> List.iter ~f:(fun line ->
          if String.is_prefix line ~prefix:"declare" || String.is_prefix line ~prefix:"define" then
            F.printf "%s@\n" line ) ;
      F.printf "round trip:@\n" ;
      read_back text ) ;
  F.print_flush () ;
  Ident.NameGenerator.reset () ;
  [%expect
    {|
    native:
    die: defined, noreturn, 0 formals
    ext: declared, 0 formals
    f: defined, 0 formals
    fatal: declared, noreturn, 1 formals
    declare ext() : void
    declare .noreturn fatal(code: int) : void
    define f() : void {
    define .noreturn die() : void {
    round trip:
    die: defined, noreturn, 0 formals
    ext: declared, 0 formals
    f: defined, 0 formals
    fatal: declared, noreturn, 1 formals
    |}]


let%expect_test "a declaration without the attribute reads as before" =
  Ident.NameGenerator.reset () ;
  read_back
    {|
    .source_language = "C"

    declare .noreturn fatal(int) : void

    declare ext(int) : void

    define g(x: int) : void {
      #b0:
        n0 = ext(1)
        n1 = fatal(0)
        ret null
    }
    |} ;
  F.print_flush () ;
  [%expect
    {|
    ext: declared, 1 formals
    fatal: declared, noreturn, 1 formals
    g: defined, 1 formals
    |}]

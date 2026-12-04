(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

(* The clang and Java frontends keep blocks that no path from the entry reaches (code after a
   return, a label nobody jumps to). Reading the Textual of a C or Java procedure keeps them too, so
   the procedure has its native nodes. Other languages drop them as before. *)

open! IStd
module F = Format

let sourcefile = SourceFile.create ~check_abs_path:false "dead.c"

let loc = Location.none sourcefile

(* every node with its id and number of instructions *)
let print_nodes pdesc =
  F.printf "%a:" Procname.pp (Procdesc.get_proc_name pdesc) ;
  List.iter (Procdesc.get_nodes pdesc) ~f:(fun node ->
      F.printf " %d(%d)"
        (Procdesc.Node.get_id node :> int)
        (Instrs.count (Procdesc.Node.get_instrs node)) ) ;
  F.printf "@\n"


let read_back textual_file text =
  match TextualParser.parse_string textual_file text with
  | Error _ ->
      print_endline "syntax error"
  | Ok module_ -> (
    match TextualParser.TextualFile.translate_keeping_procs textual_file module_ with
    | Error _ ->
        print_endline "rejected"
    | Ok {sil= {cfg}} ->
        Cfg.iter_sorted cfg ~f:print_nodes )


let%expect_test "a C procedure keeps a block after its return" =
  Ident.NameGenerator.reset () ;
  let cfg = Cfg.create () in
  let pname = Procname.from_string_c_fun "f" in
  let attrs =
    {(ProcAttributes.default sourcefile pname) with is_defined= true; ret_type= StdTyp.int; loc}
  in
  let pdesc = Cfg.create_proc_desc cfg attrs in
  let node kind instrs = Procdesc.create_node pdesc loc kind instrs in
  let ret value =
    Sil.Store
      { e1= Exp.Lvar (Pvar.get_ret_pvar pname)
      ; typ= StdTyp.int
      ; e2= Exp.Const (Cint (IntLit.of_int value))
      ; loc }
  in
  let start = node Start_node [] in
  let exit = node Exit_node [] in
  let body = node (Stmt_node ReturnStmt) [ret 1] in
  (* no path reaches it: the code after [return 1] *)
  let dead = node (Stmt_node ReturnStmt) [ret 2] in
  Procdesc.set_start_node pdesc start ;
  Procdesc.set_exit_node pdesc exit ;
  Procdesc.node_set_succs pdesc start ~normal:[body] ~exn:[] ;
  Procdesc.node_set_succs pdesc body ~normal:[exit] ~exn:[] ;
  Procdesc.node_set_succs pdesc dead ~normal:[exit] ~exn:[] ;
  F.printf "native: " ;
  print_nodes pdesc ;
  ( match TextualOfSil.to_string ~lang:C ~filename:"dead.sil" (Tenv.create ()) cfg with
  | None ->
      print_endline "no textual"
  | Some text ->
      F.printf "round trip: " ;
      read_back (Textual.SourceFile.create "dead.sil") text ) ;
  F.print_flush () ;
  Ident.NameGenerator.reset () ;
  [%expect {|
    native: f: 4(1) 3(1) 2(0) 1(0)
    round trip: f: 4(1) 3(1) 2(0) 1(0)
    |}]


let%expect_test "a Hack procedure still drops an unreachable block" =
  read_back
    (Textual.SourceFile.create "dead_hack.sil")
    {|
.source_language = "hack"

define f() : int {
  #b0:
      ret 1
  #b1:
      ret 2
}
|} ;
  F.print_flush () ;
  [%expect {| f: 4(1) 3(0) 2(0) 1(0) |}]

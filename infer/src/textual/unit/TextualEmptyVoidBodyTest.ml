(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

(* The clang frontend makes an empty void procedure a start node that flows into the exit node. Its
   Textual needs one block ([ret null]); reading the Textual of such a C procedure back gives the
   native start and exit nodes only. *)

open! IStd
module F = Format

let sourcefile = SourceFile.create ~check_abs_path:false "empty.c"

let loc = Location.none sourcefile

(* every node with its id, kind and successors *)
let print_nodes pdesc =
  F.printf "%a:" Procname.pp (Procdesc.get_proc_name pdesc) ;
  List.iter (Procdesc.get_nodes pdesc) ~f:(fun node ->
      let id n = (Procdesc.Node.get_id n :> int) in
      F.printf " %d->[%s]" (id node)
        (String.concat ~sep:","
           (List.map (Procdesc.Node.get_succs node) ~f:(fun n -> Int.to_string (id n))) ) ) ;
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


let at line col = {loc with line; col}

(* a void C procedure defined at [line], as clang makes it: [`Empty] is start -> exit,
   [`Return_stmt] has an empty node for a [return;] statement, [`Instrs] a node with [instrs] *)
let add_proc cfg name ~line body =
  let pname = Procname.from_string_c_fun name in
  let proc_loc = at line 1 in
  let attrs =
    { (ProcAttributes.default sourcefile pname) with
      is_defined= true
    ; ret_type= StdTyp.void
    ; loc= proc_loc }
  in
  let pdesc = Cfg.create_proc_desc cfg attrs in
  let node loc kind instrs = Procdesc.create_node pdesc loc kind instrs in
  let start = node proc_loc Start_node [] in
  let exit = node proc_loc Exit_node [] in
  Procdesc.set_start_node pdesc start ;
  Procdesc.set_exit_node pdesc exit ;
  let body_node =
    match body with
    | `Empty ->
        None
    | `Return_stmt ->
        Some (node (at line 20) (Stmt_node ReturnStmt) [])
    | `Instrs instrs ->
        Some (node (at line 20) (Stmt_node MethodBody) instrs)
  in
  match body_node with
  | None ->
      Procdesc.node_set_succs pdesc start ~normal:[exit] ~exn:[]
  | Some body ->
      Procdesc.node_set_succs pdesc start ~normal:[body] ~exn:[] ;
      Procdesc.node_set_succs pdesc body ~normal:[exit] ~exn:[]


let%expect_test "an empty void C procedure reads back as start -> exit, a [return;] keeps its node"
    =
  Ident.NameGenerator.reset () ;
  let cfg = Cfg.create () in
  add_proc cfg "empty" ~line:1 `Empty ;
  add_proc cfg "returns" ~line:2 `Return_stmt ;
  add_proc cfg "calls" ~line:3
    (`Instrs
       [ Sil.Call
           ( (Ident.create_fresh Ident.knormal, StdTyp.void)
           , Exp.Const (Cfun (Procname.from_string_c_fun "g"))
           , []
           , loc
           , CallFlags.default ) ] ) ;
  F.printf "native:@\n" ;
  Cfg.iter_sorted cfg ~f:print_nodes ;
  ( match TextualOfSil.to_string ~lang:C ~filename:"empty.sil" (Tenv.create ()) cfg with
  | None ->
      print_endline "no textual"
  | Some text ->
      F.printf "round trip:@\n" ;
      read_back (Textual.SourceFile.create "empty.sil") text ) ;
  F.print_flush () ;
  Ident.NameGenerator.reset () ;
  [%expect
    {|
    native:
    calls: 3->[2] 2->[] 1->[3]
    empty: 2->[] 1->[2]
    returns: 3->[2] 2->[] 1->[3]
    round trip:
    calls: 3->[2] 2->[] 1->[3]
    empty: 2->[] 1->[2]
    g:
    returns: 3->[2] 2->[] 1->[3]
    |}]


let%expect_test "an empty void Hack function keeps its block" =
  read_back
    (Textual.SourceFile.create "empty_hack.sil")
    {|
.source_language = "hack"

define f() : void {
  #b0:
      ret null
}
|} ;
  F.print_flush () ;
  [%expect {| f: 4->[2] 3->[2] 2->[] 1->[4] |}]

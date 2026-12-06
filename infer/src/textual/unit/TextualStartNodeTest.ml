(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

(* TextualSil gives every procedure a fresh start node that flows into the first Textual block, so
   the Textual conversion does not print the usual empty SIL start node: the procedure reads back
   with the same path from its start node to its exit node, and the analyses count the same
   nodes on it. *)

open! IStd
module F = Format

let sourcefile = SourceFile.create ~check_abs_path:false "start.c"

let loc = Location.none sourcefile

let proc cfg name instrs =
  let pname = Procname.from_string_c_fun name in
  let attrs =
    {(ProcAttributes.default sourcefile pname) with is_defined= true; ret_type= StdTyp.void; loc}
  in
  let pdesc = Cfg.create_proc_desc cfg attrs in
  let node kind instrs = Procdesc.create_node pdesc loc kind instrs in
  let start = node Start_node [] in
  let body = node (Stmt_node MethodBody) instrs in
  let exit = node Exit_node [] in
  Procdesc.set_start_node pdesc start ;
  Procdesc.set_exit_node pdesc exit ;
  Procdesc.node_set_succs pdesc start ~normal:[body] ~exn:[] ;
  Procdesc.node_set_succs pdesc body ~normal:[exit] ~exn:[]


let call_g () =
  Sil.Call
    ( (Ident.create Ident.knormal 0, StdTyp.void)
    , Exp.Const (Cfun (Procname.from_string_c_fun "g"))
    , []
    , loc
    , CallFlags.default )


let kind_name (kind : Procdesc.Node.nodekind) =
  match kind with
  | Start_node ->
      "start"
  | Exit_node ->
      "exit"
  | Stmt_node _ ->
      "stmt"
  | Join_node ->
      "join"
  | Prune_node _ ->
      "prune"
  | Skip_node _ ->
      "skip"


(* the nodes on the normal path from the start node, with their number of instructions *)
let print_path pdesc =
  let rec walk seen node =
    if not (Procdesc.NodeSet.mem node seen) then (
      F.printf " %s(%d)"
        (kind_name (Procdesc.Node.get_kind node))
        (Instrs.count (Procdesc.Node.get_instrs node)) ;
      List.iter (Procdesc.Node.get_succs node) ~f:(walk (Procdesc.NodeSet.add node seen)) )
  in
  walk Procdesc.NodeSet.empty (Procdesc.get_start_node pdesc) ;
  F.printf "@\n"


let%expect_test "a procedure reads back with the native path from its start node" =
  Ident.NameGenerator.reset () ;
  let cfg = Cfg.create () in
  proc cfg "f" [call_g ()] ;
  Cfg.iter_sorted cfg ~f:(fun pdesc ->
      F.printf "native:" ;
      print_path pdesc ) ;
  ( match TextualOfSil.to_string ~lang:C ~filename:"start.sil" (Tenv.create ()) cfg with
  | None ->
      print_endline "no textual"
  | Some text -> (
      let textual_file = Textual.SourceFile.create "start.sil" in
      match TextualParser.parse_string textual_file text with
      | Error _ ->
          print_endline "syntax error"
      | Ok module_ -> (
        match TextualParser.TextualFile.translate_keeping_procs textual_file module_ with
        | Error _ ->
            print_endline "rejected"
        | Ok {sil= {cfg}} ->
            Cfg.iter_sorted cfg ~f:(fun pdesc ->
                F.printf "round trip:" ;
                print_path pdesc ) ) ) ) ;
  F.print_flush () ;
  (* the conversion creates fresh idents: leave the generator as the next test expects it *)
  Ident.NameGenerator.reset () ;
  [%expect
    {|
    native: start(0) stmt(1) exit(0)
    round trip: start(0) stmt(1) exit(0)
    round trip: skip(0)
    |}]

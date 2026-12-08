(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

(* Like the clang frontend, reading the Textual of a C procedure creates no exceptions sink: its
   blocks have no exceptional successor unless the Textual names handlers. Java procedures keep
   the exceptions sink that every block flows into, as in the Java frontend. *)

open! IStd
module F = Format

let sourcefile = SourceFile.create ~check_abs_path:false "sink.c"

let loc = Location.none sourcefile

let kind_name (kind : Procdesc.Node.nodekind) =
  match kind with
  | Start_node ->
      "start"
  | Exit_node ->
      "exit"
  | Stmt_node ExceptionsSink ->
      "sink"
  | Stmt_node _ ->
      "stmt"
  | Join_node ->
      "join"
  | Prune_node _ ->
      "prune"
  | Skip_node _ ->
      "skip"


(* every node with its id, kind and exceptional successors *)
let print_nodes pdesc =
  F.printf "%a:" Procname.pp (Procdesc.get_proc_name pdesc) ;
  List.iter (Procdesc.get_nodes pdesc) ~f:(fun node ->
      let id node = (Procdesc.Node.get_id node :> int) in
      F.printf " %d:%s" (id node) (kind_name (Procdesc.Node.get_kind node)) ;
      match Procdesc.Node.get_exn node with
      | [] ->
          ()
      | exn ->
          F.printf "(exn %s)"
            (String.concat ~sep:"," (List.map exn ~f:(fun n -> Int.to_string (id n)))) )
  |> ignore ;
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


let%expect_test "a C procedure reads back with the native nodes and no exceptions sink" =
  Ident.NameGenerator.reset () ;
  let cfg = Cfg.create () in
  let pname = Procname.from_string_c_fun "f" in
  let attrs =
    {(ProcAttributes.default sourcefile pname) with is_defined= true; ret_type= StdTyp.void; loc}
  in
  let pdesc = Cfg.create_proc_desc cfg attrs in
  let node kind instrs = Procdesc.create_node pdesc loc kind instrs in
  let start = node Start_node [] in
  let exit = node Exit_node [] in
  let body =
    node (Stmt_node MethodBody)
      [ Sil.Call
          ( (Ident.create_fresh Ident.knormal, StdTyp.void)
          , Exp.Const (Cfun (Procname.from_string_c_fun "g"))
          , []
          , loc
          , CallFlags.default ) ]
  in
  Procdesc.set_start_node pdesc start ;
  Procdesc.set_exit_node pdesc exit ;
  Procdesc.node_set_succs pdesc start ~normal:[body] ~exn:[] ;
  Procdesc.node_set_succs pdesc body ~normal:[exit] ~exn:[] ;
  F.printf "native: " ;
  print_nodes pdesc ;
  ( match TextualOfSil.to_string ~lang:C ~filename:"sink.sil" (Tenv.create ()) cfg with
  | None ->
      print_endline "no textual"
  | Some text ->
      F.printf "round trip: " ;
      read_back (Textual.SourceFile.create "sink.sil") text ) ;
  F.print_flush () ;
  Ident.NameGenerator.reset () ;
  [%expect
    {|
    native: f: 3:stmt 2:exit 1:start
    round trip: f: 3:stmt 2:exit 1:start
    g:
    |}]


let%expect_test "handlers named in C Textual are kept, and Java procedures keep their sink" =
  read_back
    (Textual.SourceFile.create "h.sil")
    {|
.source_language = "C"

define f() : void {
  #b0:
      jmp b1
      .handlers b2
  #b1:
      ret null
  #b2:
      ret null
}
|} ;
  read_back
    (Textual.SourceFile.create "j.sil")
    {|
.source_language = "java"

define .static T.f() : void {
  #b0:
      ret null
}
|} ;
  F.print_flush () ;
  [%expect
    {|
    f: 5:stmt 4:stmt 3:stmt(exn 5) 2:exit 1:start
    void T.f(): 4:stmt(exn 3) 3:sink(exn 2) 2:exit 1:start(exn 2)
    |}]

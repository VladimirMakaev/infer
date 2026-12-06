(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

(* The kind of a SIL node that is not a method body is an attribute of its Textual label:
   [#b3 .join:], [#b4 .stmt = "ConditionalStmtBranch":], [#b5 .skip = "GotoLabel_out":]. It survives
   the round trip through Textual. *)

open! IStd
module F = Format
module N = Procdesc.Node

let sourcefile = SourceFile.create ~check_abs_path:false "kinds.c"

let textual_sourcefile = Textual.SourceFile.create "kinds.sil"

let loc = Location.none sourcefile

let kinds : N.nodekind list =
  [ Stmt_node ConditionalStmtBranch
  ; Join_node
  ; Stmt_node (Call "f")
  ; Stmt_node (Call {|operator""_km|})
  ; Stmt_node (Destruction DestrScope)
  ; Skip_node "GotoLabel_out"
  ; Stmt_node (BinaryOperatorStmt "Assign")
  ; Stmt_node (Scope "s")
  ; Stmt_node ReturnStmt
  ; Stmt_node MethodBody ]


(* [f()]: start -> one node of each kind, in order, each with a call to [g] -> exit *)
let add_proc cfg =
  let pname = Procname.from_string_c_fun "f" in
  let attrs =
    {(ProcAttributes.default sourcefile pname) with is_defined= true; ret_type= StdTyp.void; loc}
  in
  let pdesc = Cfg.create_proc_desc cfg attrs in
  let start = Procdesc.create_node pdesc loc Start_node [] in
  let exit = Procdesc.create_node pdesc loc Exit_node [] in
  let call () =
    Sil.Call
      ( (Ident.create_fresh Ident.knormal, StdTyp.void)
      , Const (Cfun (Procname.from_string_c_fun "g"))
      , []
      , loc
      , CallFlags.default )
  in
  let nodes = List.map kinds ~f:(fun kind -> Procdesc.create_node pdesc loc kind [call ()]) in
  Procdesc.set_start_node pdesc start ;
  Procdesc.set_exit_node pdesc exit ;
  List.iter2_exn (start :: nodes) (nodes @ [exit]) ~f:(fun n succ ->
      Procdesc.node_set_succs pdesc n ~normal:[succ] ~exn:[] )


let pp_kind fmt (kind : N.nodekind) =
  match kind with
  | Start_node ->
      F.pp_print_string fmt "Start"
  | Exit_node ->
      F.pp_print_string fmt "Exit"
  | Join_node ->
      F.pp_print_string fmt "Join"
  | Skip_node reason ->
      F.fprintf fmt "Skip %s" reason
  | Prune_node (branch, _, _) ->
      F.fprintf fmt "Prune %b" branch
  | Stmt_node stmt ->
      F.fprintf fmt "Stmt %a" N.pp_stmt stmt


(* the kinds of the nodes of every procedure, but its start, exit and exceptions sink, in the order
   of their creation *)
let node_kinds cfg =
  Cfg.fold_sorted cfg ~init:[] ~f:(fun acc pdesc ->
      Procdesc.get_nodes pdesc
      |> List.sort ~compare:(fun a b -> N.compare_id (N.get_id a) (N.get_id b))
      |> List.filter_map ~f:(fun n ->
          match N.get_kind n with
          | Start_node | Exit_node | Stmt_node ExceptionsSink ->
              None
          | kind ->
              Some (F.asprintf "%a" pp_kind kind) )
      |> ( @ ) acc )


let read_back text =
  match TextualParser.parse_string textual_sourcefile text with
  | Error errs ->
      List.iter errs ~f:(F.printf "%a@\n" (TextualParser.pp_error textual_sourcefile)) ;
      None
  | Ok module_ -> (
    match TextualParser.TextualFile.translate_keeping_procs textual_sourcefile module_ with
    | Error (_, errs) ->
        List.iter errs ~f:(F.printf "%a@\n" (TextualParser.pp_error textual_sourcefile)) ;
        None
    | Ok {sil= {cfg}; declared} ->
        List.iter declared ~f:(fun (_, errs) ->
            List.iter errs ~f:(F.printf "%a@\n" (TextualParser.pp_error textual_sourcefile)) ) ;
        Some cfg )


let%expect_test "every node kind survives the round trip" =
  Ident.NameGenerator.reset () ;
  let cfg = Cfg.create () in
  add_proc cfg ;
  ( match TextualOfSil.to_string ~lang:C ~filename:"kinds.sil" (Tenv.create ()) cfg with
  | None ->
      F.printf "no textual@\n"
  | Some text -> (
      String.split_lines text
      |> List.filter ~f:(fun line -> String.is_prefix (String.strip line) ~prefix:"#")
      |> List.iter ~f:(fun line -> F.printf "%s@\n" (String.strip line)) ;
      match read_back text with
      | None ->
          ()
      | Some rt ->
          let native = node_kinds cfg and round_trip = node_kinds rt in
          if List.equal String.equal native round_trip then
            List.iter native ~f:(F.printf "same: %s@\n")
          else
            F.printf "DIFFERS:@\nnative %s@\nround trip %s@\n" (String.concat ~sep:"; " native)
              (String.concat ~sep:"; " round_trip) ) ) ;
  F.print_flush () ;
  Ident.NameGenerator.reset () ;
  [%expect
    {|
    #node_3 .stmt = "ConditionalStmtBranch": @?
    #node_4 .join: @?
    #node_5 .stmt = "Call", "f": @?
    #node_6 .stmt = "Call", "operator\"\"_km": @?
    #node_7 .stmt = "Destruction", "DestrScope": @?
    #node_8 .skip = "GotoLabel_out": @?
    #node_9 .stmt = "BinaryOperatorStmt", "Assign": @?
    #node_10 .stmt = "Scope", "s": @?
    #node_11 .stmt = "ReturnStmt": @?
    #node_12: @?
    same: Stmt ConditionalStmt Branch
    same: Join
    same: Stmt Call f
    same: Stmt Call operator""_km
    same: Stmt Destruction(Scope)
    same: Skip GotoLabel_out
    same: Stmt BinaryOperatorStmt: Assign
    same: Stmt Scope(s)
    same: Stmt Return Stmt
    same: Stmt method_body
    |}]


let%expect_test "label attributes read from text, and the ones that name no kind" =
  let show text =
    Option.iter (read_back text) ~f:(fun cfg ->
        F.printf "%s@\n" (String.concat ~sep:"; " (node_kinds cfg)) )
  in
  show
    {|
.source_language = "C"

define f() : void {
  #b0 .stmt = "DeclStmt":
      jmp b1

  #b1 .join:
      jmp b2

  #b2:
      ret null
}
|} ;
  show
    {|
.source_language = "C"

define f() : void {
  #b0 .stmt = "NoSuchKind":
      ret null
}
|} ;
  show {|
.source_language = "C"

define f() : void {
  #b0 .join .skip = "x":
      ret null
}
|} ;
  [%expect
    {|
    Stmt DeclStmt; Join; Stmt method_body
    Textual: Transformation Error: attribute .stmt = "NoSuchKind" on the label b0 is not a node kind, or a second one in kinds.sil at line 5, column 2


    Textual: Transformation Error: attribute .skip = "x" on the label b0 is not a node kind, or a second one in kinds.sil at line 5, column 2
    |}]

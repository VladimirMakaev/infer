(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

(* The order of a node's predecessors is the order in which the analyses join the states that
   reach it, so it decides the order of the disjuncts of a summary. Reading the Textual of a C
   procedure back gives each node its native predecessor order, also when the frontend did not set
   the successors in the order it created the nodes. *)

open! IStd
module F = Format

let sourcefile = SourceFile.create ~check_abs_path:false "preds.c"

let loc = Location.none sourcefile

let id node = (Procdesc.Node.get_id node :> int)

(* the exit node's predecessors, each by its rank among them in creation (id) order: the order in
   which the analyses join their states *)
let print_exit_preds pdesc =
  let preds = List.map (Procdesc.Node.get_preds (Procdesc.get_exit_node pdesc)) ~f:id in
  let sorted = List.sort preds ~compare:Int.compare in
  let rank i = fst (List.findi_exn sorted ~f:(fun _ j -> Int.equal i j)) in
  F.printf "%a: exit preds by creation rank %s@\n" Procname.pp (Procdesc.get_proc_name pdesc)
    (String.concat ~sep:" " (List.map preds ~f:(fun i -> Int.to_string (rank i))))


let read_back textual_file text =
  match TextualParser.parse_string textual_file text with
  | Error _ ->
      print_endline "syntax error"
  | Ok module_ -> (
    match TextualParser.TextualFile.translate_keeping_procs textual_file module_ with
    | Error _ ->
        print_endline "rejected"
    | Ok {sil= {cfg}} ->
        (* the procedures defined in the module; its callees read back without a body *)
        Cfg.iter_sorted cfg ~f:(fun pdesc ->
            if Procdesc.is_defined pdesc then print_exit_preds pdesc ) )


(* start -> dispatch -> [branches] blocks, each calling g and flowing into the exit node; as clang does, a
   node's successors are set when it is created *)
let add_proc cfg ~branches =
  let pname = Procname.from_string_c_fun "f" in
  let attrs =
    {(ProcAttributes.default sourcefile pname) with is_defined= true; ret_type= StdTyp.void; loc}
  in
  let pdesc = Cfg.create_proc_desc cfg attrs in
  let node kind instrs = Procdesc.create_node pdesc loc kind instrs in
  let start = node Start_node [] in
  let exit = node Exit_node [] in
  Procdesc.set_start_node pdesc start ;
  Procdesc.set_exit_node pdesc exit ;
  let blocks =
    List.init branches ~f:(fun _ ->
        let block =
          node (Stmt_node MethodBody)
            [ Sil.Call
                ( (Ident.create_fresh Ident.knormal, StdTyp.void)
                , Exp.Const (Cfun (Procname.from_string_c_fun "g"))
                , []
                , loc
                , CallFlags.default ) ]
        in
        Procdesc.node_set_succs pdesc block ~normal:[exit] ~exn:[] ;
        block )
  in
  let dispatch = node (Stmt_node MethodBody) [] in
  Procdesc.node_set_succs pdesc dispatch ~normal:blocks ~exn:[] ;
  Procdesc.node_set_succs pdesc start ~normal:[dispatch] ~exn:[]


let%expect_test "the exit node reads back with its native predecessor order" =
  Ident.NameGenerator.reset () ;
  let cfg = Cfg.create () in
  add_proc cfg ~branches:8 ;
  F.printf "native: " ;
  Cfg.iter_sorted cfg ~f:print_exit_preds ;
  ( match TextualOfSil.to_string ~lang:C ~filename:"preds.sil" (Tenv.create ()) cfg with
  | None ->
      print_endline "no textual"
  | Some text ->
      F.printf "round trip: " ;
      read_back (Textual.SourceFile.create "preds.sil") text ) ;
  F.print_flush () ;
  Ident.NameGenerator.reset () ;
  [%expect
    {|
    native: f: exit preds by creation rank 7 6 5 4 3 2 1 0
    round trip: f: exit preds by creation rank 7 6 5 4 3 2 1 0
    |}]


(* start -> dispatch -> [a; b] -> join -> exit, with b's successors set before a's although a was
   created first, as for the join after an if without else *)
let%expect_test "a join node reads back with its native predecessor order" =
  Ident.NameGenerator.reset () ;
  let cfg = Cfg.create () in
  let pname = Procname.from_string_c_fun "j" in
  let attrs =
    {(ProcAttributes.default sourcefile pname) with is_defined= true; ret_type= StdTyp.void; loc}
  in
  let pdesc = Cfg.create_proc_desc cfg attrs in
  let node kind instrs = Procdesc.create_node pdesc loc kind instrs in
  let call callee =
    Sil.Call
      ( (Ident.create_fresh Ident.knormal, StdTyp.void)
      , Exp.Const (Cfun (Procname.from_string_c_fun callee))
      , []
      , loc
      , CallFlags.default )
  in
  let start = node Start_node [] in
  let exit = node Exit_node [] in
  (* an ordinary node: a Join_node flowing into the exit gets a node of its own before it *)
  let join = node (Stmt_node MethodBody) [call "join"] in
  let a = node (Stmt_node MethodBody) [call "a"] in
  let b = node (Stmt_node MethodBody) [call "b"] in
  let dispatch = node (Stmt_node MethodBody) [] in
  Procdesc.set_start_node pdesc start ;
  Procdesc.set_exit_node pdesc exit ;
  Procdesc.node_set_succs pdesc join ~normal:[exit] ~exn:[] ;
  Procdesc.node_set_succs pdesc b ~normal:[join] ~exn:[] ;
  Procdesc.node_set_succs pdesc a ~normal:[join] ~exn:[] ;
  Procdesc.node_set_succs pdesc dispatch ~normal:[a; b] ~exn:[] ;
  Procdesc.node_set_succs pdesc start ~normal:[dispatch] ~exn:[] ;
  (* a block by the procedure it calls *)
  let callee node =
    Instrs.find_map (Procdesc.Node.get_instrs node) ~f:(function
      | Sil.Call (_, Const (Cfun pname), _, _, _) ->
          Some (Procname.to_string pname)
      | _ ->
          None )
    |> Option.value ~default:"?"
  in
  let print_join_preds pdesc =
    let join =
      List.find_exn (Procdesc.get_nodes pdesc) ~f:(fun n -> String.equal (callee n) "join")
    in
    F.printf "join preds %s@\n"
      (String.concat ~sep:" " (List.map (Procdesc.Node.get_preds join) ~f:callee))
  in
  F.printf "native: " ;
  print_join_preds pdesc ;
  ( match TextualOfSil.to_string ~lang:C ~filename:"join.sil" (Tenv.create ()) cfg with
  | None ->
      print_endline "no textual"
  | Some text -> (
      F.printf "round trip: " ;
      let textual_file = Textual.SourceFile.create "join.sil" in
      match TextualParser.parse_string textual_file text with
      | Error _ ->
          print_endline "syntax error"
      | Ok module_ -> (
        match TextualParser.TextualFile.translate_keeping_procs textual_file module_ with
        | Error _ ->
            print_endline "rejected"
        | Ok {sil= {cfg}} ->
            Cfg.iter_sorted cfg ~f:(fun pdesc ->
                if Procdesc.is_defined pdesc then print_join_preds pdesc ) ) ) ) ;
  F.print_flush () ;
  Ident.NameGenerator.reset () ;
  [%expect {|
    native: join preds a b
    round trip: join preds a b
    |}]

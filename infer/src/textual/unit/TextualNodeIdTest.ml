(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

(* Node ids appear in summaries, for example as the node of a write or of a loop head. A C or Java
   procedure read back from its Textual gets the ids of its nodes back; the labels of other
   languages keep their meaning. *)

open! IStd
module F = Format

let sourcefile = SourceFile.create ~check_abs_path:false "ids.c"

let textual_sourcefile = Textual.SourceFile.create "ids.sil"

let loc = Location.none sourcefile

let call callee =
  Sil.Call
    ( (Ident.create_fresh Ident.knormal, StdTyp.void)
    , Exp.Const (Cfun (Procname.from_string_c_fun callee))
    , []
    , loc
    , CallFlags.default )


let callee node =
  Instrs.find_map (Procdesc.Node.get_instrs node) ~f:(function
    | Sil.Call (_, Const (Cfun pname), _, _, _) ->
        Some (Procname.to_string pname)
    | _ ->
        None )


let describe node =
  match (Procdesc.Node.get_kind node, callee node) with
  | Start_node, _ ->
      "start"
  | Exit_node, _ ->
      "exit"
  | _, Some name ->
      name
  | _, None ->
      "?"


(* every node by what it is, with its id, in id order *)
let print_ids pdesc =
  Procdesc.get_nodes pdesc
  |> List.map ~f:(fun node -> ((Procdesc.Node.get_id node :> int), describe node))
  |> List.sort ~compare:(fun (a, _) (b, _) -> Int.compare a b)
  |> List.map ~f:(fun (id, what) -> F.asprintf "%s=%d" what id)
  |> String.concat ~sep:" " |> F.printf "%s@\n"


let read_back text ~f =
  match TextualParser.parse_string textual_sourcefile text with
  | Error _ ->
      F.printf "syntax error@\n"
  | Ok module_ -> (
    match TextualParser.TextualFile.translate_keeping_procs textual_sourcefile module_ with
    | Error _ ->
        F.printf "rejected@\n"
    | Ok {sil= {cfg}} ->
        (* the procedures defined in the module; its callees read back without a body *)
        Cfg.iter_sorted cfg ~f:(fun pdesc -> if Procdesc.is_defined pdesc then f pdesc) )


(* start -> a -> loop -> b -> exit, loop -> a, where the loop head is created after [b] and one
   node is removed after its creation, leaving a gap in the ids, as the frontends' later passes do *)
let%expect_test "a C procedure reads back with the ids of its nodes" =
  Ident.NameGenerator.reset () ;
  let cfg = Cfg.create () in
  let pname = Procname.from_string_c_fun "f" in
  let attrs =
    {(ProcAttributes.default sourcefile pname) with is_defined= true; ret_type= StdTyp.void; loc}
  in
  let pdesc = Cfg.create_proc_desc cfg attrs in
  let node instrs = Procdesc.create_node pdesc loc (Stmt_node MethodBody) instrs in
  let start = Procdesc.create_node pdesc loc Start_node [] in
  let exit = Procdesc.create_node pdesc loc Exit_node [] in
  let a = node [call "a"] in
  let removed = node [call "removed"] in
  let b = node [call "b"] in
  let loop = node [call "loop"] in
  Procdesc.remove_node pdesc removed ;
  Procdesc.set_start_node pdesc start ;
  Procdesc.set_exit_node pdesc exit ;
  Procdesc.node_set_succs pdesc start ~normal:[a] ~exn:[] ;
  Procdesc.node_set_succs pdesc a ~normal:[loop] ~exn:[] ;
  Procdesc.node_set_succs pdesc loop ~normal:[b; a] ~exn:[] ;
  Procdesc.node_set_succs pdesc b ~normal:[exit] ~exn:[] ;
  F.printf "native:     " ;
  print_ids pdesc ;
  ( match TextualOfSil.to_string ~lang:C ~filename:"ids.sil" (Tenv.create ()) cfg with
  | None ->
      F.printf "no textual@\n"
  | Some text ->
      String.split_lines text
      |> List.filter ~f:(fun line -> String.is_prefix (String.strip line) ~prefix:"#")
      |> List.map ~f:String.strip |> String.concat ~sep:" " |> F.printf "labels:     %s@\n" ;
      F.printf "round trip: " ;
      read_back text ~f:print_ids ) ;
  F.print_flush () ;
  Ident.NameGenerator.reset () ;
  [%expect
    {|
    native:     start=1 exit=2 a=3 b=5 loop=6
    labels:     #node_3: @? #node_5: @? #node_6: @?
    round trip: start=1 exit=2 a=3 b=5 loop=6
    |}]


(* start -> [a; b] -> exit: a start node that branches is printed as a block, which reads back as
   the start node with its id; the exit node keeps its own *)
let%expect_test "the exit node keeps its id when the start node is printed as a block" =
  Ident.NameGenerator.reset () ;
  let cfg = Cfg.create () in
  let pname = Procname.from_string_c_fun "g" in
  let attrs =
    {(ProcAttributes.default sourcefile pname) with is_defined= true; ret_type= StdTyp.void; loc}
  in
  let pdesc = Cfg.create_proc_desc cfg attrs in
  let start = Procdesc.create_node pdesc loc Start_node [] in
  let exit = Procdesc.create_node pdesc loc Exit_node [] in
  let a = Procdesc.create_node pdesc loc (Stmt_node MethodBody) [call "a"] in
  let b = Procdesc.create_node pdesc loc (Stmt_node MethodBody) [call "b"] in
  Procdesc.set_start_node pdesc start ;
  Procdesc.set_exit_node pdesc exit ;
  Procdesc.node_set_succs pdesc start ~normal:[a; b] ~exn:[] ;
  Procdesc.node_set_succs pdesc a ~normal:[exit] ~exn:[] ;
  Procdesc.node_set_succs pdesc b ~normal:[exit] ~exn:[] ;
  F.printf "native:     " ;
  print_ids pdesc ;
  ( match TextualOfSil.to_string ~lang:C ~filename:"ids.sil" (Tenv.create ()) cfg with
  | None ->
      F.printf "no textual@\n"
  | Some text ->
      F.printf "round trip: " ;
      read_back text ~f:print_ids ) ;
  F.print_flush () ;
  Ident.NameGenerator.reset () ;
  [%expect {|
    native:     start=1 exit=2 a=3 b=4
    round trip: start=1 exit=2 a=3 b=4
    |}]


(* the same labels in Hack, and in C with a label of another form, give the nodes in block order *)
let%expect_test "other labels read as before" =
  let text ~lang ~label =
    F.asprintf
      {|
      .source_language = "%s"

      declare a() : void

      declare b() : void

      define f() : void {
        #node_9:
          n0 = a()
          jmp %s
        #%s:
          n1 = b()
          ret null
      }
      |}
      lang label label
  in
  List.iter
    [("hack", "node_3"); ("C", "exit_block")]
    ~f:(fun (lang, label) ->
      F.printf "%s, labels node_9 and %s: " lang label ;
      read_back (text ~lang ~label) ~f:print_ids ) ;
  F.print_flush () ;
  [%expect
    {|
    hack, labels node_9 and node_3: start=1 exit=2 ?=3 a=4 b=5
    C, labels node_9 and exit_block: start=1 exit=2 a=3 b=4
    |}]

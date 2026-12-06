(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

(* The clang and Java frontends give the start node of a procedure that begins with a branch the
   branch's two prune nodes as successors, and the Textual conversion prints that start node as an
   empty first block. Read back as a block, it was an extra node between the start node and the
   branch. Such a block is the start node: it jumps to two or more blocks and nothing jumps to it. *)

open! IStd
module F = Format

let textual_sourcefile = Textual.SourceFile.create "start_branch.sil"

let capture text =
  let open IResult.Let_syntax in
  let* module_ = TextualParser.parse_string textual_sourcefile text in
  let* module_ =
    TextualParser.TextualFile.verify textual_sourcefile module_ |> Result.map_error ~f:snd
  in
  TextualParser.TextualFile.textual_to_sil textual_sourcefile module_
  |> Result.map ~f:(fun (({cfg} : TextualParser.TextualFile.sil), _) -> cfg)
  |> Result.map_error ~f:snd


(* each node of each procedure with its kind and its normal successors, by id *)
let print_cfgs text =
  match capture text with
  | Error errs ->
      List.iter errs ~f:(fun err ->
          F.printf "%a@\n" (TextualParser.pp_error textual_sourcefile) err )
  | Ok cfg ->
      Cfg.iter_sorted cfg ~f:(fun pdesc ->
          F.printf "%a@\n" Procname.pp (Procdesc.get_proc_name pdesc) ;
          let id node = (Procdesc.Node.get_id node :> int) in
          Procdesc.get_nodes pdesc
          |> List.sort ~compare:(fun a b -> Int.compare (id a) (id b))
          |> List.iter ~f:(fun node ->
              let kind =
                match Procdesc.Node.get_kind node with
                | Start_node ->
                    "start"
                | Exit_node ->
                    "exit"
                | Prune_node _ ->
                    "prune"
                | Stmt_node _ ->
                    "stmt"
                | Join_node ->
                    "join"
                | Skip_node _ ->
                    "skip"
              in
              F.printf "  %d %s -> %a@\n" (id node) kind (Pp.seq ~sep:"," F.pp_print_int)
                (List.map (Procdesc.Node.get_succs node) ~f:id) ) )


let branching_start lang =
  F.asprintf
    {|
.source_language = "%s"

define f(x: int) : int {
  #node_1:
      jmp node_4, node_5

  #node_4:
      n0:int = load &x
      prune __sil_gt(n0, 0)
      ret 1

  #node_5:
      n1:int = load &x
      prune __sil_lnot(__sil_gt(n1, 0))
      ret 0
}
|}
    lang


let%expect_test "a branching start node read back as the start node, in C and Java" =
  print_cfgs (branching_start "C") ;
  print_cfgs (branching_start "java") ;
  [%expect
    {|
    f
      1 start -> 4,5
      2 exit ->
      4 prune -> 2
      5 prune -> 2
    int $TOPLEVEL$CLASS$.f(int)
      1 start -> 4,5
      2 exit ->
      3 stmt -> 2
      4 prune -> 2
      5 prune -> 2
    |}]


let%expect_test "an empty first block that a block jumps to is a block" =
  print_cfgs
    {|
.source_language = "C"

define f(x: int) : void {
  #node_1:
      jmp node_4, node_5

  #node_4:
      n0:int = load &x
      prune __sil_gt(n0, 0)
      jmp node_1

  #node_5:
      n1:int = load &x
      prune __sil_lnot(__sil_gt(n1, 0))
      ret null
}
|} ;
  [%expect
    {|
    f
      1 stmt -> 4,5
      2 exit ->
      3 start -> 1
      4 prune -> 1
      5 prune -> 2
    |}]


let%expect_test "a first block with an instruction is a block" =
  print_cfgs
    {|
.source_language = "C"

define f(x: int) : int {
  local y: int
  #node_1:
      store &y <- 1:int
      jmp node_4, node_5

  #node_4:
      n0:int = load &x
      prune __sil_gt(n0, 0)
      ret 1

  #node_5:
      n1:int = load &x
      prune __sil_lnot(__sil_gt(n1, 0))
      ret 0
}
|} ;
  [%expect
    {|
    f
      1 stmt -> 4,5
      2 exit ->
      3 start -> 1
      4 prune -> 2
      5 prune -> 2
    |}]

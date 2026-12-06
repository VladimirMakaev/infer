(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

(* The Textual conversion does not print the SIL exit node: a block that flows into it ends with
   [ret], so that the exit node TextualSil creates when reading the Textual back is reachable. *)

open! IStd
module F = Format

let sourcefile = SourceFile.create ~check_abs_path:false "exit.c"

let loc = Location.none sourcefile

let proc ?(locals = []) cfg name ~ret_type instrs =
  let pname = Procname.from_string_c_fun name in
  let attrs =
    {(ProcAttributes.default sourcefile pname) with is_defined= true; ret_type; locals; loc}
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


let call_g ?(args = []) () =
  Sil.Call
    ( (Ident.create Ident.knormal 0, StdTyp.void)
    , Exp.Const (Cfun (Procname.from_string_c_fun "g"))
    , args
    , loc
    , CallFlags.default )


(* is the exit node reachable from the start node through normal successors (the exceptions sink
   always flows into the exit node, so having a predecessor is not enough) *)
let exit_reachable pdesc =
  let exit = Procdesc.get_exit_node pdesc in
  let rec visit seen = function
    | [] ->
        false
    | node :: todo ->
        if Procdesc.Node.equal node exit then true
        else if Procdesc.NodeSet.mem node seen then visit seen todo
        else visit (Procdesc.NodeSet.add node seen) (Procdesc.Node.get_succs node @ todo)
  in
  visit Procdesc.NodeSet.empty [Procdesc.get_start_node pdesc]


(* print the procedure bodies of the Textual, then read it back and tell whether the exit node of
   each SIL procedure is reachable *)
let round_trip cfg =
  match TextualOfSil.to_string ~lang:C ~filename:"exit.sil" (Tenv.create ()) cfg with
  | None ->
      print_endline "no textual"
  | Some text -> (
      String.split_lines text
      |> List.filter ~f:(fun line ->
          (String.is_prefix line ~prefix:"define" || String.is_prefix line ~prefix:"  ")
          && not (String.is_empty (String.strip line)) )
      |> List.iter ~f:print_endline ;
      let textual_file = Textual.SourceFile.create "exit.sil" in
      match TextualParser.parse_string textual_file text with
      | Error _ ->
          print_endline "syntax error"
      | Ok module_ -> (
        match TextualParser.TextualFile.translate_keeping_procs textual_file module_ with
        | Error (_, errs) ->
            List.iter errs ~f:(fun err ->
                print_endline
                  ("rejected: " ^ String.strip (TextualParser.error_to_string textual_file err)) )
        | Ok {sil= {cfg}} ->
            Cfg.iter_sorted cfg ~f:(fun pdesc ->
                F.printf "%a: exit node %s@\n" Procname.pp (Procdesc.get_proc_name pdesc)
                  (if exit_reachable pdesc then "reachable" else "unreachable") ) ) )


let%expect_test "a void procedure ends with ret null" =
  let cfg = Cfg.create () in
  proc cfg "f" ~ret_type:StdTyp.void [call_g ()] ;
  round_trip cfg ;
  ignore ([%expect.output] : string) ;
  round_trip cfg ;
  [%expect
    {|
    define f() : void {
      #node_2: @?
          n0 = g() @?
          ret null @?
    f: exit node reachable
    g: exit node reachable
    |}]


let%expect_test
    "a return value stored before a later call stays before it, the block falls into exit" =
  let cfg = Cfg.create () in
  let x = Pvar.mk (Mangled.from_string "x") (Procname.from_string_c_fun "h") in
  let ret = Pvar.get_ret_pvar (Procname.from_string_c_fun "h") in
  let store_ret =
    Sil.Store {e1= Exp.Lvar ret; typ= StdTyp.int; e2= Exp.Const (Cint IntLit.one); loc}
  in
  proc cfg "h" ~ret_type:StdTyp.int
    ~locals:[ProcAttributes.default_var_data x StdTyp.int]
    [store_ret; call_g ~args:[(Exp.Lvar x, StdTyp.int)] ()] ;
  round_trip cfg ;
  ignore ([%expect.output] : string) ;
  round_trip cfg ;
  [%expect
    {|
    define h() : int {
      local x: int
      #node_2: @?
          store &return <- 1:int @?
          n0 = g(&x) @?
          jmp  @?
    g: exit node reachable
    h: exit node reachable
    |}]


let%expect_test "a non-void procedure that falls off its end still reaches the exit node" =
  (* e.g. after a call that does not return: the native capture links the block to the exit node
     and stores no return value *)
  let cfg = Cfg.create () in
  proc cfg "k" ~ret_type:StdTyp.int [call_g ()] ;
  round_trip cfg ;
  ignore ([%expect.output] : string) ;
  round_trip cfg ;
  [%expect
    {|
    define k() : int {
      #node_2: @?
          n0 = g() @?
          jmp  @?
    g: exit node reachable
    k: exit node reachable
    |}]

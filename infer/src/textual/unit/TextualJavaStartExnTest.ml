(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

(* The Java frontend gives the start node of every procedure the exit node as its exceptional
   successor (JFrontend.add_edges, JTrans.create_empty_cfg). Textual writes no start node, and the
   reader gave a start node no exceptional successor; it now gives a Java one the exit node, as the
   frontend does. A C procedure's start node keeps none, as clang gives it. *)

open! IStd
module F = Format

let java_sourcefile = SourceFile.create ~check_abs_path:false "C.java"

let c_sourcefile = SourceFile.create ~check_abs_path:false "c.c"

let class_c = Typ.Name.Java.from_string "C"

let node_kind (node : Procdesc.Node.t) =
  match Procdesc.Node.get_kind node with
  | Start_node ->
      "start"
  | Exit_node ->
      "exit"
  | Stmt_node ExceptionsSink ->
      "exn-sink"
  | _ ->
      "body"


let pp_nodes fmt nodes =
  F.pp_print_list
    ~pp_sep:(fun f () -> F.pp_print_string f ", ")
    F.pp_print_string fmt (List.map nodes ~f:node_kind)


let print_start_and_exit name cfg =
  Procname.Hash.iter
    (fun pname pdesc ->
      if Procdesc.is_defined pdesc then
        let start = Procdesc.get_start_node pdesc in
        let exit = Procdesc.get_exit_node pdesc in
        F.printf "%s %s: start succs [%a] exn [%a]; exit preds [%a]@\n" name
          (Procname.get_method pname) pp_nodes (Procdesc.Node.get_succs start) pp_nodes
          (Procdesc.Node.get_exn start) pp_nodes
          (List.sort (Procdesc.Node.get_preds exit) ~compare:(fun a b ->
               String.compare (node_kind a) (node_kind b) ) ) )
    cfg


(* [static int m(int x) { return x; }] with the nodes the Java frontend makes: the start node's
   exceptional successor is the exit node, the exceptions sink goes to the exit node *)
let java_program () =
  let cfg = Cfg.create () in
  let pname =
    Procname.make_java ~class_name:class_c ~return_type:(Some StdTyp.int) ~method_name:"m"
      ~parameters:[StdTyp.int] ~kind:Static
  in
  let loc = Location.none java_sourcefile in
  let attrs =
    { (ProcAttributes.default java_sourcefile pname) with
      is_defined= true
    ; loc
    ; formals= [(Mangled.from_string "x", StdTyp.int, Annot.Item.empty)]
    ; ret_type= StdTyp.int }
  in
  let pdesc = Cfg.create_proc_desc cfg attrs in
  let ret = Exp.Lvar (Pvar.get_ret_pvar pname) in
  let x = Exp.Lvar (Pvar.mk (Mangled.from_string "x") pname) in
  let id = Ident.create Ident.knormal 0 in
  let node kind instrs = Procdesc.create_node pdesc loc kind instrs in
  let start = node Start_node [] in
  let exit = node Exit_node [] in
  let sink = node Procdesc.Node.exn_sink_kind [] in
  let body =
    node (Stmt_node MethodBody)
      [ Sil.Load {id; e= x; typ= StdTyp.int; loc}
      ; Sil.Store {e1= ret; typ= StdTyp.int; e2= Exp.Var id; loc} ]
  in
  Procdesc.set_start_node pdesc start ;
  Procdesc.set_exit_node pdesc exit ;
  Procdesc.node_set_succs pdesc start ~normal:[body] ~exn:[exit] ;
  Procdesc.node_set_succs pdesc sink ~normal:[exit] ~exn:[exit] ;
  Procdesc.node_set_succs pdesc body ~normal:[exit] ~exn:[sink] ;
  cfg


(* [int f(void) { return 0; }] as clang makes it: no exceptional successors *)
let c_program () =
  let cfg = Cfg.create () in
  let pname = Procname.from_string_c_fun "f" in
  let loc = Location.none c_sourcefile in
  let attrs =
    {(ProcAttributes.default c_sourcefile pname) with is_defined= true; loc; ret_type= StdTyp.int}
  in
  let pdesc = Cfg.create_proc_desc cfg attrs in
  let ret = Exp.Lvar (Pvar.get_ret_pvar pname) in
  let node kind instrs = Procdesc.create_node pdesc loc kind instrs in
  let start = node Start_node [] in
  let exit = node Exit_node [] in
  let body =
    node (Stmt_node MethodBody) [Sil.Store {e1= ret; typ= StdTyp.int; e2= Exp.zero; loc}]
  in
  Procdesc.set_start_node pdesc start ;
  Procdesc.set_exit_node pdesc exit ;
  Procdesc.node_set_succs pdesc start ~normal:[body] ~exn:[] ;
  Procdesc.node_set_succs pdesc body ~normal:[exit] ~exn:[] ;
  cfg


let read_back name text =
  let textual_file = Textual.SourceFile.create name in
  match TextualParser.parse_string textual_file text with
  | Error _ ->
      print_endline "syntax error" ;
      Cfg.create ()
  | Ok module_ -> (
    match TextualParser.TextualFile.translate_keeping_procs textual_file module_ with
    | Error (_, errs) ->
        List.iter errs ~f:(fun err ->
            print_endline
              ("rejected: " ^ String.strip (TextualParser.error_to_string textual_file err)) ) ;
        Cfg.create ()
    | Ok {sil= {cfg}} ->
        cfg )


let%expect_test
    "a Java start node's exceptional successor is the exit node, as the frontend gives it" =
  let java = java_program () in
  print_start_and_exit "native" java ;
  let text =
    TextualOfSil.to_string ~lang:Java ~filename:"C.sil" (Tenv.create ()) java |> Option.value_exn
  in
  print_start_and_exit "read back" (read_back "C.sil" text) ;
  let c = c_program () in
  print_start_and_exit "native" c ;
  let text =
    TextualOfSil.to_string ~lang:C ~filename:"c.sil" (Tenv.create ()) c |> Option.value_exn
  in
  print_start_and_exit "read back" (read_back "c.sil" text) ;
  [%expect
    {|
    native m: start succs [body] exn [exit]; exit preds [body, exn-sink]
    read back m: start succs [body] exn [exit]; exit preds [body, exn-sink]
    native f: start succs [body] exn []; exit preds [body]
    read back f: start succs [body] exn []; exit preds [body]
    |}]


(* a Java procedure written in Textual, as the other Textual producers write one *)
let%expect_test "a Java procedure written in Textual gets the start node of the frontend" =
  print_start_and_exit "read"
    (read_back "D.sil"
       {|
.source_language = "Java"

type D = {}

define .static D.g() : void {
  #b0:
      ret null
}
|} ) ;
  [%expect {| read g: start succs [body] exn [exit]; exit preds [body, exn-sink] |}]


(* a Java procedure that begins with a branch: its first block, empty and jumping to the two prune
   blocks, is the start node itself *)
let%expect_test "a Java procedure that begins with a branch gets the start node of the frontend" =
  print_start_and_exit "read"
    (read_back "D.sil"
       {|
.source_language = "Java"

type D = {}

define .static D.h(x: int) : void {
  #b0:
      jmp b1, b2
  #b1:
      n0:int = load &x
      prune __sil_eq(n0, 0)
      ret null
  #b2:
      n1:int = load &x
      prune __sil_ne(n1, 0)
      ret null
}
|} ) ;
  [%expect {| read h: start succs [body, body] exn [exit]; exit preds [body, body, exn-sink] |}]

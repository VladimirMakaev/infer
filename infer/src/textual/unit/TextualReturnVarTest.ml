(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

(* In C and Java, [return] names the SIL return variable: a procedure can store its result before
   the end, as clang does for both branches of a conditional expression, and keep its native CFG
   through the round trip. *)

open! IStd
module F = Format

let sourcefile = SourceFile.create ~check_abs_path:false "ret.c"

let textual_sourcefile = Textual.SourceFile.create "ret.sil"

let loc = Location.none sourcefile

let pp_kind fmt (kind : Procdesc.Node.nodekind) =
  F.pp_print_string fmt
    ( match kind with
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
        "skip" )


let pp_instr fmt (instr : Sil.instr) =
  match instr with
  | Store {e1= Lvar pvar; e2} when Pvar.is_return pvar ->
      F.fprintf fmt "return := %a" Exp.pp e2
  | Store _ ->
      F.pp_print_string fmt "store"
  | Load _ ->
      F.pp_print_string fmt "load"
  | Prune _ ->
      F.pp_print_string fmt "prune"
  | Call _ ->
      F.pp_print_string fmt "call"
  | Metadata _ ->
      F.pp_print_string fmt "metadata"


(* the nodes reachable from the start node, numbered in depth-first order, and how many are not *)
let print_shape pdesc =
  let order = Procdesc.NodeHash.create 16 in
  let rec visit node =
    if not (Procdesc.NodeHash.mem order node) then (
      Procdesc.NodeHash.add order node (Procdesc.NodeHash.length order) ;
      List.iter (Procdesc.Node.get_succs node) ~f:visit )
  in
  visit (Procdesc.get_start_node pdesc) ;
  Procdesc.NodeHash.fold (fun node i acc -> (i, node) :: acc) order []
  |> List.sort ~compare:(fun (i, _) (j, _) -> Int.compare i j)
  |> List.iter ~f:(fun (i, node) ->
      let instrs =
        Instrs.fold (Procdesc.Node.get_instrs node) ~init:[] ~f:(fun acc instr ->
            match instr with Sil.Metadata _ -> acc | _ -> F.asprintf "%a" pp_instr instr :: acc )
        |> List.rev
      in
      F.printf "  %d %a [%s] -> [%s]@\n" i pp_kind (Procdesc.Node.get_kind node)
        (String.concat ~sep:"; " instrs)
        (String.concat ~sep:" "
           (List.map (Procdesc.Node.get_succs node) ~f:(fun succ ->
                Int.to_string (Procdesc.NodeHash.find order succ) ) ) ) ) ;
  let unreachable =
    List.count (Procdesc.get_nodes pdesc) ~f:(fun node -> not (Procdesc.NodeHash.mem order node))
  in
  F.printf "  unreachable nodes: %d@\n" unreachable


let print_errors errs =
  List.iter errs ~f:(F.printf "%a@\n" (TextualParser.pp_error textual_sourcefile))


let read_back text =
  match TextualParser.parse_string textual_sourcefile text with
  | Error errs ->
      print_errors errs ;
      None
  | Ok module_ -> (
    match TextualParser.TextualFile.translate_keeping_procs textual_sourcefile module_ with
    | Error (_, errs) ->
        print_errors errs ;
        None
    | Ok {sil= {cfg}; declared} ->
        List.iter declared ~f:(fun (_, errs) -> print_errors errs) ;
        Some cfg )


(* [int f(int x) { return x ? 1 : 2; }] as clang captures it: each branch stores the result, then
   both flow through a join and an empty node for the return statement into the exit node *)
let add_conditional cfg =
  let pname = Procname.from_string_c_fun "f" in
  let x = Exp.Lvar (Pvar.mk (Mangled.from_string "x") pname) in
  let ret = Exp.Lvar (Pvar.get_ret_pvar pname) in
  let attrs =
    { (ProcAttributes.default sourcefile pname) with
      is_defined= true
    ; formals= [(Mangled.from_string "x", StdTyp.int, Annot.Item.empty)]
    ; ret_type= StdTyp.int
    ; loc }
  in
  let pdesc = Cfg.create_proc_desc cfg attrs in
  let node kind instrs = Procdesc.create_node pdesc loc kind instrs in
  let start = node Start_node [] in
  let exit = node Exit_node [] in
  let return_stmt = node (Stmt_node ReturnStmt) [] in
  let join = node Join_node [] in
  let branch is_then value =
    let id = Ident.create_fresh Ident.knormal in
    let cond = if is_then then Exp.Var id else Exp.UnOp (LNot, Exp.Var id, None) in
    node
      (Prune_node
         (is_then, Ik_bexp, if is_then then PruneNodeKind_TrueBranch else PruneNodeKind_FalseBranch)
      )
      [ Sil.Load {id; e= x; typ= StdTyp.int; loc}
      ; Sil.Prune (cond, loc, is_then, Ik_bexp)
      ; Sil.Store {e1= ret; typ= StdTyp.int; e2= Exp.int (IntLit.of_int value); loc} ]
  in
  let then_ = branch true 1 and else_ = branch false 2 in
  Procdesc.set_start_node pdesc start ;
  Procdesc.set_exit_node pdesc exit ;
  Procdesc.node_set_succs pdesc return_stmt ~normal:[exit] ~exn:[] ;
  Procdesc.node_set_succs pdesc join ~normal:[return_stmt] ~exn:[] ;
  Procdesc.node_set_succs pdesc then_ ~normal:[join] ~exn:[] ;
  Procdesc.node_set_succs pdesc else_ ~normal:[join] ~exn:[] ;
  Procdesc.node_set_succs pdesc start ~normal:[then_; else_] ~exn:[]


let%expect_test "a result stored before the join keeps the native CFG" =
  Ident.NameGenerator.reset () ;
  let cfg = Cfg.create () in
  add_conditional cfg ;
  F.printf "native:@\n" ;
  Cfg.iter_sorted cfg ~f:print_shape ;
  ( match TextualOfSil.to_string ~lang:C ~filename:"ret.sil" (Tenv.create ()) cfg with
  | None ->
      F.printf "no textual@\n"
  | Some text -> (
      String.split_lines text
      |> List.filter_map ~f:(fun line ->
          let line = String.strip line in
          Option.some_if
            (List.exists ["store"; "ret"; "jmp"] ~f:(fun prefix -> String.is_prefix line ~prefix))
            line )
      |> List.iter ~f:(F.printf "%s@\n") ;
      F.printf "round trip:@\n" ;
      match read_back text with Some rt -> Cfg.iter_sorted rt ~f:print_shape | None -> () ) ) ;
  F.print_flush () ;
  Ident.NameGenerator.reset () ;
  [%expect
    {|
    native:
      0 start [] -> [1 5]
      1 prune [load; prune; return := 1] -> [2]
      2 join [] -> [3]
      3 stmt [] -> [4]
      4 exit [] -> []
      5 prune [load; prune; return := 2] -> [2]
      unreachable nodes: 0
    jmp node_5, node_6 @?
    jmp  @?
    jmp node_3 @?
    store &return <- 1:int @?
    jmp node_4 @?
    store &return <- 2:int @?
    jmp node_4 @?
    round trip:
      0 start [] -> [1]
      1 stmt [] -> [2 6]
      2 prune [load; prune; return := 1] -> [3]
      3 stmt [] -> [4]
      4 stmt [] -> [5]
      5 exit [] -> []
      6 prune [load; prune; return := 2] -> [3]
      unreachable nodes: 0
    |}]


(* [return] is the return variable only in C and Java: elsewhere it is a name like any other, which
   must be declared *)
let%expect_test "return is an ordinary name outside C and Java" =
  Ident.NameGenerator.reset () ;
  let text ~lang ~declared =
    F.asprintf
      {|
      .source_language = "%s"

      define g(x: int) : int {
        %s
        #b0:
          store &return <- 1:int
          n0:int = load &return
          ret n0
      }
      |}
      lang
      (if declared then "local return: int" else "")
  in
  List.iter
    [("C", false); ("Java", false); ("hack", false); ("hack", true); ("swift", false)]
    ~f:(fun (lang, declared) ->
      F.printf "%s%s:@\n" lang (if declared then ", declared" else "") ;
      Option.iter
        (read_back (text ~lang ~declared))
        ~f:(fun cfg ->
          Cfg.iter_sorted cfg ~f:(fun pdesc ->
              let locals =
                Procdesc.get_locals pdesc
                |> List.map ~f:(fun v -> Mangled.to_string v.ProcAttributes.name)
              in
              let stores =
                Procdesc.fold_instrs pdesc ~init:[] ~f:(fun acc _ instr ->
                    match (instr : Sil.instr) with
                    | Store {e1= Lvar pvar} ->
                        F.asprintf "%a%s" Pvar.pp_value pvar
                          (if Pvar.is_return pvar then " (the return variable)" else "")
                        :: acc
                    | _ ->
                        acc )
              in
              F.printf "  %a: locals [%s], stores to %s@\n" Procname.pp
                (Procdesc.get_proc_name pdesc) (String.concat ~sep:" " locals)
                (String.concat ~sep:", " (List.rev stores)) ) ) ) ;
  F.print_flush () ;
  [%expect
    {|
    C:
      g: locals [], stores to return (the return variable), return (the return variable)
    Java:
      int $TOPLEVEL$CLASS$.g(int): locals [], stores to return (the return variable), return (the return variable)
    hack:
    Textual: Type Error: variable return has not been declared in ret.sil at line 7, column 17

    Textual: Type Error: variable return has not been declared in ret.sil at line 8, column 25

      g: locals [], stores to
    hack, declared:
      g: locals [return], stores to return (the return variable), return (the return variable)
    swift:
    Textual: Type Error: variable return has not been declared in ret.sil at line 7, column 17

    Textual: Type Error: variable return has not been declared in ret.sil at line 8, column 25

      g: locals [], stores to
    |}]


(* [int f() { std::unique_ptr<int> x; return *x; }] as clang captures the block of the return: the
   result is stored, then the destructor C++ injects for [x] runs, and the block flows into the
   exit node *)
let add_return_then_destructor cfg =
  let pname = Procname.from_string_c_fun "g" in
  let x = Exp.Lvar (Pvar.mk (Mangled.from_string "x") pname) in
  let ret = Exp.Lvar (Pvar.get_ret_pvar pname) in
  let dtor = Procname.from_string_c_fun "destroy_x" in
  let local : ProcAttributes.var_data =
    { name= Mangled.from_string "x"
    ; typ= StdTyp.int
    ; modify_in_block= false
    ; is_constexpr= false
    ; is_declared_unused= false
    ; is_empty_pod_reference_only= false
    ; is_structured_binding= false
    ; has_cleanup_attribute= false
    ; tmp_id= None }
  in
  let attrs =
    { (ProcAttributes.default sourcefile pname) with
      is_defined= true
    ; ret_type= StdTyp.int
    ; locals= [local]
    ; loc }
  in
  let pdesc = Cfg.create_proc_desc cfg attrs in
  let node kind instrs = Procdesc.create_node pdesc loc kind instrs in
  let start = node Start_node [] in
  let exit = node Exit_node [] in
  let n1 = Ident.create_fresh Ident.knormal and n2 = Ident.create_fresh Ident.knormal in
  let n3 = Ident.create_fresh Ident.knormal in
  let return_stmt =
    node (Stmt_node ReturnStmt)
      [ Sil.Load {id= n1; e= x; typ= StdTyp.int; loc}
      ; Sil.Store {e1= ret; typ= StdTyp.int; e2= Exp.Var n1; loc}
      ; Sil.Load {id= n2; e= x; typ= StdTyp.int; loc}
      ; Sil.Call
          ((n3, StdTyp.void), Const (Cfun dtor), [(x, StdTyp.void_star)], loc, CallFlags.default) ]
  in
  Procdesc.set_start_node pdesc start ;
  Procdesc.set_exit_node pdesc exit ;
  Procdesc.node_set_succs pdesc start ~normal:[return_stmt] ~exn:[] ;
  Procdesc.node_set_succs pdesc return_stmt ~normal:[exit] ~exn:[]


let%expect_test "a result stored before a destructor stays before it" =
  Ident.NameGenerator.reset () ;
  let cfg = Cfg.create () in
  add_return_then_destructor cfg ;
  F.printf "native:@\n" ;
  Cfg.iter_sorted cfg ~f:print_shape ;
  ( match TextualOfSil.to_string ~lang:C ~filename:"ret.sil" (Tenv.create ()) cfg with
  | None ->
      F.printf "no textual@\n"
  | Some text -> (
      String.split_lines text
      |> List.filter_map ~f:(fun line ->
          let line = String.strip line in
          Option.some_if
            (List.exists ["store"; "ret"; "jmp"; "n"] ~f:(fun prefix ->
                 String.is_prefix line ~prefix ) )
            line )
      |> List.iter ~f:(F.printf "%s@\n") ;
      F.printf "round trip:@\n" ;
      match read_back text with Some rt -> Cfg.iter_sorted rt ~f:print_shape | None -> () ) ) ;
  F.print_flush () ;
  Ident.NameGenerator.reset () ;
  [%expect
    {|
    native:
      0 start [] -> [1]
      1 stmt [load; return := n$0; load; call] -> [2]
      2 exit [] -> []
      unreachable nodes: 0
    n0:int = load &x @?
    store &return <- n0:int @?
    n1:int = load &x @?
    n2 = destroy_x(&x) @?
    jmp  @?
    round trip:
      0 skip [] -> []
      unreachable nodes: 0
      0 start [] -> [1]
      1 stmt [load; return := n$0; load; call] -> [2]
      2 exit [] -> []
      unreachable nodes: 0
    |}]

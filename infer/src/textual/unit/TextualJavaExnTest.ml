(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

(* A Java [throw e] stores SIL's exception expression [Exn e] into the return variable, and so does
   the rethrow that ends the handler of a typed catch whose type does not match. Textual had no form
   for it, so every Java procedure that throws or catches, or has a [synchronized] block, was
   written as a declaration. It is written [__sil_exn(e)] and read back as [Exn e]. *)

open! IStd
module F = Format

let sourcefile = SourceFile.create ~check_abs_path:false "C.java"

let loc = Location.none sourcefile

let class_c = Typ.Name.Java.from_string "C"

let java_ptr name = Typ.mk_ptr (Typ.mk_struct (Typ.Name.Java.from_string name))

let object_typ = java_ptr "java.lang.Object"

let npe = Typ.mk_struct (Typ.Name.Java.from_string "java.lang.NullPointerException")

let java ~ret name parameters =
  Procname.make_java ~class_name:class_c ~return_type:(Some ret) ~method_name:name ~parameters
    ~kind:Static


let id n = Ident.create Ident.knormal n

let var pname name = Exp.Lvar (Pvar.mk (Mangled.from_string name) pname)

(* [typ] is the type of the arguments, and of the result if it is not [void] *)
let call ?(typ = object_typ) ?(ret_typ = StdTyp.void) ret builtin args =
  Sil.Call
    ( (id ret, ret_typ)
    , Exp.Const (Cfun builtin)
    , List.map args ~f:(fun e -> (e, typ))
    , loc
    , CallFlags.default )


(* a procedure whose CFG is given as [(label, kind, instrs, normal succs, exceptional succs)], with
   the labels "exit" and "sink" for the exit node and the exceptions sink, as the Java frontend
   builds it: start, exit and exceptions sink first, every block with the sink as its exceptional
   successor unless it has a handler *)
let add_proc cfg pname ~ret_type ~formals ~locals blocks =
  let attrs =
    { (ProcAttributes.default sourcefile pname) with
      is_defined= true
    ; loc
    ; formals=
        List.map formals ~f:(fun (name, typ) -> (Mangled.from_string name, typ, Annot.Item.empty))
    ; locals=
        List.map locals ~f:(fun (name, typ) ->
            { ProcAttributes.name= Mangled.from_string name
            ; typ
            ; modify_in_block= false
            ; is_constexpr= false
            ; is_declared_unused= false
            ; is_empty_pod_reference_only= false
            ; is_structured_binding= false
            ; has_cleanup_attribute= false
            ; tmp_id= None } )
    ; ret_type }
  in
  let pdesc = Cfg.create_proc_desc cfg attrs in
  let node kind instrs = Procdesc.create_node pdesc loc kind instrs in
  let start = node Start_node [] in
  let exit = node Exit_node [] in
  let sink = node Procdesc.Node.exn_sink_kind [] in
  Procdesc.set_start_node pdesc start ;
  Procdesc.set_exit_node pdesc exit ;
  Procdesc.node_set_succs pdesc sink ~normal:[exit] ~exn:[exit] ;
  let nodes = List.map blocks ~f:(fun (label, kind, instrs, _, _) -> (label, node kind instrs)) in
  let find label =
    match label with
    | "exit" ->
        exit
    | "sink" ->
        sink
    | _ ->
        List.Assoc.find_exn nodes ~equal:String.equal label
  in
  List.iter blocks ~f:(fun (label, _, _, normal, exn) ->
      Procdesc.node_set_succs pdesc (find label) ~normal:(List.map normal ~f:find)
        ~exn:(List.map exn ~f:find) ) ;
  (* as JFrontend.add_edges: the start node's exceptional successor is the exit node *)
  Procdesc.node_set_succs pdesc start ~normal:[snd (List.hd_exn nodes)] ~exn:[exit]


let stmt = Procdesc.Node.Stmt_node MethodBody

(* void throwIt(Object e) { throw e; } *)
let add_throw cfg =
  let pname = java ~ret:StdTyp.void "throwIt" [object_typ] in
  let ret = Exp.Lvar (Pvar.get_ret_pvar pname) in
  add_proc cfg pname ~ret_type:StdTyp.void
    ~formals:[("e", object_typ)]
    ~locals:[]
    [ ( "throw"
      , Procdesc.Node.Stmt_node Throw
      , [ Sil.Load {id= id 0; e= var pname "e"; typ= object_typ; loc}
        ; Sil.Store {e1= ret; typ= StdTyp.void; e2= Exn (Var (id 0)); loc}
        ; call 1 BuiltinDecl.__java_throw [] ]
      , []
      , ["sink"] ) ]


(* int caught(Object o) { try { return o.hashCode(); } catch (NullPointerException e) { return -1; } }
   The frontend declares the catch variable with the type of the result. *)
let add_typed_catch cfg =
  let int = StdTyp.int in
  let pname = java ~ret:int "caught" [object_typ] in
  let ret = Exp.Lvar (Pvar.get_ret_pvar pname) in
  let instanceof n =
    Sil.Call
      ( (id n, StdTyp.boolean)
      , Exp.Const (Cfun BuiltinDecl.__instanceof)
      , [ (Var (id 6), Typ.mk_ptr npe)
        ; ( Sizeof
              {typ= npe; nbytes= None; dynamic_length= None; subtype= Subtype.exact; nullable= true}
          , StdTyp.void ) ]
      , loc
      , CallFlags.default )
  in
  let prune_kind = Sil.Ik_switch in
  let exn_prune b = Procdesc.Node.Prune_node (b, prune_kind, PruneNodeKind_ExceptionHandler) in
  add_proc cfg pname ~ret_type:int
    ~formals:[("o", object_typ)]
    ~locals:[("CatchVar5", int); ("e", java_ptr "java.lang.NullPointerException")]
    [ ( "body"
      , stmt
      , [ Sil.Load {id= id 0; e= var pname "o"; typ= object_typ; loc}
        ; Sil.Call
            ( (id 1, int)
            , Exp.Const
                (Cfun
                   (Procname.make_java
                      ~class_name:(Typ.Name.Java.from_string "java.lang.Object")
                      ~return_type:(Some int) ~method_name:"hashCode" ~parameters:[]
                      ~kind:Non_Static ) )
            , [(Var (id 0), object_typ)]
            , loc
            , {CallFlags.default with cf_virtual= true} )
        ; Sil.Store {e1= ret; typ= int; e2= Var (id 1); loc} ]
      , ["exit"]
      , ["handler"] )
    ; ( "catch"
      , stmt
      , [ Sil.Load {id= id 3; e= var pname "CatchVar5"; typ= object_typ; loc}
        ; Sil.Store {e1= var pname "e"; typ= object_typ; e2= Var (id 3); loc}
        ; Sil.Store {e1= ret; typ= int; e2= Exp.Const (Cint IntLit.minus_one); loc} ]
      , ["exit"]
      , ["sink"] )
    ; ( "matches"
      , exn_prune true
      , [ instanceof 4
        ; Sil.Prune (Var (id 4), loc, true, prune_kind)
        ; Sil.Store {e1= var pname "CatchVar5"; typ= int; e2= Var (id 6); loc} ]
      , ["catch"]
      , ["sink"] )
    ; ( "rethrow"
      , exn_prune false
      , [ instanceof 5
        ; Sil.Prune (UnOp (LNot, Var (id 5), None), loc, false, prune_kind)
        ; Sil.Store {e1= ret; typ= int; e2= Exn (Var (id 6)); loc} ]
      , ["sink"]
      , ["sink"] )
    ; ( "handler"
      , Procdesc.Node.exn_handler_kind
      , [ Sil.Load {id= id 7; e= ret; typ= int; loc}
        ; Sil.Store {e1= ret; typ= int; e2= Exp.null; loc}
        ; call ~typ:int ~ret_typ:int 6 BuiltinDecl.__unwrap_exception [Var (id 7)] ]
      , ["matches"; "rethrow"]
      , ["sink"] ) ]


(* void sync(Object l) { synchronized (l) {} }: javac's catch-all handler releases the lock and
   throws the exception again *)
let add_synchronized cfg =
  let pname = java ~ret:StdTyp.void "sync" [object_typ] in
  let ret = Exp.Lvar (Pvar.get_ret_pvar pname) in
  let void = StdTyp.void in
  add_proc cfg pname ~ret_type:void
    ~formals:[("l", object_typ)]
    ~locals:[("$bcvar1", object_typ)]
    [ ( "enter"
      , Procdesc.Node.Stmt_node MonitorEnter
      , [ Sil.Load {id= id 0; e= var pname "l"; typ= object_typ; loc}
        ; call 1 BuiltinDecl.__set_locked_attribute [Var (id 0)] ]
      , ["exit_monitor"]
      , ["sink"] )
    ; ( "exit_monitor"
      , Procdesc.Node.Stmt_node MonitorExit
      , [ Sil.Load {id= id 2; e= var pname "l"; typ= object_typ; loc}
        ; call 3 BuiltinDecl.__delete_locked_attribute [Var (id 2)] ]
      , ["exit"]
      , ["handler"] )
    ; ( "handler"
      , Procdesc.Node.exn_handler_kind
      , [ Sil.Load {id= id 4; e= ret; typ= void; loc}
        ; Sil.Store {e1= ret; typ= void; e2= Exp.null; loc}
        ; call ~typ:void ~ret_typ:void 5 BuiltinDecl.__unwrap_exception [Var (id 4)]
        ; Sil.Store {e1= var pname "$bcvar1"; typ= object_typ; e2= Var (id 5); loc} ]
      , ["release"]
      , ["sink"] )
    ; ( "release"
      , Procdesc.Node.Stmt_node MonitorExit
      , [ Sil.Load {id= id 6; e= var pname "l"; typ= object_typ; loc}
        ; call 7 BuiltinDecl.__delete_locked_attribute [Var (id 6)] ]
      , ["throw"]
      , ["sink"] )
    ; ( "throw"
      , Procdesc.Node.Stmt_node Throw
      , [ Sil.Load {id= id 8; e= var pname "$bcvar1"; typ= object_typ; loc}
        ; Sil.Store {e1= ret; typ= void; e2= Exn (Var (id 8)); loc}
        ; call 9 BuiltinDecl.__java_throw [] ]
      , []
      , ["sink"] ) ]


(* void twoCatches(Object o) {
     try { o.hashCode(); } catch (NullPointerException e) {}
     try { o.hashCode(); } catch (NullPointerException e) {}
   }
   The frontend assigns the exception of both handlers to the same ident, which the prune nodes
   after each handler read; javac reuses the slot of a reference variable for an [int]. *)
let add_two_catches cfg =
  let void = StdTyp.void in
  let pname = java ~ret:void "twoCatches" [object_typ] in
  let ret = Exp.Lvar (Pvar.get_ret_pvar pname) in
  let hash_code =
    Procname.make_java
      ~class_name:(Typ.Name.Java.from_string "java.lang.Object")
      ~return_type:(Some StdTyp.int) ~method_name:"hashCode" ~parameters:[] ~kind:Non_Static
  in
  let body n next handler =
    ( Printf.sprintf "body%d" n
    , stmt
    , [ Sil.Load {id= id (20 + n); e= var pname "o"; typ= object_typ; loc}
      ; Sil.Call
          ( (id (30 + n), StdTyp.int)
          , Exp.Const (Cfun hash_code)
          , [(Var (id (20 + n)), object_typ)]
          , loc
          , {CallFlags.default with cf_virtual= true} )
      ; Sil.Store
          {e1= var pname "$bcvar1"; typ= StdTyp.int; e2= Exp.Const (Cint IntLit.minus_one); loc} ]
    , [next]
    , [handler] )
  in
  let instanceof n =
    Sil.Call
      ( (id n, StdTyp.boolean)
      , Exp.Const (Cfun BuiltinDecl.__instanceof)
      , [ (Var (id 6), Typ.mk_ptr npe)
        ; ( Sizeof
              {typ= npe; nbytes= None; dynamic_length= None; subtype= Subtype.exact; nullable= true}
          , StdTyp.void ) ]
      , loc
      , CallFlags.default )
  in
  let prune_kind = Sil.Ik_switch in
  let exn_prune b = Procdesc.Node.Prune_node (b, prune_kind, PruneNodeKind_ExceptionHandler) in
  let handler n ~matched =
    [ ( Printf.sprintf "handler%d" n
      , Procdesc.Node.exn_handler_kind
      , [ Sil.Load {id= id (40 + n); e= ret; typ= void; loc}
        ; Sil.Store {e1= ret; typ= void; e2= Exp.null; loc}
        ; call ~typ:void ~ret_typ:void 6 BuiltinDecl.__unwrap_exception [Var (id (40 + n))] ]
      , [Printf.sprintf "matches%d" n; Printf.sprintf "rethrow%d" n]
      , ["sink"] )
    ; ( Printf.sprintf "matches%d" n
      , exn_prune true
      , [ instanceof (50 + n)
        ; Sil.Prune (Var (id (50 + n)), loc, true, prune_kind)
        ; Sil.Store {e1= var pname "CatchVar"; typ= void; e2= Var (id 6); loc} ]
      , [matched]
      , ["sink"] )
    ; ( Printf.sprintf "rethrow%d" n
      , exn_prune false
      , [ instanceof (60 + n)
        ; Sil.Prune (UnOp (LNot, Var (id (60 + n)), None), loc, false, prune_kind)
        ; Sil.Store {e1= ret; typ= void; e2= Exn (Var (id 6)); loc} ]
      , ["sink"]
      , ["sink"] ) ]
  in
  add_proc cfg pname ~ret_type:void
    ~formals:[("o", object_typ)]
    ~locals:[("CatchVar", void); ("$bcvar1", object_typ)]
    ( [body 1 "body2" "handler1"; body 2 "exit" "handler2"]
    @ handler 1 ~matched:"body2" @ handler 2 ~matched:"exit" )


let program () =
  let cfg = Cfg.create () in
  add_throw cfg ;
  add_typed_catch cfg ;
  add_synchronized cfg ;
  add_two_catches cfg ;
  cfg


(* what the analyses read of each procedure: the instructions and successors of its nodes; the kinds
   of the prune nodes are checked apart (print_prune_kinds) *)
let cfg_lines pdesc =
  let node_id node = (Procdesc.Node.get_id node :> int) in
  let ids nodes = List.map nodes ~f:node_id |> List.sort ~compare:Int.compare in
  Procdesc.get_nodes pdesc
  |> List.sort ~compare:(fun a b -> Int.compare (node_id a) (node_id b))
  |> List.concat_map ~f:(fun node ->
      let instrs =
        Procdesc.Node.get_instrs node |> Instrs.get_underlying_not_reversed |> Array.to_list
        |> List.map ~f:(fun (instr : Sil.instr) ->
            F.asprintf "    %a" (Sil.pp_instr ~print_types:false Pp.text) instr )
      in
      F.asprintf "  node %d: succs %a exn %a" (node_id node) (Pp.seq ~sep:"," F.pp_print_int)
        (ids (Procdesc.Node.get_succs node))
        (Pp.seq ~sep:"," F.pp_print_int)
        (ids (Procdesc.Node.get_exn node))
      :: instrs )


(* the subtype test of each [__instanceof] *)
(* whether the type test after each handler reads the exception that handler unwraps *)
let print_exceptions_read cfg =
  let unwrapped node =
    Procdesc.Node.get_instrs node
    |> Instrs.find_map ~f:(fun (instr : Sil.instr) ->
        match instr with
        | Call ((id, _), Const (Cfun callee), _, _, _)
          when Procname.equal callee BuiltinDecl.__unwrap_exception ->
            Some id
        | _ ->
            None )
  in
  Cfg.iter_sorted cfg ~f:(fun pdesc ->
      Procdesc.iter_nodes
        (fun node ->
          Procdesc.Node.get_instrs node
          |> Instrs.iter ~f:(fun (instr : Sil.instr) ->
              match (instr, Procdesc.Node.get_preds node) with
              | Call (_, Const (Cfun callee), (Var tested, _) :: _, _, _), [pred]
                when Procname.equal callee BuiltinDecl.__instanceof -> (
                match unwrapped pred with
                | Some id ->
                    F.printf "  %a: a type test reads %s@\n" Procname.pp_unique_id
                      (Procdesc.get_proc_name pdesc)
                      ( if Ident.equal id tested then "the exception of its handler"
                        else "ANOTHER exception" )
                | None ->
                    () )
              | _ ->
                  () ) )
        pdesc )


let print_instanceof_tests cfg =
  Cfg.iter_sorted cfg ~f:(fun pdesc ->
      Procdesc.iter_instrs
        (fun _ (instr : Sil.instr) ->
          match instr with
          | Call (_, Const (Cfun callee), [_; (Sizeof {subtype}, _)], _, _)
            when Procname.equal callee BuiltinDecl.__instanceof ->
              F.printf "  %a: instanceof, %s@\n" Procname.pp_unique_id
                (Procdesc.get_proc_name pdesc)
                ( if Subtype.equal subtype Subtype.exact then "exact"
                  else if Subtype.is_instof subtype then "instof"
                  else "other" )
          | _ ->
              () )
        pdesc )


(* [line] with the idents unnumbered, [n$]: Textual assigns each ident once, so an ident SIL
   assigns again comes back as a fresh one *)
let without_idents line =
  let b = Buffer.create (String.length line) in
  let n = String.length line in
  let rec go i =
    if i < n then
      if i + 1 < n && Char.equal line.[i] 'n' && Char.equal line.[i + 1] '$' then (
        Buffer.add_string b "n$" ;
        let j = ref (i + 2) in
        while !j < n && Char.is_digit line.[!j] do
          incr j
        done ;
        go !j )
      else (
        Buffer.add_char b line.[i] ;
        go (i + 1) )
  in
  go 0 ;
  Buffer.contents b


let read_back text =
  let textual_file = Textual.SourceFile.create "C.sil" in
  match TextualParser.parse_string textual_file text with
  | Error _ ->
      print_endline "syntax error" ;
      None
  | Ok module_ -> (
    match TextualParser.TextualFile.translate_keeping_procs textual_file module_ with
    | Error (_, errs) ->
        List.iter errs ~f:(fun err ->
            print_endline
              ("rejected: " ^ String.strip (TextualParser.error_to_string textual_file err)) ) ;
        None
    | Ok {sil= {cfg}; declared} ->
        List.iter declared ~f:(fun ((proc : Textual.ProcDesc.t), errs) ->
            F.printf "declared: %a@\n" Textual.QualifiedProcName.pp proc.procdecl.qualified_name ;
            List.iter errs ~f:(fun err ->
                print_endline ("  " ^ String.strip (TextualParser.error_to_string textual_file err)) ) ) ;
        Some cfg )


let%expect_test "a throw, a typed catch and a synchronized block read back as captured" =
  let cfg = program () in
  let text =
    TextualOfSil.to_string ~lang:Java ~filename:"C.sil" (Tenv.create ()) cfg |> Option.value_exn
  in
  print_endline "-- written" ;
  String.split_lines text
  |> List.filter ~f:(fun line ->
      String.is_prefix line ~prefix:"define"
      || List.exists ["__sil_exn"; "unreachable"] ~f:(fun substring ->
          String.is_substring line ~substring ) )
  |> List.iter ~f:(fun line -> print_endline (String.strip line)) ;
  print_endline "-- captured" ;
  print_instanceof_tests cfg ;
  print_exceptions_read cfg ;
  print_endline "-- read back" ;
  ( match read_back text with
  | None ->
      ()
  | Some cfg' ->
      print_instanceof_tests cfg' ;
      print_exceptions_read cfg' ;
      Cfg.iter_sorted cfg ~f:(fun pdesc ->
          let pname = Procdesc.get_proc_name pdesc in
          let lines = cfg_lines pdesc in
          match Procname.Hash.find_opt cfg' pname with
          | None ->
              F.printf "%a: missing@\n" Procname.pp_unique_id pname
          | Some pdesc' when not (Procdesc.is_defined pdesc') ->
              F.printf "%a: declared only@\n" Procname.pp_unique_id pname
          | Some pdesc' ->
              let lines' = cfg_lines pdesc' in
              let without_idents = List.map ~f:without_idents in
              if List.equal String.equal lines lines' then
                F.printf "%a: same instructions and successors@\n" Procname.pp_unique_id pname
              else if List.equal String.equal (without_idents lines) (without_idents lines') then
                F.printf "%a: same instructions and successors, up to the idents@\n"
                  Procname.pp_unique_id pname
              else (
                F.printf "%a: differs@\n" Procname.pp_unique_id pname ;
                List.iter lines' ~f:print_endline ) ) ) ;
  F.print_flush () ;
  [%expect
    {|
    -- written
    define .static C.twoCatches_java::lang::Object(o: *java::lang::Object) : void {
    store &return <- __sil_exn(n6):void @?
    unreachable @?
    store &return <- __sil_exn(n63):void @?
    unreachable @?
    define .static C.throwIt_java::lang::Object(e: *java::lang::Object) : void {
    store &return <- __sil_exn(n0):void @?
    unreachable @?
    define .static C.sync_java::lang::Object(l: *java::lang::Object) : void {
    store &return <- __sil_exn(n8):void @?
    unreachable @?
    define .static C.caught_java::lang::Object(o: *java::lang::Object) : int {
    store &return <- __sil_exn(n6):int @?
    unreachable @?
    -- captured
      C.caught(java.lang.Object):int: instanceof, exact
      C.caught(java.lang.Object):int: instanceof, exact
      C.twoCatches(java.lang.Object):void: instanceof, exact
      C.twoCatches(java.lang.Object):void: instanceof, exact
      C.twoCatches(java.lang.Object):void: instanceof, exact
      C.twoCatches(java.lang.Object):void: instanceof, exact
      C.caught(java.lang.Object):int: a type test reads the exception of its handler
      C.caught(java.lang.Object):int: a type test reads the exception of its handler
      C.twoCatches(java.lang.Object):void: a type test reads the exception of its handler
      C.twoCatches(java.lang.Object):void: a type test reads the exception of its handler
      C.twoCatches(java.lang.Object):void: a type test reads the exception of its handler
      C.twoCatches(java.lang.Object):void: a type test reads the exception of its handler
    -- read back
      C.caught(java.lang.Object):int: instanceof, instof
      C.caught(java.lang.Object):int: instanceof, instof
      C.twoCatches(java.lang.Object):void: instanceof, instof
      C.twoCatches(java.lang.Object):void: instanceof, instof
      C.twoCatches(java.lang.Object):void: instanceof, instof
      C.twoCatches(java.lang.Object):void: instanceof, instof
      C.caught(java.lang.Object):int: a type test reads the exception of its handler
      C.caught(java.lang.Object):int: a type test reads the exception of its handler
      C.twoCatches(java.lang.Object):void: a type test reads the exception of its handler
      C.twoCatches(java.lang.Object):void: a type test reads the exception of its handler
      C.twoCatches(java.lang.Object):void: a type test reads the exception of its handler
      C.twoCatches(java.lang.Object):void: a type test reads the exception of its handler
    C.caught(java.lang.Object):int: same instructions and successors
    C.sync(java.lang.Object):void: same instructions and successors
    C.throwIt(java.lang.Object):void: same instructions and successors
    C.twoCatches(java.lang.Object):void: same instructions and successors, up to the idents
    |}]


(* The type test of a typed catch is a pair of prune nodes on a [switch] of kind
   PruneNodeKind_ExceptionHandler (jTransExn.ml); the Java frontend's other prunes are on an [if],
   of kind PruneNodeKind_MethodBody (jTrans.ml). The kind is recomputed on read from the [switch]. *)
let print_prune_kinds cfg =
  Cfg.iter_sorted cfg ~f:(fun pdesc ->
      let node_id node = (Procdesc.Node.get_id node :> int) in
      Procdesc.get_nodes pdesc
      |> List.sort ~compare:(fun a b -> Int.compare (node_id a) (node_id b))
      |> List.iter ~f:(fun node ->
          match Procdesc.Node.get_kind node with
          | Prune_node (branch, if_kind, kind) ->
              F.printf "  %a: %b prune on %a: %s@\n" Procname.pp_unique_id
                (Procdesc.get_proc_name pdesc) branch Sil.pp_if_kind if_kind
                ( match kind with
                | PruneNodeKind_ExceptionHandler ->
                    "ExceptionHandler"
                | PruneNodeKind_MethodBody ->
                    "MethodBody"
                | _ ->
                    "another kind" )
          | _ ->
              () ) )


(* void branch(int x) { if (x > 0) { x = 1; } }: the prunes of an [if] (jTrans.ml instruction, Ifd) *)
let add_if cfg =
  let int = StdTyp.int in
  let pname = java ~ret:StdTyp.void "branch" [int] in
  let x = var pname "x" in
  let test = Exp.BinOp (Gt, Var (id 0), Exp.zero) in
  let prune b e =
    ( Procdesc.Node.Prune_node (b, Ik_if, PruneNodeKind_MethodBody)
    , [Sil.Load {id= id 0; e= x; typ= int; loc}; Sil.Prune (e, loc, b, Ik_if)] )
  in
  let kind_t, instrs_t = prune true test in
  let kind_f, instrs_f = prune false (Exp.UnOp (LNot, test, None)) in
  add_proc cfg pname ~ret_type:StdTyp.void
    ~formals:[("x", int)]
    ~locals:[]
    [ ("test", stmt, [], ["then"; "else"], ["sink"])
    ; ("then", kind_t, instrs_t, ["set"], ["sink"])
    ; ("else", kind_f, instrs_f, ["exit"], ["sink"])
    ; ("set", stmt, [Sil.Store {e1= x; typ= int; e2= Exp.one; loc}], ["exit"], ["sink"]) ]


let%expect_test "the type tests of typed catches read back as exception handler prunes" =
  let cfg = program () in
  add_if cfg ;
  let text =
    TextualOfSil.to_string ~lang:Java ~filename:"C.sil" (Tenv.create ()) cfg |> Option.value_exn
  in
  print_endline "-- captured" ;
  print_prune_kinds cfg ;
  print_endline "-- read back" ;
  Option.iter (read_back text) ~f:print_prune_kinds ;
  F.print_flush () ;
  [%expect
    {|
    -- captured
      C.branch(int):void: true prune on if: MethodBody
      C.branch(int):void: false prune on if: MethodBody
      C.caught(java.lang.Object):int: true prune on switch: ExceptionHandler
      C.caught(java.lang.Object):int: false prune on switch: ExceptionHandler
      C.twoCatches(java.lang.Object):void: true prune on switch: ExceptionHandler
      C.twoCatches(java.lang.Object):void: false prune on switch: ExceptionHandler
      C.twoCatches(java.lang.Object):void: true prune on switch: ExceptionHandler
      C.twoCatches(java.lang.Object):void: false prune on switch: ExceptionHandler
    -- read back
      C.branch(int):void: true prune on if: MethodBody
      C.branch(int):void: false prune on if: MethodBody
      C.caught(java.lang.Object):int: true prune on switch: ExceptionHandler
      C.caught(java.lang.Object):int: false prune on switch: ExceptionHandler
      C.twoCatches(java.lang.Object):void: true prune on switch: ExceptionHandler
      C.twoCatches(java.lang.Object):void: false prune on switch: ExceptionHandler
      C.twoCatches(java.lang.Object):void: true prune on switch: ExceptionHandler
      C.twoCatches(java.lang.Object):void: false prune on switch: ExceptionHandler
    |}]


(* float f(Object o) { try { o.hashCode(); } finally {} return 0; }: the entry of the handler stores
   [null] into the return variable whatever the result type (jTransExn.ml create_entry_node), here
   a [float] *)
let add_float_handler cfg =
  let float = Typ.mk (Tfloat FFloat) in
  let pname = java ~ret:float "floatResult" [object_typ] in
  let ret = Exp.Lvar (Pvar.get_ret_pvar pname) in
  add_proc cfg pname ~ret_type:float
    ~formals:[("o", object_typ)]
    ~locals:[]
    [ ( "body"
      , stmt
      , [ Sil.Load {id= id 0; e= var pname "o"; typ= object_typ; loc}
        ; Sil.Store {e1= ret; typ= float; e2= Exp.Const (Cfloat 0.); loc} ]
      , ["exit"]
      , ["handler"] )
    ; ( "handler"
      , Procdesc.Node.exn_handler_kind
      , [ Sil.Load {id= id 1; e= ret; typ= float; loc}
        ; Sil.Store {e1= ret; typ= float; e2= Exp.null; loc}
        ; call ~typ:float ~ret_typ:float 2 BuiltinDecl.__unwrap_exception [Var (id 1)]
        ; Sil.Store {e1= ret; typ= float; e2= Exn (Var (id 2)); loc} ]
      , ["sink"]
      , ["sink"] ) ]


let%expect_test "a handler in a procedure with a float result reads back defined" =
  let cfg = Cfg.create () in
  add_float_handler cfg ;
  let text =
    TextualOfSil.to_string ~lang:Java ~filename:"C.sil" (Tenv.create ()) cfg |> Option.value_exn
  in
  Option.iter (read_back text) ~f:(fun cfg' ->
      Cfg.iter_sorted cfg ~f:(fun pdesc ->
          let pname = Procdesc.get_proc_name pdesc in
          match Procname.Hash.find_opt cfg' pname with
          | Some pdesc' when Procdesc.is_defined pdesc' ->
              F.printf "%a: defined, %s@\n" Procname.pp_unique_id pname
                ( if List.equal String.equal (cfg_lines pdesc) (cfg_lines pdesc') then
                    "same instructions and successors"
                  else "differs" )
          | Some _ ->
              F.printf "%a: declared only@\n" Procname.pp_unique_id pname
          | None ->
              F.printf "%a: missing@\n" Procname.pp_unique_id pname ) ) ;
  F.print_flush () ;
  [%expect {| C.floatResult(java.lang.Object):float: defined, same instructions and successors |}]


(* [__sil_exn] is not a procedure: a module may not declare or define it, and it takes one argument *)
let%expect_test "__sil_exn is reserved" =
  let check text =
    match read_back text with
    | None ->
        ()
    | Some cfg ->
        Cfg.iter_sorted cfg ~f:(fun pdesc ->
            if Procdesc.is_defined pdesc then
              F.printf "defined: %a@\n" Procname.pp_unique_id (Procdesc.get_proc_name pdesc) )
  in
  check {|
.source_language = "java"
declare __sil_exn(*java::lang::Object) : void
|} ;
  check
    {|
.source_language = "java"
define __sil_exn(e: *java::lang::Object) : void {
  #entry:
    ret null
}
|} ;
  check
    {|
.source_language = "java"
type C = {}
define C.f(e: *java::lang::Object, f: *java::lang::Object) : void {
  #entry:
    n0:*java::lang::Object = load &e
    store &return <- __sil_exn(n0, n0):void
    unreachable
}
|} ;
  F.print_flush () ;
  [%expect
    {|
    rejected: SIL: Consistency Error: __sil_exn is a reserved name: it can not be declared or defined in C.sil at line 3, column 8
    rejected: SIL: Consistency Error: __sil_exn is a reserved name: it can not be declared or defined in C.sil at line 3, column 7
    rejected: SIL: Consistency Error: __sil_exn is a reserved name: it can not be declared or defined in C.sil at line 3, column 7
      Textual: Type Error: builtin __sil_exn is called with 2 arguments while it expects 1 in C.sil at line 7, column 4
    declared: C.f
    |}]

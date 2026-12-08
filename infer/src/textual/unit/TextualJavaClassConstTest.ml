(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

(* A Java class literal [Foo.class] is SIL's class constant [Cclass Foo]: javac also writes one in
   every enum's [valueOf] and for [synchronized (Foo.class)]. Textual had no form for it, so every
   procedure with one was written as a declaration. It is written [__sil_class("Foo")] and read back
   as [Cclass Foo]. *)

open! IStd
module F = Format

let sourcefile = SourceFile.create ~check_abs_path:false "C.java"

let loc = Location.none sourcefile

let class_c = Typ.Name.Java.from_string "C"

let java_ptr name = Typ.mk_ptr (Typ.mk_struct (Typ.Name.Java.from_string name))

let object_typ = java_ptr "java.lang.Object"

let class_typ = java_ptr "java.lang.Class"

let string_typ = java_ptr "java.lang.String"

let foo_class = Exp.Const (Cclass (Ident.string_to_name "Foo"))

let java ?(class_name = class_c) ~ret name parameters =
  Procname.make_java ~class_name ~return_type:(Some ret) ~method_name:name ~parameters ~kind:Static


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

(* static Object klass() { return Foo.class; }: in an expression *)
let add_klass cfg =
  let pname = java ~ret:object_typ "klass" [] in
  add_proc cfg pname ~ret_type:object_typ ~formals:[] ~locals:[]
    [ ( "body"
      , stmt
      , [Sil.Store {e1= Exp.Lvar (Pvar.get_ret_pvar pname); typ= object_typ; e2= foo_class; loc}]
      , ["exit"]
      , ["sink"] ) ]


(* static Enum byName(String s) { return Enum.valueOf(Foo.class, s); }: a call argument, as in an
   enum's [valueOf] *)
let add_by_name cfg =
  let enum_typ = java_ptr "java.lang.Enum" in
  let pname = java ~ret:enum_typ "byName" [string_typ] in
  let value_of =
    java
      ~class_name:(Typ.Name.Java.from_string "java.lang.Enum")
      ~ret:enum_typ "valueOf" [class_typ; string_typ]
  in
  add_proc cfg pname ~ret_type:enum_typ
    ~formals:[("s", string_typ)]
    ~locals:[]
    [ ( "body"
      , stmt
      , [ Sil.Load {id= id 0; e= var pname "s"; typ= string_typ; loc}
        ; Sil.Call
            ( (id 1, enum_typ)
            , Exp.Const (Cfun value_of)
            , [(foo_class, class_typ); (Var (id 0), string_typ)]
            , loc
            , CallFlags.default )
        ; Sil.Store {e1= Exp.Lvar (Pvar.get_ret_pvar pname); typ= enum_typ; e2= Var (id 1); loc} ]
      , ["exit"]
      , ["sink"] ) ]


(* static void syncClass() { synchronized (Foo.class) {} }: with the handler that rethrows, a
   [__sil_exn] *)
let add_sync_class cfg =
  let pname = java ~ret:StdTyp.void "syncClass" [] in
  let ret = Exp.Lvar (Pvar.get_ret_pvar pname) in
  let void = StdTyp.void in
  add_proc cfg pname ~ret_type:void ~formals:[]
    ~locals:[("$bcvar0", object_typ)]
    [ ( "enter"
      , Procdesc.Node.Stmt_node MonitorEnter
      , [call ~typ:class_typ 0 BuiltinDecl.__set_locked_attribute [foo_class]]
      , ["exit_monitor"]
      , ["sink"] )
    ; ( "exit_monitor"
      , Procdesc.Node.Stmt_node MonitorExit
      , [call ~typ:class_typ 1 BuiltinDecl.__delete_locked_attribute [foo_class]]
      , ["exit"]
      , ["handler"] )
    ; ( "handler"
      , Procdesc.Node.exn_handler_kind
      , [ Sil.Load {id= id 2; e= ret; typ= void; loc}
        ; Sil.Store {e1= ret; typ= void; e2= Exp.null; loc}
        ; call ~typ:void ~ret_typ:void 3 BuiltinDecl.__unwrap_exception [Var (id 2)]
        ; Sil.Store {e1= var pname "$bcvar0"; typ= object_typ; e2= Var (id 3); loc} ]
      , ["release"]
      , ["sink"] )
    ; ( "release"
      , Procdesc.Node.Stmt_node MonitorExit
      , [call ~typ:class_typ 4 BuiltinDecl.__delete_locked_attribute [foo_class]]
      , ["throw"]
      , ["sink"] )
    ; ( "throw"
      , Procdesc.Node.Stmt_node Throw
      , [ Sil.Load {id= id 5; e= var pname "$bcvar0"; typ= object_typ; loc}
        ; Sil.Store {e1= ret; typ= void; e2= Exn (Var (id 5)); loc}
        ; call 6 BuiltinDecl.__java_throw [] ]
      , []
      , ["sink"] ) ]


let program () =
  let cfg = Cfg.create () in
  add_klass cfg ;
  add_by_name cfg ;
  add_sync_class cfg ;
  cfg


(* what the analyses read of each procedure: the instructions and successors of its nodes, not their
   kinds, which Textual does not carry *)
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


(* the class constants of each procedure *)
let print_class_constants cfg =
  Cfg.iter_sorted cfg ~f:(fun pdesc ->
      let consts = ref [] in
      Procdesc.iter_instrs
        (fun _ instr ->
          Sil.exps_of_instr instr
          |> List.iter ~f:(fun e ->
              let rec find (e : Exp.t) =
                match e with
                | Const (Cclass name) ->
                    consts := Ident.name_to_string name :: !consts
                | Cast (_, e) | UnOp (_, e, _) | Exn e | Lfield ({exp= e}, _, _) ->
                    find e
                | BinOp (_, e1, e2) | Lindex (e1, e2) ->
                    find e1 ;
                    find e2
                | _ ->
                    ()
              in
              find e ) )
        pdesc ;
      F.printf "  %a: class constants [%s]@\n" Procname.pp_unique_id (Procdesc.get_proc_name pdesc)
        (String.concat ~sep:"; " (List.rev !consts)) )


let%expect_test "class constants read back as captured" =
  let cfg = program () in
  let text =
    TextualOfSil.to_string ~lang:Java ~filename:"C.sil" (Tenv.create ()) cfg |> Option.value_exn
  in
  print_endline "-- written" ;
  String.split_lines text
  |> List.filter ~f:(fun line ->
      String.is_prefix line ~prefix:"define"
      || List.exists ["__sil_class"; "__sil_exn"] ~f:(fun substring ->
          String.is_substring line ~substring ) )
  |> List.iter ~f:(fun line -> print_endline (String.strip line)) ;
  print_endline "-- captured" ;
  print_class_constants cfg ;
  print_endline "-- read back" ;
  ( match read_back text with
  | None ->
      ()
  | Some cfg' ->
      print_class_constants cfg' ;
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
                List.iter lines ~f:print_endline ;
                print_endline "  vs" ;
                List.iter lines' ~f:print_endline ) ) ) ;
  F.print_flush () ;
  [%expect
    {|
    -- written
    define .static C.syncClass() : void {
    n0 = __set_locked_attribute(__sil_class("Foo")) @?
    n1 = __delete_locked_attribute(__sil_class("Foo")) @?
    n4 = __delete_locked_attribute(__sil_class("Foo")) @?
    store &return <- __sil_exn(n5):void @?
    define .static C.klass() : *java::lang::Object {
    ret __sil_class("Foo") @?
    define .static C.byName_java::lang::String(s: *java::lang::String) : *java::lang::Enum {
    n1 = java::lang::Enum.valueOf_java::lang::Class_java::lang::String(__sil_class("Foo"), n0) @?
    -- captured
      C.byName(java.lang.String):java.lang.Enum: class constants [Foo]
      C.klass():java.lang.Object: class constants [Foo]
      C.syncClass():void: class constants [Foo; Foo; Foo]
    -- read back
      C.byName(java.lang.String):java.lang.Enum: class constants [Foo]
      C.klass():java.lang.Object: class constants [Foo]
      C.syncClass():void: class constants [Foo; Foo; Foo]
    C.byName(java.lang.String):java.lang.Enum: same instructions and successors
    C.klass():java.lang.Object: same instructions and successors
    C.syncClass():void: same instructions and successors
    |}]


(* [__sil_class] is not a procedure: a module may not declare or define it, and it takes one string *)
let%expect_test "__sil_class is reserved" =
  let check text =
    match read_back text with
    | None ->
        ()
    | Some cfg ->
        Cfg.iter_sorted cfg ~f:(fun pdesc ->
            if Procdesc.is_defined pdesc then
              F.printf "defined: %a@\n" Procname.pp_unique_id (Procdesc.get_proc_name pdesc) )
  in
  check
    {|
.source_language = "java"
declare __sil_class(*java::lang::String) : *java::lang::Class
|} ;
  check
    {|
.source_language = "java"
define __sil_class(s: *java::lang::String) : *java::lang::Class {
  #entry:
    ret null
}
|} ;
  check
    {|
.source_language = "java"
type C = {}
define C.f(s: *java::lang::String) : *java::lang::Object {
  #entry:
    n0:*java::lang::String = load &s
    ret __sil_class(n0)
}
|} ;
  check
    {|
.source_language = "java"
type C = {}
define C.g() : *java::lang::Object {
  #entry:
    ret __sil_class("Foo", "Bar")
}
|} ;
  F.print_flush () ;
  [%expect
    {|
    rejected: SIL: Consistency Error: __sil_class is a reserved name: it can not be declared or defined in C.sil at line 3, column 8
    rejected: SIL: Consistency Error: __sil_class is a reserved name: it can not be declared or defined in C.sil at line 3, column 7
    rejected: SIL: Consistency Error: __sil_class is a reserved name: it can not be declared or defined in C.sil at line 3, column 7
      Textual: Type Error: expression n0 has type *java::lang::String, while a string literal was expected in C.sil at line 7, column 4
      Textual: Type Error: builtin __sil_class is called with 2 arguments while it expects 1 in C.sil at line 6, column 4
    declared: C.f
    declared: C.g
    |}]

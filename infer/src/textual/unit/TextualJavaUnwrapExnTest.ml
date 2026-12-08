(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

(* The handler of a Java [try] unwraps the exception the procedure stored into its return variable:
   [__unwrap_exception(n)], whose argument and result the frontend types with the procedure's result
   type. Two procedures of one module with handlers and different result types call it with
   different types, so the declaration of its first call alone made the module reject the other
   procedure. It is declared [__unwrap_exception(void) : void], which accepts every call; each call
   writes the type of its argument, which the native call has. *)

open! IStd
module F = Format

let sourcefile = SourceFile.create ~check_abs_path:false "C.java"

let loc = Location.none sourcefile

let class_c = Typ.Name.Java.from_string "C"

let java_ptr name = Typ.mk_ptr (Typ.mk_struct (Typ.Name.Java.from_string name))

let object_typ = java_ptr "java.lang.Object"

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

(* [R name(Object o) { try { o.hashCode(); } catch (Throwable e) {} return dflt; }] with the result
   type [R]: the handler unwraps the exception at type [R] and stores it into the catch variable,
   which the frontend declares with the type [R] too; the catch reads it as a [Throwable] *)
let add_catch cfg name ret_type dflt =
  let pname = java ~ret:ret_type name [object_typ] in
  let ret = Exp.Lvar (Pvar.get_ret_pvar pname) in
  let throwable = java_ptr "java.lang.Throwable" in
  let hash_code =
    Procname.make_java
      ~class_name:(Typ.Name.Java.from_string "java.lang.Object")
      ~return_type:(Some StdTyp.int) ~method_name:"hashCode" ~parameters:[] ~kind:Non_Static
  in
  add_proc cfg pname ~ret_type
    ~formals:[("o", object_typ)]
    ~locals:[("CatchVar1", ret_type); ("e", throwable)]
    [ ( "body"
      , stmt
      , [ Sil.Load {id= id 0; e= var pname "o"; typ= object_typ; loc}
        ; Sil.Call
            ( (id 1, StdTyp.int)
            , Exp.Const (Cfun hash_code)
            , [(Var (id 0), object_typ)]
            , loc
            , {CallFlags.default with cf_virtual= true} ) ]
      , ["return"]
      , ["handler"] )
    ; ( "handler"
      , Procdesc.Node.exn_handler_kind
      , [ Sil.Load {id= id 2; e= ret; typ= ret_type; loc}
        ; Sil.Store {e1= ret; typ= ret_type; e2= Exp.null; loc}
        ; call ~typ:ret_type ~ret_typ:ret_type 3 BuiltinDecl.__unwrap_exception [Var (id 2)]
        ; Sil.Store {e1= var pname "CatchVar1"; typ= ret_type; e2= Var (id 3); loc} ]
      , ["catch"]
      , ["sink"] )
    ; ( "catch"
      , stmt
      , [ Sil.Load {id= id 4; e= var pname "CatchVar1"; typ= throwable; loc}
        ; Sil.Store {e1= var pname "e"; typ= throwable; e2= Var (id 4); loc} ]
      , ["return"]
      , ["sink"] )
    ; ("return", stmt, [Sil.Store {e1= ret; typ= ret_type; e2= dflt; loc}], ["exit"], ["sink"]) ]


let program () =
  let cfg = Cfg.create () in
  add_catch cfg "count" StdTyp.int Exp.zero ;
  add_catch cfg "name" (java_ptr "java.lang.String") Exp.null ;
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


let%expect_test "handlers with different result types in one module read back" =
  let cfg = program () in
  let text =
    TextualOfSil.to_string ~lang:Java ~filename:"C.sil" (Tenv.create ()) cfg |> Option.value_exn
  in
  print_endline "-- written" ;
  String.split_lines text
  |> List.filter ~f:(fun line ->
      String.is_prefix line ~prefix:"define"
      || String.is_substring line ~substring:"__unwrap_exception" )
  |> List.iter ~f:(fun line -> print_endline (String.strip line)) ;
  print_endline "-- read back" ;
  ( match read_back text with
  | None ->
      ()
  | Some cfg' ->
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
              if List.equal String.equal lines lines' then
                F.printf "%a: same instructions and successors@\n" Procname.pp_unique_id pname
              else (
                F.printf "%a: differs@\n" Procname.pp_unique_id pname ;
                List.iter lines ~f:print_endline ;
                print_endline "  vs" ;
                List.iter lines' ~f:print_endline ) ) ) ;
  F.print_flush () ;
  [%expect
    {|
    -- written
    declare __unwrap_exception(void) : void
    define .static C.name_java::lang::Object(o: *java::lang::Object) : *java::lang::String {
    n3 = __unwrap_exception(n2 : *java::lang::String) @?
    define .static C.count_java::lang::Object(o: *java::lang::Object) : int {
    n3 = __unwrap_exception(n2 : int) @?
    -- read back
    C.count(java.lang.Object):int: same instructions and successors
    C.name(java.lang.Object):java.lang.String: same instructions and successors
    |}]

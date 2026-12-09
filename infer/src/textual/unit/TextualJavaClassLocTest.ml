(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

(* The Java frontend records where a class is declared in its source file ([JavaClassInfo.loc]),
   and the scope leakage checker names that location in a trace ("Scope declared via annotation on
   class C"). The location is written after the declaration of the class, [type C = {...} @[l:c]],
   by the module of the class's own file, and read back from that annotation. A class of another
   file, or a class without a location, is written and read back without one. *)

open! IStd
module F = Format

let java_name = Typ.Name.Java.from_string

let ptr name = Typ.mk_ptr (Typ.mk_struct (java_name name))

let c_file = SourceFile.create ~check_abs_path:false "C.java"

let d_file = SourceFile.create ~check_abs_path:false "D.java"

let at file line col = {(Location.none file) with line; col}

let java_class_info loc = Struct.ClassInfo.JavaClassInfo {kind= NormalClass; loc}

(* in C.java: [class C { D d; void m() { E e; this.d = null; } }], with
   [class D {}] in D.java and a class [E] whose location the frontend could not find *)
let program () =
  let tenv = Tenv.create () in
  let field = Struct.mk_field (Fieldname.make (java_name "C") "d") (ptr "D") in
  Tenv.mk_struct tenv ~fields:[field]
    ~class_info:(java_class_info (Some (at c_file 13 14)))
    (java_name "C")
  |> ignore ;
  Tenv.mk_struct tenv ~class_info:(java_class_info (Some (at d_file 5 1))) (java_name "D") |> ignore ;
  Tenv.mk_struct tenv ~class_info:(java_class_info None) (java_name "E") |> ignore ;
  let cfg = Cfg.create () in
  let m =
    Procname.make_java ~class_name:(java_name "C") ~return_type:(Some StdTyp.void) ~method_name:"m"
      ~parameters:[] ~kind:Non_Static
  in
  let loc = at c_file 20 5 in
  let attrs =
    { (ProcAttributes.default c_file m) with
      is_defined= true
    ; loc
    ; formals= [(Mangled.from_string "this", ptr "C", Annot.Item.empty)]
    ; locals=
        [ { name= Mangled.from_string "e"
          ; typ= ptr "E"
          ; modify_in_block= false
          ; is_constexpr= false
          ; is_declared_unused= false
          ; is_structured_binding= false
          ; has_cleanup_attribute= false
          ; tmp_id= None
          ; is_empty_pod_reference_only= false } ]
    ; ret_type= StdTyp.void }
  in
  let pdesc = Cfg.create_proc_desc cfg attrs in
  let node kind instrs = Procdesc.create_node pdesc loc kind instrs in
  let start = node Start_node [] in
  let this = Ident.create Ident.knormal 0 in
  let body =
    node (Stmt_node MethodBody)
      [ Sil.Load {id= this; e= Exp.Lvar (Pvar.mk (Mangled.from_string "this") m); typ= ptr "C"; loc}
      ; Sil.Store
          { e1=
              Exp.Lfield
                ( {exp= Exp.Var this; is_implicit= false}
                , Fieldname.make (java_name "C") "d"
                , Typ.mk_struct (java_name "C") )
          ; typ= ptr "D"
          ; e2= Exp.null
          ; loc } ]
  in
  let exit = node Exit_node [] in
  Procdesc.set_start_node pdesc start ;
  Procdesc.set_exit_node pdesc exit ;
  Procdesc.node_set_succs pdesc start ~normal:[body] ~exn:[] ;
  Procdesc.node_set_succs pdesc body ~normal:[exit] ~exn:[] ;
  (tenv, cfg)


let pp_class_info fmt (class_info : Struct.ClassInfo.t) =
  match class_info with
  | JavaClassInfo {loc= Some loc} ->
      F.fprintf fmt "%a line %d col %d" SourceFile.pp loc.file loc.line loc.col
  | JavaClassInfo {loc= None} ->
      F.pp_print_string fmt "a Java class without a location"
  | NoInfo ->
      F.pp_print_string fmt "no class information"
  | CppClassInfo _ | HackClassInfo _ ->
      F.pp_print_string fmt "another language's class information"


(* read [text] back and print the class information of [names] *)
let read_back ?(filename = "C.sil") text names =
  let textual_file = Textual.SourceFile.create filename in
  match TextualParser.parse_string textual_file text with
  | Error errs ->
      List.iter errs ~f:(fun err ->
          print_endline ("syntax error: " ^ TextualParser.error_to_string textual_file err) )
  | Ok module_ -> (
    match TextualParser.TextualFile.translate_keeping_procs textual_file module_ with
    | Error (_, errs) ->
        List.iter errs ~f:(fun err ->
            print_endline ("rejected: " ^ TextualParser.error_to_string textual_file err) )
    | Ok {sil= {tenv}} ->
        List.iter names ~f:(fun (typ_name : Typ.Name.t) ->
            match Tenv.lookup tenv typ_name with
            | None ->
                F.printf "%a: not in the tenv@\n" Typ.Name.pp typ_name
            | Some {class_info} ->
                F.printf "%a: %a@\n" Typ.Name.pp typ_name pp_class_info class_info ) ;
        F.print_flush () )


let%expect_test "a Java class's location is written after its declaration and read back" =
  let tenv, cfg = program () in
  let text = TextualOfSil.to_string ~lang:Java ~filename:"C.sil" tenv cfg |> Option.value_exn in
  print_endline "-- written" ;
  String.split_lines text
  |> List.filter ~f:(fun line ->
      String.is_prefix ~prefix:"type " line || String.is_prefix ~prefix:".source_file" line )
  |> List.iter ~f:print_endline ;
  print_endline "-- read back" ;
  read_back text (List.map ["C"; "D"; "E"] ~f:java_name) ;
  [%expect
    {|
    -- written
    .source_file = "C.java" @?
    type C = {d: *D} @[13:14]
    type D = {}
    type E = {}
    -- read back
    class C: C.java line 13 col 14
    class D: no class information
    class E: no class information
    |}]


(* The reader takes a Java class's location from its annotation only: a position in the .sil file
   is not a position in the Java file, and [@?] is no location. *)
let%expect_test "a Java class has a location only when one is written" =
  read_back
    {|
.source_language = "java"
.source_file = "C.java"

type C = {} @[13:14]

type D = {} @?

type E = {}

type F = {x: int;
          y: int} @7
|}
    (List.map ["C"; "D"; "E"; "F"] ~f:java_name) ;
  print_endline "-- without any annotation" ;
  read_back ~filename:"plain.sil" {|
.source_language = "java"

type C = {}
|} [java_name "C"] ;
  [%expect
    {|
    class C: C.java line 13 col 14
    class D: no class information
    class E: no class information
    class F: C.java line 7 col -1
    -- without any annotation
    class C: no class information
    |}]


(* the control: the class location is Java's; a C struct with an annotation gets no Java class
   information, only the C/C++ class information clang gives every struct it defines *)
let%expect_test "a C struct gets no Java class information" =
  read_back {|
.source_language = "c"
.source_file = "s.c"

type S = {x: int} @[3:8]
|}
    [Typ.Name.C.from_string "S"] ;
  [%expect {| struct S: another language's class information |}]


(* the written form parses and prints back; a struct without a written location gets none (not
   the position of its end in the .sil file), and without locations none is printed *)
let%expect_test "a struct's location prints back" =
  let text = {|.source_language = "java"

type C = {f: int} @[13:14]

type D = {}
|} in
  let textual_file = Textual.SourceFile.create "C.sil" in
  let print_types ~show_location module_ =
    F.asprintf "%a" (Textual.Module.pp ~show_location) module_
    |> String.split_lines
    |> List.filter ~f:(String.is_prefix ~prefix:"type ")
    |> List.iter ~f:print_endline
  in
  match TextualParser.parse_string textual_file text with
  | Error _ ->
      print_endline "syntax error"
  | Ok module_ ->
      (* the parser keeps the position of the closing brace in the .sil file, which the reader
         maps through the annotation on its line *)
      print_types ~show_location:true module_ ;
      print_endline "-- without locations" ;
      print_types ~show_location:false module_ ;
      [%expect
        {|
        type C = {f: int} @[3:17]
        type D = {}
        -- without locations
        type C = {f: int}
        type D = {}
        |}]

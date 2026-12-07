(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

(* A Java class read back from Textual lists its defined methods only, since a call site may declare
   its callee by the class of the receiver. The analyses look the methods a method overrides up in
   its supertypes: the annotation of an abstract method, an Android lifecycle callback of a class
   on the classpath. Those are declared as members of their class ([.member]) and come back among
   its methods. A class the module declares lists its own method of a member's signature too, or a
   call on that class would resolve to the supertype's member. *)

open! IStd
module F = Format

let sourcefile = SourceFile.create ~check_abs_path:false "App.java"

let loc = Location.none sourcefile

let java_name = Typ.Name.Java.from_string

let ptr name = Typ.mk_ptr (Typ.mk_struct (java_name name))

let object_name = "java.lang.Object"

let string_name = "java.lang.String"

let method_ ?(parameters = []) ~ret cls name =
  Procname.make_java ~class_name:(java_name cls) ~return_type:(Some ret) ~method_name:name
    ~parameters ~kind:Procname.Java.Non_Static


let add_proc ?(defined = true) ?(ret_annots = []) ?(params = []) cfg pname ~ret_type ~this instrs =
  let attrs =
    { (ProcAttributes.default sourcefile pname) with
      is_defined= defined
    ; loc
    ; formals=
        List.map
          (("this", ptr this) :: params)
          ~f:(fun (name, typ) -> (Mangled.from_string name, typ, Annot.Item.empty))
    ; ret_annots
    ; ret_type }
  in
  let pdesc = Cfg.create_proc_desc cfg attrs in
  if defined then (
    let node kind instrs = Procdesc.create_node pdesc loc kind instrs in
    let start = node Start_node [] in
    let body = node (Stmt_node MethodBody) instrs in
    let exit = node Exit_node [] in
    Procdesc.set_start_node pdesc start ;
    Procdesc.set_exit_node pdesc exit ;
    Procdesc.node_set_succs pdesc start ~normal:[body] ~exn:[] ;
    Procdesc.node_set_succs pdesc body ~normal:[exit] ~exn:[] )


let source = method_ ~ret:StdTyp.void "Base" "source"

let derived_source = method_ ~ret:StdTyp.void "Derived" "source"

let on_create = method_ ~ret:StdTyp.void "Lib" "onCreate"

let app_on_create = method_ ~ret:StdTyp.void "App" "onCreate"

let object_to_string = method_ ~ret:(ptr string_name) object_name "toString"

let sb_to_string = method_ ~ret:(ptr string_name) "Sb" "toString"

let json_to_string = method_ ~ret:(ptr string_name) "Json" "toString"

(* abstract class Base { @UserDefinedSource abstract void source(); }
   class Derived extends Base { void source() {} }
   class App extends Lib { void onCreate() {} }       // Lib, on the classpath, has onCreate()
   class Json { String toString() {...} String use(Sb sb) { return sb.toString(); } }
   // Sb, on the classpath, overrides Object.toString() *)
let program () =
  let tenv = Tenv.create () in
  let mk ?(methods = []) name supers =
    Tenv.mk_struct tenv
      ~methods:(List.map methods ~f:Struct.mk_tenv_method)
      ~supers:(List.map supers ~f:java_name) (java_name name)
    |> ignore
  in
  mk object_name [] ~methods:[object_to_string] ;
  mk "Base" [object_name] ~methods:[source] ;
  mk "Derived" ["Base"] ~methods:[derived_source] ;
  mk "Lib" [object_name] ~methods:[on_create] ;
  mk "App" ["Lib"] ~methods:[app_on_create] ;
  mk "Sb" [object_name] ~methods:[sb_to_string] ;
  mk "Json" [object_name] ~methods:[json_to_string] ;
  let cfg = Cfg.create () in
  add_proc cfg source ~defined:false
    ~ret_annots:[{Annot.class_name= "UserDefinedSource"; parameters= []}]
    ~ret_type:StdTyp.void ~this:"Base" [] ;
  add_proc cfg derived_source ~ret_type:StdTyp.void ~this:"Derived" [] ;
  add_proc cfg app_on_create ~ret_type:StdTyp.void ~this:"App" [] ;
  add_proc cfg json_to_string ~ret_type:(ptr string_name) ~this:"Json" [] ;
  let sb = Ident.create Ident.knormal 0 in
  add_proc cfg
    (method_ ~ret:(ptr string_name) ~parameters:[ptr "Sb"] "Json" "use")
    ~ret_type:(ptr string_name) ~this:"Json"
    ~params:[("sb", ptr "Sb")]
    [ Sil.Load
        {id= sb; e= Exp.Lvar (Pvar.mk (Mangled.from_string "sb") json_to_string); typ= ptr "Sb"; loc}
    ; Sil.Call
        ( (Ident.create Ident.knormal 1, ptr string_name)
        , Exp.Const (Cfun sb_to_string)
        , [(Exp.Var sb, ptr "Sb")]
        , loc
        , {CallFlags.default with cf_virtual= true} ) ] ;
  (tenv, cfg)


let%expect_test "the supertype methods a module's methods override come back as members" =
  let tenv, cfg = program () in
  let text = TextualOfSil.to_string ~lang:Java ~filename:"App.sil" tenv cfg |> Option.value_exn in
  print_endline "-- written" ;
  String.split_lines text
  |> List.filter ~f:(fun line -> String.is_substring line ~substring:".member")
  |> List.iter ~f:print_endline ;
  print_endline "-- read back" ;
  let textual_file = Textual.SourceFile.create "App.sil" in
  ( match TextualParser.parse_string textual_file text with
  | Error _ ->
      print_endline "syntax error"
  | Ok module_ -> (
    match TextualParser.TextualFile.translate_keeping_procs textual_file module_ with
    | Error (_, errs) ->
        List.iter errs ~f:(fun err ->
            print_endline ("rejected: " ^ TextualParser.error_to_string textual_file err) )
    | Ok {sil= {tenv; cfg}; attributes_only} ->
        List.iter ["Base"; "Lib"; object_name; "Sb"] ~f:(fun name ->
            match Tenv.lookup tenv (java_name name) with
            | None ->
                F.printf "%s: not in the tenv@\n" name
            | Some {methods} ->
                F.printf "%s: methods [%a]@\n" name (Pp.seq ~sep:"; " Procname.pp)
                  (List.map methods ~f:Struct.name_of_tenv_method) ) ;
        List.iter [cfg; attributes_only] ~f:(fun cfg ->
            Option.iter (Procname.Hash.find_opt cfg source) ~f:(fun pdesc ->
                F.printf "Base.source annotations: %a@\n" Annot.Item.pp
                  (Procdesc.get_attributes pdesc).ret_annots ) ) ) ) ;
  F.print_flush () ;
  [%expect
    {|
    -- written
    declare .member Base.source(*Base) : .annot = "UserDefinedSource" void
    declare .member Lib.onCreate(*Lib) : void
    declare .member Sb.toString(*Sb) : *java::lang::String
    declare .member java::lang::Object.toString(*java::lang::Object) : *java::lang::String
    -- read back
    Base: methods [void Base.source()]
    Lib: methods [void Lib.onCreate()]
    java.lang.Object: methods [String Object.toString()]
    Sb: methods [String Sb.toString()]
    Base.source annotations: <_UserDefinedSource>
    |}]

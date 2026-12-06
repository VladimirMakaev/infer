(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

(* A Java class that a module names only by type (the type of a formal, of the result, of a local, of
   a loaded value, of a callee's parameter or of a field of a class it declares) was not declared in its Textual: read back, it had no supertypes and no
   annotations, so [final], which Pulse reads, and [@ThreadConfined] were lost. Each of them is
   declared, with its supertypes; a class the module does not name is still not declared. *)

open! IStd
module F = Format

let sourcefile = SourceFile.create ~check_abs_path:false "C.java"

let loc = Location.none sourcefile

let java_name = Typ.Name.Java.from_string

let ptr name = Typ.mk_ptr (Typ.mk_struct (java_name name))

let object_name = "java.lang.Object"

let thread_confined =
  { Annot.class_name= "com.facebook.infer.annotation.ThreadConfined"
  ; parameters= [{name= Some "value"; value= Str "ANY"}] }


(* final class Message implements Parcelable {}  @ThreadConfined interface Handle {}
   final class Result {}  final class Element {}  final class Owner {}  final class Token {}
   final class Unused {}  class D { static void take(Token t) {} }
   class C { int count; Owner owner;
     Result handle(Message m) { Handle h; Element[] a; this.count = 1; D.take(null); } } *)
let program () =
  let tenv = Tenv.create () in
  let mk ?(annots = [Annot.final]) name supers =
    Tenv.mk_struct tenv ~annots ~supers:(List.map supers ~f:java_name) (java_name name) |> ignore
  in
  mk object_name [] ~annots:[] ;
  mk "android.os.Parcelable" [] ~annots:[] ;
  mk "android.os.Message" [object_name; "android.os.Parcelable"] ;
  mk "Handle" [] ~annots:[thread_confined] ;
  mk "Result" [object_name] ;
  mk "Element" [object_name] ;
  mk "Owner" [object_name] ;
  mk "Token" [object_name] ;
  mk "Unused" [object_name] ;
  mk "D" [object_name] ~annots:[] ;
  let field name typ = Struct.mk_field (Fieldname.make (java_name "C") name) typ in
  Tenv.mk_struct tenv
    ~supers:[java_name object_name]
    ~fields:[field "count" StdTyp.int; field "owner" (ptr "Owner")]
    (java_name "C")
  |> ignore ;
  let cfg = Cfg.create () in
  let handle =
    Procname.make_java ~class_name:(java_name "C")
      ~return_type:(Some (ptr "Result"))
      ~method_name:"handle"
      ~parameters:[ptr "android.os.Message"]
      ~kind:Non_Static
  in
  let take =
    Procname.make_java ~class_name:(java_name "D") ~return_type:(Some StdTyp.void)
      ~method_name:"take"
      ~parameters:[ptr "Token"]
      ~kind:Static
  in
  let array = Typ.mk_ptr (Typ.mk_array (ptr "Element")) in
  let attrs =
    { (ProcAttributes.default sourcefile handle) with
      is_defined= true
    ; loc
    ; formals=
        [ (Mangled.from_string "this", ptr "C", Annot.Item.empty)
        ; (Mangled.from_string "m", ptr "android.os.Message", Annot.Item.empty) ]
    ; locals=
        [ { name= Mangled.from_string "h"
          ; typ= ptr "Handle"
          ; modify_in_block= false
          ; is_constexpr= false
          ; is_declared_unused= false
          ; is_structured_binding= false
          ; has_cleanup_attribute= false
          ; tmp_id= None
          ; is_empty_pod_reference_only= false } ]
    ; ret_type= ptr "Result" }
  in
  let pdesc = Cfg.create_proc_desc cfg attrs in
  let node kind instrs = Procdesc.create_node pdesc loc kind instrs in
  let start = node Start_node [] in
  (* [a] is a global array of [Element], named only by the type of its load; the store declares
     [C] with its fields *)
  let this = Ident.create Ident.knormal 1 in
  let body =
    node (Stmt_node MethodBody)
      [ Sil.Load
          { id= Ident.create Ident.knormal 0
          ; e= Exp.Lvar (Pvar.mk_global (Mangled.from_string "a"))
          ; typ= array
          ; loc }
      ; Sil.Load
          {id= this; e= Exp.Lvar (Pvar.mk (Mangled.from_string "this") handle); typ= ptr "C"; loc}
      ; Sil.Store
          { e1=
              Exp.Lfield
                ( {exp= Exp.Var this; is_implicit= false}
                , Fieldname.make (java_name "C") "count"
                , Typ.mk_struct (java_name "C") )
          ; typ= StdTyp.int
          ; e2= Exp.one
          ; loc }
      ; Sil.Call
          ( (Ident.create Ident.knormal 2, StdTyp.void)
          , Exp.Const (Cfun take)
          , [(Exp.null, ptr object_name)]
          , loc
          , CallFlags.default ) ]
  in
  let exit = node Exit_node [] in
  Procdesc.set_start_node pdesc start ;
  Procdesc.set_exit_node pdesc exit ;
  Procdesc.node_set_succs pdesc start ~normal:[body] ~exn:[] ;
  Procdesc.node_set_succs pdesc body ~normal:[exit] ~exn:[] ;
  (tenv, cfg)


let print_classes tenv =
  List.iter ["android.os.Message"; "Handle"; "Result"; "Element"; "Token"; "Owner"; "Unused"]
    ~f:(fun name ->
      match Tenv.lookup tenv (java_name name) with
      | None ->
          F.printf "%s: not in the tenv@\n" name
      | Some {supers; annots} ->
          F.printf "%s: supers [%a], annots %a@\n" name (Pp.seq ~sep:"; " Typ.Name.pp) supers
            Annot.Item.pp annots ) ;
  F.print_flush ()


let%expect_test "a Java class named only by type comes back with its annotations and supertypes" =
  let tenv, cfg = program () in
  let text = TextualOfSil.to_string ~lang:Java ~filename:"C.sil" tenv cfg |> Option.value_exn in
  print_endline "-- written" ;
  String.split_lines text
  |> List.filter ~f:(String.is_prefix ~prefix:"type ")
  |> List.iter ~f:print_endline ;
  print_endline "-- read back" ;
  let textual_file = Textual.SourceFile.create "C.sil" in
  ( match TextualParser.parse_string textual_file text with
  | Error _ ->
      print_endline "syntax error"
  | Ok module_ -> (
    match TextualParser.TextualFile.translate_keeping_procs textual_file module_ with
    | Error (_, errs) ->
        List.iter errs ~f:(fun err ->
            print_endline ("rejected: " ^ TextualParser.error_to_string textual_file err) )
    | Ok {sil= {tenv}} ->
        print_classes tenv ) ) ;
  [%expect
    {|
    -- written
    type C extends java::lang::Object = {count: int; owner: *Owner}
    type D extends java::lang::Object = {}
    type Element extends java::lang::Object = .annot = "final" {}
    type Handle = .annot = "com.facebook.infer.annotation.ThreadConfined"(value = "ANY") {
    type Owner extends java::lang::Object = .annot = "final" {}
    type Result extends java::lang::Object = .annot = "final" {}
    type Token extends java::lang::Object = .annot = "final" {}
    type android::os::Message extends java::lang::Object, android::os::Parcelable = .annot = "final" {
    type android::os::Parcelable = {}
    type java::lang::Object = {}
    -- read back
    android.os.Message: supers [class java.lang.Object; class android.os.Parcelable], annots <_final>
    Handle: supers [], annots <_com.facebook.infer.annotation.ThreadConfined(value="ANY")>
    Result: supers [class java.lang.Object], annots <_final>
    Element: supers [class java.lang.Object], annots <_final>
    Token: supers [class java.lang.Object], annots <_final>
    Owner: supers [class java.lang.Object], annots <_final>
    Unused: not in the tenv
    |}]

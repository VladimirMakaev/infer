(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

(* The Textual conversion of a Java file declared a class only where one of its fields is accessed.
   The classes a method only names (allocated, tested with instanceof, called) came back with no
   supertypes and no methods, so an instanceof through a superclass, the dispatch to an overriding
   method, and the models of the collection classes went wrong after the round trip. *)

open! IStd
module F = Format

let sourcefile = SourceFile.create ~check_abs_path:false "C.java"

let loc = Location.none sourcefile

let java_name = Typ.Name.Java.from_string

let ptr name = Typ.mk_ptr (Typ.mk_struct (java_name name))

let object_name = "java.lang.Object"

let method_ ?(kind = Procname.Java.Non_Static) ?(parameters = []) ~ret cls name =
  Procname.make_java ~class_name:(java_name cls) ~return_type:(Some ret) ~method_name:name
    ~parameters ~kind


let add_proc cfg pname ~ret_type ~formals instrs =
  let attrs =
    { (ProcAttributes.default sourcefile pname) with
      is_defined= true
    ; loc
    ; formals=
        List.map formals ~f:(fun (name, typ) -> (Mangled.from_string name, typ, Annot.Item.empty))
    ; ret_type }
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


let sizeof ?(subtype = Subtype.exact) name =
  Exp.Sizeof
    { typ= Typ.mk_struct (java_name name)
    ; nbytes= None
    ; dynamic_length= None
    ; subtype
    ; nullable= false }


let call ?(flags = CallFlags.default) ret_id ret callee args =
  Sil.Call ((Ident.create Ident.knormal ret_id, ret), Exp.Const (Cfun callee), args, loc, flags)


(* class Person {}  class Faculty extends Person {}  class Professor extends Faculty {}
   class Super { Object get() { return null; } }  class Sub extends Super { Object get() {...} }
   class C {
     boolean test() { Person p = new Professor(); return p instanceof Faculty; }
     Object dispatch() { Super s = new Sub(); return s.get(); }
     boolean empty(List l) { return l.isEmpty(); } }
   [Faculty] also has a field that hides one of [Person]'s, as the Java frontend lists them. *)
let program () =
  let tenv = Tenv.create () in
  let mk ?(fields = []) ?(methods = []) name supers =
    Tenv.mk_struct tenv ~fields ~methods ~supers:(List.map supers ~f:java_name) (java_name name)
    |> ignore
  in
  let field cls name = Struct.mk_field (Fieldname.make (java_name cls) name) StdTyp.int in
  mk object_name [] ;
  mk "Person" [object_name] ~fields:[field "Person" "id"] ;
  mk "Faculty" ["Person"] ~fields:[field "Faculty" "id"; field "Person" "id"] ;
  mk "Professor" ["Faculty"] ;
  mk "java.util.Collection" [] ;
  mk "java.util.List" ["java.util.Collection"] ;
  let super_get = method_ ~ret:(ptr object_name) "Super" "get" in
  let sub_get = method_ ~ret:(ptr object_name) "Sub" "get" in
  mk "Super" [object_name] ~methods:[Struct.mk_tenv_method super_get] ;
  mk "Sub" ["Super"] ~methods:[Struct.mk_tenv_method sub_get] ;
  mk "C" [object_name] ;
  let cfg = Cfg.create () in
  add_proc cfg super_get ~ret_type:(ptr object_name) ~formals:[("this", ptr "Super")] [] ;
  add_proc cfg sub_get ~ret_type:(ptr object_name) ~formals:[("this", ptr "Sub")] [] ;
  let this = ("this", ptr "C") in
  add_proc cfg
    (method_ ~ret:StdTyp.boolean "C" "test")
    ~ret_type:StdTyp.boolean ~formals:[this]
    [ call 0 (ptr "Professor") BuiltinDecl.__new [(sizeof "Professor", ptr "Professor")]
    ; call 1 StdTyp.boolean BuiltinDecl.__instanceof
        [ (Exp.Var (Ident.create Ident.knormal 0), ptr "Person")
        ; (sizeof ~subtype:Subtype.subtypes_instof "Faculty", StdTyp.void) ] ] ;
  add_proc cfg
    (method_ ~ret:(ptr object_name) "C" "dispatch")
    ~ret_type:(ptr object_name) ~formals:[this]
    [ call 0 (ptr "Sub") BuiltinDecl.__new [(sizeof "Sub", ptr "Sub")]
    ; call 1 (ptr object_name) super_get
        ~flags:{CallFlags.default with cf_virtual= true}
        [(Exp.Var (Ident.create Ident.knormal 0), ptr "Super")] ] ;
  let is_empty = method_ ~ret:StdTyp.boolean "java.util.List" "isEmpty" in
  add_proc cfg
    (method_ ~ret:StdTyp.boolean "C" "empty" ~parameters:[ptr "java.util.List"])
    ~ret_type:StdTyp.boolean
    ~formals:[this; ("l", ptr "java.util.List")]
    [ Sil.Load
        { id= Ident.create Ident.knormal 0
        ; e= Exp.Lvar (Pvar.mk (Mangled.from_string "l") is_empty)
        ; typ= ptr "java.util.List"
        ; loc }
    ; call 1 StdTyp.boolean is_empty
        ~flags:{CallFlags.default with cf_virtual= true}
        [(Exp.Var (Ident.create Ident.knormal 0), ptr "java.util.List")] ] ;
  (tenv, cfg)


(* what PatternMatch.is_subtype and PatternMatch.Java.implements_collection read from the tenv *)
let rec is_subtype tenv name super =
  Typ.Name.equal name super
  ||
  match Tenv.lookup tenv name with
  | Some {supers} ->
      List.exists supers ~f:(fun s -> is_subtype tenv s super)
  | None ->
      false


let print_classes tenv =
  List.iter
    [ "Person"
    ; "Faculty"
    ; "Professor"
    ; "Super"
    ; "Sub"
    ; "java.util.List"
    ; "java.util.Collection"
    ; object_name ] ~f:(fun name ->
      match Tenv.lookup tenv (java_name name) with
      | None ->
          F.printf "%s: not in the tenv@\n" name
      | Some {supers; methods; fields} ->
          F.printf "%s: supers [%a], methods [%a], %d fields@\n" name (Pp.seq ~sep:"; " Typ.Name.pp)
            supers (Pp.seq ~sep:"; " Procname.pp)
            (List.map methods ~f:(fun (m : Struct.tenv_method) -> m.name))
            (List.length fields) ) ;
  F.printf "Professor is a Faculty: %b; List implements Collection: %b@\n"
    (is_subtype tenv (java_name "Professor") (java_name "Faculty"))
    (is_subtype tenv (java_name "java.util.List") (java_name "java.util.Collection")) ;
  F.print_flush ()


let%expect_test "every class a Java module names comes back with its supertypes" =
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
    type C extends java::lang::Object = {}
    type Faculty extends Person = {}
    type Person extends java::lang::Object = {}
    type Professor extends Faculty = {}
    type Sub extends Super = {}
    type Super extends java::lang::Object = {}
    type java::lang::Object = {}
    type java::util::Collection = {}
    type java::util::List extends java::util::Collection = {}
    -- read back
    Person: supers [class java.lang.Object], methods [], 0 fields
    Faculty: supers [class Person], methods [], 0 fields
    Professor: supers [class Faculty], methods [], 0 fields
    Super: supers [class java.lang.Object], methods [Object Super.get()], 0 fields
    Sub: supers [class Super], methods [Object Sub.get()], 0 fields
    java.util.List: supers [class java.util.Collection], methods [], 0 fields
    java.util.Collection: supers [], methods [], 0 fields
    java.lang.Object: supers [], methods [], 0 fields
    Professor is a Faculty: true; List implements Collection: true
    |}]

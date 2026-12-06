(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

(* A SIL annotation can have parameters, positional or named, whose values are strings, booleans,
   enum constants, classes, arrays and annotations. clang's thread-safety attributes are such
   annotations ([GuardedBy("mu")] on a field, [AcquireCapability("mu")] and
   [TryAcquireCapability("mu", fails_on_true = true)] on a function), and so are Java annotations
   with arguments ([@ThreadSafe(enableChecks = false)], [@SuppressLint({"A", "B"})]). They are
   written [.annot = "Name"(params)] and read back with their parameters; an annotation without
   parameters is still written [.annot = "Name"]. *)

open! IStd
module F = Format

let printf fmt = F.kasprintf print_string fmt

let annot ?(parameters = []) class_name = {Annot.class_name; parameters}

let positional value = {Annot.name= None; value}

let named name value = {Annot.name= Some name; value}

let pp_annots fmt annots = F.fprintf fmt "[%a]" (Pp.seq ~sep:"; " Annot.pp) annots

let capture textual_file text =
  let open IResult.Let_syntax in
  let* module_ = TextualParser.parse_string textual_file text in
  let* module_ = TextualParser.TextualFile.verify textual_file module_ |> Result.map_error ~f:snd in
  TextualParser.TextualFile.textual_to_sil textual_file module_
  |> Result.map ~f:(fun (({cfg; tenv} : TextualParser.TextualFile.sil), _) -> (tenv, cfg))
  |> Result.map_error ~f:snd


let add_proc cfg sourcefile attrs instrs =
  let pdesc = Cfg.create_proc_desc cfg attrs in
  let loc = Location.none sourcefile in
  let node kind instrs = Procdesc.create_node pdesc loc kind instrs in
  let start = node Start_node [] in
  let body = node (Stmt_node MethodBody) instrs in
  let exit = node Exit_node [] in
  Procdesc.set_start_node pdesc start ;
  Procdesc.set_exit_node pdesc exit ;
  Procdesc.node_set_succs pdesc start ~normal:[body] ~exn:[] ;
  Procdesc.node_set_succs pdesc body ~normal:[exit] ~exn:[]


(* the lines of the text that carry an annotation with parameters *)
let print_annotated_lines text =
  String.split_lines text
  |> List.filter ~f:(fun line -> String.is_substring line ~substring:"\"(")
  |> List.iter ~f:(fun line -> print_endline (String.strip line))


(* each annotation the analyses read, before and after the round trip *)
let compare_annotations ~before ~after =
  List.iter2_exn before after ~f:(fun (name, before) (_, after) ->
      printf "%s: %a%s@\n" name pp_annots after
        (if Annot.Item.equal before after then "" else F.asprintf " (captured %a)" pp_annots before) )


(* a Java class [C] annotated with one parameter of each kind of value, a field with
   [@GuardedBy("this")], and a method whose result and formal are annotated *)
module Java = struct
  let sourcefile = SourceFile.create ~check_abs_path:false "C.java"

  let loc = Location.none sourcefile

  let class_c = Typ.Name.Java.from_string "C"

  let this_typ = Typ.mk_ptr (Typ.mk_struct class_c)

  let field name = Fieldname.make class_c name

  let java_struct name = Typ.mk_struct (Typ.Name.Java.from_string name)

  (* [@Kinds("a \"quoted\" string", on = true, off = false, target = ElementType.METHOD,
     cls = String.class, prim = int.class, list = {"a", "b"}, none = {},
     inner = @Inner(x = "y"))] *)
  let kinds =
    annot "Kinds"
      ~parameters:
        [ positional (Str "a \"quoted\" string")
        ; named "on" (Bool true)
        ; named "off" (Bool false)
        ; named "target"
            (Enum {class_typ= java_struct "java.lang.annotation.ElementType"; value= "METHOD"})
        ; named "cls" (Class (java_struct "java.lang.String"))
        ; named "prim" (Class StdTyp.int)
        ; named "list" (Array [Str "a"; Str "b"])
        ; named "none" (Array [])
        ; named "inner" (Annot (annot "Inner" ~parameters:[named "x" (Str "y")])) ]


  let thread_safe = annot "com.facebook.infer.annotation.ThreadSafe"

  let guarded_by =
    annot "javax.annotation.concurrent.GuardedBy" ~parameters:[positional (Str "this")]


  let suppress_lint =
    annot "android.annotation.SuppressLint"
      ~parameters:[positional (Array [Str "STARVATION"; Str "THREAD_SAFETY_VIOLATION"])]


  let nullable_named = annot "Named" ~parameters:[named "value" (Str "o")]

  let update =
    Procname.make_java ~class_name:class_c ~return_type:(Some StdTyp.void) ~method_name:"update"
      ~parameters:[StdTyp.int] ~kind:Non_Static


  let sil_program () =
    let tenv = Tenv.create () in
    Tenv.mk_struct tenv
      ~fields:[Struct.mk_field ~annot:[guarded_by] (field "count") StdTyp.int]
      ~annots:[thread_safe; kinds] class_c
    |> ignore ;
    let cfg = Cfg.create () in
    let attrs =
      { (ProcAttributes.default sourcefile update) with
        is_defined= true
      ; loc
      ; formals=
          [ (Mangled.from_string "this", this_typ, Annot.Item.empty)
          ; (Mangled.from_string "o", StdTyp.int, [nullable_named]) ]
      ; ret_annots= [suppress_lint]
      ; ret_type= StdTyp.void }
    in
    (* [this.count = 1], so that the class is declared with its fields *)
    let this = Ident.create Ident.knormal 1 in
    add_proc cfg sourcefile attrs
      [ Sil.Load
          {id= this; e= Exp.Lvar (Pvar.mk (Mangled.from_string "this") update); typ= this_typ; loc}
      ; Sil.Store
          { e1=
              Exp.Lfield
                ({exp= Exp.Var this; is_implicit= false}, field "count", Typ.mk_struct class_c)
          ; typ= StdTyp.int
          ; e2= Exp.one
          ; loc } ] ;
    (tenv, cfg)


  let annotations (tenv, cfg) =
    ( match Tenv.lookup tenv class_c with
      | Some {annots; fields} ->
          ("class C", annots)
          :: List.map fields ~f:(fun ({name; annot} : Struct.field) ->
              ("field " ^ Fieldname.get_field_name name, annot) )
      | None ->
          [("class C", [])] )
    @
    match Procname.Hash.find_opt cfg update with
    | Some pdesc ->
        let attrs = Procdesc.get_attributes pdesc in
        ("result of update", attrs.ret_annots)
        :: List.map attrs.formals ~f:(fun (name, _, annots) ->
            (F.asprintf "formal %a" Mangled.pp name, annots) )
    | None ->
        [("update: no procedure", [])]
end

let%expect_test "Java annotations with parameters of every kind are written and read back" =
  let ((tenv, cfg) as sil) = Java.sil_program () in
  let text = TextualOfSil.to_string ~lang:Java ~filename:"C.sil" tenv cfg |> Option.value_exn in
  ignore ([%expect.output] : string) ;
  print_annotated_lines text ;
  let textual_file = Textual.SourceFile.create "C.sil" in
  ( match capture textual_file text with
  | Error errs ->
      List.iter errs ~f:(fun err -> printf "%a@\n" (TextualParser.pp_error textual_file) err)
  | Ok back ->
      compare_annotations ~before:(Java.annotations sil) ~after:(Java.annotations back) ) ;
  [%expect
    {|
    type C = .annot = "Kinds"("a \"quoted\" string", on = true, off = false, target = java::lang::annotation::ElementType.METHOD, cls = <java::lang::String>, prim = <int>, list = {"a", "b"}, none = {}, inner = "Inner"(x = "y")) .annot = "com.facebook.infer.annotation.ThreadSafe" {
    count: .annot = "javax.annotation.concurrent.GuardedBy"("this") int}
    define C.update_I(this: *C, o: .annot = "Named"(value = "o") int) : .annot = "android.annotation.SuppressLint"({"STARVATION", "THREAD_SAFETY_VIOLATION"}) void {
    class C: [_Kinds("a "quoted" string", on="true", off="false", target=".METHOD", cls="", prim="", list="a, b", none="", inner="_Inner(x="y")"); _com.facebook.infer.annotation.ThreadSafe]
    field count: [_javax.annotation.concurrent.GuardedBy("this")]
    result of update: [_android.annotation.SuppressLint("STARVATION, THREAD_SAFETY_VIOLATION")]
    formal this: []
    formal o: [_Named(value="o")]
    |}]


(* clang's thread-safety attributes:
   struct Registry { int count __attribute__((guarded_by(mu))); };
   void lock(void) __attribute__((acquire_capability(mu)));
   int try_lock(void) __attribute__((try_acquire_capability(1, mu)));
   void get(void) __attribute__((requires_capability(mu, other))) { lock(); try_lock(); } *)
module Clang = struct
  let sourcefile = SourceFile.create ~check_abs_path:false "registry.c"

  let loc = Location.none sourcefile

  let registry = Typ.CStruct (QualifiedCppName.of_list ["Registry"])

  let capability class_name names =
    annot class_name ~parameters:(List.map names ~f:(fun name -> positional (Str name)))


  let guarded_by = capability "GuardedBy" ["mu"]

  let acquire = capability "AcquireCapability" ["mu"]

  let try_acquire =
    annot "TryAcquireCapability"
      ~parameters:[positional (Str "mu"); named "fails_on_true" (Bool true)]


  let requires = capability "RequiresCapability" ["mu"; "other"]

  let lock = Procname.from_string_c_fun "lock"

  let try_lock = Procname.from_string_c_fun "try_lock"

  let get = Procname.from_string_c_fun "get"

  let sil_program () =
    let tenv = Tenv.create () in
    Tenv.mk_struct tenv
      ~fields:[Struct.mk_field ~annot:[guarded_by] (Fieldname.make registry "count") StdTyp.int]
      registry
    |> ignore ;
    let cfg = Cfg.create () in
    let declared pname ret_type ret_annots =
      Cfg.create_proc_desc cfg {(ProcAttributes.default sourcefile pname) with ret_type; ret_annots}
      |> ignore
    in
    declared lock StdTyp.void [acquire] ;
    declared try_lock StdTyp.int [try_acquire] ;
    let call pname ret =
      Sil.Call
        ((Ident.create_fresh Ident.knormal, ret), Exp.Const (Cfun pname), [], loc, CallFlags.default)
    in
    (* the access to the field declares the struct with its fields *)
    let r = Pvar.mk (Mangled.from_string "r") get in
    add_proc cfg sourcefile
      { (ProcAttributes.default sourcefile get) with
        is_defined= true
      ; loc
      ; locals=
          [ { name= Mangled.from_string "r"
            ; typ= Typ.mk_struct registry
            ; modify_in_block= false
            ; is_constexpr= false
            ; is_declared_unused= false
            ; is_empty_pod_reference_only= false
            ; is_structured_binding= false
            ; has_cleanup_attribute= false
            ; tmp_id= None } ]
      ; ret_annots= [requires]
      ; ret_type= StdTyp.void }
      [ call lock StdTyp.void
      ; call try_lock StdTyp.int
      ; Sil.Store
          { e1=
              Exp.Lfield
                ( {exp= Exp.Lvar r; is_implicit= false}
                , Fieldname.make registry "count"
                , Typ.mk_struct registry )
          ; typ= StdTyp.int
          ; e2= Exp.one
          ; loc } ] ;
    (tenv, cfg)


  let annotations (tenv, cfg) =
    ( match Tenv.lookup tenv registry with
      | Some {fields} ->
          List.map fields ~f:(fun ({name; annot} : Struct.field) ->
              ("field " ^ Fieldname.get_field_name name, annot) )
      | None ->
          [("struct Registry: not read back", [])] )
    @ List.map [lock; try_lock; get] ~f:(fun pname ->
        match Procname.Hash.find_opt cfg pname with
        | Some pdesc ->
            (F.asprintf "result of %a" Procname.pp pname, (Procdesc.get_attributes pdesc).ret_annots)
        | None ->
            (F.asprintf "%a: no procedure" Procname.pp pname, []) )
end

let%expect_test "clang's thread-safety attributes are written with their capabilities and read back"
    =
  let ((tenv, cfg) as sil) = Clang.sil_program () in
  let text = TextualOfSil.to_string ~lang:C ~filename:"registry.sil" tenv cfg |> Option.value_exn in
  ignore ([%expect.output] : string) ;
  print_annotated_lines text ;
  let textual_file = Textual.SourceFile.create "registry.sil" in
  ( match capture textual_file text with
  | Error errs ->
      List.iter errs ~f:(fun err -> printf "%a@\n" (TextualParser.pp_error textual_file) err)
  | Ok back ->
      compare_annotations ~before:(Clang.annotations sil) ~after:(Clang.annotations back) ) ;
  [%expect
    {|
    declare lock() : .annot = "AcquireCapability"("mu") void
    declare try_lock() : .annot = "TryAcquireCapability"("mu", fails_on_true = true) int
    type Registry = {count: .annot = "GuardedBy"("mu") int}
    define get() : .annot = "RequiresCapability"("mu", "other") void {
    field count: [_GuardedBy("mu")]
    result of lock: [_AcquireCapability("mu")]
    result of try_lock: [_TryAcquireCapability("mu", fails_on_true="true")]
    result of get: [_RequiresCapability("mu", "other")]
    |}]


(* the parser reads every kind of value, a nested annotation inside an array, an annotation
   without parameters and empty parameters; and an attribute value followed by a type that starts
   with a parenthesis is still read as that type: only ["Name"(], with no blank, opens the
   parameters *)
let%expect_test "annotation parameters parse and print back the same" =
  let textual_file = Textual.SourceFile.create "params.sil" in
  let parse text =
    match TextualParser.parse_string textual_file text with
    | Ok module_ ->
        Some module_
    | Error errs ->
        List.iter errs ~f:(fun err -> printf "%a@\n" (TextualParser.pp_error textual_file) err) ;
        None
  in
  let print module_ = F.asprintf "%a" (Textual.Module.pp ~show_location:false) module_ in
  let text =
    {|
.source_language = "java"

type A = .annot = "Plain" .annot = "Empty"() .annot = "All"("s \"q\"", true, b = false, e = p::E.V, c = <p::K>, i = <int>, arr = {"x", "y"}, none = {}, n = "In"(k = {"I"(z = "w")})) {
  f: .annot = "Nullable" (*int)[2];
  g: .annot = "GuardedBy"("this") int
}
|}
  in
  Option.iter (parse text) ~f:(fun module_ ->
      let printed = print module_ in
      print_endline printed ;
      match parse printed with
      | Some reparsed ->
          printf "-- prints the same after parsing back: %b@\n"
            (String.equal printed (print reparsed))
      | None ->
          print_endline "-- does NOT parse back" ) ;
  [%expect
    {|
    .source_language = "java"

    type A = .annot = "Plain" .annot = "Empty" .annot = "All"("s \"q\"", true, b = false, e = p::E.V, c = <p::K>, i = <int>, arr = {"x", "y"}, none = {}, n = "In"(k = {"I"(z = "w")})) {
    f: .annot = "Nullable" (*int)[2]; g: .annot = "GuardedBy"("this") int}


    -- prints the same after parsing back: true
    |}]

(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

(* RacerD, starvation and the issue suppression read the Java annotations of a class
   ([@ThreadSafe]), a field ([volatile], [final]), a method ([@UiThread], [@SuppressLint]) and its
   formals, and those of a callee the Java frontend found on the classpath. Each annotation without
   parameters is written as an [.annot] attribute, and [final] on a field as [.final], and read
   back. An annotation with parameters is written with them, [.annot = "Name"(params)]. *)

open! IStd
module F = Format

let printf fmt = F.kasprintf print_string fmt

let sourcefile = SourceFile.create ~check_abs_path:false "C.java"

let loc = Location.none sourcefile

let annot ?(parameters = []) class_name = {Annot.class_name; parameters}

let thread_safe = annot "com.facebook.infer.annotation.ThreadSafe"

(* [@ThreadSafe(enableChecks = false)]: an annotation with a parameter *)
let thread_safe_unchecked =
  annot "com.facebook.infer.annotation.ThreadSafe"
    ~parameters:[{name= Some "enableChecks"; value= Bool false}]


let class_c = Typ.Name.Java.from_string "C"

let class_d = Typ.Name.Java.from_string "D"

let this_typ = Typ.mk_ptr (Typ.mk_struct class_c)

let field name = Fieldname.make class_c name

let fields =
  [ Struct.mk_field ~annot:[Annot.volatile] (field "counter") StdTyp.int
  ; Struct.mk_field ~annot:[Annot.final] (field "limit") StdTyp.int
  ; Struct.mk_field
      ~annot:
        [annot "javax.annotation.concurrent.GuardedBy" ~parameters:[{name= None; value= Str "this"}]]
      (field "guarded") StdTyp.int
  ; Struct.mk_field (field "plain") StdTyp.int ]


let java ?(kind = Procname.Java.Non_Static) ?(class_name = class_c) ~ret name parameters =
  Procname.make_java ~class_name ~return_type:(Some ret) ~method_name:name ~parameters ~kind


(* [@UiThread void C.update(@Nullable Object o)] calls [@WorkerThread void D.work()], a method
   the frontend found on the classpath: undefined, with attributes *)
let object_typ = Typ.mk_ptr (Typ.mk_struct (Typ.Name.Java.from_string "java.lang.Object"))

let update = java ~ret:StdTyp.void "update" [object_typ]

let work = java ~class_name:class_d ~kind:Static ~ret:StdTyp.void "work" []

let ui_thread = annot "androidx.annotation.UiThread"

let nullable = annot "javax.annotation.Nullable"

let worker_thread = annot "androidx.annotation.WorkerThread"

let sil_program () =
  let tenv = Tenv.create () in
  Tenv.mk_struct tenv ~fields ~annots:[thread_safe; thread_safe_unchecked] class_c |> ignore ;
  Tenv.mk_struct tenv class_d |> ignore ;
  let cfg = Cfg.create () in
  let attrs =
    { (ProcAttributes.default sourcefile update) with
      is_defined= true
    ; loc
    ; formals=
        [ (Mangled.from_string "this", this_typ, Annot.Item.empty)
        ; (Mangled.from_string "o", object_typ, [nullable]) ]
    ; ret_annots= [ui_thread]
    ; ret_type= StdTyp.void }
  in
  let pdesc = Cfg.create_proc_desc cfg attrs in
  let node kind instrs = Procdesc.create_node pdesc loc kind instrs in
  let start = node Start_node [] in
  (* [this.counter = 1], so that the class is declared with its fields, then the call *)
  let this = Ident.create Ident.knormal 1 in
  let body =
    node (Stmt_node MethodBody)
      [ Sil.Load
          {id= this; e= Exp.Lvar (Pvar.mk (Mangled.from_string "this") update); typ= this_typ; loc}
      ; Sil.Store
          { e1=
              Exp.Lfield
                ({exp= Exp.Var this; is_implicit= false}, field "counter", Typ.mk_struct class_c)
          ; typ= StdTyp.int
          ; e2= Exp.one
          ; loc }
      ; Sil.Call
          ( (Ident.create Ident.knormal 0, StdTyp.void)
          , Exp.Const (Cfun work)
          , []
          , loc
          , CallFlags.default ) ]
  in
  let exit = node Exit_node [] in
  Procdesc.set_start_node pdesc start ;
  Procdesc.set_exit_node pdesc exit ;
  Procdesc.node_set_succs pdesc start ~normal:[body] ~exn:[] ;
  Procdesc.node_set_succs pdesc body ~normal:[exit] ~exn:[] ;
  let callee_attrs =
    { (ProcAttributes.default sourcefile work) with
      ret_annots= [worker_thread]
    ; ret_type= StdTyp.void }
  in
  Cfg.create_proc_desc cfg callee_attrs |> ignore ;
  (tenv, cfg)


let pp_annots fmt annots = F.fprintf fmt "[%a]" (Pp.seq ~sep:"; " Annot.pp) annots

let capture textual_file text =
  let open IResult.Let_syntax in
  let* module_ = TextualParser.parse_string textual_file text in
  let* module_ = TextualParser.TextualFile.verify textual_file module_ |> Result.map_error ~f:snd in
  TextualParser.TextualFile.textual_to_sil textual_file module_
  |> Result.map ~f:(fun (({cfg; tenv} : TextualParser.TextualFile.sil), _) -> (tenv, cfg))
  |> Result.map_error ~f:snd


(* every annotation the analyses read, from the type environment and the procedures *)
let annotations (tenv, cfg) =
  let struct_annots =
    match Tenv.lookup tenv class_c with
    | Some {annots; fields} ->
        ("class C", annots)
        :: List.map fields ~f:(fun ({name; annot} : Struct.field) ->
            ("field " ^ Fieldname.get_field_name name, annot) )
    | None ->
        [("class C", [])]
  in
  let proc_annots pname =
    match Procname.Hash.find_opt cfg pname with
    | Some pdesc ->
        let attrs = Procdesc.get_attributes pdesc in
        (F.asprintf "result of %a" Procname.pp pname, attrs.ret_annots)
        :: List.map attrs.formals ~f:(fun (name, _, annots) ->
            (F.asprintf "formal %a of %a" Mangled.pp name Procname.pp pname, annots) )
    | None ->
        [(F.asprintf "%a: no procedure" Procname.pp pname, [])]
  in
  struct_annots @ proc_annots update @ proc_annots work


let%expect_test "Java annotations are written as attributes and read back" =
  let ((tenv, cfg) as sil) = sil_program () in
  let text = TextualOfSil.to_string ~lang:Java ~filename:"C.sil" tenv cfg |> Option.value_exn in
  ignore ([%expect.output] : string) ;
  String.split_lines text
  |> List.filter ~f:(fun line -> String.is_substring line ~substring:".annot")
  |> List.iter ~f:(fun line -> print_endline (String.strip line)) ;
  let textual_file = Textual.SourceFile.create "C.sil" in
  ( match capture textual_file text with
  | Error errs ->
      List.iter errs ~f:(fun err -> printf "%a@\n" (TextualParser.pp_error textual_file) err)
  | Ok back ->
      List.iter2_exn (annotations sil) (annotations back) ~f:(fun (name, before) (_, after) ->
          printf "%s: %a%s@\n" name pp_annots after
            ( if Annot.Item.equal before after then ""
              else F.asprintf " (captured %a)" pp_annots before ) ) ) ;
  [%expect
    {|
    declare .static D.work() : .annot = "androidx.annotation.WorkerThread" void
    type C = .annot = "com.facebook.infer.annotation.ThreadSafe" .annot = "com.facebook.infer.annotation.ThreadSafe"(enableChecks = false) {
    counter: .annot = "volatile" int;
    guarded: .annot = "javax.annotation.concurrent.GuardedBy"("this") int;
    define C.update_java::lang::Object(this: *C, o: .annot = "javax.annotation.Nullable" *java::lang::Object) : .annot = "androidx.annotation.UiThread" void {
    class C: [_com.facebook.infer.annotation.ThreadSafe; _com.facebook.infer.annotation.ThreadSafe(enableChecks="false")]
    field counter: [_volatile]
    field guarded: [_javax.annotation.concurrent.GuardedBy("this")]
    field limit: [_final]
    field plain: []
    result of void C.update(Object): [_androidx.annotation.UiThread]
    formal this of void C.update(Object): []
    formal o of void C.update(Object): [_javax.annotation.Nullable]
    result of void D.work(): [_androidx.annotation.WorkerThread]
    |}]

(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

(* A class template specialization whose first template argument is a negative integer,
   [Tag<-1,int>] in C++, and a function template's arguments [<-2>]. [<-] is the arrow of a store,
   so such an argument is written after a blank, [Tag< -1,int>] and [.template_args = "< -2>"],
   and [<-] followed by a digit also reads as the bracket and a negative integer. A store writes its
   arrow followed by a blank. *)

open! IStd
module F = Format

let printf fmt = F.kasprintf print_string fmt

let sourcefile = SourceFile.invalid __FILE__

let textual_sourcefile = Textual.SourceFile.create "negative.sil"

let loc = Location.dummy

let cpp_class ~args ~mangled name : Typ.Name.t =
  CppClass
    { name= QualifiedCppName.of_qual_string name
    ; template_spec_info= Template {mangled= Some mangled; args}
    ; is_union= false }


(* [Tag<-1879048192, int>] (first argument negative), [Tag<1, int>] and [Tag<int, -1>] (a negative
   argument after the first) *)
let tag_neg =
  cpp_class "Tag" ~args:[TInt (-1879048192L); TType StdTyp.int] ~mangled:"3TagILin1879048192EiE"


let tag_pos = cpp_class "Tag" ~args:[TInt 1L; TType StdTyp.int] ~mangled:"3TagILi1EiE"

let tag_last = cpp_class "Tag" ~args:[TType StdTyp.int; TInt (-1L)] ~mangled:"3TagIiLin1EE"

let classes = [tag_neg; tag_pos; tag_last]

let field cls = Fieldname.make cls "f"

let tenv () =
  let tenv = Tenv.create () in
  List.iter classes ~f:(fun name ->
      Tenv.mk_struct tenv ~source_file:sourcefile
        ~fields:[Struct.mk_field (field name) StdTyp.int]
        name
      |> ignore ) ;
  tenv


(* [f<-2>()], a function template *)
let f_neg =
  Procname.C
    (Procname.C.c
       (QualifiedCppName.of_qual_string "f")
       ~mangled:"_Z1fILin2EEiv"
       (Template {mangled= Some "_Z1fILin2EEiv"; args= [TInt (-2L)]}) )


let add_proc cfg pname ~formals instrs =
  let attrs =
    { (ProcAttributes.default sourcefile pname) with
      is_defined= true
    ; formals=
        List.map formals ~f:(fun (name, typ) -> (Mangled.from_string name, typ, Annot.Item.empty))
    ; ret_type= StdTyp.int }
  in
  let pdesc = Cfg.create_proc_desc cfg attrs in
  let node kind instrs = Procdesc.create_node pdesc loc kind instrs in
  let start = node Start_node [] in
  let ret = Sil.Store {e1= Exp.Lvar (Pvar.get_ret_pvar pname); typ= StdTyp.int; e2= Exp.one; loc} in
  let body = node (Stmt_node MethodBody) (instrs @ [ret]) in
  let exit = node Exit_node [] in
  Procdesc.set_start_node pdesc start ;
  Procdesc.set_exit_node pdesc exit ;
  Procdesc.node_set_succs pdesc start ~normal:[body] ~exn:[] ;
  Procdesc.node_set_succs pdesc body ~normal:[exit] ~exn:[]


(* [use(p0, p1, p2)] stores [-1] into the field of each class, [p->f = -1], and calls [f<-2>] *)
let program () =
  let cfg = Cfg.create () in
  let user = Procname.from_string_c_fun "use" in
  let params = List.mapi classes ~f:(fun i cls -> (F.sprintf "p%d" i, cls)) in
  let stores =
    List.concat_mapi params ~f:(fun i (name, cls) ->
        let id = Ident.create Ident.knormal i in
        [ Sil.Load
            { id
            ; e= Exp.Lvar (Pvar.mk (Mangled.from_string name) user)
            ; typ= Typ.mk_ptr (Typ.mk_struct cls)
            ; loc }
        ; Sil.Store
            { e1= Exp.Lfield ({exp= Exp.Var id; is_implicit= false}, field cls, Typ.mk_struct cls)
            ; typ= StdTyp.int
            ; e2= Exp.Const (Cint (IntLit.of_int (-1)))
            ; loc } ] )
  in
  let call =
    Sil.Call
      ( (Ident.create Ident.knormal 10, StdTyp.int)
      , Exp.Const (Cfun f_neg)
      , []
      , loc
      , CallFlags.default )
  in
  add_proc cfg f_neg ~formals:[] [] ;
  add_proc cfg user
    ~formals:(List.map params ~f:(fun (name, cls) -> (name, Typ.mk_ptr (Typ.mk_struct cls))))
    (stores @ [call]) ;
  cfg


let%expect_test "a negative first template argument is read back" =
  Ident.NameGenerator.reset () ;
  let cfg = program () in
  let text =
    TextualOfSil.to_string ~lang:C ~sil_source_file:sourcefile ~filename:"negative.sil" (tenv ())
      cfg
    |> Option.value_exn
  in
  String.split_lines text
  |> List.filter ~f:(fun line ->
      String.is_prefix line ~prefix:"type "
      || String.is_prefix line ~prefix:"define "
      || String.is_substring line ~substring:"store n" )
  |> List.iter ~f:(fun line ->
      String.substr_replace_all line ~pattern:".source_file = \"DUMMY from src/base/Location.ml\" "
        ~with_:""
      |> String.chop_suffix_if_exists ~suffix:" @?"
      |> String.strip |> print_endline ) ;
  print_endline "-- after the round trip" ;
  ( match
      let open IResult.Let_syntax in
      let* module_ = TextualParser.parse_string textual_sourcefile text in
      let* module_ =
        TextualParser.TextualFile.verify textual_sourcefile module_ |> Result.map_error ~f:snd
      in
      TextualParser.TextualFile.textual_to_sil textual_sourcefile module_ |> Result.map_error ~f:snd
    with
  | Error errs ->
      List.iter errs ~f:(fun err -> printf "%a@\n" (TextualParser.pp_error textual_sourcefile) err)
  | Ok (({cfg= cfg'; tenv} : TextualParser.TextualFile.sil), _) ->
      List.iter classes ~f:(fun name ->
          printf "%a: %s@\n" Typ.Name.pp name
            (if Option.is_some (Tenv.lookup tenv name) then "same class" else "LOST") ) ;
      Cfg.fold_sorted cfg' ~init:() ~f:(fun () pdesc ->
          printf "%a@\n" Procname.pp_unique_id (Procdesc.get_proc_name pdesc) ;
          Procdesc.iter_instrs
            (fun _ (instr : Sil.instr) ->
              match instr with
              | Store {e1= Lfield (_, fld, _); e2} ->
                  printf "  %a.%a <- %a@\n" Typ.Name.pp (Fieldname.get_class_name fld) Fieldname.pp
                    fld Exp.pp e2
              | Call (_, Const (Cfun callee), _, _, _) ->
                  printf "  call %a: %s@\n" Procname.pp_unique_id callee
                    (if Procname.equal callee f_neg then "same callee" else "OTHER")
              | _ ->
                  () )
            pdesc ) ) ;
  F.print_flush () ;
  [%expect
    {|
    type Tag< -1879048192,int> = .mangled = "3TagILin1879048192EiE" {f: int}
    type Tag<1,int> = .mangled = "3TagILi1EiE" {f: int}
    type Tag<int,-1> = .mangled = "3TagIiLin1EE" {f: int}
    define use(p0: *Tag< -1879048192,int>, p1: *Tag<1,int>, p2: *Tag<int,-1>) : int {
    store n0.Tag< -1879048192,int>.f <- -1:int
    store n1.Tag<1,int>.f <- -1:int
    store n2.Tag<int,-1>.f <- -1:int
    define .plain_name = "f" .template_args = "< -2>" `f{_Z1fILin2EEiv}`() : int {
    -- after the round trip
    class Tag<-1879048192,int>: same class
    class Tag<1,int>: same class
    class Tag<int,-1>: same class
    f{_Z1fILin2EEiv}
    use
      class Tag<-1879048192,int>.f <- -1
      class Tag<1,int>.f <- -1
      class Tag<int,-1>.f <- -1
      call f{_Z1fILin2EEiv}: same callee
    |}]

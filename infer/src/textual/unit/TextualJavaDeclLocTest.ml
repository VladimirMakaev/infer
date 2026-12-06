(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

(* The Java frontend gives the abstract and native methods of a class a procedure without a body,
   located at [Location.none] in their file. Annotation reachability names that location in a trace
   ("C.expensive() defined here"). Such a method is written as a [declare], which carries no
   location: it is read back with none, not with the position of its name in the .sil file. A
   defined method keeps its own location. *)

open! IStd
module F = Format

let printf fmt = F.kasprintf print_string fmt

let sourcefile = SourceFile.create ~check_abs_path:false "C.java"

let class_c = Typ.Name.Java.from_string "C"

let this_typ = Typ.mk_ptr (Typ.mk_struct class_c)

let java name =
  Procname.make_java ~class_name:class_c ~return_type:(Some StdTyp.void) ~method_name:name
    ~parameters:[] ~kind:Non_Static


let expensive = java "expensive"

let caller = java "caller"

let expensive_annot = {Annot.class_name= "com.facebook.infer.annotation.Expensive"; parameters= []}

let caller_loc = {(Location.none sourcefile) with line= 18}

(* [void C.caller() { expensive(); }], with [@Expensive native void C.expensive()] *)
let sil_program () =
  let tenv = Tenv.create () in
  Tenv.mk_struct tenv class_c |> ignore ;
  let cfg = Cfg.create () in
  let this = (Mangled.from_string "this", this_typ, Annot.Item.empty) in
  let attrs =
    { (ProcAttributes.default sourcefile caller) with
      is_defined= true
    ; loc= caller_loc
    ; formals= [this]
    ; ret_type= StdTyp.void }
  in
  let pdesc = Cfg.create_proc_desc cfg attrs in
  let node kind instrs = Procdesc.create_node pdesc caller_loc kind instrs in
  let start = node Start_node [] in
  let id_this = Ident.create Ident.knormal 1 in
  let body =
    node (Stmt_node MethodBody)
      [ Sil.Load
          { id= id_this
          ; e= Exp.Lvar (Pvar.mk (Mangled.from_string "this") caller)
          ; typ= this_typ
          ; loc= caller_loc }
      ; Sil.Call
          ( (Ident.create Ident.knormal 0, StdTyp.void)
          , Exp.Const (Cfun expensive)
          , [(Exp.Var id_this, this_typ)]
          , caller_loc
          , CallFlags.default ) ]
  in
  let exit = node Exit_node [] in
  Procdesc.set_start_node pdesc start ;
  Procdesc.set_exit_node pdesc exit ;
  Procdesc.node_set_succs pdesc start ~normal:[body] ~exn:[] ;
  Procdesc.node_set_succs pdesc body ~normal:[exit] ~exn:[] ;
  let native_attrs =
    { (ProcAttributes.default sourcefile expensive) with
      loc= Location.none sourcefile
    ; formals= [this]
    ; ret_annots= [expensive_annot]
    ; ret_type= StdTyp.void }
  in
  Cfg.create_proc_desc cfg native_attrs |> ignore ;
  (tenv, cfg)


let capture textual_file text =
  let open IResult.Let_syntax in
  let* module_ = TextualParser.parse_string textual_file text in
  let* module_ = TextualParser.TextualFile.verify textual_file module_ |> Result.map_error ~f:snd in
  TextualParser.TextualFile.textual_to_sil textual_file module_
  |> Result.map ~f:(fun (({cfg; _} : TextualParser.TextualFile.sil), _) -> cfg)
  |> Result.map_error ~f:snd


let pp_loc fmt (loc : Location.t) =
  F.fprintf fmt "%a line %d col %d" SourceFile.pp loc.file loc.line loc.col


let%expect_test "a Java declaration is read back without a location" =
  let tenv, cfg_before = sil_program () in
  let text =
    TextualOfSil.to_string ~lang:Java ~filename:"C.sil" tenv cfg_before |> Option.value_exn
  in
  ignore ([%expect.output] : string) ;
  String.split_lines text
  |> List.iteri ~f:(fun i line ->
      if String.is_prefix line ~prefix:"declare" || String.is_prefix line ~prefix:"define" then
        printf "line %d: %s@\n" (i + 1) line ) ;
  let textual_file = Textual.SourceFile.create "C.sil" in
  match capture textual_file text with
  | Error errs ->
      List.iter errs ~f:(fun err -> printf "%a@\n" (TextualParser.pp_error textual_file) err)
  | Ok cfg_back ->
      List.iter [caller; expensive] ~f:(fun pname ->
          let loc cfg =
            Procname.Hash.find_opt cfg pname
            |> Option.map ~f:(fun pdesc -> (Procdesc.get_attributes pdesc).loc)
          in
          match (loc cfg_before, loc cfg_back) with
          | Some before, Some after ->
              printf "%a: %a%s@\n" Procname.pp pname pp_loc after
                ( if Location.equal before after then ""
                  else F.asprintf " (captured %a)" pp_loc before )
          | _, None ->
              printf "%a: no procedure@\n" Procname.pp pname
          | None, Some _ ->
              printf "%a: not captured@\n" Procname.pp pname ) ;
      [%expect
        {|
        line 11: declare C.expensive(*C) : .annot = "com.facebook.infer.annotation.Expensive" void
        line 15: define C.caller(this: *C) : void { @18
        void C.caller(): C.java line 18 col -1
        void C.expensive(): C.java line -1 col -1
        |}]


(* the control: the rule is Java's. clang records where a C function is declared, a location a
   [declare] cannot carry either, and dropping it would not give clang's: a C declaration with
   annotations reads back as before, at the position of its name *)
let%expect_test "a C declaration keeps its reading" =
  let c_file = SourceFile.create ~check_abs_path:false "c.c" in
  let f = Procname.from_string_c_fun "f" and g = Procname.from_string_c_fun "g" in
  let cfg = Cfg.create () in
  let g_loc = {(Location.none c_file) with line= 3} in
  let attrs = {(ProcAttributes.default c_file g) with is_defined= true; loc= g_loc} in
  let pdesc = Cfg.create_proc_desc cfg attrs in
  let node kind instrs = Procdesc.create_node pdesc g_loc kind instrs in
  let start = node Start_node [] in
  let body =
    node (Stmt_node MethodBody)
      [ Sil.Call
          ( (Ident.create Ident.knormal 0, StdTyp.void)
          , Exp.Const (Cfun f)
          , []
          , g_loc
          , CallFlags.default ) ]
  in
  let exit = node Exit_node [] in
  Procdesc.set_start_node pdesc start ;
  Procdesc.set_exit_node pdesc exit ;
  Procdesc.node_set_succs pdesc start ~normal:[body] ~exn:[] ;
  Procdesc.node_set_succs pdesc body ~normal:[exit] ~exn:[] ;
  let f_attrs =
    { (ProcAttributes.default c_file f) with
      loc= {(Location.none c_file) with line= 7}
    ; ret_annots= [{Annot.class_name= "nonnull"; parameters= []}]
    ; ret_type= Typ.mk_ptr StdTyp.int }
  in
  Cfg.create_proc_desc cfg f_attrs |> ignore ;
  let text =
    TextualOfSil.to_string ~lang:C ~filename:"c.sil" (Tenv.create ()) cfg |> Option.value_exn
  in
  ignore ([%expect.output] : string) ;
  String.split_lines text
  |> List.iteri ~f:(fun i line ->
      if String.is_prefix line ~prefix:"declare" then printf "line %d: %s@\n" (i + 1) line ) ;
  let textual_file = Textual.SourceFile.create "c.sil" in
  match capture textual_file text with
  | Error errs ->
      List.iter errs ~f:(fun err -> printf "%a@\n" (TextualParser.pp_error textual_file) err)
  | Ok cfg_back ->
      ( match Procname.Hash.find_opt cfg_back f with
      | Some pdesc ->
          printf "%a: %a@\n" Procname.pp f pp_loc (Procdesc.get_attributes pdesc).loc
      | None ->
          printf "%a: no procedure@\n" Procname.pp f ) ;
      [%expect
        {|
        line 11: declare f() : .annot = "nonnull" void
        f: c.c line 11 col 8
        |}]

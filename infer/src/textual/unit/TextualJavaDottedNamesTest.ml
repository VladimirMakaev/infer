(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

(* A Textual name holds [::] where a Java name has [.]. Two Java names other than class names
   contain dots: the synthetic methods the frontend makes for a lambda, [access_a.b.C$Lambda$_1_0],
   which embed the class name and take no parameters, and the global of a static field, named after
   its class [a.b.C]. Both read back with their dots. *)

open! IStd
module F = Format

let sourcefile = SourceFile.create ~check_abs_path:false "C.java"

let loc = Location.none sourcefile

let class_c = Typ.Name.Java.from_string "a.b.C"

let object_typ = Typ.mk_ptr (Typ.mk_struct (Typ.Name.Java.from_string "java.lang.Object"))

let static_method name ~ret =
  Procname.make_java ~class_name:class_c ~return_type:(Some ret) ~method_name:name ~parameters:[]
    ~kind:Static


(* [static void access_a.b.C$Lambda$_1_0()] and [static Object read() { return C.field; }] *)
let access = static_method "access_a.b.C$Lambda$_1_0" ~ret:StdTyp.void

let read = static_method "read" ~ret:object_typ

let global = Pvar.mk_global (Mangled.from_string "a.b.C")

let add_proc cfg pname ~ret_type instrs =
  let attrs = {(ProcAttributes.default sourcefile pname) with is_defined= true; loc; ret_type} in
  let pdesc = Cfg.create_proc_desc cfg attrs in
  let node kind instrs = Procdesc.create_node pdesc loc kind instrs in
  let start = node Start_node [] in
  let body = node (Stmt_node MethodBody) instrs in
  let exit = node Exit_node [] in
  Procdesc.set_start_node pdesc start ;
  Procdesc.set_exit_node pdesc exit ;
  Procdesc.node_set_succs pdesc start ~normal:[body] ~exn:[] ;
  Procdesc.node_set_succs pdesc body ~normal:[exit] ~exn:[]


let sil_program () =
  let tenv = Tenv.create () in
  let field = Fieldname.make class_c "field" in
  Tenv.mk_struct tenv ~statics:[Struct.mk_field field object_typ] class_c |> ignore ;
  let cfg = Cfg.create () in
  add_proc cfg access ~ret_type:StdTyp.void [] ;
  let id = Ident.create Ident.knormal 0 in
  add_proc cfg read ~ret_type:object_typ
    [ Sil.Load
        { id
        ; e= Exp.Lfield ({exp= Exp.Lvar global; is_implicit= false}, field, Typ.mk_struct class_c)
        ; typ= object_typ
        ; loc }
    ; Sil.Store {e1= Exp.Lvar (Pvar.get_ret_pvar read); typ= object_typ; e2= Exp.Var id; loc} ] ;
  (tenv, cfg)


(* the procedures, and the globals they load from *)
let print cfg =
  Cfg.iter_sorted cfg ~f:(fun pdesc ->
      F.printf "%a@\n" Procname.pp_unique_id (Procdesc.get_proc_name pdesc) ;
      Procdesc.iter_instrs
        (fun _ (instr : Sil.instr) ->
          match instr with
          | Load {e= Lfield ({exp= Lvar pvar}, _, _)} when Pvar.is_global pvar ->
              F.printf "  loads a field of the global %s@\n" (Pvar.to_string pvar)
          | _ ->
              () )
        pdesc ) ;
  F.print_flush ()


let%expect_test "a synthetic lambda method and a static field's global keep their dots" =
  let tenv, cfg = sil_program () in
  print cfg ;
  print_endline "-- after the round trip" ;
  let text = TextualOfSil.to_string ~lang:Java ~filename:"C.sil" tenv cfg |> Option.value_exn in
  let textual_file = Textual.SourceFile.create "C.sil" in
  ( match TextualParser.parse_string textual_file text with
  | Error _ ->
      print_endline "syntax error"
  | Ok module_ -> (
    match TextualParser.TextualFile.translate_keeping_procs textual_file module_ with
    | Error (_, errs) ->
        List.iter errs ~f:(fun err ->
            print_endline
              ("rejected: " ^ String.strip (TextualParser.error_to_string textual_file err)) )
    | Ok {sil= {cfg}} ->
        print cfg ) ) ;
  [%expect
    {|
    a.b.C.access_a.b.C$Lambda$_1_0():void
    a.b.C.read():java.lang.Object
      loads a field of the global a.b.C
    -- after the round trip
    a.b.C.access_a.b.C$Lambda$_1_0():void
    a.b.C.read():java.lang.Object
      loads a field of the global a.b.C
    |}]

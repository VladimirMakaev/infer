(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

(* Native Java SIL calls SIL builtins, [__get_array_length] for [a.length] and [__set_file_attribute]
   when a resource is opened, among others. The Textual of a Java module declares them at the top
   level. Read back, a Java top-level procedure named after a SIL builtin is that builtin, so its model
   runs; any other top-level name is still a method of [$TOPLEVEL$CLASS$]. *)

open! IStd
module F = Format

let printf fmt = F.kasprintf print_string fmt

let sourcefile = SourceFile.create ~check_abs_path:false "C.java"

let loc = Location.none sourcefile

let class_c = Typ.Name.Java.from_string "C"

let object_typ = Typ.mk_ptr (Typ.mk_struct (Typ.Name.Java.from_string "java.lang.Object"))

let array_typ = Typ.mk_ptr (Typ.mk_array object_typ)

(* [static int length(Object[] a) { open(a); return a.length; }], the open written as the builtin
   call that marks a resource *)
let length =
  Procname.make_java ~class_name:class_c ~return_type:(Some StdTyp.int) ~method_name:"length"
    ~parameters:[array_typ] ~kind:Static


let sil_program () =
  let cfg = Cfg.create () in
  let attrs =
    { (ProcAttributes.default sourcefile length) with
      is_defined= true
    ; loc
    ; formals= [(Mangled.from_string "a", array_typ, Annot.Item.empty)]
    ; ret_type= StdTyp.int }
  in
  let pdesc = Cfg.create_proc_desc cfg attrs in
  let a = Ident.create Ident.knormal 0 in
  let len = Ident.create Ident.knormal 1 in
  let call ret builtin args =
    Sil.Call ((ret, StdTyp.int), Exp.Const (Cfun builtin), args, loc, CallFlags.default)
  in
  let node kind instrs = Procdesc.create_node pdesc loc kind instrs in
  let start = node Start_node [] in
  let body =
    node (Stmt_node MethodBody)
      [ Sil.Load {id= a; e= Exp.Lvar (Pvar.mk (Mangled.from_string "a") length); typ= array_typ; loc}
      ; call (Ident.create Ident.knormal 2) BuiltinDecl.__set_file_attribute [(Exp.Var a, array_typ)]
      ; call len BuiltinDecl.__get_array_length [(Exp.Var a, array_typ)]
      ; Sil.Store {e1= Exp.Lvar (Pvar.get_ret_pvar length); typ= StdTyp.int; e2= Exp.Var len; loc}
      ]
  in
  let exit = node Exit_node [] in
  Procdesc.set_start_node pdesc start ;
  Procdesc.set_exit_node pdesc exit ;
  Procdesc.node_set_succs pdesc start ~normal:[body] ~exn:[] ;
  Procdesc.node_set_succs pdesc body ~normal:[exit] ~exn:[] ;
  cfg


let capture textual_file text =
  let open IResult.Let_syntax in
  let* module_ = TextualParser.parse_string textual_file text in
  let* module_ = TextualParser.TextualFile.verify textual_file module_ |> Result.map_error ~f:snd in
  TextualParser.TextualFile.textual_to_sil textual_file module_
  |> Result.map ~f:(fun (({cfg} : TextualParser.TextualFile.sil), _) -> cfg)
  |> Result.map_error ~f:snd


(* the procedures each defined procedure calls, and whether each is a SIL builtin *)
let print_callees cfg =
  Cfg.iter_sorted cfg ~f:(fun pdesc ->
      if Procdesc.is_defined pdesc then
        Procdesc.iter_instrs
          (fun _ (instr : Sil.instr) ->
            match instr with
            | Call (_, Const (Cfun callee), _, _, _) ->
                printf "%a calls %a (builtin: %b)@\n" Procname.pp (Procdesc.get_proc_name pdesc)
                  Procname.pp_verbose callee (BuiltinDecl.is_declared callee)
            | _ ->
                () )
          pdesc )


let%expect_test "Java calls to SIL builtins read back as the builtins" =
  let cfg = sil_program () in
  print_callees cfg ;
  print_endline "-- after the round trip" ;
  let text =
    TextualOfSil.to_string ~lang:Java ~filename:"C.sil" (Tenv.create ()) cfg |> Option.value_exn
  in
  let textual_file = Textual.SourceFile.create "C.sil" in
  ( match capture textual_file text with
  | Error errs ->
      List.iter errs ~f:(fun err -> printf "%a@\n" (TextualParser.pp_error textual_file) err)
  | Ok back ->
      print_callees back ) ;
  [%expect
    {|
    int C.length(Object[]) calls __set_file_attribute (builtin: true)
    int C.length(Object[]) calls __get_array_length (builtin: true)
    -- after the round trip
    int C.length(Object[]) calls __set_file_attribute (builtin: true)
    int C.length(Object[]) calls __get_array_length (builtin: true)
    |}]


(* control: a Java top-level procedure that is no builtin is still a method of [$TOPLEVEL$CLASS$] *)
let%expect_test "another Java top-level name is still a method of the top-level class" =
  let textual_file = Textual.SourceFile.create "D.sil" in
  ( match
      capture textual_file
        {|
.source_language = "java"

type D = {}

declare not_a_builtin(int) : int

define .static D.f(x: int) : int {
  #b0:
      n0:int = load &x
      n1 = not_a_builtin(n0)
      ret n1
}
|}
    with
  | Error errs ->
      List.iter errs ~f:(fun err -> printf "%a@\n" (TextualParser.pp_error textual_file) err)
  | Ok back ->
      print_callees back ) ;
  [%expect {| int D.f(int) calls $TOPLEVEL$CLASS$.not_a_builtin(int):int (builtin: false) |}]

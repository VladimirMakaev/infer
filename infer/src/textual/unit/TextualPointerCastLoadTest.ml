(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

(* A C pointer cast applied to a pointer variable, [(char* )pos] with [struct list_node* pos], is
   captured as a load of [&pos] at the cast type [char*]. The verifier asked for [&pos] to be a
   subtype of [**int<char>] and rejected the procedure. *)

open! IStd
module F = Format

let printf fmt = F.kasprintf print_string fmt

let sourcefile = SourceFile.invalid __FILE__

let textual_sourcefile = Textual.SourceFile.create "cast_load.sil"

let loc = Location.dummy

let list_node = Typ.Name.C.from_qual_name (QualifiedCppName.of_qual_string "list_node")

let f = Procname.from_string_c_fun "f"

let char_ptr = Typ.mk_ptr StdTyp.char

let pos_typ = Typ.mk_ptr (Typ.mk_struct list_node)

let n0 = Ident.create Ident.knormal 0

(* clang names a source parameter with its position among them *)
let pos = Mangled.mangled "pos" "0"

(* char* f(struct list_node* pos) { return (char* )pos; } as clang captures it *)
let captured_load = Sil.Load {id= n0; e= Exp.Lvar (Pvar.mk pos f); typ= char_ptr; loc}

let sil_program tenv =
  Tenv.mk_struct tenv ~fields:[Struct.mk_field (Fieldname.make list_node "next") pos_typ] list_node
  |> ignore ;
  let cfg = Cfg.create () in
  let attrs =
    { (ProcAttributes.default sourcefile f) with
      is_defined= true
    ; formals= [(pos, pos_typ, Annot.Item.empty)]
    ; ret_type= char_ptr }
  in
  let pdesc = Cfg.create_proc_desc cfg attrs in
  let instrs =
    [ captured_load
    ; Sil.Store {e1= Exp.Lvar (Pvar.get_ret_pvar f); typ= char_ptr; e2= Exp.Var n0; loc} ]
  in
  let node kind instrs = Procdesc.create_node pdesc loc kind instrs in
  let start = node Start_node [] in
  let body = node (Stmt_node MethodBody) instrs in
  let exit = node Exit_node [] in
  Procdesc.set_start_node pdesc start ;
  Procdesc.set_exit_node pdesc exit ;
  Procdesc.node_set_succs pdesc start ~normal:[body] ~exn:[] ;
  Procdesc.node_set_succs pdesc body ~normal:[exit] ~exn:[] ;
  cfg


let pp_errors errors =
  List.iter errors ~f:(fun err -> printf "%a@\n" (TextualParser.pp_error textual_sourcefile) err)


let capture text =
  let open IResult.Let_syntax in
  let* module_ = TextualParser.parse_string textual_sourcefile text in
  let* module_ =
    TextualParser.TextualFile.verify textual_sourcefile module_ |> Result.map_error ~f:snd
  in
  TextualParser.TextualFile.textual_to_sil textual_sourcefile module_
  |> Result.map ~f:(fun (({cfg} : TextualParser.TextualFile.sil), _) -> cfg)
  |> Result.map_error ~f:snd


let loads cfg =
  Cfg.fold_sorted cfg ~init:[] ~f:(fun acc pdesc ->
      Procdesc.fold_instrs pdesc ~init:acc ~f:(fun acc _node instr ->
          match instr with Sil.Load _ -> instr :: acc | _ -> acc ) )


let%expect_test "a pointer variable read through a pointer cast verifies and reads back" =
  let tenv = Tenv.create () in
  let text =
    TextualOfSil.to_string ~lang:C ~filename:"cast_load.sil" tenv (sil_program tenv)
    |> Option.value_exn
  in
  ignore ([%expect.output] : string) ;
  String.split_lines text
  |> List.filter ~f:(String.is_substring ~substring:"load &pos")
  |> List.iter ~f:(fun line -> print_endline (String.strip line)) ;
  ( match capture text with
  | Error errs ->
      pp_errors errs
  | Ok cfg ->
      List.iter (loads cfg) ~f:(fun back ->
          match (back, captured_load) with
          | Sil.Load {e= e1; typ= t1}, Sil.Load {e= e2; typ= t2} ->
              printf "read back: %a@\nsame load as captured: %b@\n"
                (Sil.pp_instr ~print_types:true Pp.text)
                back
                (Exp.equal e1 e2 && Typ.equal t1 t2)
          | _ ->
              () ) ) ;
  [%expect
    {|
    n0:*int<char> = load &pos @?
    read back: n$0=*&pos:char* [line -1]
    same load as captured: true
    |}]


let verify text =
  match capture text with Error errs -> pp_errors errs | Ok _ -> print_endline "ACCEPTED"


let%expect_test "a pointer variable is not read as a struct" =
  verify
    {|
.source_language = "C"

type S = {x: int}

define f(p: *int) : void {
  #entry:
      n0:S = load &p
      ret null
}
|} ;
  [%expect
    {| Textual: Type Error: expression &p has type **int, while a subtype of *S was expected in cast_load.sil at line 8, column 19 |}]


let%expect_test "outside C, a pointer variable is read at its own type" =
  verify
    {|
.source_language = "java"

define T.f(p: *int) : void {
  #entry:
      n0:*float = load &p
      ret null
}
|} ;
  [%expect
    {| Textual: Type Error: expression &p has type **int, while a subtype of **float was expected in cast_load.sil at line 6, column 24 |}]

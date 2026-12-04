(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

(* In C, [p[i]] indexes through any pointer value: clang captures [s[6]] with [s: char*] as a load
   from [Lindex(n0, 6)] where [n0] is the loaded pointer, not the address of an array. The Textual
   file must verify and read back as the same load. *)

open! IStd
module F = Format

let printf fmt = F.kasprintf print_string fmt

let sourcefile = SourceFile.invalid __FILE__

let textual_sourcefile = Textual.SourceFile.create "index.sil"

let loc = Location.dummy

let f = Procname.from_string_c_fun "f"

let id n = Ident.create Ident.knormal n

let char_ptr = Typ.mk_ptr StdTyp.char

(* char f(char* s) { return s[6]; } as clang captures it *)
let captured_load =
  Sil.Load
    {id= id 1; e= Exp.Lindex (Exp.Var (id 0), Exp.int (IntLit.of_int 6)); typ= StdTyp.char; loc}


let sil_program () =
  let cfg = Cfg.create () in
  let attrs =
    { (ProcAttributes.default sourcefile f) with
      is_defined= true
    ; formals= [(Mangled.from_string "s", char_ptr, Annot.Item.empty)]
    ; ret_type= StdTyp.char }
  in
  let pdesc = Cfg.create_proc_desc cfg attrs in
  let instrs =
    [ Sil.Load {id= id 0; e= Exp.Lvar (Pvar.mk (Mangled.from_string "s") f); typ= char_ptr; loc}
    ; captured_load
    ; Sil.Store {e1= Exp.Lvar (Pvar.get_ret_pvar f); typ= StdTyp.char; e2= Exp.Var (id 1); loc} ]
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


let index_loads cfg =
  Cfg.fold_sorted cfg ~init:[] ~f:(fun acc pdesc ->
      Procdesc.fold_instrs pdesc ~init:acc ~f:(fun acc _node instr ->
          match instr with Sil.Load {e= Lindex _} -> instr :: acc | _ -> acc ) )


(* the same load, locations aside: ident, address expression and type *)
let same_load (a : Sil.instr) (b : Sil.instr) =
  match (a, b) with
  | Load {id= ia; e= ea; typ= ta}, Load {id= ib; e= eb; typ= tb} ->
      Ident.equal ia ib && Exp.equal ea eb && Typ.equal ta tb
  | _ ->
      false


let%expect_test "indexing through a C pointer verifies and reads back as the same load" =
  let text =
    TextualOfSil.to_string ~lang:C ~filename:"index.sil" (Tenv.create ()) (sil_program ())
    |> Option.value_exn
  in
  ignore ([%expect.output] : string) ;
  String.split_lines text
  |> List.filter ~f:(String.is_substring ~substring:"[6]")
  |> List.iter ~f:(fun line -> print_endline (String.strip line)) ;
  ( match capture text with
  | Error errs ->
      pp_errors errs
  | Ok cfg ->
      List.iter (index_loads cfg) ~f:(fun back ->
          printf "read back: %a@\n" (Sil.pp_instr ~print_types:true Pp.text) back ;
          printf "same load as captured: %b@\n" (same_load back captured_load) ) ) ;
  [%expect
    {|
    n1:int<char> = load n0[6] @?
    read back: n$1=*n$0[6]:char [line -1]
    same load as captured: true
    |}]


let verify text =
  match capture text with Error errs -> pp_errors errs | Ok _ -> print_endline "ACCEPTED"


let%expect_test "a C local typed void (a clang vector) is indexed with void elements" =
  verify
    {|
.source_language = "C"

define f() : int {
  local v: void
  #entry:
      n0:int = load &v[0]
      ret n0
}
|} ;
  [%expect {| ACCEPTED |}]


let%expect_test "outside C, indexing still needs a pointer to an array" =
  verify
    {|
.source_language = "java"

define T.f(p: *int) : int {
  #entry:
      n0:*int = load &p
      n1:int = load n0[6]
      ret n1
}
|} ;
  [%expect
    {| Textual: Type Error: expression n0 has type *int, while a pointer of array type was expected in index.sil at line 7, column 6 |}]

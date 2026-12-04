(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

(* A C struct or array copy is captured as a store of the source's address, with the aggregate as
   the stored type: [t = s] with [struct S s, t] is [store &t <- &s : S], and [char buf[] = "abc"]
   is [store &buf <- "abc" : char[]]. The Textual file must verify and read back as the same
   store. *)

open! IStd
module F = Format

let printf fmt = F.kasprintf print_string fmt

let sourcefile = SourceFile.invalid __FILE__

let textual_sourcefile = Textual.SourceFile.create "store.sil"

let loc = Location.dummy

let f = Procname.from_string_c_fun "f"

let s_typ = Typ.mk_struct (Typ.CStruct (QualifiedCppName.of_list ["S"]))

let var name = Exp.Lvar (Pvar.mk (Mangled.from_string name) f)

(* void f() { struct S s, t; t = s; } as clang captures it *)
let captured_store = Sil.Store {e1= var "t"; typ= s_typ; e2= var "s"; loc}

let local name typ : ProcAttributes.var_data =
  { name= Mangled.from_string name
  ; typ
  ; modify_in_block= false
  ; is_constexpr= false
  ; is_declared_unused= false
  ; is_empty_pod_reference_only= false
  ; is_structured_binding= false
  ; has_cleanup_attribute= false
  ; tmp_id= None }


let sil_program () =
  let cfg = Cfg.create () in
  let attrs =
    { (ProcAttributes.default sourcefile f) with
      is_defined= true
    ; locals= [local "s" s_typ; local "t" s_typ]
    ; ret_type= StdTyp.int }
  in
  let pdesc = Cfg.create_proc_desc cfg attrs in
  let instrs =
    [ captured_store
    ; Sil.Store {e1= Exp.Lvar (Pvar.get_ret_pvar f); typ= StdTyp.int; e2= Exp.zero; loc} ]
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


let aggregate_stores cfg =
  Cfg.fold_sorted cfg ~init:[] ~f:(fun acc pdesc ->
      Procdesc.fold_instrs pdesc ~init:acc ~f:(fun acc _node instr ->
          match instr with Sil.Store {typ= {desc= Tstruct _}} -> instr :: acc | _ -> acc ) )


(* the same store, locations aside *)
let same_store (a : Sil.instr) (b : Sil.instr) =
  match (a, b) with
  | Store {e1= a1; typ= ta; e2= a2}, Store {e1= b1; typ= tb; e2= b2} ->
      Exp.equal a1 b1 && Typ.equal ta tb && Exp.equal a2 b2
  | _ ->
      false


let%expect_test "a C struct copy verifies and reads back as the same store" =
  let text =
    TextualOfSil.to_string ~lang:C ~filename:"store.sil" (Tenv.create ()) (sil_program ())
    |> Option.value_exn
  in
  ignore ([%expect.output] : string) ;
  String.split_lines text
  |> List.filter ~f:(String.is_substring ~substring:"store &t")
  |> List.iter ~f:(fun line -> print_endline (String.strip line)) ;
  ( match capture text with
  | Error errs ->
      pp_errors errs
  | Ok cfg ->
      List.iter (aggregate_stores cfg) ~f:(fun back ->
          printf "read back: %a@\n" (Sil.pp_instr ~print_types:true Pp.text) back ;
          printf "same store as captured: %b@\n" (same_store back captured_store) ) ) ;
  [%expect
    {|
    store &t <- &s:S @?
    read back: *&t:S=&s [line -1]
    same store as captured: true
    |}]


let verify text =
  match capture text with Error errs -> pp_errors errs | Ok _ -> print_endline "ACCEPTED"


let%expect_test "a C char array is initialised from a string literal" =
  verify
    {|
.source_language = "C"

define f() : void {
  local buf: int<char>[]
  #entry:
      store &buf <- "abc":int<char>[]
      ret null
}
|} ;
  [%expect {| ACCEPTED |}]


let%expect_test "a pointer to int is not stored as a struct" =
  verify
    {|
.source_language = "C"

type S = {x: int}

define f(p: *int) : void {
  local t: S
  #entry:
      n0:*int = load &p
      store &t <- n0:S
      ret null
}
|} ;
  [%expect
    {| Textual: Type Error: expression n0 has type *int, while a subtype of S was expected in store.sil at line 10, column 6 |}]


let%expect_test "outside C, a struct store still needs a struct value" =
  verify
    {|
.source_language = "java"

type S = {x: int}

define T.f() : void {
  local s: S, t: S
  #entry:
      store &t <- &s:S
      ret null
}
|} ;
  [%expect
    {| Textual: Type Error: expression &s has type *S, while a subtype of S was expected in store.sil at line 9, column 19 |}]

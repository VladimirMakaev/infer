(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

(* A C struct or array passed by value is captured as its address, with the aggregate as the
   argument type: [g(s)] with [struct S s] is [g(&s)], and the Textual conversion declares [g]'s
   formal as [S]. The Textual file must verify and read back as the same call. *)

open! IStd
module F = Format

let printf fmt = F.kasprintf print_string fmt

let sourcefile = SourceFile.invalid __FILE__

let textual_sourcefile = Textual.SourceFile.create "aggregate.sil"

let loc = Location.dummy

let f = Procname.from_string_c_fun "f"

let g = Procname.from_string_c_fun "g"

let id n = Ident.create Ident.knormal n

let s_typ = Typ.mk_struct (Typ.CStruct (QualifiedCppName.of_list ["S"]))

let s = Exp.Lvar (Pvar.mk (Mangled.from_string "s") f)

(* int f() { struct S s; return g(s); } as clang captures it *)
let captured_call =
  Sil.Call ((id 0, StdTyp.int), Exp.Const (Cfun g), [(s, s_typ)], loc, CallFlags.default)


let sil_program () =
  let cfg = Cfg.create () in
  let local : ProcAttributes.var_data =
    { name= Mangled.from_string "s"
    ; typ= s_typ
    ; modify_in_block= false
    ; is_constexpr= false
    ; is_declared_unused= false
    ; is_empty_pod_reference_only= false
    ; is_structured_binding= false
    ; has_cleanup_attribute= false
    ; tmp_id= None }
  in
  let attrs =
    { (ProcAttributes.default sourcefile f) with
      is_defined= true
    ; locals= [local]
    ; ret_type= StdTyp.int }
  in
  let pdesc = Cfg.create_proc_desc cfg attrs in
  let instrs =
    [ captured_call
    ; Sil.Store {e1= Exp.Lvar (Pvar.get_ret_pvar f); typ= StdTyp.int; e2= Exp.Var (id 0); loc} ]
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


let calls cfg =
  Cfg.fold_sorted cfg ~init:[] ~f:(fun acc pdesc ->
      Procdesc.fold_instrs pdesc ~init:acc ~f:(fun acc _node instr ->
          match instr with Sil.Call _ -> instr :: acc | _ -> acc ) )


(* the same call, locations aside: return ident and type, callee, each argument and its type, flags *)
let same_call (a : Sil.instr) (b : Sil.instr) =
  match (a, b) with
  | Call ((ra, ta), ca, argsa, _, fa), Call ((rb, tb), cb, argsb, _, fb) ->
      Ident.equal ra rb && Typ.equal ta tb && Exp.equal ca cb && CallFlags.equal fa fb
      && List.equal (fun (ea, ta) (eb, tb) -> Exp.equal ea eb && Typ.equal ta tb) argsa argsb
  | _ ->
      false


let%expect_test "a struct passed by value verifies and reads back as the same call" =
  let text =
    TextualOfSil.to_string ~lang:C ~filename:"aggregate.sil" (Tenv.create ()) (sil_program ())
    |> Option.value_exn
  in
  ignore ([%expect.output] : string) ;
  String.split_lines text
  |> List.filter ~f:(String.is_substring ~substring:"g(")
  |> List.iter ~f:(fun line -> print_endline (String.strip line)) ;
  ( match capture text with
  | Error errs ->
      pp_errors errs
  | Ok cfg ->
      List.iter (calls cfg) ~f:(fun back ->
          printf "read back: %a@\n" (Sil.pp_instr ~print_types:true Pp.text) back ;
          printf "same call as captured: %b@\n" (same_call back captured_call) ) ) ;
  [%expect
    {|
    declare g(S) : int
    n0 = g(&s) @?
    read back: n$0=_fun_g(&s:S) [line -1]
    same call as captured: true
    |}]


let verify text =
  match capture text with Error errs -> pp_errors errs | Ok _ -> print_endline "ACCEPTED"


let%expect_test "an array passed by value is taken by address too" =
  verify
    {|
.source_language = "C"

declare g(int[]) : int

define f() : int {
  local a: int[]
  #entry:
      n0 = g(&a)
      ret n0
}
|} ;
  [%expect {| ACCEPTED |}]


let%expect_test "the address of a scalar is not taken for a struct" =
  verify
    {|
.source_language = "C"

type S = {x: int}

declare g(S) : int

define f() : int {
  local i: int
  #entry:
      n0 = g(&i)
      ret n0
}
|} ;
  [%expect
    {| Textual: Type Error: expression &i has type *int, while a subtype of S was expected in aggregate.sil at line 11, column 14 |}]


let%expect_test "the address of a struct is not a struct outside a call" =
  verify
    {|
.source_language = "C"

type S = {x: int}

define f() : int {
  local s: S, t: S
  #entry:
      store &t <- &s:S
      ret 0
}
|} ;
  [%expect
    {| Textual: Type Error: expression &s has type *S, while a subtype of S was expected in aggregate.sil at line 9, column 19 |}]


let%expect_test "outside C, a struct formal still needs a struct" =
  verify
    {|
.source_language = "java"

type S = {x: int}

declare T.g(S) : int

define T.f() : int {
  local s: S
  #entry:
      n0 = T.g(&s)
      ret n0
}
|} ;
  [%expect
    {| Textual: Type Error: expression &s has type *S, while a subtype of S was expected in aggregate.sil at line 11, column 16 |}]

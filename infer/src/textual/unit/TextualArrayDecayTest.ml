(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

(* In C, an array passed to a function decays to a pointer to its first element: clang captures
   [g(a)] with [int a[10]] and [int g(int* )] as [g(&a)], the address of the array typed as the
   formal [int*]. The Textual file must verify and read back as the same call. *)

open! IStd
module F = Format

let printf fmt = F.kasprintf print_string fmt

let sourcefile = SourceFile.invalid __FILE__

let textual_sourcefile = Textual.SourceFile.create "decay.sil"

let loc = Location.dummy

let f = Procname.from_string_c_fun "f"

let g = Procname.from_string_c_fun "g"

let id n = Ident.create Ident.knormal n

let int_ptr = Typ.mk_ptr StdTyp.int

let a = Exp.Lvar (Pvar.mk (Mangled.from_string "a") f)

(* int f() { int a[10]; return g(a); } as clang captures it *)
let captured_call =
  Sil.Call ((id 0, StdTyp.int), Exp.Const (Cfun g), [(a, int_ptr)], loc, CallFlags.default)


let sil_program () =
  let cfg = Cfg.create () in
  let local : ProcAttributes.var_data =
    { name= Mangled.from_string "a"
    ; typ= Typ.mk_array ~length:(IntLit.of_int 10) StdTyp.int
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


let%expect_test "an array passed for a C pointer verifies and reads back as the same call" =
  let text =
    TextualOfSil.to_string ~lang:C ~filename:"decay.sil" (Tenv.create ()) (sil_program ())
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
    declare g(*int) : int
    n0 = g(&a) @?
    read back: n$0=_fun_g(&a:int*) [line -1]
    same call as captured: true
    |}]


let verify text =
  match capture text with Error errs -> pp_errors errs | Ok _ -> print_endline "ACCEPTED"


let%expect_test "an array of pointers decays to a pointer to a pointer" =
  verify
    {|
.source_language = "C"

declare g(**int) : int

define f() : int {
  local a: (*int)[]
  #entry:
      n0 = g(&a)
      ret n0
}
|} ;
  [%expect {| ACCEPTED |}]


let%expect_test "an array does not decay to a pointer to another element type" =
  verify
    {|
.source_language = "C"

declare g(*float) : int

define f() : int {
  local a: int[]
  #entry:
      n0 = g(&a)
      ret n0
}
|} ;
  [%expect
    {| Textual: Type Error: expression &a has type *int[], while a subtype of *float was expected in decay.sil at line 9, column 14 |}]


let%expect_test "outside C, an array is not taken for a pointer to its element" =
  verify
    {|
.source_language = "java"

declare T.g(*int) : int

define T.f() : int {
  local a: int[]
  #entry:
      n0 = T.g(&a)
      ret n0
}
|} ;
  [%expect
    {| Textual: Type Error: expression &a has type *int[], while a subtype of *int was expected in decay.sil at line 9, column 16 |}]

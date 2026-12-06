(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

(* C++ [new] and [delete] are captured as calls to the SIL builtins [__new], [__delete] and
   [__delete_array], whose argument and result types change from call to call. The Textual
   conversion must not declare them from the first call site, or every other call is a type
   error. *)

open! IStd
module F = Format

let printf fmt = F.kasprintf print_string fmt

let sourcefile = SourceFile.invalid __FILE__

let textual_sourcefile = Textual.SourceFile.create "newdelete.sil"

let loc = Location.dummy

let f = Procname.from_string_c_fun "f"

let id n = Ident.create Ident.knormal n

let s_ptr = Typ.mk_ptr (Typ.mk_struct (Typ.CStruct (QualifiedCppName.of_list ["S"])))

let int_ptr = Typ.mk_ptr StdTyp.int

let char_ptr = Typ.mk_ptr StdTyp.char

let sizeof typ =
  Exp.Sizeof {typ; nbytes= None; dynamic_length= None; subtype= Subtype.exact; nullable= false}


let call ret ret_typ callee args =
  Sil.Call ((ret, ret_typ), Exp.Const (Cfun callee), args, loc, CallFlags.default)


(* void f(int* p, S* q, char* r) { delete p; delete q; delete[] r; } as clang captures it *)
let deletes =
  [ call (id 5) StdTyp.void BuiltinDecl.__delete [(Exp.Var (id 0), int_ptr)]
  ; call (id 6) StdTyp.void BuiltinDecl.__delete [(Exp.Var (id 1), s_ptr)]
  ; call (id 7) StdTyp.void BuiltinDecl.__delete_array [(Exp.Var (id 2), char_ptr)] ]


(* int* a = new int; char* b = new char; *)
let news =
  [ call (id 3) int_ptr BuiltinDecl.__new [(sizeof StdTyp.int, StdTyp.uint)]
  ; call (id 4) char_ptr BuiltinDecl.__new [(sizeof StdTyp.char, StdTyp.uint)] ]


let sil_program calls_captured =
  let cfg = Cfg.create () in
  let formals =
    List.map
      [("p", int_ptr); ("q", s_ptr); ("r", char_ptr)]
      ~f:(fun (name, typ) -> (Mangled.from_string name, typ, Annot.Item.empty))
  in
  let attrs =
    {(ProcAttributes.default sourcefile f) with is_defined= true; formals; ret_type= StdTyp.void}
  in
  let pdesc = Cfg.create_proc_desc cfg attrs in
  let var name = Exp.Lvar (Pvar.mk (Mangled.from_string name) f) in
  let loads =
    [ Sil.Load {id= id 0; e= var "p"; typ= int_ptr; loc}
    ; Sil.Load {id= id 1; e= var "q"; typ= s_ptr; loc}
    ; Sil.Load {id= id 2; e= var "r"; typ= char_ptr; loc} ]
  in
  let node kind instrs = Procdesc.create_node pdesc loc kind instrs in
  let start = node Start_node [] in
  let body = node (Stmt_node MethodBody) (loads @ calls_captured) in
  let ret = node (Stmt_node MethodBody) [] in
  let exit = node Exit_node [] in
  Procdesc.set_start_node pdesc start ;
  Procdesc.set_exit_node pdesc exit ;
  Procdesc.node_set_succs pdesc start ~normal:[body] ~exn:[] ;
  Procdesc.node_set_succs pdesc body ~normal:[ret] ~exn:[] ;
  Procdesc.node_set_succs pdesc ret ~normal:[exit] ~exn:[] ;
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
  |> List.rev


(* the same call, types aside: return ident, callee, argument expressions *)
let same_call_but_types (a : Sil.instr) (b : Sil.instr) =
  match (a, b) with
  | Call ((ra, _), ca, argsa, _, _), Call ((rb, _), cb, argsb, _, _) ->
      Ident.equal ra rb && Exp.equal ca cb
      && List.equal (fun (ea, _) (eb, _) -> Exp.equal ea eb) argsa argsb
  | _ ->
      false


let to_text calls =
  TextualOfSil.to_string ~lang:C ~filename:"newdelete.sil" (Tenv.create ()) (sil_program calls)
  |> Option.value_exn


let%expect_test "deletes of different types verify and read back as the same calls" =
  let text = to_text deletes in
  ignore ([%expect.output] : string) ;
  String.split_lines text
  |> List.filter ~f:(fun l ->
      String.is_substring l ~substring:"__new" || String.is_substring l ~substring:"__delete" )
  |> List.iter ~f:(fun line -> print_endline (String.strip line)) ;
  ( match capture text with
  | Error errs ->
      pp_errors errs
  | Ok cfg ->
      let back = calls cfg in
      List.iter back ~f:(fun c ->
          printf "read back: %a@\n" (Sil.pp_instr ~print_types:true Pp.text) c ) ;
      printf "same calls as captured (types aside): %b@\n"
        (List.equal same_call_but_types back deletes) ) ;
  [%expect
    {|
    declare __delete(...) : void
    declare __delete_array(...) : void
    n5 = __delete(n0) @?
    n6 = __delete(n1) @?
    n7 = __delete_array(n2) @?
    read back: n$5=_fun___delete(n$0:int*) [line -1]
    read back: n$6=_fun___delete(n$1:S*) [line -1]
    read back: n$7=_fun___delete_array(n$2:char*) [line -1]
    same calls as captured (types aside): true
    |}]


let verify text =
  match
    let open IResult.Let_syntax in
    let* module_ = TextualParser.parse_string textual_sourcefile text in
    TextualParser.TextualFile.verify textual_sourcefile module_ |> Result.map_error ~f:snd
  with
  | Ok _ ->
      print_endline "VERIFIED"
  | Error errs ->
      pp_errors errs


let%expect_test "news of different types pass type verification" =
  (* their sizeof argument is a type expression, which the translation to SIL does not accept yet *)
  let text = to_text news in
  ignore ([%expect.output] : string) ;
  String.split_lines text
  |> List.filter ~f:(String.is_substring ~substring:"__new")
  |> List.iter ~f:(fun line -> print_endline (String.strip line)) ;
  verify text ;
  [%expect
    {|
    declare __new(...) : *void
    n3 = __new(__sil_sizeof(<int>) : int<unsigned int>) @?
    n4 = __new(__sil_sizeof(<int<char>>) : int<unsigned int>) @?
    VERIFIED
    |}]

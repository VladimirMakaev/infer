(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

(* The Textual export declares a C callee without a definition from its calls. A SIL builtin
   ([__infer_skip], [__builtin_cxx_co_return]) or a function without a prototype can be called with
   different numbers of arguments in one file: declared from one of its calls, the other calls were
   rejected, and with them the whole file. Such a callee is declared with unknown formals, and each
   argument of a call reads back with its own type, as in the native capture, or with the type
   written after it when C converted it. *)

open! IStd
module F = Format

let printf fmt = F.kasprintf print_string fmt

let sourcefile = SourceFile.invalid __FILE__

let textual_sourcefile = Textual.SourceFile.create "arities.sil"

let loc = Location.dummy

let char_ptr = Typ.mk_ptr StdTyp.char

(* int kr();  int takes(char* );
   void caller(char* p, int i) {
     kr(i); kr(p, i);                        -- no prototype: two arities
     __infer_skip(i); __infer_skip(p, i);    -- a SIL builtin: two arities
     takes(p); takes(p);                     -- one arity: declared from its calls
   } *)
let kr = Procname.from_string_c_fun "kr"

let takes = Procname.from_string_c_fun "takes"

let sil_program () =
  let cfg = Cfg.create () in
  Cfg.create_proc_desc cfg {(ProcAttributes.default sourcefile kr) with ret_type= StdTyp.int}
  |> ignore ;
  Cfg.create_proc_desc cfg
    { (ProcAttributes.default sourcefile takes) with
      ret_type= StdTyp.int
    ; formals= [(Mangled.from_string "s", char_ptr, Annot.Item.empty)] }
  |> ignore ;
  let caller = Procname.from_string_c_fun "caller" in
  let pdesc =
    Cfg.create_proc_desc cfg
      { (ProcAttributes.default sourcefile caller) with
        is_defined= true
      ; formals=
          [ (Mangled.from_string "p", char_ptr, Annot.Item.empty)
          ; (Mangled.from_string "i", StdTyp.int, Annot.Item.empty) ]
      ; ret_type= StdTyp.void }
  in
  let id n = Ident.create Ident.knormal n in
  let load i name typ =
    Sil.Load {id= id i; e= Exp.Lvar (Pvar.mk (Mangled.from_string name) caller); typ; loc}
  in
  let p = (Exp.Var (id 0), char_ptr) in
  let i = (Exp.Var (id 1), StdTyp.int) in
  let call ret callee args =
    Sil.Call ((id ret, StdTyp.int), Exp.Const (Cfun callee), args, loc, CallFlags.default)
  in
  let instrs =
    [ load 0 "p" char_ptr
    ; load 1 "i" StdTyp.int
    ; call 2 kr [i]
    ; call 3 kr [p; i]
    ; call 4 BuiltinDecl.__infer_skip [i]
    ; call 5 BuiltinDecl.__infer_skip [p; i]
    ; call 6 takes [p]
    ; call 7 takes [p] ]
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


(* each call, with the types of its arguments *)
let calls cfg =
  Cfg.fold_sorted cfg ~init:[] ~f:(fun acc pdesc ->
      Procdesc.fold_instrs pdesc ~init:acc ~f:(fun acc _ (instr : Sil.instr) ->
          match instr with
          | Call (_, Const (Cfun callee), args, _, _) ->
              F.asprintf "%a(%a)" Procname.pp callee
                (Pp.comma_seq (fun fmt (_, typ) -> Typ.pp_full Pp.text fmt typ))
                args
              :: acc
          | _ ->
              acc ) )
  |> List.rev


let%expect_test "a callee called with several numbers of arguments has unknown formals" =
  let cfg = sil_program () in
  let text =
    TextualOfSil.to_string ~lang:C ~filename:"arities.sil" (Tenv.create ()) cfg |> Option.value_exn
  in
  ignore ([%expect.output] : string) ;
  String.split_lines text
  |> List.filter ~f:(String.is_prefix ~prefix:"declare")
  |> List.iter ~f:print_endline ;
  ( match capture text with
  | Error errs ->
      pp_errors errs
  | Ok back ->
      let native = calls cfg in
      let back = calls back in
      List.iter back ~f:print_endline ;
      printf "same argument types as captured: %b@\n" (List.equal String.equal native back) ) ;
  [%expect
    {|
    declare __infer_skip(...) : int
    declare kr(...) : int
    declare takes(s: *int<char>) : int
    kr(int)
    kr(char*,int)
    __infer_skip(int)
    __infer_skip(char*,int)
    takes(char*)
    takes(char*)
    same argument types as captured: true
    |}]


(* struct S;  void* kr();
   void construct_twice(struct S* buf) {
     kr(buf);                   -- the argument has its own type: nothing is written
     new (buf) ...;             -- __placement_new(4, (void* )buf)
     new (buf, 0) ...;          -- __placement_new(4, (void* )buf, 0)
   }
   [__placement_new] is called with two numbers of arguments, so it has unknown formals. C converts
   its storage to [void*], the type the placement new models find it by, which the argument's own
   type [S*] would lose: the call writes it. The size, an [unsigned long] constant, writes it too;
   the [int] constant and [kr]'s argument read back with their own types and write none. *)
let%expect_test "an argument C converted keeps its type in the call" =
  let cfg = Cfg.create () in
  let pname = Procname.from_string_c_fun "construct_twice" in
  let s_ptr = Typ.mk_ptr (Typ.mk_struct (Typ.CStruct (QualifiedCppName.of_list ["S"]))) in
  Cfg.create_proc_desc cfg {(ProcAttributes.default sourcefile kr) with ret_type= StdTyp.void_star}
  |> ignore ;
  let pdesc =
    Cfg.create_proc_desc cfg
      { (ProcAttributes.default sourcefile pname) with
        is_defined= true
      ; formals= [(Mangled.from_string "buf", s_ptr, Annot.Item.empty)]
      ; ret_type= StdTyp.void }
  in
  let id n = Ident.create Ident.knormal n in
  let size = (Exp.Const (Cint (IntLit.of_int 4)), Typ.mk (Tint IULong)) in
  let storage = (Exp.Var (id 0), StdTyp.void_star) in
  let call ret callee args =
    Sil.Call ((id ret, StdTyp.void_star), Exp.Const (Cfun callee), args, loc, CallFlags.default)
  in
  let instrs =
    [ Sil.Load {id= id 0; e= Exp.Lvar (Pvar.mk (Mangled.from_string "buf") pname); typ= s_ptr; loc}
    ; call 1 kr [(Exp.Var (id 0), s_ptr)]
    ; call 2 kr [(Exp.Var (id 0), s_ptr)]
    ; call 3 BuiltinDecl.__placement_new [size; storage]
    ; call 4 BuiltinDecl.__placement_new [size; storage; (Exp.zero, StdTyp.int)] ]
  in
  let node kind instrs = Procdesc.create_node pdesc loc kind instrs in
  let start = node Start_node [] in
  let body = node (Stmt_node MethodBody) instrs in
  let exit = node Exit_node [] in
  Procdesc.set_start_node pdesc start ;
  Procdesc.set_exit_node pdesc exit ;
  Procdesc.node_set_succs pdesc start ~normal:[body] ~exn:[] ;
  Procdesc.node_set_succs pdesc body ~normal:[exit] ~exn:[] ;
  let text =
    TextualOfSil.to_string ~lang:C ~filename:"arities.sil" (Tenv.create ()) cfg |> Option.value_exn
  in
  ignore ([%expect.output] : string) ;
  String.split_lines text
  |> List.filter_map ~f:(fun line ->
      let line = String.strip line in
      Option.some_if
        ( String.is_prefix line ~prefix:"declare"
        || String.is_substring line ~substring:"kr("
        || String.is_substring line ~substring:"__placement_new(" )
        line )
  |> List.iter ~f:print_endline ;
  ( match capture text with
  | Error errs ->
      pp_errors errs
  | Ok back ->
      let native = calls cfg in
      let back = calls back in
      List.iter back ~f:print_endline ;
      printf "same argument types as captured: %b@\n" (List.equal String.equal native back) ) ;
  [%expect
    {|
    declare __placement_new(...) : *void
    declare kr(*S) : *void
    n1 = kr(n0) @?
    n2 = kr(n0) @?
    n3 = __placement_new(4 : int<unsigned long>, n0 : *void) @?
    n4 = __placement_new(4 : int<unsigned long>, n0 : *void, 0) @?
    kr(S*)
    kr(S*)
    __placement_new(unsigned long,void*)
    __placement_new(unsigned long,void*,int)
    same argument types as captured: true
    |}]


(* the type written after an argument is its type in the call, whether the callee's formals are
   unknown or declared; an argument without one keeps the type its formal or its expression gives
   it, and a module prints the written types back *)
let%expect_test "a written argument type is read as the argument's type in the call" =
  let text =
    {|
.source_language = "C"

declare kr(...) : int

declare takes(*int) : int

define caller(p: *int) : void {
  #entry:
      n0:*int = load &p
      n1 = kr(n0 : *void, 1)
      n2 = kr(n0, 1 : int<unsigned long>)
      n3 = takes(n0 : *void)
      n4 = takes(n0)
      ret null
}
|}
  in
  ( match TextualParser.parse_string textual_sourcefile text with
  | Error errs ->
      pp_errors errs
  | Ok module_ ->
      F.asprintf "%a" (Textual.Module.pp ~show_location:false) module_
      |> String.split_lines
      |> List.filter ~f:(fun line ->
          String.is_substring line ~substring:"= kr("
          || String.is_substring line ~substring:"= takes(" )
      |> List.iter ~f:(fun line -> print_endline (String.strip line)) ) ;
  ( match capture text with
  | Error errs ->
      pp_errors errs
  | Ok cfg ->
      List.iter (calls cfg) ~f:print_endline ) ;
  [%expect
    {|
    n1 = kr(n0 : *void, 1)
    n2 = kr(n0, 1 : int<unsigned long>)
    n3 = takes(n0 : *void)
    n4 = takes(n0)
    kr(void*,int)
    kr(int*,unsigned long)
    takes(void*)
    takes(int*)
    |}]

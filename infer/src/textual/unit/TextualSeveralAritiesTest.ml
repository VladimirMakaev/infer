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
   argument of a call reads back with its own type, as in the native capture. *)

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


let%expect_test "__placement_new keeps the declaration of a call" =
  (* control: its storage is found by its [void*] formal, which unknown formals would lose *)
  let cfg = Cfg.create () in
  let pname = Procname.from_string_c_fun "construct_twice" in
  let pdesc =
    Cfg.create_proc_desc cfg
      { (ProcAttributes.default sourcefile pname) with
        is_defined= true
      ; formals= [(Mangled.from_string "buf", StdTyp.void_star, Annot.Item.empty)]
      ; ret_type= StdTyp.void }
  in
  let id n = Ident.create Ident.knormal n in
  let size = (Exp.Const (Cint (IntLit.of_int 4)), Typ.mk (Tint IULong)) in
  let storage = (Exp.Var (id 0), StdTyp.void_star) in
  let new_ ret args =
    Sil.Call
      ( (id ret, StdTyp.void_star)
      , Exp.Const (Cfun BuiltinDecl.__placement_new)
      , args
      , loc
      , CallFlags.default )
  in
  let instrs =
    [ Sil.Load
        { id= id 0
        ; e= Exp.Lvar (Pvar.mk (Mangled.from_string "buf") pname)
        ; typ= StdTyp.void_star
        ; loc }
    ; new_ 1 [size; storage]
    ; new_ 2 [size; storage; (Exp.zero, StdTyp.int)] ]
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
  |> List.filter ~f:(String.is_prefix ~prefix:"declare")
  |> List.iter ~f:print_endline ;
  [%expect {| declare __placement_new(int<unsigned long>, *void, int) : *void |}]

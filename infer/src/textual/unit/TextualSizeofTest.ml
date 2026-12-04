(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

(* A SIL [Sizeof] in C, as in [malloc(sizeof(T))], is written [__sil_sizeof(<T>[, nbytes[,
   dynamic_length]])] and read back as the same [Sizeof]. It was printed as the type expression
   [<T>], which dropped [nbytes] and the dynamic length and which the verifier rejects outside the
   type builtins. *)

open! IStd
module F = Format

let printf fmt = F.kasprintf print_string fmt

let sourcefile = SourceFile.invalid __FILE__

let textual_sourcefile = Textual.SourceFile.create "sizeof.sil"

let loc = Location.dummy

let s_name = Typ.CStruct (QualifiedCppName.of_list ["S"])

let sizeof ?nbytes ?dynamic_length typ =
  Exp.Sizeof {typ; nbytes; dynamic_length; subtype= Subtype.exact; nullable= false}


(* f(n) { malloc(sizeof(int)); malloc(sizeof(struct S)); malloc(sizeof(char[n])) with and without
   a byte size } *)
let n = Ident.create Ident.knormal 0

let sizeofs =
  [ sizeof ~nbytes:4 StdTyp.int
  ; sizeof (Typ.mk_struct s_name)
  ; sizeof ~dynamic_length:(Exp.Var n) (Typ.mk_array ~stride:IntLit.one StdTyp.char)
  ; sizeof ~nbytes:1 ~dynamic_length:(Exp.Var n) (Typ.mk_array ~stride:IntLit.one StdTyp.char) ]


let sil_program tenv =
  Tenv.mk_struct tenv ~fields:[Struct.mk_field (Fieldname.make s_name "x") StdTyp.int] s_name
  |> ignore ;
  let cfg = Cfg.create () in
  let f = Procname.from_string_c_fun "f" and malloc = Procname.from_string_c_fun "malloc" in
  let attrs =
    { (ProcAttributes.default sourcefile f) with
      is_defined= true
    ; formals= [(Mangled.from_string "len", StdTyp.uint, Annot.Item.empty)]
    ; ret_type= StdTyp.void }
  in
  let pdesc = Cfg.create_proc_desc cfg attrs in
  let instrs =
    Sil.Load {id= n; e= Lvar (Pvar.mk (Mangled.from_string "len") f); typ= StdTyp.uint; loc}
    :: List.map sizeofs ~f:(fun size ->
        Sil.Call
          ( (Ident.create_fresh Ident.knormal, StdTyp.void_star)
          , Const (Cfun malloc)
          , [(size, StdTyp.uint)]
          , loc
          , CallFlags.default ) )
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


let call_args cfg =
  Cfg.fold_sorted cfg ~init:[] ~f:(fun acc pdesc ->
      Procdesc.fold_instrs pdesc ~init:acc ~f:(fun acc _node -> function
        | Sil.Call (_, _, args, _, _) ->
            List.rev_map args ~f:fst @ acc
        | _ ->
            acc ) )
  |> List.rev


let%expect_test "a C sizeof reads back as the same SIL Sizeof" =
  let tenv = Tenv.create () in
  let text =
    TextualOfSil.to_string ~lang:C ~filename:"sizeof.sil" tenv (sil_program tenv)
    |> Option.value_exn
  in
  ignore ([%expect.output] : string) ;
  String.split_lines text
  |> List.filter ~f:(String.is_substring ~substring:"malloc(")
  |> List.iter ~f:(fun line -> print_endline (String.strip line)) ;
  ( match capture text with
  | Error errs ->
      pp_errors errs
  | Ok back ->
      let back = call_args back in
      List.iter back ~f:(fun e ->
          printf "read back: %a@\n" (Exp.pp_diff ~print_types:true Pp.text) e ) ;
      printf "same Sizeof expressions as captured: %b@\n" (List.equal Exp.equal back sizeofs) ) ;
  [%expect
    {|
    declare malloc(int<unsigned int>) : *void
    n1 = malloc(__sil_sizeof(<int>, 4)) @?
    n2 = malloc(__sil_sizeof(<S>)) @?
    n3 = malloc(__sil_sizeof(<int<char>[]>, null, n0)) @?
    n4 = malloc(__sil_sizeof(<int<char>[]>, 1, n0)) @?
    read back: sizeof(t=int;nbytes=4;nullable=false)
    read back: sizeof(t=S;nullable=false)
    read back: sizeof(t=char[_*1];len=[n$0];nullable=false)
    read back: sizeof(t=char[_*1];nbytes=1;len=[n$0];nullable=false)
    same Sizeof expressions as captured: true
    |}]


let verify text =
  match capture text with Error errs -> pp_errors errs | Ok _ -> print_endline "ACCEPTED"


let%expect_test "the byte size of a sizeof is a constant" =
  verify
    {|
.source_language = "C"

declare malloc(int<unsigned long>) : *void

define f(k: int) : *void {
  #entry:
      n0:int = load &k
      n1 = malloc(__sil_sizeof(<int>, n0))
      ret n1
}
|} ;
  [%expect
    {|
    Textual: Type Error: expression n0 has type int, while an integer literal was expected in sizeof.sil at line 9, column 6
    Textual: Type Error: ident n1 is read before being written in sizeof.sil at line 10, column 6
    |}]


let%expect_test "a sizeof takes a type" =
  verify
    {|
.source_language = "C"

declare malloc(int<unsigned long>) : *void

define f() : *void {
  #entry:
      n1 = malloc(__sil_sizeof(4))
      ret n1
}
|} ;
  [%expect
    {|
    Textual: Type Error: expression 4 has type int, while the type of all types was expected in sizeof.sil at line 8, column 6
    Textual: Type Error: ident n1 is read before being written in sizeof.sil at line 9, column 6
    |}]


let%expect_test "a sizeof is passed for the formal type of its call site, no other integer is" =
  (* clang types the argument [sizeof(struct S)] as [S] at the call site, and the declaration made
     from the first call keeps that type for the other calls *)
  verify
    {|
.source_language = "C"

type S = {x: int}

declare malloc(S) : *void

define f(k: int) : *void {
  #entry:
      n0:int = load &k
      n1 = malloc(__sil_sizeof(<S>, 4))
      n2 = malloc(__sil_sizeof(<int>, 4))
      n3 = malloc(n0)
      ret n1
}
|} ;
  [%expect
    {| Textual: Type Error: expression n0 has type int, while a subtype of S was expected in sizeof.sil at line 13, column 6 |}]


let%expect_test "a sizeof is stored with the type it measures" =
  (* struct iovec iov = {.iov_len = sizeof(buf)} with char buf[40], as clang captures it *)
  verify
    {|
.source_language = "C"

define f() : void {
  local n: int<unsigned long>
  #entry:
      store &n <- __sil_sizeof(<int<char>[40]>, 40):int<char>[40]
      ret null
}
|} ;
  [%expect {| ACCEPTED |}]


let%expect_test "a stored sizeof reads back with the type it measures" =
  (* f() { size_t n = sizeof(char[40]); } as clang captures it: the Store has the measured type *)
  let f = Procname.from_string_c_fun "g" in
  let buf = Typ.mk_array ~length:(IntLit.of_int 40) ~stride:IntLit.one StdTyp.char in
  let captured_store =
    Sil.Store
      {e1= Lvar (Pvar.mk (Mangled.from_string "n") f); typ= buf; e2= sizeof ~nbytes:40 buf; loc}
  in
  let cfg = Cfg.create () in
  let n_local : ProcAttributes.var_data =
    { name= Mangled.from_string "n"
    ; typ= StdTyp.uint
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
    ; locals= [n_local]
    ; ret_type= StdTyp.void }
  in
  let pdesc = Cfg.create_proc_desc cfg attrs in
  let node kind instrs = Procdesc.create_node pdesc loc kind instrs in
  let start = node Start_node [] in
  let body = node (Stmt_node MethodBody) [captured_store] in
  let exit = node Exit_node [] in
  Procdesc.set_start_node pdesc start ;
  Procdesc.set_exit_node pdesc exit ;
  Procdesc.node_set_succs pdesc start ~normal:[body] ~exn:[] ;
  Procdesc.node_set_succs pdesc body ~normal:[exit] ~exn:[] ;
  let text =
    TextualOfSil.to_string ~lang:C ~filename:"sizeof.sil" (Tenv.create ()) cfg |> Option.value_exn
  in
  ignore ([%expect.output] : string) ;
  String.split_lines text
  |> List.filter ~f:(String.is_substring ~substring:"__sil_sizeof")
  |> List.iter ~f:(fun line -> print_endline (String.strip line)) ;
  ( match capture text with
  | Error errs ->
      pp_errors errs
  | Ok back ->
      Cfg.fold_sorted back ~init:() ~f:(fun () pdesc ->
          Procdesc.iter_instrs
            (fun _ instr ->
              match (instr, captured_store) with
              | Sil.Store {e1; typ; e2}, Sil.Store {e1= e1'; typ= typ'; e2= e2'} ->
                  printf "read back: %a@\nsame Store (address, type, value) as captured: %b@\n"
                    (Sil.pp_instr ~print_types:true Pp.text)
                    instr
                    (Exp.equal e1 e1' && Typ.equal typ typ' && Exp.equal e2 e2')
              | _ ->
                  () )
            pdesc ) ) ;
  [%expect
    {|
    store &n <- __sil_sizeof(<int<char>[40]>, 40):int<char>[40] @?
    read back: *&n:char[40*1]=sizeof(t=char[40*1];nbytes=40;nullable=false) [line -1]
    same Store (address, type, value) as captured: true
    |}]

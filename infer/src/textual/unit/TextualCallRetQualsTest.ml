(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

(* clang types a call by its expression: a call of a non-class type is a prvalue, with no top-level
   const, volatile or restrict, so [const int g()] is called as [int] while [g] keeps its qualified
   result. The call reads back with the call's type, not with the callee's qualified result. *)

open! IStd
module F = Format

let printf fmt = F.kasprintf print_string fmt

let file = SourceFile.create ~check_abs_path:false "f.c"

let fn = Procname.from_string_c_fun

let quals ~is_const ~is_volatile ~is_restrict =
  Typ.mk_type_quals_exhaustive ~is_const ~is_volatile ~is_restrict ~is_reference:false ()


let with_quals (typ : Typ.t) quals = {typ with quals}

let int = Typ.mk (Tint IInt)

let long = Typ.mk (Tint ILong)

let int_ptr = Typ.mk_ptr int

(* a callee: its result, and whether the file defines it (then its declaration is its definition) *)
let callees =
  [ (* [const int g(void)], declared *)
    (fn "g", with_quals int (quals ~is_const:true ~is_volatile:false ~is_restrict:false), false)
  ; (* [volatile int v(void)], declared *)
    (fn "v", with_quals int (quals ~is_const:false ~is_volatile:true ~is_restrict:false), false)
  ; (* [int *restrict p(void)], declared *)
    (fn "p", with_quals int_ptr (quals ~is_const:false ~is_volatile:false ~is_restrict:true), false)
  ; (* [const volatile long d(void) { ... }], defined in the file *)
    (fn "d", with_quals long (quals ~is_const:true ~is_volatile:true ~is_restrict:false), true)
  ; (* [int u(void)], declared: the control, nothing to drop *)
    (fn "u", int, false) ]


let unqualified (typ : Typ.t) = {typ with quals= Typ.mk_type_quals ()}

let sil_program () =
  let cfg = Cfg.create () in
  let loc = {(Location.none file) with line= 20; col= 1} in
  let caller = fn "caller" in
  let pdesc =
    Cfg.create_proc_desc cfg {(ProcAttributes.default file caller) with is_defined= true; loc}
  in
  let call (pname, ret, _) =
    Sil.Call
      ( (Ident.create_fresh Ident.knormal, unqualified ret)
      , Exp.Const (Cfun pname)
      , []
      , loc
      , CallFlags.default )
  in
  let link pdesc instrs =
    let node kind instrs = Procdesc.create_node pdesc loc kind instrs in
    let start = node Start_node [] in
    let body = node (Stmt_node MethodBody) instrs in
    let exit = node Exit_node [] in
    Procdesc.set_start_node pdesc start ;
    Procdesc.set_exit_node pdesc exit ;
    Procdesc.node_set_succs pdesc start ~normal:[body] ~exn:[] ;
    Procdesc.node_set_succs pdesc body ~normal:[exit] ~exn:[]
  in
  link pdesc (List.map callees ~f:call) ;
  List.iter callees ~f:(fun (pname, ret, defined) ->
      let callee =
        Cfg.create_proc_desc cfg
          {(ProcAttributes.default file pname) with is_defined= defined; loc; ret_type= ret}
      in
      if defined then link callee [] ) ;
  cfg


let capture textual_file text =
  let open IResult.Let_syntax in
  let* module_ = TextualParser.parse_string textual_file text in
  let* module_ = TextualParser.TextualFile.verify textual_file module_ |> Result.map_error ~f:snd in
  TextualParser.TextualFile.textual_to_sil textual_file module_
  |> Result.map ~f:(fun (({cfg} : TextualParser.TextualFile.sil), _) -> cfg)
  |> Result.map_error ~f:snd


let pp_quals fmt ({quals} : Typ.t) =
  let flags =
    List.filter_map
      [ (Typ.is_const quals, "const")
      ; (Typ.is_volatile quals, "volatile")
      ; (Typ.is_restrict quals, "restrict") ]
      ~f:(fun (has, name) -> Option.some_if has name)
  in
  F.pp_print_string fmt (if List.is_empty flags then "-" else String.concat ~sep:" " flags)


(* each call of [caller] with the qualifiers of its type, and each callee's result *)
let print_calls cfg =
  let caller = Procname.Hash.find cfg (fn "caller") in
  Procdesc.iter_instrs
    (fun _ instr ->
      match instr with
      | Sil.Call ((_, typ), Const (Cfun pname), _, _, _) ->
          let callee =
            Procname.Hash.find_opt cfg pname
            |> Option.value_map ~default:"no procedure" ~f:(fun pdesc ->
                F.asprintf "%a" pp_quals (Procdesc.get_ret_type pdesc) )
          in
          printf "call %a : %a (callee result: %s)@\n" Procname.pp pname pp_quals typ callee
      | _ ->
          () )
    caller


let%expect_test "a call has the type of its value, not the callee's qualified result" =
  let cfg = sil_program () in
  print_endline "native:" ;
  print_calls cfg ;
  let text =
    TextualOfSil.to_string ~lang:C ~sil_source_file:file ~filename:"f.sil" (Tenv.create ()) cfg
    |> Option.value_exn
  in
  let textual_file = Textual.SourceFile.create "f.sil" in
  ( match capture textual_file text with
  | Error errs ->
      List.iter errs ~f:(fun err -> printf "%a@\n" (TextualParser.pp_error textual_file) err)
  | Ok cfg ->
      print_endline "read back:" ;
      print_calls cfg ) ;
  [%expect
    {|
    native:
    call g : - (callee result: const)
    call v : - (callee result: volatile)
    call p : - (callee result: restrict)
    call d : - (callee result: const volatile)
    call u : - (callee result: -)
    read back:
    call g : - (callee result: const)
    call v : - (callee result: volatile)
    call p : - (callee result: restrict)
    call d : - (callee result: const volatile)
    call u : - (callee result: -)
    |}]

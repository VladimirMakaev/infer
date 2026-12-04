(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

(* Pulse runs the initializer of a global constant when the constant is read, and finds it by
   [Pvar.get_initializer_pname] of the global. For a static global, that name carries the CRC of the
   file defining it, which Textual does not print: the initializer came back as a procedure Pulse
   never finds, so the constant was not inlined after the round trip. *)

open! IStd
module F = Format

let source = SourceFile.create ~check_abs_path:false "dir/orig.c"

let int = StdTyp.int

let loc = Location.dummy

(* [static const int s = 1;] has a CRC in its initializer's name; [const int n = 2;] does not *)
let s =
  Pvar.mk_global ~translation_unit:source ~is_const:true ~is_static_global:true
    (Mangled.from_string "s")


let n = Pvar.mk_global ~translation_unit:source ~is_const:true (Mangled.from_string "n")

let add_proc cfg pname instrs =
  let attrs = {(ProcAttributes.default source pname) with is_defined= true; ret_type= int} in
  let pdesc = Cfg.create_proc_desc cfg attrs in
  let node kind instrs = Procdesc.create_node pdesc loc kind instrs in
  let start = node Start_node [] in
  let body = node (Stmt_node MethodBody) instrs in
  let exit = node Exit_node [] in
  Procdesc.set_start_node pdesc start ;
  Procdesc.set_exit_node pdesc exit ;
  Procdesc.node_set_succs pdesc start ~normal:[body] ~exn:[] ;
  Procdesc.node_set_succs pdesc body ~normal:[exit] ~exn:[]


let initializer_of pvar = Pvar.get_initializer_pname pvar |> Option.value_exn

let sil_program () =
  let cfg = Cfg.create () in
  let init pvar value =
    add_proc cfg (initializer_of pvar) [Sil.Store {e1= Lvar pvar; typ= int; e2= Exp.int value; loc}]
  in
  init s (IntLit.of_int 1) ;
  init n (IntLit.of_int 2) ;
  (* a C function with the initializer prefix but no such global keeps its plain name *)
  add_proc cfg (Procname.from_string_c_fun (Config.clang_initializer_prefix ^ "missing")) [] ;
  add_proc cfg (Procname.from_string_c_fun "f")
    (List.map [s; n] ~f:(fun pvar ->
         Sil.Load {id= Ident.create_fresh Ident.knormal; e= Lvar pvar; typ= int; loc} ) ) ;
  cfg


let capture text =
  let sourcefile = Textual.SourceFile.create "init.sil" in
  let open IResult.Let_syntax in
  let* module_ = TextualParser.parse_string sourcefile text in
  let* module_ = TextualParser.TextualFile.verify sourcefile module_ |> Result.map_error ~f:snd in
  TextualParser.TextualFile.textual_to_sil sourcefile module_
  |> Result.map ~f:(fun (({cfg} : TextualParser.TextualFile.sil), _) -> cfg)
  |> Result.map_error ~f:snd


let procnames cfg =
  Cfg.fold_sorted cfg ~init:[] ~f:(fun acc pdesc -> Procdesc.get_proc_name pdesc :: acc)
  |> List.sort ~compare:Procname.compare


let read_globals cfg =
  Cfg.fold_sorted cfg ~init:[] ~f:(fun acc pdesc ->
      Procdesc.fold_instrs pdesc ~init:acc ~f:(fun acc _node -> function
        | Sil.Load {e= Lvar pvar} when Pvar.is_global pvar ->
            pvar :: acc
        | _ ->
            acc ) )


let%expect_test "the initializer of a static global keeps the name Pulse looks it up by" =
  let cfg = sil_program () in
  let text =
    TextualOfSil.to_string ~lang:C ~filename:"init.sil" (Tenv.create ()) cfg |> Option.value_exn
  in
  ignore ([%expect.output] : string) ;
  match capture text with
  | Error errs ->
      List.iter errs ~f:(fun err ->
          F.printf "%a@\n" (TextualParser.pp_error (Textual.SourceFile.create "init.sil")) err )
  | Ok back ->
      let pp_names names =
        List.iter names ~f:(fun pname -> F.printf "  %s@\n" (Procname.to_unique_id pname))
      in
      F.printf "captured:@\n" ;
      pp_names (procnames cfg) ;
      F.printf "read back:@\n" ;
      pp_names (procnames back) ;
      List.iter (read_globals back) ~f:(fun global ->
          F.printf "initializer of %a found: %b@\n" (Pvar.pp Pp.text) global
            (List.mem (procnames back) (initializer_of global) ~equal:Procname.equal) ) ;
      [%expect
        {|
        captured:
          __infer_globals_initializer_missing
          __infer_globals_initializer_n
          __infer_globals_initializer_s{838c3bb26c25d5f34bde68cb049b4f3a}
          f
        read back:
          __infer_globals_initializer_missing
          __infer_globals_initializer_n
          __infer_globals_initializer_s{838c3bb26c25d5f34bde68cb049b4f3a}
          f
        initializer of &#GB<dir/orig.c>$n found: true
        initializer of &#GB<dir/orig.c>$s found: true
        |}]

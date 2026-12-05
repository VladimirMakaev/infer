(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

(* The clang frontend names a local variable after the position of its declaration: [x] is
   [Mangled.mangled "x" crc]. That tells apart two locals of the same name declared in different
   scopes, and Pulse identifies program variables by that full name. Reading the Textual of a C
   procedure back gives each local its full name again, keeps two locals of the same name apart, and
   leaves a local without a mangled part plain. *)

open! IStd
module F = Format

let sourcefile = SourceFile.create ~check_abs_path:false "locals.c"

let loc = Location.none sourcefile

(* the locals and the program variables stored to, with their full names *)
let print_names pdesc =
  F.printf "%a: locals" Procname.pp (Procdesc.get_proc_name pdesc) ;
  List.iter (Procdesc.get_locals pdesc) ~f:(fun ({name} : ProcAttributes.var_data) ->
      F.printf " %s" (Mangled.to_string_full name) ) ;
  F.printf "; stores" ;
  Procdesc.iter_instrs
    (fun _ (instr : Sil.instr) ->
      match instr with
      | Store {e1= Lvar pvar; e2= Const (Cint i)} ->
          F.printf " %s=%a" (Mangled.to_string_full (Pvar.get_name pvar)) IntLit.pp i
      | _ ->
          () )
    pdesc ;
  F.printf "@\n"


let read_back textual_file text =
  match TextualParser.parse_string textual_file text with
  | Error _ ->
      print_endline "syntax error"
  | Ok module_ -> (
    match TextualParser.TextualFile.translate_keeping_procs textual_file module_ with
    | Error _ ->
        print_endline "rejected"
    | Ok {sil= {cfg}} ->
        Cfg.iter_sorted cfg ~f:print_names )


(* a procedure that stores [i] into the [i]-th of its [locals] (name, clang's mangled part) *)
let add_proc cfg pname locals =
  let locals =
    List.map locals ~f:(fun (name, mangled) ->
        match mangled with Some m -> Mangled.mangled name m | None -> Mangled.from_string name )
  in
  let attrs =
    { (ProcAttributes.default sourcefile pname) with
      is_defined= true
    ; ret_type= StdTyp.void
    ; loc
    ; locals=
        List.map locals ~f:(fun name ->
            { ProcAttributes.name
            ; typ= StdTyp.int
            ; modify_in_block= false
            ; is_constexpr= false
            ; is_declared_unused= false
            ; is_empty_pod_reference_only= false
            ; is_structured_binding= false
            ; has_cleanup_attribute= false
            ; tmp_id= None } ) }
  in
  let pdesc = Cfg.create_proc_desc cfg attrs in
  let node kind instrs = Procdesc.create_node pdesc loc kind instrs in
  let stores =
    List.mapi locals ~f:(fun i name ->
        Sil.Store
          {e1= Exp.Lvar (Pvar.mk name pname); typ= StdTyp.int; e2= Exp.int (IntLit.of_int i); loc} )
  in
  let start = node Start_node [] in
  let exit = node Exit_node [] in
  let body = node (Stmt_node MethodBody) stores in
  Procdesc.set_start_node pdesc start ;
  Procdesc.set_exit_node pdesc exit ;
  Procdesc.node_set_succs pdesc start ~normal:[body] ~exn:[] ;
  Procdesc.node_set_succs pdesc body ~normal:[exit] ~exn:[]


let%expect_test "locals keep clang's names, two locals of one name stay apart" =
  let cfg = Cfg.create () in
  add_proc cfg (Procname.from_string_c_fun "f")
    [ ("x", Some "6a2b13ee7a2a3bfe0b4ac0ec3f8aef33")
    ; ("x", Some "0c8d61b0f2d30b2d4ddf95ddd96e4f31")
    ; ("tmp", None) ] ;
  F.printf "native:@\n" ;
  Cfg.iter_sorted cfg ~f:print_names ;
  ( match TextualOfSil.to_string ~lang:C ~filename:"locals.sil" (Tenv.create ()) cfg with
  | None ->
      print_endline "no textual"
  | Some text ->
      F.printf "round trip:@\n" ;
      read_back (Textual.SourceFile.create "locals.sil") text ) ;
  F.print_flush () ;
  [%expect
    {|
    native:
    f: locals x{x{6a2b13ee7a2a3bfe0b4ac0ec3f8aef33}} x{x{0c8d61b0f2d30b2d4ddf95ddd96e4f31}} tmp; stores x{x{6a2b13ee7a2a3bfe0b4ac0ec3f8aef33}}=0 x{x{0c8d61b0f2d30b2d4ddf95ddd96e4f31}}=1 tmp=2
    round trip:
    f: locals x{x{6a2b13ee7a2a3bfe0b4ac0ec3f8aef33}} x{x{0c8d61b0f2d30b2d4ddf95ddd96e4f31}} tmp; stores x{x{6a2b13ee7a2a3bfe0b4ac0ec3f8aef33}}=0 x{x{0c8d61b0f2d30b2d4ddf95ddd96e4f31}}=1 tmp=2
    |}]

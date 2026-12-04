(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

(* The clang frontend names a source parameter with its position among them: [x] is
   [Mangled.mangled "x" "0"]. Pulse orders and identifies program variables by that full name. The
   Textual of a C procedure prints plain names; reading it back gives the source parameters their
   position again, and leaves [this] and the return parameter plain, as clang does. *)

open! IStd
module F = Format

let sourcefile = SourceFile.create ~check_abs_path:false "params.c"

let loc = Location.none sourcefile

(* the formals and the program variables of the instructions, with their full names *)
let print_names pdesc =
  F.printf "%a: formals" Procname.pp (Procdesc.get_proc_name pdesc) ;
  List.iter (Procdesc.get_formals pdesc) ~f:(fun (name, _, _) ->
      F.printf " %s" (Mangled.to_string_full name) ) ;
  F.printf "; uses" ;
  Procdesc.iter_instrs
    (fun _ (instr : Sil.instr) ->
      match instr with
      | Load {e= Lvar pvar} ->
          F.printf " %s" (Mangled.to_string_full (Pvar.get_name pvar))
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


(* a procedure that loads each of its [formals] (name, clang's mangled part) *)
let add_proc cfg pname formals =
  let formals =
    List.map formals ~f:(fun (name, mangled) ->
        ( (match mangled with Some m -> Mangled.mangled name m | None -> Mangled.from_string name)
        , StdTyp.int ) )
  in
  let attrs =
    { (ProcAttributes.default sourcefile pname) with
      is_defined= true
    ; ret_type= StdTyp.void
    ; loc
    ; formals= List.map formals ~f:(fun (name, typ) -> (name, typ, Annot.Item.empty)) }
  in
  let pdesc = Cfg.create_proc_desc cfg attrs in
  let node kind instrs = Procdesc.create_node pdesc loc kind instrs in
  let loads =
    List.map formals ~f:(fun (name, typ) ->
        Sil.Load {id= Ident.create_fresh Ident.knormal; e= Exp.Lvar (Pvar.mk name pname); typ; loc} )
  in
  let start = node Start_node [] in
  let exit = node Exit_node [] in
  let body = node (Stmt_node MethodBody) loads in
  Procdesc.set_start_node pdesc start ;
  Procdesc.set_exit_node pdesc exit ;
  Procdesc.node_set_succs pdesc start ~normal:[body] ~exn:[] ;
  Procdesc.node_set_succs pdesc body ~normal:[exit] ~exn:[]


let%expect_test "source parameters keep clang's names, this stays plain" =
  Ident.NameGenerator.reset () ;
  let cfg = Cfg.create () in
  add_proc cfg (Procname.from_string_c_fun "f") [("x", Some "0"); ("y", Some "1")] ;
  add_proc cfg (Procname.from_string_c_fun "m") [("this", None); ("a", Some "0")] ;
  F.printf "native:@\n" ;
  Cfg.iter_sorted cfg ~f:print_names ;
  ( match TextualOfSil.to_string ~lang:C ~filename:"params.sil" (Tenv.create ()) cfg with
  | None ->
      print_endline "no textual"
  | Some text ->
      F.printf "round trip:@\n" ;
      read_back (Textual.SourceFile.create "params.sil") text ) ;
  F.print_flush () ;
  Ident.NameGenerator.reset () ;
  [%expect
    {|
    native:
    f: formals x{x{0}} y{y{1}}; uses x{x{0}} y{y{1}}
    m: formals this a{a{0}}; uses this a{a{0}}
    round trip:
    f: formals x{x{0}} y{y{1}}; uses x{x{0}} y{y{1}}
    m: formals this a{a{0}}; uses this a{a{0}}
    |}]

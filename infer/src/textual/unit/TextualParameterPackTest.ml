(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

(* clang gives every element of a C++ parameter pack the same name and tells the formals apart by
   the mangled part of their names, the parameter index. Read back from Textual, each formal is the
   same SIL variable as natively, and the code that uses it still uses that one. *)

open! IStd
module F = Format

let sourcefile = SourceFile.create ~check_abs_path:false "pack.cpp"

let textual_sourcefile = Textual.SourceFile.create "pack.sil"

let loc = Location.none sourcefile

(* [int sum(int ts...)] reading its three formals in reverse order: sum(ts{0}, ts{1}, ts{2}) *)
let add_proc cfg =
  let pname = Procname.from_string_c_fun "sum" in
  let formal i = Mangled.mangled "ts" (Int.to_string i) in
  let attrs =
    { (ProcAttributes.default sourcefile pname) with
      is_defined= true
    ; formals= List.init 3 ~f:(fun i -> (formal i, StdTyp.int, Annot.Item.empty))
    ; ret_type= StdTyp.int
    ; loc }
  in
  let pdesc = Cfg.create_proc_desc cfg attrs in
  let load i =
    let id = Ident.create_fresh Ident.knormal in
    (id, Sil.Load {id; e= Exp.Lvar (Pvar.mk (formal i) pname); typ= StdTyp.int; loc})
  in
  let loads = List.map [2; 1; 0] ~f:load in
  let sum =
    List.map loads ~f:(fun (id, _) -> Exp.Var id)
    |> List.reduce_exn ~f:(fun a b -> Exp.BinOp (PlusA None, a, b))
  in
  let ret = Sil.Store {e1= Exp.Lvar (Pvar.get_ret_pvar pname); typ= StdTyp.int; e2= sum; loc} in
  let start = Procdesc.create_node pdesc loc Start_node [] in
  let exit = Procdesc.create_node pdesc loc Exit_node [] in
  let body =
    Procdesc.create_node pdesc loc (Stmt_node MethodBody) (List.map loads ~f:snd @ [ret])
  in
  Procdesc.set_start_node pdesc start ;
  Procdesc.set_exit_node pdesc exit ;
  Procdesc.node_set_succs pdesc start ~normal:[body] ~exn:[] ;
  Procdesc.node_set_succs pdesc body ~normal:[exit] ~exn:[]


(* the formals, then the variables the loads read, in order, by their full SIL names *)
let print_proc pdesc =
  let formals =
    Procdesc.get_pvar_formals pdesc
    |> List.map ~f:(fun (pvar, _) -> Mangled.to_string_full (Pvar.get_name pvar))
  in
  let loaded =
    Procdesc.fold_instrs pdesc ~init:[] ~f:(fun acc _ instr ->
        match (instr : Sil.instr) with
        | Load {e= Lvar pvar} ->
            Mangled.to_string_full (Pvar.get_name pvar) :: acc
        | _ ->
            acc )
    |> List.rev
  in
  F.printf "formals %s; loads %s@\n" (String.concat ~sep:" " formals)
    (String.concat ~sep:" " loaded)


let%expect_test "the formals of a parameter pack keep apart through the round trip" =
  Ident.NameGenerator.reset () ;
  let cfg = Cfg.create () in
  add_proc cfg ;
  F.printf "native:     " ;
  Cfg.iter_sorted cfg ~f:print_proc ;
  ( match TextualOfSil.to_string ~lang:C ~filename:"pack.sil" (Tenv.create ()) cfg with
  | None ->
      F.printf "no textual@\n"
  | Some text -> (
      String.split_lines text
      |> List.filter ~f:(fun line ->
          String.is_prefix line ~prefix:"define" || String.is_substring line ~substring:"= load" )
      |> List.iter ~f:(fun line -> F.printf "%s@\n" (String.strip line)) ;
      F.printf "round trip: " ;
      match TextualParser.parse_string textual_sourcefile text with
      | Error _ ->
          F.printf "syntax error@\n"
      | Ok module_ -> (
        match TextualParser.TextualFile.translate_keeping_procs textual_sourcefile module_ with
        | Error (_, errs) ->
            List.iter errs ~f:(F.printf "%a@\n" (TextualParser.pp_error textual_sourcefile))
        | Ok {sil= {cfg}; declared} ->
            List.iter declared ~f:(fun (_, errs) ->
                List.iter errs ~f:(F.printf "%a@\n" (TextualParser.pp_error textual_sourcefile)) ) ;
            Cfg.iter_sorted cfg ~f:print_proc ) ) ) ;
  F.print_flush () ;
  Ident.NameGenerator.reset () ;
  [%expect
    {|
    native:     formals ts{ts{0}} ts{ts{1}} ts{ts{2}}; loads ts{ts{2}} ts{ts{1}} ts{ts{0}}
    define sum(ts: int, `ts{1}`: int, `ts{2}`: int) : int {
    n0:int = load &`ts{2}` @?
    n1:int = load &`ts{1}` @?
    n2:int = load &ts @?
    round trip: formals ts{ts{0}} ts{ts{1}} ts{ts{2}}; loads ts{ts{2}} ts{ts{1}} ts{ts{0}}
    |}]

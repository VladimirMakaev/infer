(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

(* The clang frontend names a static local [f.buf], after its function, and the analyses show the
   part after the last dot ([Pvar.get_simplified_name]: BufferOverrun's "Global `buf[*]`", impurity,
   starvation). A Textual name turns every dot into [::], so a static local read back as [f::buf]
   was shown with its function. The reader turns the last [::] of a static local back into the dot;
   other globals keep their [::] (a C++ namespace). *)

open! IStd
module F = Format

let source = SourceFile.create ~check_abs_path:false "dir/locals.cpp"

let int_array n = Typ.mk_array ~length:(IntLit.of_int n) ~stride:(IntLit.of_int 4) StdTyp.int

(* [static int buf[8]] in [f], [static int m] in [ns::g], [static int x] in [op:], and the namespace
   global [ns::counter] *)
let static_local name =
  Pvar.mk_global ~translation_unit:source ~is_static_local:true ~is_static_global:true
    (Mangled.from_string name)


let buf = static_local "f.buf"

let m = static_local "ns::g.m"

(* a function name ending in [:] (an Objective-C selector): written [op:::x], its dot is the last
   [::] counting overlaps *)
let x = static_local "op:.x"

let counter = Pvar.mk_global ~translation_unit:source (Mangled.from_string "ns::counter")

let add_proc cfg name ~globals loads =
  let pname = Procname.from_string_c_fun name in
  let attrs =
    {(ProcAttributes.default source pname) with is_defined= true; ret_type= StdTyp.void}
  in
  let pdesc = Cfg.create_proc_desc cfg attrs in
  List.iter globals ~f:(fun (pvar, typ) -> Procdesc.add_global pdesc pvar typ) ;
  let instrs =
    List.map loads ~f:(fun (e, typ) ->
        Sil.Load {id= Ident.create_fresh Ident.knormal; e; typ; loc= Location.dummy} )
  in
  let node kind instrs = Procdesc.create_node pdesc Location.dummy kind instrs in
  let start = node Start_node [] in
  let body = node (Stmt_node MethodBody) instrs in
  let exit = node Exit_node [] in
  Procdesc.set_start_node pdesc start ;
  Procdesc.set_exit_node pdesc exit ;
  Procdesc.node_set_succs pdesc start ~normal:[body] ~exn:[] ;
  Procdesc.node_set_succs pdesc body ~normal:[exit] ~exn:[]


let sil_program () =
  let cfg = Cfg.create () in
  add_proc cfg "f" ~globals:[(buf, int_array 8)] [(Exp.Lindex (Lvar buf, Exp.one), StdTyp.int)] ;
  add_proc cfg "ns::g" ~globals:[] [(Exp.Lvar m, StdTyp.int)] ;
  add_proc cfg "op:" ~globals:[] [(Exp.Lvar x, StdTyp.int)] ;
  add_proc cfg "h" ~globals:[] [(Exp.Lvar counter, StdTyp.int)] ;
  cfg


let capture text =
  let sourcefile = Textual.SourceFile.create "locals.sil" in
  let open IResult.Let_syntax in
  let* module_ = TextualParser.parse_string sourcefile text in
  let* module_ = TextualParser.TextualFile.verify sourcefile module_ |> Result.map_error ~f:snd in
  TextualParser.TextualFile.textual_to_sil sourcefile module_
  |> Result.map ~f:(fun (({cfg} : TextualParser.TextualFile.sil), _) -> cfg)
  |> Result.map_error ~f:snd


(* the globals each procedure loads, with the name the analyses show *)
let print_loaded_globals side cfg =
  Cfg.fold_sorted cfg ~init:() ~f:(fun () pdesc ->
      Procdesc.iter_instrs
        (fun _ (instr : Sil.instr) ->
          match instr with
          | Load {e= Lvar pvar | Lindex (Lvar pvar, _)} when Pvar.is_global pvar ->
              F.printf "%s %a: %s, shown %s@\n" side Procname.pp (Procdesc.get_proc_name pdesc)
                (Pvar.to_string pvar) (Pvar.get_simplified_name pvar)
          | _ ->
              () )
        pdesc )


let%expect_test "a static local is read back with its clang name" =
  let cfg = sil_program () in
  let text =
    TextualOfSil.to_string ~lang:C ~sil_source_file:source ~filename:"locals.sil" (Tenv.create ())
      cfg
    |> Option.value_exn
  in
  ignore ([%expect.output] : string) ;
  print_loaded_globals "native" cfg ;
  F.print_flush () ;
  String.split_lines text
  |> List.filter ~f:(String.is_prefix ~prefix:"global ")
  |> List.iter ~f:print_endline ;
  ( match capture text with
  | Error errs ->
      List.iter errs ~f:(fun err ->
          F.printf "rejected: %a@\n"
            (TextualParser.pp_error (Textual.SourceFile.create "locals.sil"))
            err )
  | Ok cfg' ->
      print_loaded_globals "back" cfg' ) ;
  [%expect
    {|
    native f: f.buf, shown buf
    native ns::g: ns::g.m, shown m
    native h: ns::counter, shown ns::counter
    native op:: op:.x, shown x
    global f::buf: .translation_unit = "dir/locals.cpp" .static_local .static_global int[8]
    global ns::counter: .translation_unit = "dir/locals.cpp" int
    global ns::g::m: .translation_unit = "dir/locals.cpp" .static_local .static_global int
    global op:::x: .translation_unit = "dir/locals.cpp" .static_local .static_global int
    back f: f.buf, shown buf
    back ns::g: ns::g.m, shown m
    back h: ns::counter, shown ns::counter
    back op:: op:.x, shown x
    |}]

(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

(* The clang frontend records in [ProcAttributes.globals] the declared type of each global array or
   struct a procedure names. BufferOverrun reads it to see a global array as an array, whose
   elements are weak cells with symbolic values: without it, [if (g[1] > 6) a[g[1]] = 0] bounds the
   second read of [g[1]] by the first, as for a scalar. Read back from Textual, each procedure gets
   the same [globals], and the global is declared with its type instead of [void]. A scalar global,
   which [globals] does not record, is declared with the type it is loaded and stored with. *)

open! IStd
module F = Format

let source = SourceFile.create ~check_abs_path:false "dir/globals.c"

let a_name = Typ.CStruct (QualifiedCppName.of_list ["A"])

let int_array n = Typ.mk_array ~length:(IntLit.of_int n) ~stride:(IntLit.of_int 4) StdTyp.int

(* [lookup] is a global array, [counts] a global struct, [scalar] a global int: the frontend records
   no type for a scalar in [globals] *)
let lookup =
  Pvar.mk_global ~translation_unit:source ~is_static_global:true (Mangled.from_string "lookup")


let counts = Pvar.mk_global ~translation_unit:source (Mangled.from_string "counts")

let scalar = Pvar.mk_global ~translation_unit:source (Mangled.from_string "scalar")

let two_types = Pvar.mk_global ~translation_unit:source (Mangled.from_string "two_types")

(* an array of pointers, whose type Textual prints in parentheses *)
let pointers =
  Pvar.mk_global ~translation_unit:source ~is_static_global:true (Mangled.from_string "pointers")


let tenv () =
  let tenv = Tenv.create () in
  Tenv.mk_struct tenv ~source_file:source
    ~fields:[Struct.mk_field (Fieldname.make a_name "n") StdTyp.int]
    a_name
  |> ignore ;
  tenv


let add_proc ?pname cfg name ~globals loads =
  let pname = Option.value pname ~default:(Procname.from_string_c_fun name) in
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
  let elem = Exp.Lindex (Lvar lookup, Exp.one) in
  add_proc cfg "read_lookup_twice"
    ~globals:[(lookup, int_array 4)]
    [(elem, StdTyp.int); (elem, StdTyp.int)] ;
  add_proc cfg "read_counts"
    ~globals:[(counts, Typ.mk_struct a_name)]
    [ ( Exp.Lfield
          ({exp= Lvar counts; is_implicit= false}, Fieldname.make a_name "n", Typ.mk_struct a_name)
      , StdTyp.int ) ] ;
  add_proc cfg "read_both"
    ~globals:[(counts, Typ.mk_struct a_name); (lookup, int_array 4)]
    [ (elem, StdTyp.int)
    ; ( Exp.Lfield
          ({exp= Lvar counts; is_implicit= false}, Fieldname.make a_name "n", Typ.mk_struct a_name)
      , StdTyp.int ) ] ;
  add_proc cfg "read_scalar" ~globals:[] [(Exp.Lvar scalar, StdTyp.int)] ;
  (* [two_types] is loaded as an int and as a char: it stays [void] *)
  add_proc cfg "read_two_types_int" ~globals:[] [(Exp.Lvar two_types, StdTyp.int)] ;
  add_proc cfg "read_two_types_char" ~globals:[] [(Exp.Lvar two_types, Typ.mk (Tint IChar))] ;
  add_proc cfg "read_pointers"
    ~globals:
      [ ( pointers
        , Typ.mk_array ~length:(IntLit.of_int 2) ~stride:(IntLit.of_int 8) (Typ.mk_ptr StdTyp.int)
        ) ]
    [(Exp.Lindex (Lvar pointers, Exp.one), Typ.mk_ptr StdTyp.int)] ;
  (* the initializer of [lookup] defines it: the frontend records nothing *)
  add_proc cfg "init"
    ~pname:(Option.value_exn (Pvar.get_initializer_pname lookup))
    ~globals:[]
    [(Exp.Lindex (Lvar lookup, Exp.zero), StdTyp.int)] ;
  cfg


let capture text =
  let sourcefile = Textual.SourceFile.create "globals.sil" in
  let open IResult.Let_syntax in
  let* module_ = TextualParser.parse_string sourcefile text in
  let* module_ = TextualParser.TextualFile.verify sourcefile module_ |> Result.map_error ~f:snd in
  TextualParser.TextualFile.textual_to_sil sourcefile module_
  |> Result.map ~f:(fun (({cfg} : TextualParser.TextualFile.sil), _) -> cfg)
  |> Result.map_error ~f:snd


let pp_globals fmt pdesc =
  let globals =
    List.sort (Procdesc.get_globals pdesc) ~compare:(fun (p1, _) (p2, _) -> Pvar.compare p1 p2)
  in
  F.fprintf fmt "%a: [%a]" Procname.pp (Procdesc.get_proc_name pdesc)
    (Pp.semicolon_seq (fun fmt (pvar, typ) ->
         F.fprintf fmt "%a:%a" (Pvar.pp Pp.text) pvar (Typ.pp_full Pp.text) typ ) )
    globals


let%expect_test
    "each procedure gets back the declared types of the global arrays and structs it names" =
  let cfg = sil_program () in
  let text =
    TextualOfSil.to_string ~lang:C ~sil_source_file:source ~filename:"globals.sil" (tenv ()) cfg
    |> Option.value_exn
  in
  ignore ([%expect.output] : string) ;
  Cfg.fold_sorted cfg ~init:() ~f:(fun () pdesc -> F.printf "native %a@\n" pp_globals pdesc) ;
  String.split_lines text
  |> List.filter ~f:(String.is_prefix ~prefix:"global ")
  |> List.iter ~f:print_endline ;
  ( match capture text with
  | Error errs ->
      List.iter errs ~f:(fun err ->
          F.printf "rejected: %a@\n"
            (TextualParser.pp_error (Textual.SourceFile.create "globals.sil"))
            err )
  | Ok cfg' ->
      Cfg.fold_sorted cfg' ~init:() ~f:(fun () pdesc -> F.printf "back %a@\n" pp_globals pdesc) ) ;
  [%expect
    {|
    native __infer_globals_initializer_lookup: []
    native read_both: [&#GB<dir/globals.c>$counts:A; &#GB<dir/globals.c>$lookup:int[4*4]]
    native read_counts: [&#GB<dir/globals.c>$counts:A]
    native read_lookup_twice: [&#GB<dir/globals.c>$lookup:int[4*4]]
    native read_pointers: [&#GB<dir/globals.c>$pointers:int*[2*8]]
    native read_scalar: []
    native read_two_types_char: []
    native read_two_types_int: []
    global counts: .translation_unit = "dir/globals.c" A
    global lookup: .translation_unit = "dir/globals.c" .static_global int[4]
    global pointers: .translation_unit = "dir/globals.c" .static_global (*int)[2]
    global scalar: .translation_unit = "dir/globals.c" int
    global two_types: .translation_unit = "dir/globals.c" void
    back __infer_globals_initializer_lookup: []
    back read_both: [&#GB<dir/globals.c>$counts:A; &#GB<dir/globals.c>$lookup:int[4*4]]
    back read_counts: [&#GB<dir/globals.c>$counts:A]
    back read_lookup_twice: [&#GB<dir/globals.c>$lookup:int[4*4]]
    back read_pointers: [&#GB<dir/globals.c>$pointers:int*[2*8]]
    back read_scalar: []
    back read_two_types_char: []
    back read_two_types_int: []
    |}]


let%expect_test "the address of a global array of rows is a pointer to its first row" =
  (* [global_2d_arr], declared [void] before, is now [int[3][5]]: passed where an [int[3]*] is
     expected, it decays as in C *)
  let text =
    {|
.source_language = "C"

global grid: .static_global .constant_array int[3][5]

declare first(*int[3]) : int

declare cell(*int) : int

define use_grid() : int {
  #entry:
      n0 = first(&grid)
      n1 = cell(&grid[1])
      ret n1
}
|}
  in
  ( match capture text with
  | Error errs ->
      List.iter errs ~f:(fun err ->
          F.printf "rejected: %a@\n"
            (TextualParser.pp_error (Textual.SourceFile.create "globals.sil"))
            err )
  | Ok cfg ->
      Cfg.fold_sorted cfg ~init:() ~f:(fun () pdesc ->
          F.printf "captured %a@\n" Procname.pp (Procdesc.get_proc_name pdesc) ) ) ;
  [%expect {|
    captured cell
    captured first
    captured use_grid
    |}]


let%expect_test "an array of rows does not decay to a pointer to another element type" =
  let text =
    {|
.source_language = "C"

global grid: int[3][5]

declare first_float(*float[3]) : int

define use_grid() : int {
  #entry:
      n0 = first_float(&grid)
      ret n0
}
|}
  in
  ( match capture text with
  | Error errs ->
      List.iter errs ~f:(fun err ->
          F.printf "rejected: %a@\n"
            (TextualParser.pp_error (Textual.SourceFile.create "globals.sil"))
            err )
  | Ok _ ->
      F.printf "captured@\n" ) ;
  [%expect
    {| rejected: Textual: Type Error: expression &grid has type *int[3][5], while a subtype of *float[3] was expected in globals.sil at line 10, column 24 |}]

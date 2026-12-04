(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

(* A global variable of captured C code keeps its SIL [Global_var] record through the Textual
   conversion: the translation unit it is defined in and its flags. Analyses read them (Starvation
   keys a global lock by its translation unit), so a re-captured program must get back the same
   [Pvar], not a bare name. *)

open! IStd
module F = Format

let source = SourceFile.create ~check_abs_path:false "dir/orig.c"

let int = StdTyp.int

(* [g] is defined in dir/orig.c with flags that are not the defaults; [e] is extern (no translation
   unit) with default flags; [l] is a function-static local with the other flags *)
let g =
  Pvar.mk_global ~translation_unit:source ~is_const:true ~is_static_global:true ~is_pod:false
    ~is_constant_array:true ~is_volatile:true (Mangled.from_string "g")


let e = Pvar.mk_global (Mangled.from_string "e")

let l =
  Pvar.mk_global ~translation_unit:source ~is_constexpr:true ~is_ice:true ~is_static_local:true
    ~is_weak:true ~is_thread_local:true (Mangled.from_string "l_static")


let globals = [g; e; l]

let sil_program () =
  let cfg = Cfg.create () in
  let pname = Procname.from_string_c_fun "f" in
  let attrs = {(ProcAttributes.default source pname) with is_defined= true; ret_type= int} in
  let pdesc = Cfg.create_proc_desc cfg attrs in
  let loads =
    List.map globals ~f:(fun pvar ->
        Sil.Load {id= Ident.create_fresh Ident.knormal; e= Lvar pvar; typ= int; loc= Location.dummy} )
  in
  let node kind instrs = Procdesc.create_node pdesc Location.dummy kind instrs in
  let start = node Start_node [] in
  let body = node (Stmt_node MethodBody) loads in
  let exit = node Exit_node [] in
  Procdesc.set_start_node pdesc start ;
  Procdesc.set_exit_node pdesc exit ;
  Procdesc.node_set_succs pdesc start ~normal:[body] ~exn:[] ;
  Procdesc.node_set_succs pdesc body ~normal:[exit] ~exn:[] ;
  cfg


let capture text =
  let sourcefile = Textual.SourceFile.create "f.sil" in
  let open IResult.Let_syntax in
  let* module_ = TextualParser.parse_string sourcefile text in
  let* module_ = TextualParser.TextualFile.verify sourcefile module_ |> Result.map_error ~f:snd in
  TextualParser.TextualFile.textual_to_sil sourcefile module_
  |> Result.map ~f:(fun (({cfg} : TextualParser.TextualFile.sil), _) -> cfg)
  |> Result.map_error ~f:snd


let global_lvars cfg =
  Cfg.fold_sorted cfg ~init:[] ~f:(fun acc pdesc ->
      Procdesc.fold_instrs pdesc ~init:acc ~f:(fun acc _node -> function
        | Sil.Load {e= Lvar pvar} when Pvar.is_global pvar ->
            pvar :: acc
        | _ ->
            acc ) )
  |> List.rev


let pp_kind fmt pvar =
  let flags =
    [ ("constexpr", Pvar.is_compile_constant pvar)
    ; ("ice", Pvar.is_ice pvar)
    ; ("not_pod", not (Pvar.is_pod pvar))
    ; ("static_local", Pvar.is_static_local pvar)
    ; ("static_global", Pvar.is_static_global pvar)
    ; ("constant_array", Pvar.is_constant_array pvar)
    ; ("const", Pvar.is_const pvar)
    ; ("volatile", Pvar.is_volatile pvar)
    ; ("weak", Pvar.is_weak pvar)
    ; ("thread_local", Pvar.is_thread_local pvar) ]
    |> List.filter_map ~f:(fun (name, b) -> Option.some_if b name)
  in
  F.fprintf fmt "translation unit %s; flags [%s]"
    (Option.value_map (Pvar.get_translation_unit pvar) ~default:"none" ~f:SourceFile.to_string)
    (String.concat ~sep:" " flags)


let%expect_test "a C global keeps its translation unit and flags through Textual" =
  let text =
    TextualOfSil.to_string ~lang:C ~sil_source_file:source ~filename:"f.sil" (Tenv.create ())
      (sil_program ())
    |> Option.value_exn
  in
  ignore ([%expect.output] : string) ;
  String.split_lines text
  |> List.filter ~f:(String.is_prefix ~prefix:"global ")
  |> List.iter ~f:print_endline ;
  [%expect
    {|
    global e: void
    global g: .translation_unit = "dir/orig.c" .not_pod .static_global .constant_array .const .volatile void
    global l_static: .translation_unit = "dir/orig.c" .constexpr .ice .static_local .weak .thread_local void
    |}] ;
  match capture text with
  | Error errs ->
      List.iter errs ~f:(fun err ->
          F.printf "rejected: %a@\n"
            (TextualParser.pp_error (Textual.SourceFile.create "f.sil"))
            err )
  | Ok cfg ->
      List.iter (global_lvars cfg) ~f:(fun back ->
          let orig =
            List.find_exn globals ~f:(fun p -> Mangled.equal (Pvar.get_name p) (Pvar.get_name back))
          in
          (* [Pvar.equal] ignores only the temporary id and [pv_is_syntactic]; the latter is
             compared too: the re-captured value must be the same, field for field *)
          F.printf "%a: %s; %a@\n" Mangled.pp (Pvar.get_name back)
            ( if Pvar.equal orig back && Bool.equal (Pvar.is_syntactic orig) (Pvar.is_syntactic back)
              then "identical Pvar"
              else F.asprintf "DIFFERS from the captured %a" pp_kind orig )
            pp_kind back ) ;
      [%expect
        {|
        g: identical Pvar; translation unit dir/orig.c; flags [not_pod static_global constant_array const volatile]
        e: identical Pvar; translation unit none; flags []
        l_static: identical Pvar; translation unit dir/orig.c; flags [constexpr ice static_local weak thread_local]
        |}]


let%expect_test "global attributes another frontend does not write change nothing" =
  (* a hand-written global keeps the defaults of [Pvar.mk_global]; an unknown attribute is
     ignored *)
  let text =
    {|
.source_language = "C"

global h: .cool int

define f() : int {
  #entry:
      n0:int = load &h
      ret n0
}
|}
  in
  ( match capture text with
  | Error _ ->
      print_endline "rejected"
  | Ok cfg ->
      List.iter (global_lvars cfg) ~f:(fun back ->
          F.printf "%a: %s; %a@\n" Mangled.pp (Pvar.get_name back)
            ( if Pvar.equal back (Pvar.mk_global (Mangled.from_string "h")) then "default Pvar"
              else "NOT the default Pvar" )
            pp_kind back ) ) ;
  [%expect {| h: default Pvar; translation unit none; flags [] |}]

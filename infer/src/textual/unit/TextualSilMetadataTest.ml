(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

(* SIL metadata instructions (Sil.instr_metadata) have no Textual syntax: the Textual conversion of a
   C or Java capture prints each one as a call to a [__sil_metadata_<kind>] builtin. Reading the
   converted text back must accept these calls and turn them into the same metadata
   instructions. *)

open! IStd
module F = Format

let sourcefile = SourceFile.invalid __FILE__

let pname = Procname.from_string_c_fun "f"

let pvar name = Pvar.mk (Mangled.from_string name) pname

let local name typ : ProcAttributes.var_data =
  { name= Mangled.from_string name
  ; typ
  ; modify_in_block= false
  ; is_constexpr= false
  ; is_declared_unused= false
  ; is_empty_pod_reference_only= false
  ; is_structured_binding= false
  ; has_cleanup_attribute= false
  ; tmp_id= None }


let loc = Location.dummy

let id = Ident.create_fresh Ident.knormal

(* one instruction of every metadata kind, around a load that defines the logical variable [id] *)
let instrs =
  let open Sil in
  [ Metadata
      (VariableLifetimeBegins
         {pvar= pvar "y"; typ= StdTyp.int; loc; is_cpp_structured_binding= false} )
  ; Metadata
      (VariableLifetimeBegins {pvar= pvar "z"; typ= StdTyp.int; loc; is_cpp_structured_binding= true}
      )
  ; Load {id; e= Exp.Lvar (pvar "x"); typ= StdTyp.int; loc}
  ; Metadata (ExitScope ([Var.of_id id; Var.of_pvar (pvar "y")], loc))
  ; Metadata (Nullify (pvar "z", loc))
  ; Metadata (Abstract loc)
  ; Metadata Skip
  ; Metadata (LoopEntry {header_id= 3})
  ; Metadata (LoopBackEdge {header_id= 3})
  ; Metadata (LoopExit {header_id= 3})
  ; Metadata (TryEntry {try_id= 7; loc})
  ; Metadata (TryExit {try_id= 7; loc})
  ; Metadata (CatchEntry {try_id= 7; loc})
  ; Metadata (UnevaluatedMention {pvars= [pvar "y"; pvar "z"]; loc}) ]


let cfg () =
  let cfg = Cfg.create () in
  let attrs =
    { (ProcAttributes.default sourcefile pname) with
      is_defined= true
    ; formals= [(Mangled.from_string "x", StdTyp.int, Annot.Item.empty)]
    ; locals= [local "y" StdTyp.int; local "z" StdTyp.int]
    ; ret_type= StdTyp.void }
  in
  let pdesc = Cfg.create_proc_desc cfg attrs in
  let node kind instrs = Procdesc.create_node pdesc loc kind instrs in
  let start = node Start_node [] in
  let body = node (Stmt_node MethodBody) instrs in
  let exit = node Exit_node [] in
  Procdesc.set_start_node pdesc start ;
  Procdesc.set_exit_node pdesc exit ;
  Procdesc.node_set_succs pdesc start ~normal:[body] ~exn:[] ;
  Procdesc.node_set_succs pdesc body ~normal:[exit] ~exn:[] ;
  cfg


let metadata_of cfg =
  Cfg.fold_sorted cfg ~init:[] ~f:(fun acc pdesc ->
      Procdesc.fold_instrs pdesc ~init:acc ~f:(fun acc _node instr ->
          match (instr : Sil.instr) with Metadata _ -> instr :: acc | _ -> acc ) )
  |> List.rev


let pp_instr fmt instr = Sil.pp_instr ~print_types:true Pp.text fmt instr

let%expect_test "metadata printed by the Textual conversion is read back as metadata" =
  let text = TextualOfSil.to_string ~lang:C ~filename:"f.sil" (Tenv.create ()) (cfg ()) in
  let result =
    let open IResult.Let_syntax in
    let textual_sourcefile = Textual.SourceFile.create "f.sil" in
    let* text = Option.value_map text ~default:(Error []) ~f:Result.return in
    let* module_ = TextualParser.parse_string textual_sourcefile text in
    let* module_ =
      TextualParser.TextualFile.verify textual_sourcefile module_ |> Result.map_error ~f:snd
    in
    TextualParser.TextualFile.textual_to_sil textual_sourcefile module_
    |> Result.map ~f:(fun (({cfg} : TextualParser.TextualFile.sil), _) -> cfg)
    |> Result.map_error ~f:snd
  in
  ignore ([%expect.output] : string) ;
  ( match text with
  | None ->
      print_endline "no textual"
  | Some text ->
      String.split_lines text
      |> List.filter ~f:(String.is_substring ~substring:"__sil_metadata_")
      |> List.iter ~f:(fun line -> print_endline (String.strip line)) ) ;
  ( match result with
  | Error errors ->
      List.iter errors ~f:(fun err ->
          F.printf "REJECTED: %a@\n"
            (TextualParser.pp_error (Textual.SourceFile.create "f.sil"))
            err )
  | Ok cfg ->
      let expected = List.filter instrs ~f:(function Sil.Metadata _ -> true | _ -> false) in
      let actual = metadata_of cfg in
      (* locations are not compared: the reader does not keep the printed @[line:col]
         annotations yet, so every location is a position in the .sil file *)
      let without_location s =
        match String.substr_index s ~pattern:"; [line" with
        | Some i ->
            String.prefix s i
        | None ->
            s
      in
      let show l = List.map l ~f:(fun instr -> without_location (F.asprintf "%a" pp_instr instr)) in
      if List.equal String.equal (show expected) (show actual) then
        print_endline "read back: the same metadata instructions"
      else (
        print_endline "read back DIFFERENT metadata instructions:" ;
        List.iter (show actual) ~f:print_endline ) ) ;
  [%expect
    {|
    _ = __sil_metadata_variable_lifetime_begins(&y, <int>) @?
    _ = __sil_metadata_variable_lifetime_begins(&z, <int>, 1) @?
    _ = __sil_metadata_exit_scope(n0, &y) @?
    _ = __sil_metadata_nullify(&z) @?
    _ = __sil_metadata_abstract() @?
    _ = __sil_metadata_skip() @?
    _ = __sil_metadata_loop_entry(3) @?
    _ = __sil_metadata_loop_back_edge(3) @?
    _ = __sil_metadata_loop_exit(3) @?
    _ = __sil_metadata_try_entry(7) @?
    _ = __sil_metadata_try_exit(7) @?
    _ = __sil_metadata_catch_entry(7) @?
    _ = __sil_metadata_unevaluated_mention(&y, &z) @?
    read back: the same metadata instructions
    |}]


let capture text =
  let textual_sourcefile = Textual.SourceFile.create "m.sil" in
  let open IResult.Let_syntax in
  let* module_ = TextualParser.parse_string textual_sourcefile text in
  let* module_ =
    TextualParser.TextualFile.verify textual_sourcefile module_ |> Result.map_error ~f:snd
  in
  TextualParser.TextualFile.textual_to_sil textual_sourcefile module_
  |> Result.map ~f:(fun (({cfg} : TextualParser.TextualFile.sil), _) -> cfg)
  |> Result.map_error ~f:snd


let print_capture result =
  match result with
  | Error errors ->
      List.iter errors ~f:(fun err ->
          F.printf "rejected: %s@\n"
            (String.strip
               (F.asprintf "%a" (TextualParser.pp_error (Textual.SourceFile.create "m.sil")) err) ) )
  | Ok cfg ->
      metadata_of cfg
      |> List.iter ~f:(fun instr ->
          let s = F.asprintf "%a" pp_instr instr in
          let s =
            match String.substr_index s ~pattern:"; [line" with
            | Some i ->
                String.prefix s i
            | None ->
                s
          in
          print_endline s )


let%expect_test "the reader understands metadata builtins in C and Java only" =
  let java =
    {|
.source_language = "java"

define .static C.m(x: int) : void {
  local y: int
  #b0:
      n0:int = load &x
      _ = __sil_metadata_variable_lifetime_begins(&y, <int>)
      _ = __sil_metadata_exit_scope(n0, &y)
      _ = __sil_metadata_nullify(&y)
      ret null
}
|}
  in
  let hack =
    {|
.source_language = "hack"

define f() : void {
  #b0:
      _ = __sil_metadata_skip()
      ret null
}
|}
  in
  let bad_arguments =
    {|
.source_language = "C"

define f(x: int) : void {
  #b0:
      _ = __sil_metadata_nullify(42)
      ret null
}
|}
  in
  let results = List.map [java; hack; bad_arguments] ~f:capture in
  ignore ([%expect.output] : string) ;
  List.iter results ~f:(fun result ->
      print_capture result ;
      print_endline "--" ) ;
  [%expect
    {|
    VARIABLE_DECLARED(y:int)
    EXIT_SCOPE(n$0,y)
    NULLIFY(&y)
    --
    SIL: Consistency Error: function __sil_metadata_skip which can be called with 0 arguments is not declared in m.sil at line 6, column 10
    rejected:
    --
    rejected: Textual: Transformation Error: unexpected arguments for the SIL metadata builtin __sil_metadata_nullify: 42 in m.sil at line 6, column 6
    --
    |}]

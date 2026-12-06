(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

(* The Swift frontend gives a compiler-generated procedure the location 0:0 (the line DWARF records
   for code with no source line), on the procedure and on every instruction, and no location to its
   exit. 0:0 is the procedure's own location, so the [define] line prints it like any other, the
   exit prints as unknown, and both read back as they were. *)

open! IStd
module F = Format

let printf fmt = F.kasprintf print_string fmt

let source = SourceFile.create ~check_abs_path:false "generated.swift"

let textual_sourcefile = Textual.SourceFile.create "generated.sil"

let at line col = {Location.line; col; file= source; macro_file_opt= None; macro_line= -1}

let f = Procname.from_string_c_fun "getter"

(* getter() at 0:0: start -> one statement at 0:0 -> an exit node with no location *)
let sil_program () =
  let cfg = Cfg.create () in
  let attrs =
    {(ProcAttributes.default source f) with is_defined= true; ret_type= StdTyp.void; loc= at 0 0}
  in
  let pdesc = Cfg.create_proc_desc cfg attrs in
  let start = Procdesc.create_node pdesc (at 0 0) Start_node [] in
  let body =
    Procdesc.create_node pdesc (at 0 0) (Stmt_node MethodBody) [Sil.Metadata (Abstract (at 0 0))]
  in
  let exit = Procdesc.create_node pdesc (Location.none source) Exit_node [] in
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


let locations cfg =
  let pdesc = Procname.Hash.find cfg f in
  let line_col (loc : Location.t) = (loc.line, loc.col) in
  ( line_col (Procdesc.get_loc pdesc)
  , line_col (Procdesc.Node.get_loc (Procdesc.get_exit_node pdesc)) )


let pp_locations fmt ((pl, pc), (el, ec)) =
  F.fprintf fmt "procedure at %d:%d, exit node at %d:%d" pl pc el ec


let%expect_test "a procedure at 0:0 whose exit has no location" =
  let cfg = sil_program () in
  let text =
    TextualOfSil.to_string ~lang:C ~filename:"generated.sil" (Tenv.create ()) cfg
    |> Option.value_exn
  in
  ignore ([%expect.output] : string) ;
  String.split_lines text
  |> List.filter ~f:(fun line ->
      String.is_prefix line ~prefix:"define" || String.is_prefix line ~prefix:"}" )
  |> List.iter ~f:print_endline ;
  ( match capture text with
  | Error errs ->
      pp_errors errs
  | Ok back ->
      printf "captured:  %a@\nread back: %a@\n" pp_locations (locations cfg) pp_locations
        (locations back) ) ;
  [%expect
    {|
    define getter() : void { @[0:0]
    } @?
    captured:  procedure at 0:0, exit node at -1:-1
    read back: procedure at 0:0, exit node at -1:-1
    |}]

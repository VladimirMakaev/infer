(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

(* A procedure's location is its first line, and its exit node is at its closing brace, where Pulse
   reports a leak found at the end of the procedure. The Textual conversion printed one location
   per procedure, the first line, after the closing brace, and the exit node read it back. The
   procedure's location is now printed on its [define] line and the exit's after the brace. *)

open! IStd
module F = Format

let printf fmt = F.kasprintf print_string fmt

let source = SourceFile.create ~check_abs_path:false "dir/leak.c"

let textual_sourcefile = Textual.SourceFile.create "leak.sil"

let at line col = {Location.line; col; file= source; macro_file_opt= None; macro_line= -1}

let f = Procname.from_string_c_fun "malloc_out_parameter_local_mutation_bad"

(* void malloc_out_parameter_local_mutation_bad(...) {   // line 23
     ...                                                  // line 24
   }                                                      // line 26 *)
let sil_program () =
  let cfg = Cfg.create () in
  let attrs =
    {(ProcAttributes.default source f) with is_defined= true; ret_type= StdTyp.void; loc= at 23 1}
  in
  let pdesc = Cfg.create_proc_desc cfg attrs in
  let start = Procdesc.create_node pdesc (at 23 1) Start_node [] in
  let body =
    Procdesc.create_node pdesc (at 24 3) (Stmt_node MethodBody) [Sil.Metadata (Abstract (at 24 3))]
  in
  let exit = Procdesc.create_node pdesc (at 26 1) Exit_node [] in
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


let%expect_test "the procedure's location and its exit's are printed and read back" =
  let cfg = sil_program () in
  let text =
    TextualOfSil.to_string ~lang:C ~filename:"leak.sil" (Tenv.create ()) cfg |> Option.value_exn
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
    define malloc_out_parameter_local_mutation_bad() : void { @[23:1]
    } @[26:1]
    captured:  procedure at 23:1, exit node at 26:1
    read back: procedure at 23:1, exit node at 26:1
    |}]


let%expect_test "a file printed without the location on the define line reads as before" =
  ( match
      capture
        {|
.source_language = "C"
.source_file = "dir/leak.c"

define malloc_out_parameter_local_mutation_bad() : void {
  #node_0: @[24:3]
      ret null @[24:3]

} @[23:1]
|}
    with
  | Error errs ->
      pp_errors errs
  | Ok back ->
      printf "read back: %a@\n" pp_locations (locations back) ) ;
  [%expect {| read back: procedure at 23:1, exit node at 23:1 |}]

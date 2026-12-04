(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

(* The Textual conversion ends each construct with its source location ([@[line:col]], [@line] for
   Java, [@?] when unknown) and names the source file in [.source_file]. Reading such a file back
   must give the constructs these locations, so that a re-captured program reports the original
   file and lines. A file without annotations keeps positions in the Textual file. *)

open! IStd
module F = Format

let capture text =
  let sourcefile = Textual.SourceFile.create "f.sil" in
  let open IResult.Let_syntax in
  let* module_ = TextualParser.parse_string sourcefile text in
  let* module_ = TextualParser.TextualFile.verify sourcefile module_ |> Result.map_error ~f:snd in
  TextualParser.TextualFile.textual_to_sil sourcefile module_
  |> Result.map ~f:(fun (({cfg} : TextualParser.TextualFile.sil), _) -> cfg)
  |> Result.map_error ~f:snd


let pp_loc fmt ({line; col; file} : Location.t) =
  F.fprintf fmt "%a:%d:%d" SourceFile.pp file line col


let print_locations cfg =
  Cfg.fold_sorted cfg ~init:() ~f:(fun () pdesc ->
      let attrs = Procdesc.get_attributes pdesc in
      F.printf "%a at %a, translation unit %a@\n" Procname.pp (Procdesc.get_proc_name pdesc) pp_loc
        (Procdesc.get_loc pdesc) SourceFile.pp attrs.translation_unit ;
      Procdesc.iter_instrs
        (fun _node instr -> F.printf "  %a@\n" pp_loc (Sil.location_of_instr instr))
        pdesc )


let print result =
  match result with
  | Ok cfg ->
      print_locations cfg
  | Error errs ->
      List.iter errs ~f:(fun err ->
          F.printf "rejected: %s@\n"
            (String.strip
               (F.asprintf "%a" (TextualParser.pp_error (Textual.SourceFile.create "f.sil")) err) ) )


let annotated =
  {|
.source_language = "C"
.source_file = "dir/orig.c"

define .source_file = "dir/orig.h" inl() : int {
  #b0: @[3:1]
      ret 0 @[4:3]
} @[2:1]

define f(x: int) : int {
  local y: int
  #entry: @[10:1]
      n0:int = load &x @[11:7]
      store &y <- n0:int @[11:3]
      n1:int = load &y @15
      ret n1 @[13:3]
} @[9:1]
|}


(* the same program without annotations, as a hand-written file would be *)
let plain =
  {|
.source_language = "C"
.source_file = "dir/orig.c"

define .source_file = "dir/orig.h" inl() : int {
  #b0:
      ret 0
}

define f(x: int) : int {
  local y: int
  #entry:
      n0:int = load &x
      store &y <- n0:int
      n1:int = load &y
      ret n1
}
|}


let%expect_test "annotated constructs get the annotated locations and files" =
  let result = capture annotated in
  ignore ([%expect.output] : string) ;
  print result ;
  [%expect
    {|
    f at dir/orig.c:9:1, translation unit dir/orig.c
      dir/orig.c:11:7
      dir/orig.c:11:3
      dir/orig.c:15:-1
      dir/orig.c:13:3
    inl at dir/orig.h:2:1, translation unit dir/orig.c
      dir/orig.h:4:3
    |}]


let%expect_test "a file without annotations keeps positions in the Textual file" =
  let result = capture plain in
  ignore ([%expect.output] : string) ;
  print result ;
  [%expect
    {|
    f at f.sil:10:7, translation unit f.sil
      f.sil:13:6
      f.sil:14:6
      f.sil:15:6
      f.sil:16:6
    inl at f.sil:5:35, translation unit f.sil
      f.sil:7:6
    |}]

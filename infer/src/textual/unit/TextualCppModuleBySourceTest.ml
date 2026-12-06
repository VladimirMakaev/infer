(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

(* Clang names every record of a C++ translation unit a C++ class, also in a file with no method.
   Textual does not tell a struct from a class, so a module printed from a C++ source file (its
   [.source_file] has a C++ extension) reads its records back as C++ classes, in a local's type
   and in a template argument alike; a module printed from a C source file keeps C structs. *)

open! IStd
module F = Format

let printf fmt = F.kasprintf print_string fmt

let textual_sourcefile = Textual.SourceFile.create "module.sil"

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


(* a module with a free function, a struct and a global specialized at that struct, and no method *)
let program ~source_file =
  Printf.sprintf
    {|
.source_language = "C"
.source_file = "%s"

type X = {}

global `is_same_v<int,X>`: .plain_name = "is_same_v" .template_args = "<int,X>" int

define f() : void {
  local x: X
  #b0:
      n0:int = load &`is_same_v<int,X>`
      ret null
}
|}
    source_file


let kind (name : Typ.Name.t) =
  match name with CppClass _ -> "C++ class" | CStruct _ -> "C struct" | _ -> "other"


let describe cfg =
  let pdesc = Procname.Hash.find cfg (Procname.from_string_c_fun "f") in
  List.iter (Procdesc.get_locals pdesc) ~f:(fun ({name; typ} : ProcAttributes.var_data) ->
      match typ.desc with
      | Tstruct tname ->
          printf "local %a: %s@\n" Mangled.pp name (kind tname)
      | _ ->
          () ) ;
  Procdesc.fold_instrs pdesc ~init:() ~f:(fun () _ instr ->
      match instr with
      | Sil.Load {e= Lvar pvar} -> (
        match Pvar.get_template_args pvar with
        | Template {args= [_; TType {desc= Tstruct tname}]} ->
            printf "template argument X of %a: %s@\n" (Pvar.pp Pp.text) pvar (kind tname)
        | _ ->
            () )
      | _ ->
          () )


let%expect_test "the records of a module printed from a C++ or a C source file" =
  List.iter ["dir/std_is_same.cpp"; "dir/plain.c"] ~f:(fun source_file ->
      printf "%s:@\n" source_file ;
      match capture (program ~source_file) with
      | Error errs ->
          pp_errors errs
      | Ok cfg ->
          describe cfg ) ;
  [%expect
    {|
    dir/std_is_same.cpp:
    local x: C++ class
    template argument X of &#GB<>$is_same_v<int,X>: C++ class
    dir/plain.c:
    local x: C struct
    template argument X of &#GB<>$is_same_v<int,X>: C struct
    |}]

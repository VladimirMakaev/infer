(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

(* An attribute with several values is printed with each value as its own string, which is how the
   parser reads them, also where the attribute is followed by a comma-separated list (formals). *)

open! IStd
module F = Format

let sourcefile = Textual.SourceFile.create "attr_values.sil"

let parse text =
  match TextualParser.parse_string sourcefile text with
  | Ok module_ ->
      Some module_
  | Error errs ->
      List.iter errs ~f:(fun err ->
          F.printf "%s@\n" (String.strip (TextualParser.error_to_string sourcefile err)) ) ;
      None


let print module_ = F.asprintf "%a" (Textual.Module.pp ~show_location:false) module_

(* every attribute of the module, with its values *)
let attribute_values (module_ : Textual.Module.t) =
  let show ({name; values} : Textual.Attr.t) =
    F.asprintf "%s=[%s]" name (String.concat ~sep:"|" values)
  in
  let of_annotated ({attributes} : Textual.Typ.annotated) = List.map attributes ~f:show in
  let of_procdecl ({attributes; formals_types; result_type} : Textual.ProcDecl.t) =
    List.map attributes ~f:show
    @ List.concat_map (Option.value formals_types ~default:[]) ~f:of_annotated
    @ of_annotated result_type
  in
  List.concat_map module_.decls ~f:(function
    | Textual.Module.Struct {fields} ->
        List.concat_map fields ~f:(fun ({attributes} : Textual.FieldDecl.t) ->
            List.map attributes ~f:show )
    | Textual.Module.Procdecl procdecl | Textual.Module.Proc {procdecl} ->
        of_procdecl procdecl
    | Textual.Module.Global _ ->
        [] )
  |> String.concat ~sep:" "


let%expect_test "attributes with several values print back as they are read" =
  Option.iter
    (parse
       {|
.source_language = "hack"

type T = {f: .c = "p", "q" int; g: int}

declare h(.a = "x", "y" int, int) : .b = "1", "2" int

define .args = "a", "b" .single = "s" g(x: .d = "u", "v" int, y: int) : void {
  #b0:
      ret null
}
|} )
    ~f:(fun module_ ->
      F.printf "read:     %s@." (attribute_values module_) ;
      let printed = print module_ in
      print_endline printed ;
      match parse printed with
      | Some reparsed ->
          F.printf "read back: %s@." (attribute_values reparsed)
      | None ->
          print_endline "-- the printed module does NOT parse back" ) ;
  [%expect
    {|
    read:     c=[p|q] a=[x|y] b=[1|2] args=[a|b] single=[s] d=[u|v]
    .source_language = "hack"

    type T = {f: .c = "p", "q" int; g: int}

    declare h(.a = "x", "y" int, int) : .b = "1", "2" int

    define .args = "a", "b" .single = "s" g(x: .d = "u", "v" int, y: int) : void {
      #b0:
          ret null

    }


    read back: c=[p|q] a=[x|y] b=[1|2] args=[a|b] single=[s] d=[u|v]
    |}]

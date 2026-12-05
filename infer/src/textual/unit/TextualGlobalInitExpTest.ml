(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

(* The Rust and LLVM frontends give a global the expression that initializes it ([init_exp]). The
   grammar has no initializer for a global and the translation to SIL does not read it, so a global is
   printed without it: printing it made a dump that does not parse. *)

open! IStd
module F = Format

let sourcefile = Textual.SourceFile.create "global_init.sil"

let parse text =
  match TextualParser.parse_string sourcefile text with
  | Ok module_ ->
      Some module_
  | Error errs ->
      List.iter errs ~f:(fun err ->
          F.printf "%s@\n" (String.strip (TextualParser.error_to_string sourcefile err)) ) ;
      None


let print module_ = F.asprintf "%a" (Textual.Module.pp ~show_location:false) module_

let captures module_ =
  match TextualParser.TextualFile.verify sourcefile module_ with
  | Ok module_ -> (
    match TextualParser.TextualFile.textual_to_sil sourcefile module_ with
    | Ok _ ->
        "captures"
    | Error _ ->
        "is NOT translated" )
  | Error _ ->
      "is NOT verified"


(* [static X: i32 = 1;] as the Rust frontend builds it: the global, and the call to the procedure that
   computes its value as its [init_exp] *)
let rust_module () =
  let module_ =
    parse
      {|
.source_language = "Rust"

global `GLOBAL@global_place::X`: int

global `GLOBAL@global_place::Y`: int

define global_place::X() : int {
  #node_0:
      ret 1
}

define main() : int {
  #node_0:
      n0:int = load &`GLOBAL@global_place::X`
      ret n0
}
|}
    |> Option.value_exn
  in
  let init_x =
    List.find_map_exn module_.decls ~f:(function
      | Textual.Module.Proc {procdecl= {qualified_name}}
        when String.equal (Textual.ProcName.to_string qualified_name.name) "global_place::X" ->
          Some (Textual.Exp.call_non_virtual qualified_name [])
      | _ ->
          None )
  in
  let decls =
    List.map module_.decls ~f:(function
      | Textual.Module.Global global
        when String.equal (Textual.VarName.to_string global.name) "GLOBAL@global_place::X" ->
          Textual.Module.Global {global with init_exp= Some init_x}
      | decl ->
          decl )
  in
  {module_ with decls}


let%expect_test "a global with an initializer prints without it and the module parses back" =
  let printed = print (rust_module ()) in
  print_endline printed ;
  ( match parse printed with
  | Some reparsed ->
      F.printf "-- the printed module parses back, %s, and %s@."
        (if String.equal (print reparsed) printed then "prints the same" else "prints DIFFERENTLY")
        (captures reparsed)
  | None ->
      print_endline "-- the printed module does NOT parse back" ) ;
  [%expect
    {|
    .source_language = "Rust"

    global `GLOBAL@global_place::X`: int

    global `GLOBAL@global_place::Y`: int

    define global_place::X() : int {
      #node_0:
          ret 1

    }

    define main() : int {
      #node_0:
          n0:int = load &`GLOBAL@global_place::X`
          ret n0

    }


    -- the printed module parses back, prints the same, and captures
    |}]


(* control: the form printed before is rejected, so the check above is the one that failed *)
let%expect_test "a global written with an initializer does not parse" =
  ignore
    (parse
       {|
.source_language = "Rust"

global `GLOBAL@global_place::X`: int = [Some global_place::X()]
|} ) ;
  [%expect {| global_init.sil, line 4, column 37: SIL syntax error: unexpected token = |}]

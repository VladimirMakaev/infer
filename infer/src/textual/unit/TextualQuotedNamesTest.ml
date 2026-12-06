(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

(* Names that are not plain identifiers (C++ destructors, operators and template instances, names
   with spaces, locals named like SSA identifiers, keywords) are written between backquotes. They
   read back as the exact name, and the printer quotes exactly the names that need it. *)

open! IStd
module F = Format

let sourcefile = Textual.SourceFile.create "q.sil"

let parse text =
  match TextualParser.parse_string sourcefile text with
  | Ok module_ ->
      module_
  | Error errs ->
      List.iter errs ~f:(fun err ->
          F.printf "%s@\n" (String.strip (TextualParser.error_to_string sourcefile err)) ) ;
      Stdlib.failwith "parse error"


let print module_ = F.asprintf "%a" (Textual.Module.pp ~show_location:false) module_

let text =
  {|
.source_language = "C"

declare `std::operator!=`(int, int) : int

type `std::vector<int, std::allocator<int>>` = {`n0`: int; size: int}

define `std::vector<int, std::allocator<int>>`.`~vector`(this: *`std::vector<int, std::allocator<int>>`) : void {
  #b0:
      ret null
}

define `operator()`(`n1`: int, `if`: int, `two words`: int) : int {
  local `n2`: int
  #b0:
      n0:int = load &`n1`
      n3 = `std::operator!=`(n0, 2)
      store &`n2` <- n3:int
      ret n3
}
|}


let%expect_test "quoted names read back exactly and print quoted only when needed" =
  let module_ = parse text in
  let printed = print module_ in
  print_endline printed ;
  [%expect
    {|
    .source_language = "C"

    declare `std::operator!=`(int, int) : int

    type `std::vector<int, std::allocator<int>>` = {`n0`: int; size: int}

    define `std::vector<int, std::allocator<int>>`.`~vector`(this: *`std::vector<int, std::allocator<int>>`) : void {
      #b0:
          ret null

    }

    define `operator()`(`n1`: int, `if`: int, `two words`: int) : int {
      local `n2`: int
      #b0:
          n0:int = load &`n1`
          n3 = `std::operator!=`(n0, 2)
          store &`n2` <- n3:int
          ret n3

    }
    |}] ;
  (* printing what was read gives the same text again *)
  let reprinted = print (parse printed) in
  F.printf "fixpoint: %b@\n" (String.equal printed reprinted) ;
  [%expect {| fixpoint: true |}]


let%expect_test "the names come back exact in SIL" =
  let module_ = parse text in
  let result =
    let open IResult.Let_syntax in
    let* module_ = TextualParser.TextualFile.verify sourcefile module_ |> Result.map_error ~f:snd in
    TextualParser.TextualFile.textual_to_sil sourcefile module_ |> Result.map_error ~f:snd
  in
  ignore ([%expect.output] : string) ;
  ( match result with
  | Ok (({cfg} : TextualParser.TextualFile.sil), _) ->
      Cfg.fold_sorted cfg ~init:() ~f:(fun () pdesc ->
          let attrs = Procdesc.get_attributes pdesc in
          F.printf "%a(%a)@\n" Procname.pp_verbose (Procdesc.get_proc_name pdesc)
            (Pp.comma_seq (fun fmt (name, _, _) -> Mangled.pp fmt name))
            attrs.formals )
  | Error errs ->
      List.iter errs ~f:(fun err ->
          F.printf "rejected: %s@\n" (String.strip (TextualParser.error_to_string sourcefile err)) )
  ) ;
  [%expect
    {|
    std::operator!=(__param_0,__param_1)
    operator()(n1,if,two words)
    ~vector(this)
    |}]


let%expect_test "which names are plain" =
  List.iter
    [ "f"
    ; "std::vector"
    ; "a$b"
    ; "_x1"
    ; "A:::b"
    ; "n0"
    ; "n12"
    ; "n"
    ; "nx1"
    ; "if"
    ; "~S"
    ; "operator!="
    ; "f<int>"
    ; "a b"
    ; "T[]"
    ; "0x"
    ; "a:b" ] ~f:(fun name ->
      F.printf "%s: %s@\n" name (if Textual.is_plain_ident name then "plain" else "quoted") ) ;
  [%expect
    {|
    f: plain
    std::vector: plain
    a$b: plain
    _x1: plain
    A:::b: plain
    n0: quoted
    n12: quoted
    n: plain
    nx1: plain
    if: quoted
    ~S: quoted
    operator!=: quoted
    f<int>: quoted
    a b: quoted
    T[]: quoted
    0x: quoted
    a:b: quoted
    |}]

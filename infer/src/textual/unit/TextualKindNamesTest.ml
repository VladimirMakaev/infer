(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

(* Each integer and float kind is written as C writes it, between angle brackets: [int<unsigned
   char>], [int<long long>], [float<long double>], ... It reads back as the same kind. The words
   are not keywords, and a type named [bool] or [long] is a struct type, as before. *)

open! IStd
module F = Format

let sourcefile = Textual.SourceFile.create "k.sil"

let parse text =
  match TextualParser.parse_string sourcefile text with
  | Ok module_ ->
      module_
  | Error errs ->
      List.iter errs ~f:(fun err ->
          F.printf "%s@\n" (String.strip (TextualParser.error_to_string sourcefile err)) ) ;
      Stdlib.failwith "parse error"


let print module_ = F.asprintf "%a" (Textual.Module.pp ~show_location:false) module_

let all_kinds =
  (Textual.Typ.Int :: List.map Textual.Typ.all_of_int_kind ~f:(fun k -> Textual.Typ.IntKind k))
  @ Textual.Typ.Float
    :: List.map Textual.Typ.all_of_float_kind ~f:(fun k -> Textual.Typ.FloatKind k)


let describe (typ : Textual.Typ.t) =
  match typ with
  | IntKind _ | FloatKind _ | Int | Float ->
      F.asprintf "kind %a" Textual.Typ.pp typ
  | Struct name ->
      F.asprintf "struct %a" Textual.TypeName.pp name
  | _ ->
      F.asprintf "other %a" Textual.Typ.pp typ


let read_type name =
  let text = F.sprintf ".source_language = \"C\"\ndeclare f(%s) : void\n" name in
  match TextualParser.parse_string sourcefile text with
  | Ok {decls= [Procdecl {formals_types= Some [{typ}]}]} ->
      Ok typ
  | Ok _ ->
      Error "unexpected module"
  | Error errs ->
      Error
        (String.concat ~sep:" "
           (List.map errs ~f:(fun err ->
                String.strip (TextualParser.error_to_string sourcefile err) ) ) )


let%expect_test "each kind is written as C writes it and reads back as the same kind" =
  List.iter all_kinds ~f:(fun typ ->
      let name = F.asprintf "%a" Textual.Typ.pp typ in
      let back =
        match read_type name with
        | Ok typ' when Textual.Typ.equal typ typ' ->
            "same"
        | Ok typ' ->
            F.asprintf "DIFFERENT %a" Textual.Typ.pp typ'
        | Error err ->
            "UNREADABLE " ^ err
      in
      F.printf "%s: %s@\n" name back ) ;
  F.printf "17 kinds: %b@\n" (Int.equal (List.length all_kinds) 17) ;
  List.iter
    [ "int<int>"
    ; "float<float>"
    ; "int<  unsigned   char >"
    ; "bool"
    ; "long"
    ; "int<unsigned>"
    ; "int<double>"
    ; "float<long long>"
    ; "int<u8>" ] ~f:(fun name ->
      F.printf "%s reads as %s@\n" name
        (match read_type name with Ok typ -> describe typ | Error err -> err) ) ;
  [%expect
    {|
    int: same
    int<char>: same
    int<signed char>: same
    int<unsigned char>: same
    int<bool>: same
    int<short>: same
    int<unsigned short>: same
    int<unsigned int>: same
    int<long>: same
    int<unsigned long>: same
    int<long long>: same
    int<unsigned long long>: same
    int<__int128>: same
    int<unsigned __int128>: same
    float: same
    float<double>: same
    float<long double>: same
    17 kinds: true
    int<int> reads as kind int
    float<float> reads as kind float
    int<  unsigned   char > reads as kind int<unsigned char>
    bool reads as struct bool
    long reads as struct long
    int<unsigned> reads as k.sil, line 2, column 14: SIL syntax error: unknown integer kind unsigned
    int<double> reads as k.sil, line 2, column 14: SIL syntax error: unknown integer kind double
    float<long long> reads as k.sil, line 2, column 16: SIL syntax error: unknown float kind long long
    int<u8> reads as k.sil, line 2, column 14: SIL syntax error: unknown integer kind u8
    |}]


let print_formals module_ =
  List.iter module_.Textual.Module.decls ~f:(function
    | Textual.Module.Proc {procdecl= {qualified_name; formals_types= Some formals}} ->
        F.printf "%a:" Textual.QualifiedProcName.pp qualified_name ;
        List.iter formals ~f:(fun ({typ} : Textual.Typ.annotated) -> F.printf " %s;" (describe typ)) ;
        F.printf "@\n"
    | _ ->
        () )


let c_text =
  {|
.source_language = "C"

type S = {unsigned: int<unsigned char>; long: int<long>; d: float<double>}

global g: int<unsigned long>

declare char(int<int>, float<float>) : int<bool>

define f(c: int<char>, s: int<signed char>, uc: int<unsigned char>, b: int<bool>, h: int<short>, uh: int<unsigned short>, i: int, u: int<unsigned int>, l: int<long>, ul: int<unsigned long>, ll: int<long long>, ull: int<unsigned long long>, x: int<__int128>, ux: int<unsigned __int128>, fl: float, d: float<double>, ld: float<long double>) : *S {
  local long: int<unsigned char>, p: *int<long long>
  #b0:
      n0:int<unsigned int> = load &u
      store &long <- __sil_cast(<int<unsigned char>>, n0):int<unsigned char>
      n1 = char(n0, 1.5)
      ret null
}
|}


let%expect_test "a module with every kind prints the same text again" =
  let module_ = parse c_text in
  print_formals module_ ;
  [%expect
    {| f: kind int<char>; kind int<signed char>; kind int<unsigned char>; kind int<bool>; kind int<short>; kind int<unsigned short>; kind int; kind int<unsigned int>; kind int<long>; kind int<unsigned long>; kind int<long long>; kind int<unsigned long long>; kind int<__int128>; kind int<unsigned __int128>; kind float; kind float<double>; kind float<long double>; |}] ;
  let printed = print module_ in
  print_endline printed ;
  [%expect
    {|
    .source_language = "C"

    type S = {unsigned: int<unsigned char>; long: int<long>; d: float<double>}

    global g: int<unsigned long>

    declare char(int, float) : int<bool>

    define f(c: int<char>, s: int<signed char>, uc: int<unsigned char>, b: int<bool>, h: int<short>, uh: int<unsigned short>, i: int, u: int<unsigned int>, l: int<long>, ul: int<unsigned long>, ll: int<long long>, ull: int<unsigned long long>, x: int<__int128>, ux: int<unsigned __int128>, fl: float, d: float<double>, ld: float<long double>) : *S {
      local long: int<unsigned char>, p: *int<long long>
      #b0:
          n0:int<unsigned int> = load &u
          store &long <- __sil_cast(<int<unsigned char>>, n0):int<unsigned char>
          n1 = char(n0, 1.5)
          ret null

    }
    |}] ;
  F.printf "fixpoint: %b@\n" (String.equal printed (print (parse printed))) ;
  [%expect {| fixpoint: true |}]


let%expect_test "integer kinds mix with each other, not with floats" =
  let verify text =
    match TextualParser.TextualFile.verify sourcefile (parse text) with
    | Ok _ ->
        print_endline "verified"
    | Error (_, errs) ->
        List.iter errs ~f:(fun err ->
            F.printf "%s@\n" (String.strip (TextualParser.error_to_string sourcefile err)) )
  in
  verify
    {|
.source_language = "C"
declare g(int, float<double>) : void
define f(a: int<unsigned char>, b: int<long long>, c: float) : void {
  #b0:
      n0:int<unsigned char> = load &a
      n1:float = load &c
      n2 = g(n0, n1)
      store &b <- n0:int<unsigned char>
      ret null
}
|} ;
  [%expect {| verified |}] ;
  verify
    {|
.source_language = "C"
define f(a: int<unsigned char>, d: float<double>) : void {
  #b0:
      n0:int<unsigned char> = load &a
      store &d <- n0:int<unsigned char>
      ret null
}
|} ;
  [%expect
    {| Textual: Type Error: expression &d has type *float<double>, while a supertype of *int<unsigned char> was expected in k.sil at line 6, column 13 |}]


let%expect_test "type names are unchanged in every language" =
  let text lang =
    F.sprintf
      {|
.source_language = "%s"

define f(b: bool, l: long, d: double, i: int) : void {
  #b0:
      ret null
}
|}
      lang
  in
  List.iter ["hack"; "python"; "Rust"; "Swift"; "C"; "java"] ~f:(fun lang ->
      F.printf "%s: " lang ;
      print_formals (parse (text lang)) ) ;
  [%expect
    {|
    hack: f: struct bool; struct long; struct double; kind int;
    python: f: struct bool; struct long; struct double; kind int;
    Rust: f: struct bool; struct long; struct double; kind int;
    Swift: f: struct bool; struct long; struct double; kind int;
    C: f: struct bool; struct long; struct double; kind int;
    java: f: struct bool; struct long; struct double; kind int;
    |}]

(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

(* The lexer reads [name (] as the name of a procedure and its opening parenthesis. An attribute
   without values is a name too, and the type after it can start with a parenthesis: an array of
   pointers [( *int)[1]] or a function type. Such a declaration must parse, and print back the
   same. *)

open! IStd
module F = Format

let sourcefile = Textual.SourceFile.create "attributes.sil"

let parse_and_print text =
  match TextualParser.parse_string sourcefile text with
  | Error errs ->
      List.iter errs ~f:(fun err -> F.printf "%a@\n" (TextualParser.pp_error sourcefile) err)
  | Ok module_ ->
      let printed = F.asprintf "%a" (Textual.Module.pp ~show_location:false) module_ in
      let reparsed =
        match TextualParser.parse_string sourcefile printed with
        | Ok module2 ->
            String.equal printed (F.asprintf "%a" (Textual.Module.pp ~show_location:false) module2)
        | Error _ ->
            false
      in
      String.split_lines printed
      |> List.filter ~f:(fun line -> String.is_substring line ~substring:" .")
      |> List.iter ~f:(fun line -> F.printf "%s@\n" (String.strip line)) ;
      F.printf "prints back the same: %b@\n" reparsed


(* every attribute without values that is written before a declared type *)
let value_less =
  [ "cleanup"
  ; "constexpr"
  ; "declared_unused"
  ; "empty_pod_reference_only"
  ; "modify_in_block"
  ; "structured_binding"
  ; "final"
  ; "notnull"
  ; "constant" ]


let%expect_test "an attribute without values before an array of pointers, in each position" =
  List.iter value_less ~f:(fun attr ->
      parse_and_print
        (F.asprintf
           {|
.source_language = "C"

type S = {a: .%s (*int)[1]}

declare g(.%s (*int)[1]) : .%s (*int)[1]

define f(p: .%s (*int)[1]) : void {
  local x: .%s (*int)[1], y: .tmp = "7" .%s (*int)[1]
  #entry:
      ret null
}
|}
           attr attr attr attr attr attr ) ) ;
  [%expect
    {|
    type S = {a: .cleanup (*int)[1]}
    declare g(.cleanup (*int)[1]) : .cleanup (*int)[1]
    define f(p: .cleanup (*int)[1]) : void {
    local x: .cleanup (*int)[1], y: .tmp = "7" .cleanup (*int)[1]
    prints back the same: true
    type S = {a: .constexpr (*int)[1]}
    declare g(.constexpr (*int)[1]) : .constexpr (*int)[1]
    define f(p: .constexpr (*int)[1]) : void {
    local x: .constexpr (*int)[1], y: .tmp = "7" .constexpr (*int)[1]
    prints back the same: true
    type S = {a: .declared_unused (*int)[1]}
    declare g(.declared_unused (*int)[1]) : .declared_unused (*int)[1]
    define f(p: .declared_unused (*int)[1]) : void {
    local x: .declared_unused (*int)[1], y: .tmp = "7" .declared_unused (*int)[1]
    prints back the same: true
    type S = {a: .empty_pod_reference_only (*int)[1]}
    declare g(.empty_pod_reference_only (*int)[1]) : .empty_pod_reference_only (*int)[1]
    define f(p: .empty_pod_reference_only (*int)[1]) : void {
    local x: .empty_pod_reference_only (*int)[1], y: .tmp = "7" .empty_pod_reference_only (*int)[1]
    prints back the same: true
    type S = {a: .modify_in_block (*int)[1]}
    declare g(.modify_in_block (*int)[1]) : .modify_in_block (*int)[1]
    define f(p: .modify_in_block (*int)[1]) : void {
    local x: .modify_in_block (*int)[1], y: .tmp = "7" .modify_in_block (*int)[1]
    prints back the same: true
    type S = {a: .structured_binding (*int)[1]}
    declare g(.structured_binding (*int)[1]) : .structured_binding (*int)[1]
    define f(p: .structured_binding (*int)[1]) : void {
    local x: .structured_binding (*int)[1], y: .tmp = "7" .structured_binding (*int)[1]
    prints back the same: true
    type S = {a: .final (*int)[1]}
    declare g(.final (*int)[1]) : .final (*int)[1]
    define f(p: .final (*int)[1]) : void {
    local x: .final (*int)[1], y: .tmp = "7" .final (*int)[1]
    prints back the same: true
    type S = {a: .notnull (*int)[1]}
    declare g(.notnull (*int)[1]) : .notnull (*int)[1]
    define f(p: .notnull (*int)[1]) : void {
    local x: .notnull (*int)[1], y: .tmp = "7" .notnull (*int)[1]
    prints back the same: true
    type S = {a: .constant (*int)[1]}
    declare g(.constant (*int)[1]) : .constant (*int)[1]
    define f(p: .constant (*int)[1]) : void {
    local x: .constant (*int)[1], y: .tmp = "7" .constant (*int)[1]
    prints back the same: true
    |}]


let%expect_test "an attribute without values before a function type" =
  parse_and_print
    {|
.source_language = "C"

declare g(.notnull (fun (int) -> int), .notnull (fun _ -> _)) : void

define f(p: .notnull (fun (int) -> int)) : void {
  local x: .cleanup (fun _ -> _)
  #entry:
      ret null
}
|} ;
  [%expect
    {|
    declare g(.notnull (fun (int) -> int), .notnull (fun _ -> _)) : void
    define f(p: .notnull (fun (int) -> int)) : void {
    local x: .cleanup (fun _ -> _)
    prints back the same: true
    |}]


let%expect_test "two attributes without values before an array of pointers" =
  parse_and_print
    {|
.source_language = "C"

global g: .static_global .constant_array (*int)[2]

global h: .translation_unit = "t.c" .static_global .constant_array (*int)[2]

type S = {a: .final .notnull (*int)[1]}

define f(p: .notnull .constant (*int)[1]) : void {
  local x: .cleanup .constexpr (*int)[1]
  #entry:
      ret null
}
|} ;
  [%expect
    {|
    global g: .static_global .constant_array (*int)[2]
    global h: .translation_unit = "t.c" .static_global .constant_array (*int)[2]
    type S = {a: .final .notnull (*int)[1]}
    define f(p: .notnull .constant (*int)[1]) : void {
    local x: .cleanup .constexpr (*int)[1]
    prints back the same: true
    |}]


let%expect_test "a call, and a call with a blank before its parenthesis, still parse" =
  parse_and_print
    {|
.source_language = "C"

declare g(int) : int

declare A.h(int) : int

define f(p: .notnull *int) : int {
  #entry:
      n0 = g(1)
      n1 = g (n0)
      n2 = A.h(n1)
      n3 = A.h (n2)
      ret n3
}
|} ;
  [%expect {|
    define f(p: .notnull *int) : int {
    prints back the same: true
    |}]

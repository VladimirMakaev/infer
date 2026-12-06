(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

(* The clang frontend loads into the dummy identifier [_] a value it discards, such as the object a
   destructor injected at the end of a scope is called on: [_=*&guard]. The analyses skip such a
   load (Starvation, Pulse, BufferOverrun, liveness, ...), but Textual names every loaded
   identifier. A C load of a struct-typed variable whose identifier no instruction reads is read
   back as a discarded load; any other load keeps its identifier, read or not, as clang makes
   those. The Java frontend dereferences the receiver of a virtual call, and the array of a length
   or an element, the same way, and Cost does not count such a load: a Java load of an object or
   array type from an identifier that no instruction reads is read back as discarded. *)

open! IStd
module F = Format

let textual_sourcefile = Textual.SourceFile.create "discarded_load.sil"

let capture text =
  let open IResult.Let_syntax in
  let* module_ = TextualParser.parse_string textual_sourcefile text in
  let* module_ =
    TextualParser.TextualFile.verify textual_sourcefile module_ |> Result.map_error ~f:snd
  in
  TextualParser.TextualFile.textual_to_sil textual_sourcefile module_
  |> Result.map ~f:(fun (({cfg} : TextualParser.TextualFile.sil), _) -> cfg)
  |> Result.map_error ~f:snd


let print_loads text =
  match capture text with
  | Error errs ->
      List.iter errs ~f:(fun err ->
          F.printf "%a@\n" (TextualParser.pp_error textual_sourcefile) err )
  | Ok cfg ->
      Cfg.iter_sorted cfg ~f:(fun pdesc ->
          Procdesc.iter_instrs
            (fun _ (instr : Sil.instr) ->
              match instr with
              | Load {id; e= Lvar pvar} ->
                  F.printf "load of %s: %s@\n"
                    (Mangled.to_string (Pvar.get_name pvar))
                    (if Ident.is_none id then "discarded" else "kept")
              | Load {id; e= Var _; typ} ->
                  F.printf "load through an identifier, at type %a: %s@\n" (Typ.pp_full Pp.text) typ
                    (if Ident.is_none id then "discarded" else "kept")
              | _ ->
                  () )
            pdesc )


let%expect_test
    "an unread load of a struct variable is read back as discarded, other loads are kept" =
  print_loads
    {|
.source_language = "C"

type Guard = {m: int}

define f(this: *Guard) : void {
  local guard: Guard, read: Guard, copy: Guard, k: int
  #entry:
      n0:Guard = load &guard
      n1:int = load &k
      n2:*Guard = load &this
      n3:Guard = load &read
      store &copy <- n3:Guard
      ret null
}
|} ;
  [%expect
    {|
    load of guard: discarded
    load of k: kept
    load of this: kept
    load of read: kept
    |}]


let%expect_test "outside C, an unread load of a struct variable is kept" =
  print_loads
    {|
.source_language = "hack"

type Guard = {m: int}

define f() : void {
  local guard: Guard
  #entry:
      n0:Guard = load &guard
      ret null
}
|} ;
  [%expect {| load of guard: kept |}]


let%expect_test "an unread Java load of an object or array is read back as discarded" =
  print_loads
    {|
.source_language = "java"

type C = {f: int}

declare C.m(*C) : void

declare __get_array_length(*int[]) : int

define C.g(this: *C, a: *int[]) : int {
  local copy: C
  #entry:
      n0:*C = load &this
      n1:C = load n0
      n2 = n0.C.m()
      n3:*int[] = load &a
      n4:int[] = load n3
      n5 = __get_array_length(n3)
      n6:C = load n0
      store &copy <- n6:C
      n7:int = load n0.C.f
      ret n5
}
|} ;
  [%expect
    {|
    load of this: kept
    load through an identifier, at type C: discarded
    load of a: kept
    load through an identifier, at type int[_*_]: discarded
    load through an identifier, at type C: kept
    |}]


let%expect_test "in C, an unread load through an identifier is kept" =
  print_loads
    {|
.source_language = "C"

type S = {m: int}

define f(p: *S) : void {
  #entry:
      n0:*S = load &p
      n1:S = load n0
      ret null
}
|} ;
  [%expect {|
    load of p: kept
    load through an identifier, at type S: kept
    |}]

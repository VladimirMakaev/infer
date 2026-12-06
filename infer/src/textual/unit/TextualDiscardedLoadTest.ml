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
   those. *)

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

(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

(* The order a file's procedures are analysed in is the order the cfg's hash table lists them, which
   depends on how many procedures the table holds. A C declaration that says more than a call site
   can gets a procdesc without a body; one that no procedure of the module calls is kept out of the
   cfg and stored as attributes only, as the clang frontend stores a method it declares but does not
   translate, so that declaring it does not reorder the analysis of the file. *)

open! IStd
module F = Format

let sourcefile = Textual.SourceFile.create "decls.sil"

let translate text =
  match TextualParser.parse_string sourcefile text with
  | Error _ ->
      print_endline "syntax error" ;
      None
  | Ok module_ -> (
    match TextualParser.TextualFile.translate_keeping_procs sourcefile module_ with
    | Error (_, errs) ->
        List.iter errs ~f:(fun err ->
            print_endline
              ("rejected: " ^ String.strip (TextualParser.error_to_string sourcefile err)) ) ;
        None
    | Ok translated ->
        Some translated )


let names cfg =
  Cfg.fold_sorted cfg ~init:[] ~f:(fun acc pdesc ->
      F.asprintf "%a%s" Procname.pp (Procdesc.get_proc_name pdesc)
        (if Procdesc.is_defined pdesc then "" else " (no body)")
      :: acc )
  |> List.rev |> String.concat ~sep:", "


let%expect_test "a declaration no procedure calls is kept out of the cfg" =
  Option.iter
    (translate
       {|
.source_language = "C"

declare .noreturn called(int) : void

declare .noreturn uncalled(int) : void

define caller() : void {
  #b0:
      n0 = called(1)
      ret null
}
|} )
    ~f:(fun ({sil= {cfg}; attributes_only} : TextualParser.TextualFile.translated) ->
      F.printf "cfg: %s@\nattributes only: %s@\n" (names cfg) (names attributes_only) ) ;
  [%expect {|
    cfg: called (no body), caller
    attributes only: uncalled (no body)
    |}]


(* [f0()] ... [f15()], each calling the next, with and without forty declarations no procedure
   calls *)
let module_text ~uncalled =
  let defines =
    List.init 16 ~f:(fun i ->
        if i < 15 then
          F.asprintf "define f%d() : void {\n  #b0:\n      n0 = f%d()\n      ret null\n}\n" i (i + 1)
        else F.asprintf "define f%d() : void {\n  #b0:\n      ret null\n}\n" i )
  in
  let declares =
    List.init uncalled ~f:(fun i -> F.asprintf "declare .noreturn unused%d(int) : void\n" i)
  in
  String.concat ~sep:"\n" ({|.source_language = "C"|} :: (declares @ defines))


let%expect_test "declarations no procedure calls do not change the order of the file's procedures" =
  let order uncalled =
    Option.map
      (translate (module_text ~uncalled))
      ~f:(fun {TextualParser.TextualFile.sil= {cfg}} -> Cfg.get_all_defined_proc_names cfg)
  in
  ( match (order 0, order 40) with
  | Some without, Some with_declarations ->
      F.printf "same order: %b@\n" (List.equal Procname.equal without with_declarations)
  | _ ->
      () ) ;
  [%expect {| same order: true |}]

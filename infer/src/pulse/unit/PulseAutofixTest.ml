(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

open! IStd
module Jsonbug_t = ATDGenerated.Jsonbug_t

(** run [f] on a procedure of a source file whose only text is [text] *)
let with_source text ~f =
  let path = Stdlib.Filename.temp_file "pulse_autofix_position" ".src" in
  Exn.protect
    ~finally:(fun () -> Stdlib.Sys.remove path)
    ~f:(fun () ->
      Out_channel.write_all path ~data:(text ^ "\n") ;
      let file = SourceFile.from_abs_path path in
      let procname = Procname.from_string_c_fun "autofix_test" in
      let procdesc = Procdesc.from_proc_attributes (ProcAttributes.default file procname) in
      f file procname procdesc )


let original = "auto copy = "

let replacement = "auto& copy = "

(** the autofix of a copy [auto copy = source.get();] reported at [line] and [col] *)
let autofix ?(line = 1) ~col text =
  with_source text ~f:(fun file procname procdesc ->
      let pvar name = Pvar.mk (Mangled.from_string name) procname in
      let diagnostic =
        PulseDiagnostic.UnnecessaryCopy
          { copied_into= PulseAttribute.CopiedInto.IntoVar {copied_var= Var.of_pvar (pvar "copy")}
          ; source_typ= None
          ; source_opt=
              Some
                ( PulseDecompilerExpr.PVar (pvar "source")
                , [PulseDecompilerExpr.MethodCall (PulseCallEvent.Model "get")] )
          ; location= {(Location.none file) with line; col}
          ; copied_location= None
          ; location_instantiated= None
          ; from= PulseAttribute.CopyOrigin.CopyCtor
          ; has_no_move_operations= false
          ; move_copies= false
          ; in_conditional_arm= false }
      in
      PulseAutofix.get_autofix procdesc diagnostic )


let direct = function
  | [{Jsonbug_t.original= Some text; replacement= Some edit; additional= None}] ->
      String.equal text original && String.equal edit replacement
  | _ ->
      false


let additional ?(original = original) ?(replacement = replacement) ~column = function
  | [ { Jsonbug_t.original= None
      ; replacement= None
      ; additional= Some [{line; column= actual_column; original= text; replacement= edit}] } ] ->
      Int.equal line 1 && Int.equal actual_column column && String.equal text original
      && String.equal edit replacement
  | _ ->
      false


let source = "auto copy = source.get();"

let%test "matching source position keeps the direct edit" = direct (autofix ~col:1 source)

let%test "columns are one-based" = direct (autofix ~col:3 ("  " ^ source))

let%test "valid mismatching position keeps the fallback edit" =
  additional ~column:3 (autofix ~col:1 ("  " ^ source))


let%test "last character keeps the fallback edit without reading past the line" =
  additional ~column:1 (autofix ~col:(String.length source) source)


let%test "end-of-line position keeps the valid fallback" =
  additional ~column:1 (autofix ~col:(String.length source + 1) source)


let%test "past end of line withholds the edit even when text matches elsewhere" =
  List.is_empty (autofix ~col:(String.length source + 2) source)


let%test "zero column withholds the edit" = List.is_empty (autofix ~col:0 source)

let%test "unknown column withholds the edit" = List.is_empty (autofix ~col:(-1) source)

let%test "minimum column does not wrap when converted to an offset" =
  List.is_empty (autofix ~col:Int.min_value source)


let%test "maximum column withholds the edit" = List.is_empty (autofix ~col:Int.max_value source)

let%test "empty line has no edit" = List.is_empty (autofix ~col:1 "")

let%test "out-of-range column on an empty line has no edit" = List.is_empty (autofix ~col:9 "")

let%test "missing source line has no edit" = List.is_empty (autofix ~line:2 ~col:1 source)

(** the autofix of an unawaited Hack awaitable allocated at [col] of the only line *)
let await_autofix ~col text =
  with_source text ~f:(fun file _procname procdesc ->
      let location = {(Location.none file) with line= 1; col} in
      let diagnostic =
        PulseDiagnostic.ResourceLeak
          { resource= PulseDiagnostic.Awaitable
          ; allocation_trace= PulseTrace.Immediate {location; history= PulseValueHistory.epoch}
          ; location }
      in
      let language = Language.get_language () in
      Language.set_language Language.Hack ;
      Exn.protect
        ~finally:(fun () -> Language.set_language language)
        ~f:(fun () -> PulseAutofix.get_autofix procdesc diagnostic) )


let hack_source = "$_ = $x->genFoo();"

let await_edit = additional ~original:"$x->genFoo()" ~replacement:"await $x->genFoo()" ~column:6

let%test "hack: known line with an unknown column keeps the whole-line await edit" =
  await_edit (await_autofix ~col:(-1) hack_source)


let%test "hack: zero column keeps the whole-line await edit" =
  await_edit (await_autofix ~col:0 hack_source)


let%test "hack: minimum column searches the whole line without wrapping" =
  await_edit (await_autofix ~col:Int.min_value hack_source)


let%test "hack: column of the call keeps the await edit" =
  await_edit (await_autofix ~col:6 hack_source)


let%test "hack: past-end column withholds the await edit" =
  List.is_empty (await_autofix ~col:(String.length hack_source + 2) hack_source)

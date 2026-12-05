(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

(* A method defined in another file is declared from its first call, whose receiver may be a
   subclass of the method's class: [Base::set] called on a [Derived] is declared with a [*Derived]
   receiver. Read back, the call must name the procedure the other file defines, or the analyses do
   not find its summary. *)

open! IStd
module F = Format

let printf fmt = F.kasprintf print_string fmt

let to_sil name text =
  let sourcefile = Textual.SourceFile.create name in
  match
    let open IResult.Let_syntax in
    let* module_ = TextualParser.parse_string sourcefile text in
    let* module_ = TextualParser.TextualFile.verify sourcefile module_ |> Result.map_error ~f:snd in
    TextualParser.TextualFile.textual_to_sil sourcefile module_ |> Result.map_error ~f:snd
  with
  | Ok (({cfg} : TextualParser.TextualFile.sil), _) ->
      cfg
  | Error errs ->
      List.iter errs ~f:(fun err -> printf "%a@\n" (TextualParser.pp_error sourcefile) err) ;
      Cfg.create ()


let defined cfg =
  Cfg.fold_sorted cfg ~init:[] ~f:(fun acc pdesc ->
      if Procdesc.is_defined pdesc then Procdesc.get_proc_name pdesc :: acc else acc )


let callees cfg =
  Cfg.fold_sorted cfg ~init:[] ~f:(fun acc pdesc ->
      Procdesc.fold_instrs pdesc ~init:acc ~f:(fun acc _ (instr : Sil.instr) ->
          match instr with Call (_, Const (Cfun callee), _, _, _) -> callee :: acc | _ -> acc ) )


let types = {|
type Base = {x: int}

type Derived extends Base = {y: int}
|}

let base_file =
  {|
.source_language = "C"
|} ^ types
  ^ {|
define .plain_name = "set" Base.`set(15225873734797822595)`(this: *Base, v: int) : void {
  #entry:
      n0:*Base = load &this
      n1:int = load &v
      store n0.Base.x <- n1:int
      ret null
}

define .plain_name = "make" Base.`make(class Derived)(42)`(d: *Derived) : void {
  #entry:
      ret null
}
|}


(* [Derived::run] calls [Base::set] on itself, and the static [Base::make] with itself *)
let derived_file =
  {|
.source_language = "C"
|} ^ types
  ^ {|
declare .plain_name = "set" Base.`set(15225873734797822595)`(*Derived, int) : void

declare .plain_name = "make" Base.`make(class Derived)(42)`(*Derived) : void

define .plain_name = "run" Derived.`run(7)`(this: *Derived) : void {
  #entry:
      n0:*Derived = load &this
      n1 = Base.`set(15225873734797822595)`(n0, 1)
      n2 = Base.`make(class Derived)(42)`(n0)
      ret null
}
|}


let%expect_test "a method called on a subclass in another file names the method defined there" =
  let defined = defined (to_sil "base.sil" base_file) in
  List.iter
    (callees (to_sil "derived.sil" derived_file))
    ~f:(fun callee ->
      printf "%a: %s@\n" Procname.pp_unique_id callee
        ( if List.mem defined callee ~equal:Procname.equal then "the procedure base.sil defines"
          else "NO procedure base.sil defines" ) ) ;
  [%expect
    {|
    class Base::make(class Derived)(42): the procedure base.sil defines
    class Base::set(15225873734797822595): the procedure base.sil defines
    |}]

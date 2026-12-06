(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

(* Clang passes a class by value as a reference to a copy: the callee's formal is a reference,
   marked [.by_value] since it is not one of the procedure's reference formals, and the native call
   gives its argument, the address of the copy, the type of the class itself. The models that report
   a copy name it by that type. Read back, such an argument has the class type; an argument of a
   reference formal keeps the reference type, and so does a receiver that a call site types as a
   reference. *)

open! IStd
module F = Format

let printf fmt = F.kasprintf print_string fmt

let to_sil text =
  let sourcefile = Textual.SourceFile.create "byvalue.sil" in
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


let print_call_args text =
  Cfg.iter_sorted (to_sil text) ~f:(fun pdesc ->
      Procdesc.iter_instrs
        (fun _ (instr : Sil.instr) ->
          match instr with
          | Call (_, Const (Cfun callee), args, _, _) ->
              printf "%s(%a)@\n" (Procname.get_method callee)
                (Pp.seq ~sep:", " (fun f (_, typ) -> Typ.pp_full Pp.text f typ))
                args
          | _ ->
              () )
        pdesc )


(* [copy] takes an [Arr] by value, [keep] by reference; [Arr::size]'s receiver is typed as a
   reference by a call site, and [Arr::merge] takes another [Arr] by value; [count] has a [.by_value]
   reference to an [int], which is not a class *)
let module_ =
  {|
.source_language = "C"

type Arr = {size: int}

declare copy(.by_value .lvalue_reference *Arr) : void

declare keep(.lvalue_reference *Arr) : void

declare .plain_name = "size" Arr.`size(1)`(.by_value .lvalue_reference *Arr) : int

declare .plain_name = "merge" Arr.`merge(2)`(.by_value .lvalue_reference *Arr, .by_value .lvalue_reference *Arr) : void

declare count(.by_value .lvalue_reference *int) : int

define run(arr: *Arr, n: *int) : void {
  local tmp: Arr, other: Arr
  #entry:
      n0 = copy(&tmp)
      n1 = keep(&tmp)
      n2 = Arr.`size(1)`(&tmp)
      n3 = Arr.`merge(2)`(&tmp, &other)
      n4:*int = load &n
      n5 = count(n4)
      ret null
}
|}


let%expect_test "an argument passed by value as a reference to a copy has the type of its class" =
  print_call_args module_ ;
  [%expect
    {|
    copy(Arr)
    keep(Arr&)
    size(Arr&)
    merge(Arr&, Arr)
    count(int&)
    |}]

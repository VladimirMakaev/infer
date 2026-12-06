(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

(* A C++ callee declared from its first call takes the classes of that call's arguments. A method of
   a base class called on two subclasses is declared with the first subclass as its receiver, and
   the native call on the second subclass keeps that second class (clang's derived-to-base
   conversion does not change the type of the argument): the models that key on the class of the
   receiver tell the two calls apart by it. Read back, each argument keeps the class of its own
   expression when it is a subclass of the formal's class. *)

open! IStd
module F = Format

let printf fmt = F.kasprintf print_string fmt

let to_sil text =
  let sourcefile = Textual.SourceFile.create "args.sil" in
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


(* [Map::get] of the base class [Map], declared from a call on [ValueMap] (as a method a module
   only calls is); [FastMap] derives from [ValueMap], [Other] from nothing *)
let module_ =
  {|
.source_language = "C"

type Map = {size: int}

type ValueMap extends Map = {v: int}

type FastMap extends ValueMap = {f: int}

type Other = {o: int}

declare .plain_name = "get" Map.`get(1)`(*ValueMap, int) : int

declare .plain_name = "size_of" Map.`size_of(2)`(.lvalue_reference *ValueMap) : int

declare .plain_name = "count" Map.`count(3)`(*Map) : int

define .plain_name = "run" `run{4}`(fast: *FastMap, value: *ValueMap, other: *Other) : void {
  local local_fast: FastMap
  #entry:
      n0:*FastMap = load &fast
      n1 = Map.`get(1)`(n0, 1)
      n2:*ValueMap = load &value
      n3 = Map.`get(1)`(n2, 2)
      n4 = Map.`size_of(2)`(n0)
      n5 = Map.`get(1)`(&local_fast, 3)
      n6:*Other = load &other
      n7 = Map.`count(3)`(n6)
      n8 = Map.`count(3)`(n0)
      ret null
}
|}


let%expect_test "an argument keeps the class of its own expression when it is a subclass" =
  print_call_args module_ ;
  [%expect
    {|
    get(FastMap*, int)
    get(ValueMap*, int)
    size_of(FastMap&)
    get(FastMap*, int)
    count(Map*)
    count(FastMap*)
    |}]


(* a const object of a subclass, passed where the callee takes a pointer to the base class without
   const (a method called on a const object of the subclass): the argument keeps both its own class
   and its const, as in the native call; a const object of the formal's own class keeps its const *)
let const_module =
  {|
.source_language = "C"

type Map = {size: int}

type FastMap extends Map = {f: int}

declare .plain_name = "count" Map.`count(3)`(*Map) : int

define .plain_name = "run" `run{4}`(cfast: *.constant FastMap, cmap: *.constant Map) : void {
  #entry:
      n0:*.constant FastMap = load &cfast
      n1 = Map.`count(3)`(n0)
      n2:*.constant Map = load &cmap
      n3 = Map.`count(3)`(n2)
      ret null
}
|}


let%expect_test "a const argument of a subclass keeps its class and its const" =
  print_call_args const_module ;
  [%expect {|
    count(FastMap const *)
    count(Map const *)
    |}]

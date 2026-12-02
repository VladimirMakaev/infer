(*
 * Copyright (c) 2009-2013, Monoidics ltd.
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

(** The Smallfoot Intermediate Language: Binary Operators *)

open! IStd

(** Binary operations *)
type t =
  | PlusA of Typ.ikind option [@ignore] [@pb 1]  (** arithmetic + *)
  | PlusPI [@pb 2]  (** pointer + integer *)
  | MinusA of Typ.ikind option [@ignore] [@pb 3]  (** arithmetic - *)
  | MinusPI [@pb 4]  (** pointer - integer *)
  | MinusPP [@pb 5]  (** pointer - pointer *)
  | Mult of Typ.ikind option [@ignore] [@pb 6]  (** * *)
  | DivI [@pb 7]  (** / for integers *)
  | DivF [@pb 8]  (** / for floats *)
  | Mod [@pb 9]  (** % *)
  | Shiftlt [@pb 10]  (** shift left *)
  | Shiftrt [@pb 11]  (** shift right *)
  | Lt [@pb 12]  (** < (arithmetic comparison) *)
  | Gt [@pb 13]  (** > (arithmetic comparison) *)
  | Le [@pb 14]  (** <= (arithmetic comparison) *)
  | Ge [@pb 15]  (** >= (arithmetic comparison) *)
  | Eq [@pb 16]  (** == (arithmetic comparison) *)
  | Ne [@pb 17]  (** != (arithmetic comparison) *)
  | BAnd [@pb 18]  (** bitwise and *)
  | BXor [@pb 19]  (** exclusive-or *)
  | BOr [@pb 20]  (** inclusive-or *)
  | LAnd [@pb 21]  (** logical and. Does not always evaluate both operands. *)
  | LOr [@pb 22]  (** logical or. Does not always evaluate both operands. *)
[@@deriving compare, equal, hash, normalize, yojson_of, capture]

let to_string = function
  | PlusA _ ->
      "+"
  | PlusPI ->
      "+"
  | MinusA _ | MinusPP ->
      "-"
  | MinusPI ->
      "-"
  | Mult _ ->
      "*"
  | DivI ->
      "/"
  | DivF ->
      "/."
  | Mod ->
      "%"
  | Shiftlt ->
      "<<"
  | Shiftrt ->
      ">>"
  | Lt ->
      "<"
  | Gt ->
      ">"
  | Le ->
      "<="
  | Ge ->
      ">="
  | Eq ->
      "=="
  | Ne ->
      "!="
  | BAnd ->
      "&"
  | BXor ->
      "^"
  | BOr ->
      "|"
  | LAnd ->
      "&&"
  | LOr ->
      "||"


let str pe binop =
  match pe.Pp.kind with
  | HTML -> (
    match binop with
    | Ge ->
        " &gt;= "
    | Le ->
        " &lt;= "
    | Gt ->
        " &gt; "
    | Lt ->
        " &lt; "
    | Shiftlt ->
        " &lt;&lt; "
    | Shiftrt ->
        " &gt;&gt; "
    | _ ->
        to_string binop )
  | _ ->
      to_string binop


let pp f binop = Format.fprintf f "%s" (to_string binop)

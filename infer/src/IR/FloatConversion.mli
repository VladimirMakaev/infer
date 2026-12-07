(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

open! IStd

(** The conversions of C that can change a value of arithmetic type and involve a floating type, on
    exact rational values. [float] is IEEE 754 binary32 and [double] binary64; the format of
    [long double] depends on the target and is not modelled. The rounding mode of a conversion is
    not known, so an inexact rounding has two possible results. *)

type t =
  | ToFloating of Typ.fkind  (** to [float] or [double] *)
  | ToIntegral
      (** from a floating type to an integer type, of a value of that type: truncation towards zero
      *)
[@@deriving compare, equal]

val roundings : Typ.fkind -> Q.t -> (Q.t * Q.t) option
(** [roundings fkind q]: the values of [fkind] below and above [q], equal when [q] is one of them;
    [None] when one is an infinity, or for [long double] *)

val is_exact : IntegerWidths.t -> Typ.ikind -> Typ.fkind -> bool
(** whether every value of the integer type is a value of [float] or [double] *)

val is_widening : Typ.fkind -> Typ.fkind -> bool
(** [is_widening from to_]: whether every value of [from] is a value of [to_] *)

val bound_above : t -> strict:bool -> Q.t -> Q.t option
(** [bound_above conversion ~strict c]: a lower bound of the converted values of the operands above
    [c], strictly when [strict], in any rounding direction *)

val bound_below : t -> strict:bool -> Q.t -> Q.t option
(** likewise, an upper bound of the converted values of the operands below [c] *)

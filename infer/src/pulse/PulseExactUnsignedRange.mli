(*
 * Copyright (c) Meta Platforms, Inc. and affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

open! IStd
module F = Format
module AbstractValue = PulseAbstractValue

(** Payloads of {!PulseAttribute.ExactUnsignedRange} and {!PulseAttribute.UnsignedCellView}. *)

type bound = AbstractValue.t * IntLit.t [@@deriving compare, equal, yojson_of]

(** What is known of an exact value [v] of an unsigned [kind] from comparisons of [v] itself with
    constants and with other exact values only, never from the path condition: [v] is in
    [[lower, upper]], at most [w + k] for each [(w, k)] in [at_most] and at least [w + k] for each
    [(w, k)] in [at_least] (another exact value [w], kept so that the bound becomes a number once
    [w]'s value is known, for instance in a caller). *)
type t =
  {kind: Typ.ikind; lower: IntLit.t; upper: IntLit.t; at_most: bound list; at_least: bound list}
[@@deriving compare, equal, yojson_of]

(** On the address of a cell: [value] was stored in the cell, or read from it when the read brought
    the cell into the state, as a [view_kind]; [literal] when it was stored from that integer
    literal. *)
type view = {view_kind: Typ.ikind; value: AbstractValue.t; literal: IntLit.t option}
[@@deriving compare, equal, yojson_of]

val pp : F.formatter -> t -> unit

val pp_view : F.formatter -> view -> unit

val kind_of_typ : Typ.t -> Typ.ikind option
(** the unsigned integer kind of [typ] when values of that type can be exact: not [bool], whose
    conversions are not translated, nor plain [char], whose signedness depends on the target *)

val view_kind_of_typ : Typ.t -> Typ.ikind option
(** the integer kind of [typ] for an {!PulseAttribute.UnsignedCellView}: any integer kind but
    [bool], as an exact value can be stored into, and read from, a wider signed integer *)

val range : Typ.ikind -> (Z.t * Z.t) option

val contains : outer:Typ.ikind -> inner:Typ.ikind -> bool
(** the range of [outer] contains that of [inner]; false when the widths are not known *)

val same_range : Typ.ikind -> Typ.ikind -> bool

val typ_preserves : Typ.ikind -> Typ.t -> bool
(** every value of the kind is also a value of [typ], so that converting it to [typ] leaves it
    unchanged *)

val full : Typ.ikind -> t option
(** the whole range of the kind, no symbolic bound; [None] when the widths are not known *)

val literal_in : Typ.ikind -> IntLit.t -> bool
(** the literal is a value of the kind, so storing it as one does not change it *)

val lower : t -> Z.t

val upper : t -> Z.t

val is_empty : t -> bool

val at_most : Z.t -> t -> t

val at_least : Z.t -> t -> t

val differs_from : Z.t -> t -> t
(** [v != z]: moves an end of the interval that is [z] *)

val add_at_most : bound -> t -> t

val add_at_least : bound -> t -> t

val meet : t -> t -> t
(** both hold of the same value; keeps the kind of the first *)

val hull : kind:Typ.ikind -> t -> t -> t
(** either holds; drops the symbolic bounds *)

val wider : Typ.ikind -> Typ.ikind -> Typ.ikind option
(** the kind whose range contains that of both, if one contains the other *)

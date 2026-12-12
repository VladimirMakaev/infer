(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

open! IStd
module F = Format
module AbstractValue = PulseAbstractValue
module Access = PulseAccess
module CallEvent = PulseCallEvent
module DecompilerExpr = PulseDecompilerExpr
module ValueHistory = PulseValueHistory

(** {1 Describe abstract values in terms of source code elements} *)

type key = AbstractValue.t

type t

val pp : F.formatter -> t -> unit

val empty : t

val invalid : t

val add_var_source : key -> Var.t -> t -> t

val add_block_source : key -> string -> t -> t

val add_call_source :
  key -> CallEvent.t -> ((AbstractValue.t * ValueHistory.t) * Typ.t) list -> t -> t

val add_access_source : key -> Access.t -> src:key -> t -> t

val find_access : key -> Access.t -> src:key -> t -> DecompilerExpr.t option
(** The expression for the value reached from [src] by [access], without recording it; [None] when
    [src] has no expression of its own. *)

val add_iterator_source : key -> CallEvent.t -> src:key -> is_reference_receiver:bool -> t -> t
(** Record an iterator's modeled dereference/operator call instead of exposing its synthetic array
    and position. Unknown receivers retain their existing provenance. *)

val find : AbstractValue.t -> t -> DecompilerExpr.t

val keep_source : src:key -> held_by:Ident.t -> key -> t -> t
(** The identifier [held_by] holds [src], which now stands for the value, e.g. after the two were
    found equal. Unless the value has an expression of its own, or [src] has none, describe the
    value as [src] when it is read from [held_by], see {!find_held_by}. Other expressions that
    evaluate to the value keep their description. *)

val find_held_by : Ident.t -> key -> t -> DecompilerExpr.t option
(** The expression {!keep_source} gave to the value read from the identifier, if any. *)

val has_borrowed : t -> bool
(** Whether {!keep_source} gave an expression that {!drop_borrowed} has not dropped yet. *)

val drop_borrowed : Ident.t list -> t -> t
(** The identifiers go out of scope: forget the expressions {!keep_source} gave for them. *)

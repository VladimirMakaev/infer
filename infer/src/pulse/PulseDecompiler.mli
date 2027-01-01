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

val add_null_case : ValueHistory.t -> DecompilerExpr.source_expr -> t -> t
(** Name the null that a model's null case left with this history (see {!find_null_case}). *)

val add_null_case_of : ValueHistory.t -> src:key -> t -> t
(** {!add_null_case} with the expression of [src], if [src] has one. *)

val find_null_case : AbstractValue.t * ValueHistory.t -> t -> DecompilerExpr.t option
(** The name of the null case whose history this is exactly: a value with that history is the null
    itself, not a copy that went through memory. *)

val find_access : key -> Access.t -> src:key -> t -> DecompilerExpr.t option
(** The expression for the value reached from [src] by [access], without recording it; [None] when
    [src] has no expression of its own. *)

val add_iterator_source : key -> CallEvent.t -> src:key -> is_reference_receiver:bool -> t -> t
(** Record an iterator's modeled dereference/operator call instead of exposing its synthetic array
    and position. Unknown receivers retain their existing provenance. *)

val find : AbstractValue.t -> t -> DecompilerExpr.t

(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

open! IStd
module AbductiveDomain = PulseAbductiveDomain
module AbstractValue = PulseAbstractValue
module CallEvent = PulseCallEvent
module DecompilerExpr = PulseDecompilerExpr
module ValueHistory = PulseValueHistory
module ValueOrigin = PulseValueOrigin

(** {1 Wrapper to access the [PulseDecompiler.t] inside [AbductiveDomain.t]; all of the interface of
    [PulseDecompiler] is duplicated for ease of use} *)

val add_call_source :
     AbstractValue.t
  -> CallEvent.t
  -> ((AbstractValue.t * ValueHistory.t) * Typ.t) list
  -> AbductiveDomain.t
  -> AbductiveDomain.t

val find : AbstractValue.t -> AbductiveDomain.t -> DecompilerExpr.t

val keep_source_of_merged :
  held_by:Ident.t -> AbstractValue.t -> AbductiveDomain.t -> AbductiveDomain.t
(** After the value, held by the identifier [held_by], has been found equal to another one, the
    state uses that other value in its place. If that other value has no expression, a read of
    [held_by] keeps being described with the value's expression, see {!find_held_by}; other
    expressions that evaluate to it are not. *)

val find_held_by : Ident.t -> AbstractValue.t -> AbductiveDomain.t -> DecompilerExpr.t option
(** The description {!keep_source_of_merged} kept for the value read from the identifier. *)

val drop_borrowed_names : Var.t list -> AbductiveDomain.t -> AbductiveDomain.t
(** The variables go out of scope: see {!Decompiler.drop_borrowed}. *)

val find_from_origin : ValueOrigin.t -> AbductiveDomain.t -> DecompilerExpr.t
(** Like {!find}, but names the memory cell the value was loaded from when there is one, or uses
    {!find_held_by} for a value read from an identifier. The decompiler keeps one expression per
    value, so a value shared with unrelated expressions, every null pointer and every zero of a path
    among them, carries whichever name was recorded last; the origin of a load is not shared. Falls
    back to {!find}. *)

val find_call_argument :
  Exp.t -> AbstractValue.t * ValueHistory.t -> AbductiveDomain.t -> DecompilerExpr.t
(** Name an already-evaluated argument from its expression and load origin before summary
    materialization can rename equal values. Literal arguments do not borrow a value's name. *)

val add_iterator_source :
     AbstractValue.t
  -> CallEvent.t
  -> src:AbstractValue.t
  -> is_reference_receiver:bool
  -> AbductiveDomain.t
  -> AbductiveDomain.t

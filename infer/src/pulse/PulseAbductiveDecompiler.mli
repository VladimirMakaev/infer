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

val add_null_case_source :
     Procdesc.t
  -> callee:Procname.t
  -> location:Location.t
  -> Ident.t
  -> src:AbstractValue.t
  -> AbductiveDomain.t
  -> AbductiveDomain.t
(** A model of the call to [callee] at [location] in the procedure has just bound the identifier to
    the null of its null case, equal to 0: name that null after [src], the value the call was named
    by, from the history the identifier now has. Every zero of a path is one value, so the name
    cannot go with the value: see {!find_null_case}. Nothing is named when the call is not the only
    one to that name on its source line, or when [callee] is a builtin standing for an operator. *)

val add_null_case_expr :
     Procdesc.t
  -> callee:Procname.t
  -> location:Location.t
  -> Ident.t
  -> DecompilerExpr.source_expr
  -> AbductiveDomain.t
  -> AbductiveDomain.t
(** {!add_null_case_source} with the expression to name the null by *)

val find_null_case :
  AbstractValue.t * ValueHistory.t -> AbductiveDomain.t -> DecompilerExpr.t option
(** The name of the null case whose history this is: the value is the null a model's null case
    returned, reaching here without going through memory. [None] otherwise. *)

val find : AbstractValue.t -> AbductiveDomain.t -> DecompilerExpr.t

val find_from_origin : ValueOrigin.t -> AbductiveDomain.t -> DecompilerExpr.t
(** Like {!find}, but names the memory cell the value was loaded from when there is one. The
    decompiler keeps one expression per value, so a value shared with unrelated expressions, every
    null pointer and every zero of a path among them, carries whichever name was recorded last; the
    origin of a load is not shared. Falls back to {!find}. *)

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

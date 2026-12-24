(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

open! IStd
open PulseBasicInterface
open PulseDomainInterface
open PulseOperationResult.Import
open PulseModelsImport

(** Model of an object that may or may not contain a value, such as an optional: a pointer to the
    contained value and a flag that is 1 when the object is engaged and 0 when it is empty. *)

val internal_value_access : Access.t
(** the field pointing to the contained value *)

val has_value_access : Access.t
(** the field holding the flag *)

val to_internal_value_deref :
     PathContext.t
  -> access_mode
  -> Location.t
  -> AbstractValue.t * ValueHistory.t
  -> AbductiveDomain.t
  -> (AbductiveDomain.t * (AbstractValue.t * ValueHistory.t)) AccessResult.t
(** the contained value *)

val read_fields :
     PathContext.t
  -> Location.t
  -> value_mode:access_mode
  -> flag_mode:access_mode
  -> AbstractValue.t * ValueHistory.t
  -> AbductiveDomain.t
  -> (AbductiveDomain.t * (AbstractValue.t * ValueHistory.t) * (AbstractValue.t * ValueHistory.t))
     AccessResult.t
(** the contained value and the flag, read together *)

val prune_engaged :
     flag:AbstractValue.t
  -> pointer:AbstractValue.t
  -> AbductiveDomain.t
  -> AbductiveDomain.t AccessResult.t SatUnsat.t
(** assume the object is engaged *)

val must_be_valid_in_pre :
     AbstractValue.t
  -> AbductiveDomain.t
  -> (Timestamp.t * Trace.t * Invalidation.must_be_valid_reason option) option

val empty_after_access :
  AbstractValue.t -> AbductiveDomain.t -> AbductiveDomain.t AccessResult.t SatUnsat.t
(** the contained value [value] has been accessed on a path where the object is empty: a latent
    issue if [value] comes from the precondition, an infeasible path otherwise *)

val prune_empty :
     flag:AbstractValue.t
  -> value:AbstractValue.t
  -> AbductiveDomain.t
  -> AbductiveDomain.t AccessResult.t SatUnsat.t
(** assume the object is empty, see [empty_after_access] *)

val write_value :
     PathContext.t
  -> Location.t
  -> AbstractValue.t * ValueHistory.t
  -> value:AbstractValue.t * ValueHistory.t
  -> engaged:bool
  -> desc:string
  -> AbductiveDomain.t
  -> (AbductiveDomain.t * ((AbstractValue.t * ValueHistory.t) * (AbstractValue.t * ValueHistory.t)))
     AccessResult.t
(** set both fields; returns the field pointing to the contained value and the value written *)

val assign_none :
  ?marker:AbstractValue.t -> ValueHistory.t -> ValueOrigin.t -> desc:string -> model_no_non_disj
(** make the object empty; [marker] is the value to invalidate as the contained value, fresh by
    default *)

val assign_non_empty_value : ValueHistory.t -> ValueOrigin.t -> desc:string -> model_no_non_disj
(** make the object engaged with a fresh contained value *)

(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

open! IStd
open PulseBasicInterface
open PulseDomainInterface
open PulseModelsImport
open PulseOperationResult.Import

val matchers : matcher list

val eval :
     PathContext.t
  -> access_mode
  -> Location.t
  -> AbstractValue.t * ValueHistory.t
  -> AbductiveDomain.t
  -> (AbductiveDomain.t * (AbstractValue.t * ValueHistory.t)) AccessResult.t

val access : Access.t

val field : Fieldname.t

val size_field : Fieldname.t

val last_field : Fieldname.t

val element :
     PathContext.t
  -> Location.t
  -> AbstractValue.t * ValueHistory.t
  -> AbstractValue.t
  -> AbductiveDomain.t
  -> (AbductiveDomain.t * (AbstractValue.t * ValueHistory.t)) AccessResult.t

val eval_element :
     PathContext.t
  -> Location.t
  -> AbstractValue.t * ValueHistory.t
  -> AbstractValue.t
  -> AbductiveDomain.t
  -> (AbductiveDomain.t * (AbstractValue.t * ValueHistory.t)) AccessResult.t

val eval_pointer_to_last_element :
     PathContext.t
  -> Location.t
  -> AbstractValue.t * ValueHistory.t
  -> AbductiveDomain.t
  -> (AbductiveDomain.t * (AbstractValue.t * ValueHistory.t)) AccessResult.t

val size : AbstractValue.t * ValueHistory.t -> desc:string -> model_no_non_disj

val increase_size :
     PathContext.t
  -> Location.t
  -> AbstractValue.t * ValueHistory.t
  -> desc:string
  -> AbductiveDomain.t
  -> AbductiveDomain.t PulseOperationResult.t

val decrease_size :
     PathContext.t
  -> Location.t
  -> AbstractValue.t * ValueHistory.t
  -> desc:string
  -> AbductiveDomain.t
  -> AbductiveDomain.t PulseOperationResult.t

val empty : AbstractValue.t * ValueHistory.t -> desc:string -> model_no_non_disj

val default_constructor : AbstractValue.t * ValueHistory.t -> desc:string -> model_no_non_disj

val to_internal_size_deref :
     PathContext.t
  -> access_mode
  -> Location.t
  -> AbstractValue.t * ValueHistory.t
  -> AbductiveDomain.t
  -> (AbductiveDomain.t * (AbstractValue.t * ValueHistory.t)) AccessResult.t

val assign_size :
     PathContext.t
  -> Location.t
  -> AbstractValue.t * ValueHistory.t
  -> AbstractValue.t * ValueHistory.t
  -> desc:string
  -> AbductiveDomain.t
  -> AbductiveDomain.t AccessResult.t

val assign_size_constant :
     PathContext.t
  -> Location.t
  -> AbstractValue.t * ValueHistory.t
  -> constant:IntLit.t
  -> desc:string
  -> AbductiveDomain.t
  -> AbductiveDomain.t PulseOperationResult.t

module Iterator : sig
  val search_index :
       AbstractValue.t * ValueHistory.t
    -> AbductiveDomain.t
    -> (AbstractValue.t * ValueHistory.t) option

  val record_search_index :
       AbstractValue.t * ValueHistory.t
    -> AbstractValue.t * ValueHistory.t
    -> AbductiveDomain.t
    -> AbductiveDomain.t

  val forget_search_index :
    AbstractValue.t * ValueHistory.t -> AbductiveDomain.t -> AbductiveDomain.t

  val vector_positions_field : Fieldname.t

  val vector_positions :
    AbstractValue.t -> AbductiveDomain.t -> (AbstractValue.t * ValueHistory.t) option

  val vector_index :
    AbstractValue.t -> AbductiveDomain.t -> (AbstractValue.t * ValueHistory.t) option

  val record_vector_index :
       PathContext.t
    -> Location.t
    -> AbstractValue.t * ValueHistory.t
    -> AbstractValue.t * ValueHistory.t
    -> AbductiveDomain.t
    -> AbductiveDomain.t AccessResult.t

  val record_element_index :
       AbstractValue.t * ValueHistory.t
    -> AbstractValue.t * ValueHistory.t
    -> AbductiveDomain.t
    -> AbductiveDomain.t
  (** [record_element_index position index] records that [position] designates the element at
      [index], so that dereferencing it reads the cell [operator[]] reads *)

  val internal_pointer : Fieldname.t

  val to_internal_pointer_deref :
       PathContext.t
    -> access_mode
    -> Location.t
    -> AbstractValue.t * ValueHistory.t
    -> AbductiveDomain.t
    -> (AbductiveDomain.t * (AbstractValue.t * ValueHistory.t) * (AbstractValue.t * ValueHistory.t))
       AccessResult.t

  val check_not_end :
       Location.t
    -> ?index:AbstractValue.t * ValueHistory.t
    -> AbstractValue.t * ValueHistory.t
    -> AbductiveDomain.t
    -> AbductiveDomain.t AccessResult.t
  (** report an access to the end iterator of a collection if the value (or [index]) is the
      past-the-end value of the collection *)

  val to_internal_pointer :
       PathContext.t
    -> access_mode
    -> Location.t
    -> AbstractValue.t * ValueHistory.t
    -> AbductiveDomain.t
    -> (AbductiveDomain.t * (AbstractValue.t * ValueHistory.t)) AccessResult.t

  val position_in_range :
       desc:string
    -> AbstractValue.t * ValueHistory.t
    -> (AbstractValue.t * ValueHistory.t) list
    -> model_no_non_disj

  val compare_values :
    [< `Equal | `NotEqual] -> desc:string -> AbstractValue.t -> AbstractValue.t -> model_no_non_disj
  (** [operator==] or [operator!=] on two iterators whose positions are the given values *)

  val distance :
       desc:string
    -> AbstractValue.t * ValueHistory.t
    -> AbstractValue.t * ValueHistory.t
    -> model_no_non_disj

  val construct :
       PathContext.t
    -> Location.t
    -> ValueHistory.event
    -> init:AbstractValue.t * ValueHistory.t
    -> ref:AbstractValue.t * ValueHistory.t
    -> AbductiveDomain.t
    -> AbductiveDomain.t AccessResult.t

  val point_into :
       PathContext.t
    -> Location.t
    -> ValueHistory.event
    -> collection:AbstractValue.t * ValueHistory.t
    -> iter:AbstractValue.t * ValueHistory.t
    -> ?index:AbstractValue.t
    -> ?track_vector_index:bool
    -> AbductiveDomain.t
    -> AbductiveDomain.t AccessResult.t
  (** make [iter] point to the element at [index], or at an unknown position if not given, in the
      backing array of [collection], which is either a collection or an iterator into it *)

  val point_at :
       PathContext.t
    -> Location.t
    -> ValueHistory.event
    -> collection:AbstractValue.t * ValueHistory.t
    -> iter:AbstractValue.t * ValueHistory.t
    -> position:AbstractValue.t
    -> AbductiveDomain.t
    -> AbductiveDomain.t AccessResult.t
  (** make [iter] point into [collection] at the position of another iterator *)
end

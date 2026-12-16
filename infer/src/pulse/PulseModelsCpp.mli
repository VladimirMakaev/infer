(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

open! IStd
open PulseModelsImport
open PulseBasicInterface
open PulseDomainInterface

val abort_matchers : matcher list

val matchers : matcher list

val has_destructor_effects : Tenv.t -> Typ.Name.t -> bool
(** whether destroying a value of this class runs anything, so that something it owns is reclaimed
    with it *)

val preserves_string_proofs : Tenv.t -> Procname.t -> bool

module InitializerList : sig
  val is_type : Typ.t -> bool

  val copy_value :
       PathContext.t
    -> Location.t
    -> src:AbstractValue.t * ValueHistory.t
    -> dst:AbstractValue.t * ValueHistory.t
    -> AbductiveDomain.t
    -> AbductiveDomain.t AccessResult.t
end

module Vector : sig
  val at :
    desc:string -> AbstractValue.t * ValueHistory.t -> AbstractValue.t * 'a -> model_no_non_disj

  val invalidate_references :
    Invalidation.std_vector_function -> AbstractValue.t * ValueHistory.t -> model_no_non_disj

  val push_back : AbstractValue.t * ValueHistory.t -> desc:string -> model_no_non_disj
end

module TypeTaggedRef : sig
  val matchers : class_name:string -> accessor:string -> predicate:string -> matcher list
  (** Models for [class_name] (e.g. ["ns::Ref"]), a class holding a reference to an object of one of
      several types, whose const method template [accessor<T>()] returns the object when it has type
      [T] and null otherwise, and [predicate<T>() const] tells whether it does. Calls run as usual;
      the model relates the results of the two through a flag kept for each [T], which a call whose
      summary writes to a holder forgets. Not bound to any class yet. *)
end

module GenericMapCollection : sig
  val pair_second_access : Typ.t -> Typ.t -> Access.t
end

module Function : sig
  val operator_call :
       deref_lambda_ptr:bool
    -> (AbstractValue.t * ValueHistory.t) FuncArg.t
    -> (AbstractValue.t * ValueHistory.t) FuncArg.t list
    -> model
end

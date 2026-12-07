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

module TypeIndex : sig
  val is_standard_constructor : Tenv.t -> Procname.t -> bool
  (** a bodiless standard constructor of [std::type_index] (from a [const std::type_info&], or the
      implicit copy or move constructor) of a class with the layout of libstdc++ or libc++ *)

  val keep_allocation_of_constructed_object :
       before:AbductiveDomain.t
    -> this:AbstractValue.t
    -> ExecutionDomain.t AccessResult.t list
    -> ExecutionDomain.t AccessResult.t list
  (** after an unknown call to such a constructor, the object under construction keeps the
      allocation it had [before] the call *)
end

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

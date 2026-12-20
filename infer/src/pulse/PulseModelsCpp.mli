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

(** [__cxx_typeid(sizeof(std::type_info), operand, tests_null)] is a typeid that evaluates its
    operand, a glvalue of polymorphic class type; other typeid expressions have no third argument.
    The call of the first two arguments stays the unknown call it is for the others, and the
    evaluation is modelled around it. *)
module TypeInfo : sig
  val evaluated_operand :
       Procname.t option
    -> ValueOrigin.t FuncArg.t list
    -> (ValueOrigin.t FuncArg.t list * ValueOrigin.t FuncArg.t * bool) option
  (** for a typeid that evaluates its operand, the arguments of the call without the third one, the
      operand, and whether typeid tests the address of the operand for null *)

  val typeid :
       PathContext.t
    -> Location.t
    -> Ident.t * Typ.t
    -> ValueOrigin.t FuncArg.t
    -> tests_null:bool
    -> call:
         (   AbductiveDomain.t
          -> NonDisjDomain.t
          -> ExecutionDomain.t AccessResult.t list * NonDisjDomain.t )
    -> AbductiveDomain.t
    -> NonDisjDomain.t
    -> ExecutionDomain.t AccessResult.t list * NonDisjDomain.t
  (** [typeid path location ret operand ~tests_null ~call] runs [call] and models what typeid does
      around it. When [tests_null], typeid throws std::bad_typeid instead if the address is null:
      that exception is not modelled, so nothing is added unless the address is known not to be
      null. Otherwise typeid reads the dynamic type of the object, reported only when the object is
      known to be gone (deleted, freed, out of scope, or null from a null constant that the history
      of the operand records), and returns a descriptor, which is not null. Descriptors of the same
      type or object may still be the same object. *)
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

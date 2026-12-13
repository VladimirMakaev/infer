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

module StdVisit : sig
  val keeps_captures :
       PulseSummary.t InterproceduralAnalysis.t
    -> PathContext.t
    -> Location.t
    -> ret:Ident.t * Typ.t
    -> Procname.t
    -> (AbstractValue.t * ValueHistory.t) FuncArg.t list
    -> tracked:AbstractValue.t list
    -> AbductiveDomain.t
    -> NonDisjDomain.t
    -> bool
  (** Whether a [std::visit] call, which stays an unknown call, keeps its visitor's [tracked]
      addresses (the visitor, the closures reachable from it and the sources of their reference
      captures) with the caller: whether, for every combination of the variants' alternatives,
      exactly one [operator()] of the visitor takes it as it is, and none of these may call back
      into the current procedure, hands one of the [tracked] addresses to unknown code, or makes one
      reachable from the caller *)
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

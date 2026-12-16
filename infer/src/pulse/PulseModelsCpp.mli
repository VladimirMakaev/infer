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

module GenericMapCollection : sig
  val pair_second_access : Typ.t -> Typ.t -> Access.t
end

(** Whether a folly F14 map has entries, as its models know it in a procedure *)
module F14Emptiness : sig
  type query

  val query_before_call :
       Procname.t
    -> Procname.t option
    -> ValueOrigin.t FuncArg.t list
    -> AbductiveDomain.t
    -> query option
  (** [query_before_call proc_name callee args astate] when the call in [proc_name] is [size()] or
      [empty()] of an F14 map whose emptiness is known: the call runs as any other, then
      [narrow_result] keeps only the results that agree *)

  val narrow_result :
    query -> AbstractValue.t -> AbductiveDomain.t -> AbductiveDomain.t AccessResult.t SatUnsat.t

  val after_call :
       Tenv.t
    -> PathContext.t
    -> Location.t
    -> Procname.t
    -> Procname.t option
    -> modelled:bool
    -> ValueOrigin.t FuncArg.t list
    -> AbductiveDomain.t
    -> AbductiveDomain.t
  (** after a call in the procedure, [modelled] if a model ran for it: unless the call runs no code
      of the program, the facts of every map stop holding, except the one a model of these maps left
      on the map it works on *)
end

module Function : sig
  val operator_call :
       deref_lambda_ptr:bool
    -> (AbstractValue.t * ValueHistory.t) FuncArg.t
    -> (AbstractValue.t * ValueHistory.t) FuncArg.t list
    -> model
end

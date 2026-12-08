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

type model_data =
  { analysis_data: PulseSummary.t InterproceduralAnalysis.t
  ; dispatch_call_eval_args:
         PulseSummary.t InterproceduralAnalysis.t
      -> PathContext.t
      -> Ident.t * Typ.t
      -> Exp.t
      -> ValueOrigin.t FuncArg.t list
      -> Location.t
      -> CallFlags.t
      -> AbductiveDomain.t
      -> NonDisjDomain.t
      -> Procname.t option
      -> ExecutionDomain.t AccessResult.t list * NonDisjDomain.t
  ; path: PathContext.t
  ; callee_procname: Procname.t
  ; location: Location.t
  ; ret: Ident.t * Typ.t
  ; call_flags: CallFlags.t
        (** the [CallFlags] of the originating SIL call, including any per-call return annotations
            recovered by the frontend (see [CallFlags.cf_caller_ret_annots]) *) }

type model_no_non_disj = model_data -> AbductiveDomain.t -> ExecutionDomain.t AccessResult.t list

type model =
     model_data
  -> AbductiveDomain.t
  -> NonDisjDomain.t
  -> ExecutionDomain.t AccessResult.t list * NonDisjDomain.t

val lift_model : model_no_non_disj -> model

val observe_model : rule:string -> model -> model
(** Tag a selected dispatch rule in opt-in test observations without changing model execution. *)

val observe_matcher :
     rule:string
  -> ('a, model, 'b) ProcnameDispatcher.Call.matcher
  -> ('a, model, 'b) ProcnameDispatcher.Call.matcher

type matcher = (Tenv.t * Procname.t, model, ValueOrigin.t) ProcnameDispatcher.Call.matcher

val with_non_disj :
     ('a, model_no_non_disj, 'b) ProcnameDispatcher.Call.matcher
  -> ('a, model, 'b) ProcnameDispatcher.Call.matcher

module Hist : sig
  val alloc_event : PathContext.t -> Location.t -> ?more:string -> string -> ValueHistory.event

  val call_event :
       PathContext.t
    -> ?in_call:ValueHistory.t
    -> Location.t
    -> ?more:string
    -> string
    -> ValueHistory.event

  val add_event : ValueHistory.event -> ValueHistory.t -> ValueHistory.t

  val single_event : ValueHistory.event -> ValueHistory.t

  val add_call :
       PathContext.t
    -> ?in_call:ValueHistory.t
    -> Location.t
    -> string
    -> ?more:string
    -> ValueHistory.t
    -> ValueHistory.t

  val single_call :
       PathContext.t
    -> ?in_call:ValueHistory.t
    -> Location.t
    -> ?more:string
    -> string
    -> ValueHistory.t

  val single_alloc : PathContext.t -> Location.t -> ?more:string -> string -> ValueHistory.t

  val binop : Binop.t -> ValueHistory.t -> ValueHistory.t -> ValueHistory.t
end

module Basic : sig
  val continue : 'a -> 'a execution_domain_base_t

  val ok_continue : 'a -> ('a execution_domain_base_t, 'b) pulse_result list

  val map_continue : ('a, 'b) pulse_result -> ('a execution_domain_base_t, 'b) pulse_result

  val shallow_copy_value :
       ?ask_specialization:bool
    -> PathContext.t
    -> Location.t
    -> ValueHistory.event
    -> Ident.t
    -> AbstractValue.t * ValueHistory.t
    -> AbstractValue.t * ValueHistory.t
    -> AbductiveDomain.t
    -> AbductiveDomain.t execution_domain_base_t AccessResult.t list

  val shallow_copy :
       ?ask_specialization:bool
    -> PathContext.t
    -> Location.t
    -> ValueHistory.event
    -> Ident.t
    -> AbstractValue.t * ValueHistory.t
    -> AbstractValue.t * ValueHistory.t
    -> AbductiveDomain.t
    -> AbductiveDomain.t execution_domain_base_t AccessResult.t list

  val shallow_copy_model :
       string
    -> AbstractValue.t * ValueHistory.t
    -> AbstractValue.t * ValueHistory.t
    -> model_no_non_disj

  val deep_copy :
       PathContext.t
    -> Location.t
    -> value:AbstractValue.t * ValueHistory.t
    -> desc:string
    -> AbductiveDomain.t
    -> (AbductiveDomain.t * (AbstractValue.t * ValueHistory.t)) PulseOperationResult.t

  val alloc_value_address :
       Typ.t
    -> desc:string
    -> model_data
    -> AbductiveDomain.t
    -> (AbductiveDomain.t * (AbstractValue.t * ValueHistory.t)) PulseOperationResult.t

  val early_exit : kind:ExecutionDomain.exit_kind -> model_no_non_disj

  val return_int : desc:string -> int64 -> model_no_non_disj

  val nondet : desc:string -> model_no_non_disj

  val skip : model_no_non_disj

  val id_first_arg : desc:string -> AbstractValue.t * ValueHistory.t -> model_no_non_disj

  (** How the storage of an object is released after its destructor ran. *)
  type deallocation =
    | GlobalDeallocation
        (** the standard global [operator delete]: releasing the storage has no other effect *)
    | SelectedDeallocation of
        {deallocator: Procname.t; destroying: bool; size: int option; alignment: int option}
        (** the deallocation function of the class that clang selected, called after the destructor
            with the [size] and [alignment] of the object when known; a destroying [operator delete]
            runs instead of the destructor and owns the destruction *)

  val class_deallocation : Tenv.t -> array:bool -> Typ.Name.t -> deallocation
  (** the deallocation function clang selected for a [delete] (or, with [array], a [delete[]]) of an
      object of the class, as the capture recorded it on the class: [GlobalDeallocation] when the
      class has no deallocation function of its own, or when the capture recorded nothing *)

  val virtual_deallocation :
       Tenv.t
    -> array:bool
    -> static_class:Typ.Name.t
    -> static:(unit -> deallocation)
    -> AbstractValue.t
    -> AbductiveDomain.t
    -> deallocation
  (** how a [delete] of the object at the address releases it when the destructor of [static_class]
      is virtual: the deallocation function of its dynamic type, [static ()] when that type is
      [static_class], and [GlobalDeallocation] when the dynamic type is not known *)

  val free_or_delete :
       ?deallocation:deallocation
    -> [< `Delete | `Free]
    -> Invalidation.t
    -> ValueOrigin.t FuncArg.t
    -> model
  (** [deallocation] defaults to [GlobalDeallocation]. A call to a selected deallocation function
      that leaves an unknown effect on a value the caller reaches, when that reaches what the caller
      knows, has two outcomes: the one of [GlobalDeallocation], and the call. A new object the call
      begins in the storage keeps it. One of the deleted object's class keeps its subobjects too;
      for any other the old subobjects are released and the storage gets fresh ones. *)

  val release_storage : Invalidation.t -> ValueOrigin.t FuncArg.t -> model
  (** a call to the global [operator delete] function itself: the storage is released and no
      destructor runs, the object may already have been destroyed in place *)

  val begin_cpp_lifetime_in_storage :
    ?constructed:Typ.Name.t -> AbstractValue.t -> AbductiveDomain.t -> AbductiveDomain.t
  (** [constructed] is the class of the new object, when known *)

  val alloc_not_null :
       ?desc:string
    -> Attribute.allocator
    -> Exp.t option
    -> initialize:bool
    -> model_data
    -> AbductiveDomain.t
    -> AbductiveDomain.t PulseOperationResult.t

  val alloc_no_leak_not_null :
       ?desc:string
    -> Exp.t option
    -> initialize:bool
    -> model_data
    -> AbductiveDomain.t
    -> AbductiveDomain.t PulseOperationResult.t

  val call_constructor :
       Typ.name
    -> Typ.t list
    -> ValueOrigin.t FuncArg.t list
    -> Exp.t
    -> model_data
    -> AbductiveDomain.t
    -> NonDisjDomain.t
    -> ExecutionDomain.t AccessResult.t list * NonDisjDomain.t

  val assert_ : (AbstractValue.t * ValueHistory.t) FuncArg.t -> model_no_non_disj

  val unknown_call :
       ?force_pure:bool
    -> ?unresolved_callee:bool
    -> string
    -> (AbstractValue.t * ValueHistory.t) FuncArg.t list
    -> model_no_non_disj

  val skipped_known_call : (AbstractValue.t * ValueHistory.t) FuncArg.t list -> model_no_non_disj
  (** exactly what a call to a function without a summary does, including the uninterpreted function
      term for calls that look pure and the record of the skipped call *)

  val unknown_call_without_formals :
       ?force_pure:bool
    -> ?unresolved_callee:bool
    -> string
    -> ((AbstractValue.t * ValueHistory.t) * Typ.t) list
    -> model_no_non_disj

  val matchers : matcher list
end

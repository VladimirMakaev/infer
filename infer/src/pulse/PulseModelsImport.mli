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

type dispatch =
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

(** The engine's way to run a procedure, and to ask for a summary, for a model. Opaque: only a
    capability ([Cap.t]) opens it, and only the annotation of the selected matcher ([with_cap]) or
    the engine's selection ([declared_model]) gives one. A model that is given no capability cannot
    run a procedure: its code does not compile. *)
module Dispatcher : sig
  type t
end

(** what a matched model may run, computed from the call site alone: the callee and the static
    arguments of the SIL call *)
type declaration = Tenv.t -> Procname.t -> (Exp.t * Typ.t) list -> PulseModelEffects.t

(** The capability to run procedures and ask for summaries. It carries no authority of its own: each
    procedure it runs, and each summary asked for, is checked against the declaration the engine
    entered for the model it selected ({!PulseModelEffects.Running}), and it works only while that
    model runs. A capability obtained any other way therefore cannot widen what a model may run. *)
module Cap : sig
  type t

  val dispatch_call_eval_args : t -> dispatch

  val call :
       t
    -> ?disjunct_limit:int
    -> PulseSummary.t InterproceduralAnalysis.t
    -> PathContext.t
    -> Location.t
    -> Procname.t
    -> ret:Ident.t * Typ.t
    -> actuals:((AbstractValue.t * ValueHistory.t) * Typ.t) list
    -> formals_opt:(Pvar.t * Typ.t) list option
    -> PulseOperations.call_kind
    -> CallFlags.t
    -> AbductiveDomain.t
    -> NonDisjDomain.t
    -> ExecutionDomain.t AccessResult.t list
       * NonDisjDomain.t
       * PulseInterproc.contradiction option
       * [`KnownCall | `UnknownCall]
  (** [PulseCallOperations.call] *)

  val analyze_dependency : t -> Procname.t -> PulseSummary.t AnalysisResult.t
end

type model_data =
  { analysis_data: PulseSummary.t InterproceduralAnalysis.t
        (** its [analyze_dependency] reports the request as a violation (see
            {!PulseModelEffects.violation}) before it makes it: a model asks for summaries with its
            capability ({!Cap.analyze_dependency}, {!Cap.call}) *)
  ; dispatcher: Dispatcher.t
  ; path: PathContext.t
  ; callee_procname: Procname.t
  ; location: Location.t
  ; ret: Ident.t * Typ.t
  ; call_flags: CallFlags.t
        (** the [CallFlags] of the originating SIL call, including any per-call return annotations
            recovered by the frontend (see [CallFlags.cf_caller_ret_annots]) *) }

val model_data :
     PulseSummary.t InterproceduralAnalysis.t
  -> dispatch
  -> path:PathContext.t
  -> callee_procname:Procname.t
  -> location:Location.t
  -> ret:Ident.t * Typ.t
  -> call_flags:CallFlags.t
  -> model_data
[@@alert
  model_dispatch
    "Only the engine builds model data: it holds the engine's dispatch and summary requests."]

type model_no_non_disj = model_data -> AbductiveDomain.t -> ExecutionDomain.t AccessResult.t list

type model =
     model_data
  -> AbductiveDomain.t
  -> NonDisjDomain.t
  -> ExecutionDomain.t AccessResult.t list * NonDisjDomain.t

val with_cap :
     declaration
  -> ('a, Cap.t -> model, 'b) ProcnameDispatcher.Call.matcher
  -> ('a, model, 'b) ProcnameDispatcher.Call.matcher
(** declare what the models of a matcher may run, and give them the capability to run it *)

val with_effects :
     declaration
  -> ('a, model, 'b) ProcnameDispatcher.Call.matcher
  -> ('a, model, 'b) ProcnameDispatcher.Call.matcher
(** declare what the models of a matcher may run when they take no capability: they run nothing, so
    this declares their escapes, or says what the matchers they wrap may run *)

val declared_model : declaration -> (Cap.t -> model) -> model
[@@alert
  model_dispatch
    "Only the engine's selection declares a model outside the matcher lists: a model's code that \
     does it would give itself a capability."]
(** a model selected outside the matcher lists (Erlang models from the database, Python and Swift
    builtins), declared where the engine selects it *)

(** declarations shared by the model files *)
module Declare : sig
  val self : declaration
  (** the model may run the translated body of the procedure it matched *)

  val opaque : string -> declaration

  val callable_arg : int -> declaration
  (** the model may call what this actual (0-based) is: see {!PulseModelEffects.callable} *)

  val callable_last : declaration
  (** [callable_arg] of the last actual *)

  val call_operator_of_arg : int -> declaration
  (** the model may call the [operator()] of the static class of this actual (0-based), whatever the
      class, e.g. a predicate it resolves from its type alone *)

  val lifetime : declaration
  (** the model may construct or destroy objects of the classes the actuals' static types reach, or
      the class of the method itself: see {!PulseModelEffects.lifetime_of_arg_classes} *)
end

val opaque_matchers :
     string
  -> ('a, model, 'b) ProcnameDispatcher.Call.matcher list
  -> ('a, model, 'b) ProcnameDispatcher.Call.matcher list
(** models that may run anything, e.g. dispatching on dynamic types *)

(** The declarations of the model a dispatch selects: noted by the mapping functions of the selected
    matcher, which run only for that matcher, so wrapping the model afterwards (e.g. test
    observability) cannot lose them. The engine and {!PulseModels.static_effect} read them the same
    way. *)
module Declared : sig
  val collect : f:(unit -> 'a) -> 'a * declaration list
  (** run a model dispatch and collect the declarations of the model it selects; none for a model
      whose matcher declares nothing. A collection made during another one (e.g. a static query from
      a mapping function), or one that raises, leaves the outer collection as it was. *)
end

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

  val free_or_delete :
    [< `Delete of Cap.t | `Free] -> Invalidation.t -> ValueOrigin.t FuncArg.t -> model
  (** [`Delete] runs the destructor of the static pointee class: declare
      {!PulseModelEffects.lifetime_of_arg_classes} *)

  val begin_cpp_lifetime_in_storage : AbstractValue.t -> AbductiveDomain.t -> AbductiveDomain.t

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
       Cap.t
    -> Typ.name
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

(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

open! IStd
open PulseBasicInterface
open PulseDomainInterface

val unknown_call_log_message :
  ?summary_fields:(string * Yojson.Safe.t) list -> CallEvent.t -> string
(** Observation formatter; no symbolic-state operations. Also exercised by logging unit tests. *)

val fnptr_model_log_message : Procname.t -> string
(** Observation of a model standing in for an unresolved callee; identifies the model only. *)

val log_fnptr_model : Location.t -> Procname.t -> unit
(** Uses the existing full/sampled unknown-call log settings; formatting is lazy when disabled. *)

val call :
     ?disjunct_limit:int
  -> PulseSummary.t InterproceduralAnalysis.t
  -> PathContext.t
  -> Location.t
  -> ?unresolved_reason:Tenv.unresolved_reason
  -> ?tb_arg_exps:Exp.t list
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
(** perform an interprocedural call: apply the summary for the call proc name passed as argument if
    it exists *)

val call_as_unknown :
     ?disjunct_limit:int
  -> ?arg_exps:Exp.t list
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
(** like [call] but ignores the summary of the callee, as if it had none *)

val object_filled_through_first_member :
  Tenv.t -> AbductiveDomain.t -> AbstractValue.t -> Exp.t -> AbstractValue.t option
(** [object_filled_through_first_member tenv astate actual arg_exp] is the object whose address
    [actual], the value of the argument [arg_exp], also is when [arg_exp] is the address of a struct
    that is the first member of a non-const C struct or C++ standard-layout class, no unknown call
    has seen [actual] in [astate] yet, and [astate] has a write into the storage of that member: the
    caller prepared a header, so an unknown callee given it may initialize the whole object *)

val initialize_inline_storage : AbstractValue.t -> AbductiveDomain.t -> AbductiveDomain.t
(** initializes the storage of the object at the given address: its fields and array elements,
    recursively, but not the objects its pointers point to *)

val unknown_call :
     Tenv.t
  -> PathContext.t
  -> Location.t
  -> CallEvent.t
  -> ?force_pure:bool
  -> ?arg_exps:Exp.t list
  -> Procname.t option
  -> ret:Ident.t * Typ.t
  -> actuals:((AbstractValue.t * ValueHistory.t) * Typ.t) list
  -> formals_opt:(Pvar.t * Typ.t) list option
  -> AbductiveDomain.t
  -> AbductiveDomain.t AccessResult.t SatUnsat.t
(** performs a call to a function with no summary by optimistically havoc'ing the by-ref actuals and
    the return value as appropriate; [arg_exps], the expressions of the [actuals] when known, let a
    by-ref actual that is the address of a header, the first member of an object, that the caller
    has written into initialize the storage of the whole object (see
    [object_filled_through_first_member]); nothing more of the object is havoc'd *)

module GlobalForStats : sig
  val init_before_call : unit -> unit

  val is_node_not_stuck : unit -> bool

  val node_is_not_stuck : unit -> unit

  val is_one_call_stuck : unit -> bool

  val one_call_is_stuck : unit -> unit
end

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

val may_catch_exceptions : Procdesc.t -> bool
(** The procedure has a handler, which the CFG does not connect from the calls that may raise in its
    try block: a C++ [try] statement, or any code of an Objective-C translation unit, whose [@catch]
    blocks are not translated at all. *)

val raised_like_callee : unit -> bool
(** the analysis of the current procedure turned a call into a raise, because every path of its
    callee raises *)

val never_raise_like_callee : unit -> unit
(** for the rest of the analysis of the current procedure, analyse such a call as any other *)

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

val unknown_call :
     Tenv.t
  -> PathContext.t
  -> Location.t
  -> CallEvent.t
  -> ?force_pure:bool
  -> Procname.t option
  -> ret:Ident.t * Typ.t
  -> actuals:((AbstractValue.t * ValueHistory.t) * Typ.t) list
  -> formals_opt:(Pvar.t * Typ.t) list option
  -> AbductiveDomain.t
  -> AbductiveDomain.t AccessResult.t SatUnsat.t
(** performs a call to a function with no summary by optimistically havoc'ing the by-ref actuals and
    the return value as appropriate *)

module GlobalForStats : sig
  val init_before_call : unit -> unit

  val is_node_not_stuck : unit -> bool

  val node_is_not_stuck : unit -> unit

  val is_one_call_stuck : unit -> bool

  val one_call_is_stuck : unit -> unit
end

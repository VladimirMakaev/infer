(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

open! IStd
open PulseBasicInterface
open PulseDomainInterface

type pre_post_list = ExecutionDomain.summary list [@@deriving yojson_of]

type exit_condition_kind = IsNull [@@deriving equal, compare, yojson_of]

type exit_condition = {formal_index: int; deref_depth: int; condition: exit_condition_kind}
[@@deriving equal, compare, yojson_of]

type summary =
  { pre_post_list: pre_post_list
  ; non_disj: NonDisjDomain.Summary.t
  ; exit_conditions: exit_condition list
        (** what a caller may conclude about this procedure: it exits fatally exactly when the value
            [deref_depth] dereferences into formal [formal_index] is null. The depth is what makes a
            reference parameter's pointee expressible; keyed on the formal alone, the shipped
            precondition macros would never match. *) }
[@@deriving yojson_of]

val forces_null : AbductiveDomain.Summary.t -> AbstractValue.t -> bool
(** does this state's path condition pin [v] to zero? Asked by identity with the formula's own
    representative for the constant 0, because the direct queries are incomplete: see the
    implementation for the measured list of what answers false on a state that prints [{v = 0}]. *)

type t =
  { main: summary
  ; specialized: summary Specialization.Pulse.Map.t
  ; failed: string Specialization.Pulse.Map.t
        (** specializations whose analysis timed out, with the run that recorded the failure *) }
[@@deriving yojson_of]

val of_posts :
     t InterproceduralAnalysis.t
  -> Specialization.Pulse.t option
  -> Location.t
  -> (ExecutionDomain.t * PathContext.t) list
  -> NonDisjDomain.t
  -> summary

val add_disjunctive_pre_post : ExecutionDomain.summary -> summary -> summary

val empty : summary

val join : summary -> summary -> summary

val report_latent_issues_reached_on_both_sides_of_a_test :
  t InterproceduralAnalysis.t -> (ExecutionDomain.t * PathContext.t) list -> unit
(** C, C++ and ObjC: when two latent [AccessToInvalidAddress] disjuncts among the final [posts] have
    one report identity, the same precondition and the same branches of the current procedure, and
    reach the error on both sides of a test of their callees (see
    {!Formula.first_complementary_pair}) under conditions of the current procedure only, report the
    issue once more, as manifest, where it happens. The summary is unchanged: callers keep their
    latent disjuncts. *)

val force_exit_program :
     ignore_leaks:bool
  -> exit:ExecutionDomain.exit_info
  -> t InterproceduralAnalysis.t
  -> PathContext.t
  -> Location.t
  -> ExecutionDomain.t
  -> _ ExecutionDomain.base_t SatUnsat.t
(** Summarize the state at a call to a function that does not return as [ExitProgram]. Leaks are
    reported unless [ignore_leaks], which callers set when the call terminates the whole program, as
    [exit()] or [abort()] do, and not when it only ends the calling thread. *)

val pp : Pp.env -> Procname.t -> Format.formatter -> t -> unit

val append_objc_actual_self_positive :
     Procname.t
  -> ProcAttributes.t
  -> ((AbstractValue.t * ValueHistory.t) * Typ.t) option
  -> AbductiveDomain.t
  -> AbductiveDomain.t AccessResult.t SatUnsat.t

val initial_with_positive_self : ProcAttributes.t -> AbductiveDomain.t -> AbductiveDomain.t
(** The initial state of the analysis, with the additional path condition [self > 0] for Objective-C
    and [this>0] for C++ instance methods. *)

val mk_objc_nil_messaging_summary : Tenv.t -> ProcAttributes.t -> ExecutionDomain.summary option

val add_failed : Specialization.Pulse.t -> t -> t
(** record that the analysis of the specialization timed out in the current run *)

val is_failed : Specialization.Pulse.t -> t -> bool
(** whether the analysis of the specialization timed out in the current run; failures recorded by
    earlier runs, e.g. before an [--incremental-analysis] run, are ignored so that the
    specialization is analyzed again *)

val merge : t -> t -> t
(** Merge specialized summaries. Specialized summaries take precedence over failures, and failures
    recorded by earlier runs are dropped. *)

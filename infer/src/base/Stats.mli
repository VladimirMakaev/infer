(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)
open! IStd

(** collect statistics about various operations *)

type t

val incr_summary_file_try_load : unit -> unit
(** a query to the filesystem attempting to load a summary file *)

val incr_summary_read_from_disk : unit -> unit
(** a summary file is deserialized from disk *)

val incr_summary_specializations : unit -> unit

val incr_ondemand_procs_analyzed : unit -> unit

val incr_ondemand_procs_failed : unit -> unit
(** the analysis of a procedure raised an exception that [--keep-going] ignored *)

val incr_ondemand_double_analysis_prevented : unit -> unit

val incr_ondemand_recursion_cycle_restart_limit_hit : unit -> unit

val incr_ondemand_callchain_limit_hit : unit -> unit

val add_to_proc_locker_lock_time : ExecutionDuration.t -> unit

val add_to_proc_locker_unlock_time : ExecutionDuration.t -> unit

val add_to_restart_scheduler_total_time : ExecutionDuration.t -> unit

val add_to_restart_scheduler_useful_time : ExecutionDuration.t -> unit

val incr_pulse_aliasing_contradictions : unit -> unit

val incr_pulse_args_length_contradictions : unit -> unit

val incr_pulse_captured_vars_length_contradictions : unit -> unit

val add_pulse_disjuncts_dropped : int -> unit

val add_pulse_interrupted_loops : int -> unit

val incr_pulse_unknown_calls : unit -> unit

val incr_pulse_unknown_calls_on_hack_resource : unit -> unit

val incr_pulse_unknown_calls_arity_mismatch : unit -> unit

val incr_pulse_swift_alloc_unknown_type : unit -> unit
(** a [swift_allocObject] call reached the Pulse model but the size argument was not a [Sizeof]
    expression, so we could not recover the dynamic type of the allocated object *)

val incr_pulse_closure_invocations : unit -> unit
(** an attempt to compute what calling a C++ lambda closure does, for code without a summary that
    may call it; every attempt is either computed or falls back for one reason *)

val incr_pulse_closure_invocations_computed : unit -> unit
(** the effect of calling such a closure was computed from its call operator's summary *)

val incr_pulse_closure_invocation_rounds : unit -> unit

val incr_pulse_closure_records_made : unit -> unit

val incr_pulse_closure_records_applied : unit -> unit

val incr_pulse_closure_destructions : unit -> unit
(** a closure was destroyed without being called *)

val incr_pulse_closure_invocation_splits : unit -> unit
(** the invoked execution and the not yet invoked one were both kept after an unknown call *)

val incr_pulse_closure_unresolved_effects : unit -> unit
(** a computed invocation gave the unknown effect to a callable it could not resolve *)

val incr_pulse_closure_records_dropped : unit -> unit
(** a record was not kept: the bound on records was reached *)

val incr_pulse_closure_held_made : unit -> unit
(** a closure kept by unknown code was recorded, to run at a later call *)

val incr_pulse_closure_held_applied : unit -> unit
(** a kept closure was run at a later unknown call *)

val incr_pulse_closure_discovery_capped : unit -> unit
(** the search for closures reached by an argument stopped at its bound *)

(** why the effect of calling a closure given to unknown code was not computed, so that the call
    kept its usual effect *)
type closure_fallback =
  | UnknownType  (** a caller's closure whose type is not known there *)
  | NoSummary  (** the call operator has no summary *)
  | IncompleteSummary  (** the call operator's summary dropped disjuncts *)
  | ParameterWrite
      (** the call operator writes through a parameter that may designate memory the caller sees *)
  | RoundCap  (** repeated calls did not stabilize within the bound *)
  | DepthCap  (** nested closure invocations went deeper than the bound *)
  | OpaqueCapture  (** a callee's closure holds a value the caller cannot see *)
  | Sibling  (** another closure given to the same call fell back *)

val incr_pulse_closure_fallback : closure_fallback -> unit

val incr_pulse_closure_abandoned : unit -> unit
(** an attempt that an exception (a timeout, a restarted analysis) cut short, with neither outcome
*)

val add_pulse_closure_speculative_evicted : int -> unit
(** speculative disjuncts that a disjunct limit removed or did not admit, to leave the room to
    disjuncts that are not speculative *)

val incr_pulse_summaries_contradictions : unit -> unit

val incr_pulse_summaries_unsat_for_caller : unit -> unit

val incr_pulse_summaries_with_some_unreachable_nodes : unit -> unit

val incr_pulse_summaries_with_some_unreachable_returns : unit -> unit

val incr_pulse_summaries_count_0_continue_program : unit -> unit

val add_pulse_summaries_count : int -> unit

val add_proc_duration_us : string -> string -> int -> unit

val incr_timeouts : unit -> unit

val add_timing : Timeable.t -> float -> unit

val set_process_times : ExecutionDuration.t -> unit

val set_useful_times : ExecutionDuration.t -> unit

val incr_spec_store_times : ExecutionDuration.counter -> unit

val reset : unit -> unit
(** reset all stats *)

val get : unit -> t
(** get the stats so far *)

val log_aggregate : t list -> unit
(** log aggregated stats to infer's log file and to stats *)

val get_ondemand_procs_failed : t -> int

val add_cache_hit : name:string -> unit

val add_cache_miss : name:string -> unit

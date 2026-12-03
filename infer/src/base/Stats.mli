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

val incr_racerd_caller_table_scans : unit -> unit

val add_racerd_caller_index_lookups : int -> unit

val add_to_proc_locker_lock_time : ExecutionDuration.t -> unit

val add_to_proc_locker_unlock_time : ExecutionDuration.t -> unit

val add_to_restart_scheduler_total_time : ExecutionDuration.t -> unit

val add_to_restart_scheduler_useful_time : ExecutionDuration.t -> unit

val incr_pulse_aliasing_contradictions : unit -> unit

val incr_pulse_args_length_contradictions : unit -> unit

val incr_pulse_captured_vars_length_contradictions : unit -> unit

val add_pulse_disjuncts_dropped : int -> unit

val add_pulse_interrupted_loops : int -> unit

val incr_pulse_array_read_procedures_with_proofs : unit -> unit
(** Analysis invocations with at least one directly generated bounded-array proof. *)

val incr_pulse_array_read_writes_refreshed : unit -> unit
(** Writes that actually refreshed symbolic array contents, not unrelated or unchanged writes. *)

val incr_pulse_array_read_unknown_scans : unit -> unit
(** Full-heap refresh scans, including scans that do not change any cell. *)

val incr_pulse_array_read_unknown_writes_refreshed : unit -> unit
(** The subset of full-heap scans that refresh symbolic contents. *)

val incr_pulse_array_read_unknown_call_roots : unit -> unit
(** Completed summary applications whose callee roots still cannot be translated. *)

val incr_pulse_array_read_unknown_join_roots : unit -> unit
(** Joins whose root tracking result is Unknown, including propagated Unknown. *)

val incr_pulse_unknown_calls : unit -> unit

val incr_pulse_unknown_calls_on_hack_resource : unit -> unit

val incr_pulse_unknown_calls_arity_mismatch : unit -> unit

val incr_pulse_swift_alloc_unknown_type : unit -> unit
(** a [swift_allocObject] call reached the Pulse model but the size argument was not a [Sizeof]
    expression, so we could not recover the dynamic type of the allocated object *)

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

val get_pulse_array_read_procedures_with_proofs : t -> int

val get_pulse_array_read_writes_refreshed : t -> int

val get_pulse_array_read_unknown_scans : t -> int

val get_pulse_array_read_unknown_writes_refreshed : t -> int

val get_pulse_array_read_unknown_call_roots : t -> int

val get_pulse_array_read_unknown_join_roots : t -> int

val get_ondemand_procs_failed : t -> int

val add_cache_hit : name:string -> unit

val add_cache_miss : name:string -> unit

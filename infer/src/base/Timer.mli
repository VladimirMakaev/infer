(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

open! IStd

(** Time long-running operations listed in {!Timeable} under a timeout *)

type state

exception Timeout of float

(** raised when the budget of the enclosing {!with_total_budget} is exhausted; unlike {!Timeout} it
    is not caught by {!time}, so it unwinds the whole unit of work instead of one checker *)
exception TotalTimeout of float

val check_timeout : unit -> unit
(** check if the timer has been running for more than {!Config.timeout} seconds, and if the
    enclosing {!with_total_budget} has been running for more than {!Config.timeout_total} seconds *)

(** Measurement only (never enforced): the steps a deterministic per-procedure budget would charge,
    counted at the [check_timeout] sites, with the wall time of the same run and, when the
    [M1_STEPS_DIR] environment variable is set, its process CPU time and minor-heap allocation. *)
type step_kind =
  | DisjunctInstr
  | Instr
  | CalleePrePost
  | BoMemLocs  (** InferBO candidate: abstract locations in the memory after a transfer *)
  | BoCalleeLocs  (** InferBO candidate: callee locations copied by a summary instantiation *)

type steps =
  { disjunct_instr: int
  ; instr: int
  ; callee_pre_post: int
  ; bo_mem_locs: int
  ; bo_callee_locs: int
  ; wall_s: float
  ; cpu_s: float
  ; minor_words: float
  ; outcome: string
        (** ["ok"], ["timeout"], or ["exception:<name>"] for any other exception leaving the run
            (scheduler restarts, a total timeout, a crash), which is re-raised unchanged *) }

val count_step : step_kind -> unit
(** count one step of the current {!time} run; a no-op outside of one *)

val count_steps : step_kind -> int -> unit
(** count [n] steps of the current {!time} run; a no-op outside of one *)

val time :
  ?on_steps:(steps -> unit) -> Timeable.t -> on_timeout:(float -> 'a) -> f:(unit -> 'a) -> 'a
(** [on_steps] receives the steps of this run (excluding on-demand callee analyses, like the timer)
    when it ends, whatever the outcome; it must not raise *)

val with_total_budget : on_timeout:(float -> 'a) -> f:(unit -> 'a) -> 'a
(** run [f] under a {!Config.timeout_total} budget which, unlike the one of {!time}, the nested
    calls to {!time} underneath it do not restart. A no-op when {!Config.timeout_total} is unset. *)

val suspend : unit -> state

val resume : state -> unit

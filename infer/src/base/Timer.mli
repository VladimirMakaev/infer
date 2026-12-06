(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

open! IStd

(** Time long-running operations listed in {!Timeable} under a timeout.

    For Pulse and the buffer-overrun analysis and checker pass, [--timeout T] is first a budget of
    work: each run of {!time} may charge at most [N0 + K x T] units of work, constants of each
    checker (see [budget_of] in the implementation). The work is counted the same way on every
    machine and under any load, so for the same procedure, callee summaries and configuration,
    whether a run completes does not depend on where or next to what it is analysed. The wall clock
    stops such a run only after 8 times the seconds its budget stands for, [8 x (N0 / K + T)], as a
    safety net, and a run it stops has no such guarantee. Every other checker and the preanalysis
    give up after [T] seconds of wall-clock time, as before, and so does every run when [T] is not
    positive, not a number, or so large that its budget could not be counted. *)

type state

exception Timeout of float

(** raised when the budget of the enclosing {!with_total_budget} is exhausted; unlike {!Timeout} it
    is not caught by {!time}, so it unwinds the whole unit of work instead of one checker *)
exception TotalTimeout of float

(** The work a run of {!time} is charged for. Each checker with a budget weighs these differently:
    see [budget_of] in the implementation. *)
type work =
  | DisjunctInstr  (** an instruction executed on one disjunct of a disjunctive analysis *)
  | Instr  (** an instruction executed by an abstract interpreter *)
  | CalleePrePost  (** one pre/post pair of a callee summary applied by Pulse *)
  | PulseStateAddress
      (** for each instruction Pulse executes on a disjunct, an address of that disjunct's state:
          one with edges in the heap of its post, one with attributes in its post, one with edges or
          attributes in its pre *)
  | PulseCalleePostAddress
      (** for each callee summary Pulse applies, an address with edges or attributes in the callee
          post *)
  | BoIntervalJoin  (** a join or widening of two intervals by the buffer-overrun domain *)
  | BoCalleeLocation  (** a callee location copied into the caller by the buffer-overrun analysis *)
  | BoConditionComparison
      (** two proof obligations compared by the buffer-overrun checker pass when adding one *)

val charge : work -> int -> unit
(** [charge w n] charges [n] units of [w] to the budget of the current {!time} run; a no-op outside
    of one or when it has no budget *)

val is_charging : unit -> bool
(** whether the current {!time} run has a budget: callers whose charge costs work of its own to
    compute skip it when it does not *)

val charge_sampled : work -> (unit -> int) -> unit
(** [charge_sampled w count] charges [16 x count ()] units of [w] on one call in 16, chosen from the
    calls of the current {!time} run by their number alone, so the same calls are chosen in every
    run; [count] is called only then. For work frequent and costly to count, whose total is then
    charged up to sampling error. *)

val charge_bo_interval_join : unit -> unit
(** [charge BoIntervalJoin 1], at a fraction of the cost: the joins are charged to the run at its
    next check *)

val check_timeout : unit -> unit
(** stop the current {!time} run by raising {!Timeout} if it has exhausted its budget or has been
    running for too long, and stop the enclosing {!with_total_budget} by raising {!TotalTimeout} if
    it has been running for more than {!Config.timeout_total} seconds *)

val time : ?timeout:float -> Timeable.t -> on_timeout:(float -> 'a) -> f:(unit -> 'a) -> 'a
(** run [f] under the limits of [timeable] for a [timeout] (default {!Config.timeout}; no limit when
    neither is set) and call [on_timeout] with the elapsed seconds when it is stopped. On-demand
    analyses of callees inside [f] get their own limits and are not charged to this run. *)

val with_total_budget : on_timeout:(float -> 'a) -> f:(unit -> 'a) -> 'a
(** run [f] under a {!Config.timeout_total} budget which, unlike the one of {!time}, the nested
    calls to {!time} underneath it do not restart. A no-op when {!Config.timeout_total} is unset. *)

val suspend : unit -> state

val resume : state -> unit

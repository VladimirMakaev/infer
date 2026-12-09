(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

open! IStd
open PulseDomainInterface

(** A loop whose exit test is known to fail in its first iterations, such as a walk over a local
    table ended by a sentinel entry or a counted loop with a constant bound, can reach Pulse's
    iteration bound before any state leaves it. Everything after such a loop is then never analyzed.
    When that happens in C, C++ or Objective-C, once the analysis of the procedure is complete, the
    first of the states that the bound kept out goes on through the loop, for real, one state per
    iteration and for at most [max_extra_iterations] more iterations (see
    {!TransferFunctions.loop_exit_seeding}); the states it brings to the loop's exits carry on from
    there. Nothing is guessed about the iterations: their writes, the exact values of their counters
    and their exceptions are those of the program.

    These states and the ones computed from them are marked in their {!PathContext}. They are only
    reported on: the summary of the procedure, its non-disjunctive state and the reports on the
    other paths are those of the analysis without them.

    A loop is not recovered when some instruction of it computes a value of an unsigned integer kind
    or of one narrower than [int], or uses the result of a call that a model handles, or when the
    state to take through it holds memory from an allocation model: Pulse does not model wrapping
    arithmetic, and these models can give values less precise than the program's, which the extra
    iterations or their exit would depend on. *)

val max_extra_iterations : int

val recovery_work_floor : int

val is_seed : ExecutionDomain.t * PathContext.t -> bool

val start :
     PulseSummary.t InterproceduralAnalysis.t
  -> loop_nodes:Procdesc.Node.t list
  -> exits:(Procdesc.Node.t * Procdesc.Node.t) list
  -> post_of:(Procdesc.Node.t -> (ExecutionDomain.t * PathContext.t) list)
  -> rejected:(ExecutionDomain.t * PathContext.t) list Lazy.t
  -> (ExecutionDomain.t * PathContext.t) option
(** a seed when no state that carries on reaches any of the loop's [exits] and the loop can be
    recovered *)

val continue_with :
  (ExecutionDomain.t * PathContext.t) list -> (ExecutionDomain.t * PathContext.t) option

val leaves :
     PulseSummary.t InterproceduralAnalysis.t
  -> Procdesc.Node.t
  -> ExecutionDomain.t * PathContext.t
  -> bool

(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

open! IStd

(** Transfer functions that push abstract states across instructions. A typical client should
    implement the Make signature to allow the transfer functions to be used with any kind of CFG. *)

module type S = sig
  module CFG : ProcCfg.S

  (** abstract domain whose state we propagate *)
  module Domain : AbstractDomain.S

  (** read-only extra state (results of previous analyses, globals, etc.) *)
  type analysis_data

  (** type of the instructions the transfer functions operate on *)
  type instr

  val exec_instr :
    Domain.t -> analysis_data -> CFG.Node.t -> ProcCfg.InstrNode.instr_index -> instr -> Domain.t
  (** [exec_instr astate proc_data node idx instr] should usually return [astate'] such that
      [{astate} instr {astate'}] is a valid Hoare triple. In other words, [exec_instr] defines how
      executing an instruction from a given abstract state changes that state into a new one. This
      is usually called the {i transfer function} in Abstract Interpretation terms. [node] is the
      node containing the current instruction and [idx] is the index of the instruction in the node.
  *)

  val pp_session_name : CFG.Node.t -> Format.formatter -> unit
  (** print session name for HTML debug *)
end

module type SIL = sig
  include S with type instr := Sil.instr
end

module type HIL = sig
  include S with type instr := HilInstr.t

  val call_return_alias :
    analysis_data -> Procname.t -> HilExp.t list -> HilExp.AccessExpression.t option
  (** [call_return_alias analysis_data callee actuals] is [Some exp] if a call to [callee] with
      [actuals] returns the value of [exp], an access expression over the caller's variables. The
      HIL translation then resolves the identifier assigned the return value of the call to [exp],
      as it does for identifiers assigned by loads. *)
end

(** When the set of disjuncts gets bigger than [n] then just stop adding new states to it, drop any
    further states on the floor. This corresponds to an under-approximation/bounded approach. *)
type join_policy_t = UnderApproximateAfter of int

type widen_policy_t = UnderApproximateAfterNumIterations of int

module type DisjunctiveConfig = sig
  val join_policy : join_policy_t

  val widen_policy : widen_policy_t
end

(** Recovery of the exit of a loop that [UnderApproximateAfterNumIterations] cut before any state
    could leave it. When a loop head reaches the iteration bound while it still receives new states,
    [start] may pick one of the states kept out, the seed. This is asked at most once per loop head
    in the analysis of a procedure, and the analysis itself goes on unchanged. Once it is complete,
    the recovery goes through the procedure again, executing only the seeds and the states computed
    from them: at the head of its loop, a seed goes on through the loop, one state per extra
    iteration, for at most [max_extra_iterations] iterations; the states it reaches on an edge
    leaving the loop are added to the post of that edge's source and carry on from there. A loop
    that only these states take to the bound is asked about then. The recovery may execute as many
    transfers as the analysis did, and at least [recovery_work_floor]; when it runs out of that or
    of time, the result of the analysis is kept and the recovery is dropped. *)
type ('disjunct, 'analysis_data, 'node) loop_exit_seeding =
  { start:
         'analysis_data
      -> loop_nodes:'node list
      -> exits:('node * 'node) list
      -> post_of:('node -> 'disjunct list)
      -> rejected:'disjunct list Lazy.t
      -> 'disjunct option
        (** [loop_nodes] are the nodes of the loop, its head first; [exits] the normal edges from a
            node of the loop to a node outside it; [post_of] the disjuncts currently in the post of
            a node; [rejected] the disjuncts that reached the head at this iteration and were kept
            out of it, most recent first *)
  ; continue_with: 'disjunct list -> 'disjunct option
        (** the state to take into the next extra iteration, among those coming back to the head at
            the end of one *)
  ; leaves: 'analysis_data -> 'node -> 'disjunct -> bool
        (** whether a disjunct of the post of an exit edge's source can go into its target *)
  ; is_seed: 'disjunct -> bool
        (** whether a disjunct is a seed or was computed from one: such a disjunct never takes the
            place of another one at the disjunct limit, is the first one dropped there, and does not
            contribute to the non-disjunctive state *)
  ; max_extra_iterations: int
  ; recovery_work_floor: int }

module type DisjReady = sig
  module CFG : ProcCfg.S

  module DisjDomain : AbstractDomain.Disjunct

  module NonDisjDomain : AbstractDomain.WithBottomTop

  type analysis_data

  val exec_instr :
       limit:int
    -> DisjDomain.t * NonDisjDomain.t
    -> analysis_data
    -> CFG.Node.t
    -> Sil.instr
    -> DisjDomain.t list * NonDisjDomain.t

  val exec_instr_non_disj :
    NonDisjDomain.t -> analysis_data -> CFG.Node.t -> Sil.instr -> NonDisjDomain.t

  val remember_dropped_disjuncts : DisjDomain.t list -> NonDisjDomain.t -> NonDisjDomain.t

  val non_disj_of_non_executable : DisjDomain.t list -> NonDisjDomain.t -> NonDisjDomain.t
  (** the non-disjunctive state after a node where none of the given disjuncts is executable, given
      the one computed for that node; usually [NonDisjDomain.top] *)

  val loop_exit_seeding : (DisjDomain.t, analysis_data, CFG.Node.t) loop_exit_seeding option
  (** [None] keeps the iteration bound as it is *)

  val pp_session_name : CFG.Node.t -> Format.formatter -> unit

  val pp_disjunct : Pp.print_kind -> Format.formatter -> DisjDomain.t -> unit

  val pp_non_disj : Pp.print_kind -> Format.formatter -> NonDisjDomain.t -> unit
end

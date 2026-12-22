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

  val remember_dropped_executable : NonDisjDomain.t -> NonDisjDomain.t
  (** the disjunct limit left out an executable disjunct that was not counted as dropped (and so not
      given to [remember_dropped_disjuncts]) *)

  val has_dropped_executable : NonDisjDomain.t -> bool
  (** whether [remember_dropped_executable], or [remember_dropped_disjuncts] of an executable
      disjunct, has been applied on the way: once recorded, such a loss is kept *)

  val non_disj_of_non_executable :
    stopped_at_node:bool -> DisjDomain.t list -> NonDisjDomain.t -> NonDisjDomain.t
  (** the non-disjunctive state after a node where none of the given disjuncts is executable, given
      the one computed for that node; [stopped_at_node] says whether one of them stopped at that
      node rather than reaching it stopped; usually [NonDisjDomain.top] *)

  val pp_session_name : CFG.Node.t -> Format.formatter -> unit

  val pp_disjunct : Pp.print_kind -> Format.formatter -> DisjDomain.t -> unit

  val pp_non_disj : Pp.print_kind -> Format.formatter -> NonDisjDomain.t -> unit
end

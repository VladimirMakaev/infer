(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

open! IStd
open PulseBasicInterface
open PulseDomainInterface

val has_copy_in : string -> bool
(** Check if the string includes "copy" in case-insensitive *)

val init_const_refable_parameters :
     Procdesc.t
  -> IntegerWidths.t
  -> Tenv.t
  -> ExecutionDomain.t list
  -> NonDisjDomain.t
  -> NonDisjDomain.t
(** Initialize candidate parameters for const refable in the non-disj domain *)

val call :
     IntegerWidths.t
  -> Tenv.t
  -> Procdesc.t
  -> Procdesc.Node.t
  -> PathContext.t
  -> Location.t
  -> call_exp:Exp.t
  -> actuals:(Exp.t * Typ.t) list
  -> astates_before:AbductiveDomain.t list
  -> ExecutionDomain.t list
  -> NonDisjDomain.t
  -> NonDisjDomain.t * ExecutionDomain.t list
(** Abstract semantics for a funcation call *)

val mark_modified_copies_and_parameters :
  Var.t list -> ExecutionDomain.t list -> NonDisjDomain.t -> NonDisjDomain.t
(** Mark if copies and parameters has been modified so far *)

val mark_written_copy :
  address:AbstractValue.t -> AbductiveDomain.t -> NonDisjDomain.t -> NonDisjDomain.t
(** Preserve writes to copies or their sources, including writes through aliases, before dropping
    paths. *)

val mark_copies_of_shared_object :
  address:AbstractValue.t -> AbductiveDomain.t -> NonDisjDomain.t -> NonDisjDomain.t
(** A copy whose source lies in the object at [address], or in what that object owns, is a necessary
    snapshot: the caller's last visible owner of the object is gone, and only owners Pulse cannot
    see keep it alive. *)

val mark_copies_published_through_globals :
  ExecutionDomain.t list -> NonDisjDomain.t -> NonDisjDomain.t
(** To call on the states after a call whose effects Pulse does not see: an unknown callee, a model
    that may run user code, a summary that depends on such calls. That call may change whatever a
    global can reach, without leaving any trace in the states. So a copy that lives across it is a
    necessary snapshot when the copy or its source is a local object that a global can reach, e.g.
    one whose address was published in a global for a callback to use. *)

val record_aliased_at_stop :
  named:Var.Set.t -> AbductiveDomain.t -> NonDisjDomain.t -> NonDisjDomain.t
(** To call with the state before an instruction that stopped a path at an error. Records the
    tracked copies, sources and parameters that some other cell the program can reach points to
    (their object, or what they point to), and those in [named]: had the error not happened, the
    rest of the path could have changed them through such an alias without naming them. *)

val mark_modified_copies_eagerly : ExecutionDomain.t list -> NonDisjDomain.t -> NonDisjDomain.t
(** Preserve callee mutation witnesses before the returned disjuncts are truncated. *)

val mark_modified_copies_and_parameters_on_abductive :
  Var.t list -> AbductiveDomain.t -> NonDisjDomain.t -> NonDisjDomain.t
(** Similar to [mark_modified_copies_and_parameters], but given by [PulseAbductiveDomain.t] instead
*)

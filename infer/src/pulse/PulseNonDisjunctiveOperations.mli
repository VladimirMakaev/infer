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

val mark_field_copy_source_used_by :
  Exp.t -> AbductiveDomain.t -> NonDisjDomain.t -> NonDisjDomain.t
(** On this path, the expression loads from, or is the address stored of, an object copied into a
    field earlier on the same path, also through an alias: a use that moving from the object may
    leave unchanged *)

val mark_written_copy :
  address:AbstractValue.t -> AbductiveDomain.t -> NonDisjDomain.t -> NonDisjDomain.t
(** Preserve writes to copies or their sources, including writes through aliases, before dropping
    paths. *)

val mark_copies_of_shared_object :
  address:AbstractValue.t -> AbductiveDomain.t -> NonDisjDomain.t -> NonDisjDomain.t
(** A copy whose source lies in the object at [address], or in what that object owns, is a necessary
    snapshot: the caller's last visible owner of the object is gone, and only owners Pulse cannot
    see keep it alive. *)

val mark_modified_copies_eagerly : ExecutionDomain.t list -> NonDisjDomain.t -> NonDisjDomain.t
(** Preserve callee mutation witnesses before the returned disjuncts are truncated. *)

val mark_modified_copies_and_parameters_on_abductive :
  Var.t list -> AbductiveDomain.t -> NonDisjDomain.t -> NonDisjDomain.t
(** Similar to [mark_modified_copies_and_parameters], but given by [PulseAbductiveDomain.t] instead
*)

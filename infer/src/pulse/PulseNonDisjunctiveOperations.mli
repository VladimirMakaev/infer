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

val mark_escaped_copy :
     stored:AbstractValue.t
  -> is_escape:(unit -> bool)
  -> AbductiveDomain.t
  -> NonDisjDomain.t
  -> NonDisjDomain.t
(** [stored] is a pointer being stored; if it points into a copy or its source and [is_escape ()]
    says the destination can be reached by code outside this procedure, treat the copy as modified:
    writes through the escaped pointer may be invisible to the analysis. *)

val record_reads_through_copies :
     Location.t
  -> Timestamp.t
  -> loaded:AbstractValue.t
  -> AbductiveDomain.t
  -> NonDisjDomain.t
  -> NonDisjDomain.t
(** [loaded] is the address a load reads; after an opaque callback, a load from memory a copy holds
    is recorded as a read of that copy. *)

val mark_modified_copies_eagerly : ExecutionDomain.t list -> NonDisjDomain.t -> NonDisjDomain.t
(** Preserve callee mutation witnesses before the returned disjuncts are truncated. *)

val mark_modified_copies_and_parameters_on_abductive :
  Var.t list -> AbductiveDomain.t -> NonDisjDomain.t -> NonDisjDomain.t
(** Similar to [mark_modified_copies_and_parameters], but given by [PulseAbductiveDomain.t] instead
*)

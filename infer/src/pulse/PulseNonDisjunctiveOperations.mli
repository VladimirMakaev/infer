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

val mark_modified_copies_eagerly : ExecutionDomain.t list -> NonDisjDomain.t -> NonDisjDomain.t
(** Preserve callee mutation witnesses before the returned disjuncts are truncated. *)

val has_borrow_snapshots : NonDisjDomain.t -> bool
(** Whether some local copy can still get borrowing advice; the snapshot hooks do nothing else. *)

val mark_snapshot_observation :
  addresses:AbstractValue.t list -> AbductiveDomain.t -> NonDisjDomain.t -> NonDisjDomain.t
(** [addresses] are read: a load, or what a collection or iterator model reads. Reject borrowing a
    snapshot when one of them is its own cell and a callback may have changed its source. Values
    loaded from the snapshot earlier, and cells its source shares, do not count. *)

val mark_opaque_invocation :
     callee:Procname.t option
  -> actuals:(AbstractValue.t * Typ.t) list
  -> before:AbductiveDomain.t
  -> ExecutionDomain.t AccessResult.t list
  -> NonDisjDomain.t
  -> NonDisjDomain.t
(** An opaque callee given the snapshot's own cells may read them, except destruction and
    address-only builtins; one that records an obligation may read them after changing the source
    ([mark_snapshot_crossing]). Callers skip models and callees with summaries. *)

val mark_snapshot_crossing :
     actuals:(AbstractValue.t * Typ.t) list
  -> before:AbductiveDomain.t
  -> ExecutionDomain.t list
  -> NonDisjDomain.t
  -> NonDisjDomain.t
(** An opaque callback that records an obligation observes the snapshot cells that its own reference
    or callable arguments reached on entry, since it can read them after changing the source. *)

val is_declared_side_effect_free : Procname.t -> bool
(** The procedure carries [Annotations.side_effect_free] (declared [const] or [pure]). *)

val record_snapshot_callback :
     proc_desc:Procdesc.t
  -> direct:bool
  -> callee:Procname.t option
  -> callback:AbstractValue.t option
  -> actuals:(AbstractValue.t * Typ.t) list
  -> before:AbductiveDomain.t
  -> AbductiveDomain.t
  -> NonDisjDomain.t
  -> AbductiveDomain.t
(** Record a path-local copy-advice obligation, without memory havoc, when an unresolved invocation
    may change a snapshot's source: the dispatched callable [callback] was loaded from the snapshot
    and hidden state can reach the source, or ([direct]: the unresolved callee receives [actuals]
    itself) an argument that is no pointer or reference to const reaches the source. [actuals] carry
    the callee's declared formal types where it has them: a reference to const is passed as a plain
    pointer. [callee] is the exactly resolved target, [None] when it is not resolved. Nothing is
    recorded for a [callee] declared free of side effects ([Annotations.side_effect_free]). An
    unresolved target loaded from the snapshot counts only when it can come from the caller (a
    caller value, or a source that holds its entry state or escaped): a function registered in this
    procedure that Pulse does not resolve keeps the advice. *)

val mark_modified_copies_and_parameters_on_abductive :
  Var.t list -> AbductiveDomain.t -> NonDisjDomain.t -> NonDisjDomain.t
(** Similar to [mark_modified_copies_and_parameters], but given by [PulseAbductiveDomain.t] instead
*)

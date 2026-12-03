(*
 * Copyright (c) Meta Platforms, Inc. and affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

open! IStd

val live_at_head : Exp.t Ident.Map.t -> Procdesc.Node.t -> Procdesc.NodeSet.t -> Pvar.Set.t

val carried_variables : Procdesc.t -> Procdesc.Node.t -> Procdesc.NodeSet.t -> Pvar.Set.t
(** Local scalar variables live at the loop head whose direct updates depend on their previous
    values. Unsupported updates and address-taking conservatively decline recovery. *)

val havoc_carried :
     Pvar.Set.t
  -> Procdesc.Node.t
  -> PulsePathContext.t
  -> PulseAbductiveDomain.t
  -> PulseAbductiveDomain.t
(** Retain addresses, derived temporaries and other memory; replace only carried scalar contents. *)

val latest_continuing :
     (PulseExecutionDomain.t * PulsePathContext.t) list
  -> (PulseAbductiveDomain.t * PulsePathContext.t) option

val seed :
     Procdesc.Node.t
  -> (PulseExecutionDomain.t * PulsePathContext.t) list
  -> (PulseExecutionDomain.t * PulsePathContext.t) option

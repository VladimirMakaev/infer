(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

open! IStd
module F = Format
open PulseBasicInterface
module AbductiveDomain = PulseAbductiveDomain
module Diagnostic = PulseDiagnostic

(** A subset of [PulseDiagnostic] that can be "latent", i.e. there is a potential issue in the code
    but we want to delay reporting until we see the conditions for the bug manifest themselves in
    some calling context. *)

type t =
  | AccessToInvalidAddress of Diagnostic.access_to_invalid_address
  | ErlangError of Diagnostic.ErlangError.t
[@@deriving compare, equal, yojson_of]

val pp : F.formatter -> t -> unit

val to_diagnostic : t -> Diagnostic.t

val witness_summary :
     ProcAttributes.t
  -> Location.t
  -> AbductiveDomain.t
  -> Diagnostic.t
  -> AbductiveDomain.Summary.t option
(** for a C/C++ null dereference in a state that can carry witnesses of lost callee guards: a
    summary of [astate] that also keeps the dereferenced address, used only to decide whether that
    null is such a witness; the summary that is stored is unchanged *)

val should_report :
     ?witness_summary:AbductiveDomain.Summary.t
  -> AbductiveDomain.Summary.t
  -> Diagnostic.t
  -> [> `DelayReport of t | `ReportNow]

val add_call :
     CallEvent.t * Location.t
  -> (AbstractValue.t * ValueHistory.t) AbstractValue.Map.t * ValueHistory.t CellId.Map.t
  -> AbductiveDomain.t
  -> t
  -> t

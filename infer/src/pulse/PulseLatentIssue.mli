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

val should_report : AbductiveDomain.Summary.t -> Diagnostic.t -> [> `DelayReport of t | `ReportNow]

val is_constant_deref_without_invalidation : Invalidation.t -> Trace.t -> bool
(** a constant dereference whose access trace does not contain the source of the constant *)

val is_borrowed_null : ValueHistory.t CellId.Map.t -> t -> bool
(** [is_borrowed_null hist_map latent_issue] is [latent_issue] a null dereference whose pointer only
    shares its null with another value, which the caller cannot supply? To be asked before applying
    the call, on the callee's issue: [hist_map] is the call's map from the cells of the callee's
    pre-condition to caller histories. Such an issue stays latent in every caller. *)

val add_call :
     is_borrowed_null:bool
  -> CallEvent.t * Location.t
  -> (AbstractValue.t * ValueHistory.t) AbstractValue.Map.t * ValueHistory.t CellId.Map.t
  -> AbductiveDomain.t
  -> t
  -> t

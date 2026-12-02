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
[@@deriving compare, equal, yojson_of, variants]

val pp : F.formatter -> t -> unit

val to_diagnostic : t -> Diagnostic.t

val aborts_execution : Diagnostic.PathContext.t -> t -> bool
(** whether the issue, once it happens, stops the program on that path. A latent issue becomes a
    stopped state whether or not it aborts, so code that treats a latent stop as the end of its path
    must ask this rather than assume it. *)

val should_report : AbductiveDomain.Summary.t -> Diagnostic.t -> [> `DelayReport of t | `ReportNow]

val add_call :
     CallEvent.t * Location.t
  -> (AbstractValue.t * ValueHistory.t) AbstractValue.Map.t * ValueHistory.t CellId.Map.t
  -> AbductiveDomain.t
  -> t
  -> t

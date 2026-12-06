(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

open! IStd
module F = Format
open PulseDomainInterface

(** A manifest issue that a procedure reported, with the state it was found in. It is kept beside
    the procedure's summary when no disjunct of that summary is an error for the issue: an issue
    that does not stop the path (an uninitialized read), an error disjunct that the disjunct limit
    dropped after the issue was reported, or an issue found by the non-disjunctive execution.

    Callers never apply a witness. It is not an {!ExecutionDomain.summary}, so it cannot join a list
    of disjuncts without a conversion written out in the code. *)

type t =
  { diagnostic: Diagnostic.t  (** the diagnostic as it was reported *)
  ; astate: AbductiveDomain.Summary.t  (** the summary of the state the issue was found in *)
  ; non_disj: bool  (** found by the over-approximate, non-disjunctive execution *) }
[@@deriving yojson_of]

type key = IssueType.t * Location.t [@@deriving equal]

val key_of_diagnostic : Diagnostic.t -> key
(** what report.json, and the consumers that match its rows, identify a finding by: its issue type
    and its location *)

val key : t -> key

val is_witnessed_kind : Diagnostic.t -> bool
(** the kinds that get a witness: invalid accesses (null, deleted or freed memory, invalidated
    iterators, ...) and uninitialized reads *)

val pp : F.formatter -> t -> unit

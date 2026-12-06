(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

open! IStd
module F = Format
open PulseDomainInterface

type t = {diagnostic: Diagnostic.t; astate: AbductiveDomain.Summary.t; non_disj: bool}
[@@deriving yojson_of]

type key = IssueType.t * Location.t [@@deriving equal]

let key_of_diagnostic diagnostic =
  (Diagnostic.get_issue_type ~latent:false diagnostic, Diagnostic.get_location diagnostic)


let key {diagnostic} = key_of_diagnostic diagnostic

let is_witnessed_kind (diagnostic : Diagnostic.t) =
  match diagnostic with AccessToInvalidAddress _ | ReadUninitialized _ -> true | _ -> false


let pp fmt {diagnostic; astate; non_disj} =
  let issue_type, location = key_of_diagnostic diagnostic in
  F.fprintf fmt "@[<v>%a at %a%s@;%a@]" IssueType.pp issue_type Location.pp location
    (if non_disj then " (non-disjunctive)" else "")
    AbductiveDomain.Summary.pp astate

(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

open! IStd
open OUnit2
module Diagnostic = Pulselib.PulseDiagnostic
module Invalidation = Pulselib.PulseInvalidation
module LatentIssue = Pulselib.PulseLatentIssue
module PathContext = Pulselib.PulsePathContext
module Trace = Pulselib.PulseTrace
module ValueHistory = Pulselib.PulseValueHistory
module DecompilerExpr = Pulselib.PulseDecompilerExpr

(* A latent issue becomes a stopped state whether or not it aborts execution, while a manifest one
   stops its path only if it does. Pulse treats a latent stop as the end of its path when it builds
   the non-disjunctive state after a node, which is only right for issues that abort. It asks per
   issue, so a latent issue that does not abort is left alone; these cases pin that every latent
   issue today does abort, so that the rule is not quietly a no-op, and that a new kind of latent
   issue cannot arrive without a sample here. *)

let immediate = Trace.Immediate {location= Location.dummy; history= ValueHistory.epoch}

let samples =
  [ LatentIssue.AccessToInvalidAddress
      { Diagnostic.calling_context= []
      ; invalid_address= DecompilerExpr.Unknown None
      ; invalidation= Invalidation.ConstantDereference IntLit.zero
      ; invalidation_trace= immediate
      ; access_trace= immediate
      ; may_depend_on_an_unknown_value= false
      ; must_be_valid_reason= None }
  ; LatentIssue.ErlangError
      (Diagnostic.ErlangError.Badarg {calling_context= []; location= Location.dummy}) ]


let name = LatentIssue.Variants.to_name

let test_every_kind_has_a_sample _ =
  let kinds =
    List.map LatentIssue.Variants.descriptions ~f:fst |> List.sort ~compare:String.compare
  in
  let sampled = List.map samples ~f:name |> List.dedup_and_sort ~compare:String.compare in
  assert_equal ~printer:(String.concat ~sep:", ") kinds sampled


let test_every_latent_issue_aborts _ =
  List.iter samples ~f:(fun issue ->
      assert_bool
        (name issue ^ " can be latent but does not abort execution")
        (LatentIssue.aborts_execution PathContext.initial issue) )


(* the control: without it, an [aborts_execution] that always answers true would pass the case
   above *)
let test_the_answer_depends_on_the_path _ =
  let non_disj = PathContext.set_is_non_disj PathContext.initial in
  List.iter samples ~f:(fun issue ->
      assert_bool
        (name issue ^ " claims to abort on the non-disjunctive path")
        (not (LatentIssue.aborts_execution non_disj issue)) )


let tests =
  "pulse_latent_issue"
  >::: [ "every_kind_has_a_sample" >:: test_every_kind_has_a_sample
       ; "every_latent_issue_aborts" >:: test_every_latent_issue_aborts
       ; "the_answer_depends_on_the_path" >:: test_the_answer_depends_on_the_path ]

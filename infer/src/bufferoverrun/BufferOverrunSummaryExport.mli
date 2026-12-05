(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

open! IStd

(** The buffer-overrun section of the summary export ([infer/src/atd/jsonsummary.atd]). Read-only.
*)

val export :
     SummaryExportCommon.ctx
  -> BufferOverrunCheckerSummary.t
  -> Jsonsummary_t.bufferoverrun_section option
(** [None] when the section would be empty. An obligation that cannot be written is counted in the
    section's [omitted], never the procedure: a symbol whose path has a field step the static types
    do not resolve ([SummaryExportCommon.field_step] raises [Unexportable_procedure] for it) is
    caught and counted as [symbol] (section 9.3). *)

(** only used for unit tests *)
module Testing : sig
  val bound : SummaryExportCommon.ctx -> Bounds.Bound.t -> Jsonsummary_t.bound
  (** raises [SummaryExportCommon.Unexportable] for a symbol with no core path (section 9.3) *)

  val bo_cmp : Binop.t -> Jsonsummary_t.bo_cmp option

  val condition :
       SummaryExportCommon.ctx
    -> BufferOverrunProofObligations.Condition.view
    -> Jsonsummary_t.bo_condition

  val guard :
       SummaryExportCommon.ctx
    -> (Binop.t * Itv.t * Itv.t) option list
    -> Jsonsummary_t.comparison list * bool
  (** the guard and [unknown_guard] *)
end

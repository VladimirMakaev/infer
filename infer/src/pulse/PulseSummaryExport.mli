(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

open! IStd

(** The Pulse section of the summary export ([infer/src/atd/jsonsummary.atd]). Read-only. *)

val export : SummaryExportCommon.ctx -> PulseSummary.t -> Jsonsummary_t.pulse_section

(** only used for unit tests *)
module Testing : sig
  val with_raw_order_reversed : (unit -> 'a) -> 'a
  (** [f ()] with the raw orders reversed, as [--summary-export-reverse-raw-order] reverses them *)

  val raw_elements : PulseAbstractValue.t list -> PulseAbstractValue.t list
  (** the values in raw order, as the export visits a set of values *)

  val raw_list : 'a list -> 'a list
  (** a list in raw order, as the export visits a list of edges *)

  val disjunct :
       SummaryExportCommon.ctx
    -> roots:(Jsonsummary_t.root * PulseAbstractValue.t * [`Pre | `Post]) list
    -> pre_edges:(PulseAbstractValue.t * PulseAccess.t * PulseAbstractValue.t) list
    -> post_edges:(PulseAbstractValue.t * PulseAccess.t * PulseAbstractValue.t) list
    -> formula:PulseFormula.t
    -> post_attrs:(PulseAbstractValue.t * PulseAttribute.t) list
    -> named_by_issue:PulseAbstractValue.t list
    -> Jsonsummary_t.disjunct
  (** an [ok] disjunct with these heaps, path condition and post attributes, exported as the export
      does once it has read a disjunct's abstract state: integrality, constants, the canonical
      numbering with the real decorations, and the rendering *)

  val numbering :
       SummaryExportCommon.ctx
    -> roots:(Jsonsummary_t.root * PulseAbstractValue.t * [`Pre | `Post]) list
    -> pre_edges:(PulseAbstractValue.t * PulseAccess.t * PulseAbstractValue.t) list
    -> post_edges:(PulseAbstractValue.t * PulseAccess.t * PulseAbstractValue.t) list
    -> atoms:PulseFormulaAtom.t list
    -> kinds:(PulseFormulaTerm.t * Typ.ikind) list
    -> consts:(PulseAbstractValue.t * Q.t) list
    -> decorations:(PulseAbstractValue.t * string) list
    -> values:PulseAbstractValue.t list
    -> string list * bool
  (** the value graph the roots, edges and facts form, numbered and written as [render] numbers a
      disjunct (section 12.3), with [values] the internal values, [consts] the values written as
      their constant and [decorations] standing for what the file writes beside a value's path: one
      line per value in id order (its path and decoration), then the edges and facts with the final
      ids, sorted; and whether a group of tied values kept the analysis's order *)

  val invalidation : PulseInvalidation.t -> Jsonsummary_t.invalidation

  val allocator : PulseAttribute.allocator -> string option

  val term_omission : PulseFormulaTerm.t -> string option
  (** the [omitted] reason of a term the export cannot write, [None] when it writes it *)

  val term_values : PulseFormulaTerm.t -> PulseAbstractValue.t list
  (** the values a term mentions, in raw order *)

  val integer_operands : PulseFormulaTerm.t -> PulseAbstractValue.t list
  (** the values a term makes integers as operands of integer-only operations, in raw order *)

  val is_address_requirement : PulseInvalidation.must_be_valid_reason option -> bool

  val caller_effect_omitted : PulseAttribute.t -> string option

  val formula_excludes_zero : PulseFormula.t -> PulseAbstractValue.t -> bool
  (** the nullness probe of section 6.6 *)

  val without_fresh_values : (unit -> 'a) -> 'a
  (** [f ()], with Pulse's fresh-value counters as they were afterwards, also when [f] raises *)

  val counting : (SummaryExportCommon.Counts.t -> 'a) -> 'a * (string * int) list
  (** the result, then the counts it made: read only once the result is computed *)
end

(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

open! IStd

val virtual_call_log_message :
     caller:Procname.t
  -> callee_pname:Procname.t option
  -> resolved_callee:Procname.t option
  -> devirtualization_status:string
  -> call_as_unknown:bool
  -> receiver_exp:Exp.t
  -> receiver_has_dynamic_type:bool
  -> receiver_is_stack_local:bool
  -> named_method_is_defined:bool option
  -> specialization_requested:bool
  -> string
(** Observation formatter only; does not resolve calls or modify symbolic state. *)

val is_selected_move_operation : PulseAttribute.CopyOrigin.t -> Procname.t -> bool
(** whether a method is the move operation that [std::move] at a copy of this origin would select;
    loads the method's attributes only if it is a constructor (for a copy that constructs) or an
    [operator=] (for a copy assignment) *)

val checker :
     ?specialization:PulseSummary.t * Specialization.t
  -> PulseSummary.t InterproceduralAnalysis.t
  -> PulseSummary.t option

val is_already_specialized : Specialization.t -> PulseSummary.t -> bool

val mark_specialization_failed : Specialization.t -> PulseSummary.t -> PulseSummary.t
(** record that the analysis of a specialization timed out: for the rest of the run, callers use the
    main summary instead of analyzing the specialization again *)

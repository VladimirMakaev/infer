(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

open! IStd
open PulseBasicInterface
open PulseModelsImport

val alloc_common :
  null_case:bool -> initialize:bool -> desc:string -> Attribute.allocator -> Exp.t option -> model
(** allocation that may also return null when [null_case] is true *)

val apply_unknown_callee_effect_on_actuals :
     desc:string
  -> ValueHistory.t
  -> (AbstractValue.t * Typ.t) list
  -> PulseAbductiveDomain.t
  -> PulseAbductiveDomain.t
(** what an unknown callee may do to the actuals, given with the types of the formals: write through
    the pointers to non-const and take ownership of the file descriptors passed by value *)

(** What the models know of the position of an iterator of folly's value storage, also written by a
    whole-object copy such as [memcpy] *)
module ValueIteratorPosition : sig
  val position_field : Fieldname.t

  val end_marker_field : Fieldname.t

  val end_position : int
  (** the position of every past-the-end iterator *)

  val unknown_position : int
  (** the position of an iterator whose former position was replaced by an unknown one *)

  val is_value_iterator_name : Typ.Name.t -> bool

  val field_dsl :
    PulseModelsDSL.aval -> Fieldname.t -> PulseModelsDSL.aval option PulseModelsDSL.model_monad
  (** the field of the iterator in this procedure *)

  val in_precondition_dsl : PulseModelsDSL.aval -> bool PulseModelsDSL.model_monad

  val given_field_dsl :
    PulseModelsDSL.aval -> Fieldname.t -> PulseModelsDSL.aval option PulseModelsDSL.model_monad
  (** the field of the iterator here or, for an iterator of the caller, read by abduction *)

  val write_dsl :
       PulseModelsDSL.aval
    -> position:PulseModelsDSL.aval option
    -> marker:PulseModelsDSL.aval option
    -> unit PulseModelsDSL.model_monad
  (** set the given facts and drop the others *)

  val copy_dsl :
    src:PulseModelsDSL.aval -> dst:PulseModelsDSL.aval -> unit PulseModelsDSL.model_monad

  val new_marker_dsl : ValueHistory.t -> PulseModelsDSL.aval PulseModelsDSL.model_monad
  (** a marker proving that the iterator carrying it is past the end *)

  val proof_dsl : PulseModelsDSL.aval -> PulseModelsDSL.aval option PulseModelsDSL.model_monad
  (** the proof that the iterator is past the end, if it has one here *)

  val forget_marker_dsl : PulseModelsDSL.aval -> unit PulseModelsDSL.model_monad
  (** withdraw the proof of the marker of the iterator, for all its copies *)
end

val matchers : matcher list

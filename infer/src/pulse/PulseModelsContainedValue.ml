(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

open! IStd
open PulseBasicInterface
open PulseDomainInterface
open PulseOperationResult.Import
open PulseModelsImport

(* An object that may or may not contain a value, such as an optional, is modelled with two fields:
   - [__infer_has_value] is 1 when the object contains a value (it is engaged) and 0 when it is
     empty;
   - [__infer_backing_value] points to the contained object when it is engaged, and to a marker
     value invalidated with [OptionalEmpty] when it is empty.

   The marker must never be equal to a constant: values equal to the same constant are merged
   together with their attributes, so the invalidation would also apply to every null pointer on the
   path. *)
let internal_value = Fieldname.make PulseOperations.pulse_model_type "__infer_backing_value"

let internal_value_access = Access.FieldAccess internal_value

let has_value_access =
  Access.FieldAccess (Fieldname.make PulseOperations.pulse_model_type "__infer_has_value")


let to_internal_value path mode location optional astate =
  PulseOperations.eval_access path mode location optional internal_value_access astate


let to_internal_value_deref path mode location optional astate =
  let* astate, pointer = to_internal_value path Read location optional astate in
  PulseOperations.eval_access path mode location pointer Dereference astate


(* The two fields are always read together: an unknown call only havocs the edges that already
   exist, so a field read for the first time after an unknown call would still be taken from the
   precondition while the other one has been havoced. *)
let read_fields path location ~value_mode ~flag_mode optional astate =
  let* astate, value = to_internal_value_deref path value_mode location optional astate in
  let* astate, field =
    PulseOperations.eval_access path Read location optional has_value_access astate
  in
  let+ astate, flag =
    PulseOperations.eval_access path flag_mode location field Dereference astate
  in
  (astate, value, flag)


(* Do not record [flag > 0] as a test made by the program: in callers, it would make every later
   issue latent, as [is_manifest] only ignores such tests on allocated values. *)
let prune_engaged ~flag ~pointer astate =
  PulseArithmetic.and_positive flag astate >>== PulseArithmetic.prune_positive pointer


let must_be_valid_in_pre value astate =
  AddressAttributes.find_opt `Pre value astate |> Option.bind ~f:Attributes.get_must_be_valid


let is_accessed value astate =
  let has_edge pre_or_post = Memory.exists_edge ~pre_or_post value astate ~f:(fun _ -> true) in
  has_edge `Post || has_edge `Pre


(* The contained value is only accessed when the optional is engaged, so a path where it has been
   accessed but the optional is empty is infeasible, unless the optional comes from the precondition
   and is empty in the caller. Stop with a latent issue on the access then, as Pulse does for pointers
   that are compared to null after being dereferenced. *)
let empty_after_access value astate =
  match must_be_valid_in_pre value astate with
  | Some (_, trace, reason) ->
      Sat
        (AccessResult.of_abductive_result
           (Error (`PotentialInvalidAccess (astate, value, (trace, reason)))) )
  | None ->
      Unsat
        { reason= (fun () -> "the contained value of an empty optional was accessed")
        ; source= __POS__ }


let prune_empty ~flag ~value astate =
  let** astate = PulseArithmetic.prune_eq_zero flag astate in
  if is_accessed value astate then empty_after_access value astate else Sat (Ok astate)


let write_value path location this ~value ~engaged ~desc astate =
  let* astate, value_field = to_internal_value path Read location this astate in
  let value_hist = (fst value, Hist.add_call path location desc (snd value)) in
  let* astate = PulseOperations.write_deref path location ~ref:value_field ~obj:value_hist astate in
  let* astate, flag_field =
    PulseOperations.eval_access path Read location this has_value_access astate
  in
  let astate, flag =
    PulseArithmetic.absval_of_int astate (if engaged then IntLit.one else IntLit.zero)
  in
  let+ astate =
    PulseOperations.write_deref path location ~ref:flag_field ~obj:(flag, snd value_hist) astate
  in
  (astate, (value_field, value_hist))


let assign_none ?marker history this ~desc : model_no_non_disj =
 fun {path; location} astate ->
  let this = ValueOrigin.addr_hist this in
  let marker = Option.value_or_thunk marker ~default:AbstractValue.mk_fresh in
  let<+> astate, (pointer, value) =
    write_value path location this ~value:(marker, history) ~engaged:false ~desc astate
  in
  PulseOperations.invalidate path
    (MemoryAccess {pointer; access= Dereference; hist_obj_default= snd value})
    location OptionalEmpty value astate


let assign_non_empty_value history this ~desc : model_no_non_disj =
 fun {path; location} astate ->
  (* This model marks the optional object to be non-empty *)
  let<*> astate, (_, value) =
    write_value path location (ValueOrigin.addr_hist this)
      ~value:(AbstractValue.mk_fresh (), history)
      ~engaged:true ~desc astate
  in
  let<++> astate = PulseArithmetic.and_positive (fst value) astate in
  astate

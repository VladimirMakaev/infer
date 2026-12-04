(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

open! IStd
open PulseBasicInterface
open PulseDomainInterface

(* What the confined default constructor of a [unique_ptr]'s deleter stored, see
   [PulseModelsSmartPointers]. Each such value carries a last history event of its own, so that a
   value any code stores later in the same cell, even an equal constant, is told apart from it. The
   deleter's [constructed] model field is [1] after the constructor ran and [0] once an operation
   that may have changed the deleter happened since. *)

let fact_desc = "value set by the deleter's default constructor"

let forgotten_desc = "deleter value no longer known"

let constructed_access =
  Access.FieldAccess (Fieldname.make PulseOperations.pulse_model_type "__infer_deleter_constructed")


let max_depth = 4

let model_call {PathContext.timestamp} location desc hist =
  ValueHistory.sequence
    (Call {f= Model desc; location; in_call= ValueHistory.epoch; timestamp})
    hist


(** Whether [hist] says the constructor's value is still in its cell. Applying a callee's summary
    wraps the history of each cell it reaches in a call event: the callee may have stored the
    constructor's value, or only read the cell, which leaves the history it had before. *)
let rec is_fact (hist : ValueHistory.t) =
  match hist with
  | FromCellIds (_, hist) ->
      is_fact hist
  | Sequence (Call {f= Model desc}, _) ->
      String.equal desc fact_desc
  | Sequence (Call {f= Call _; in_call}, hist_before) ->
      is_fact in_call
      || ((not (ValueHistory.exists in_call ~f:(fun _ -> true))) && is_fact hist_before)
  | _ ->
      false


(** a reference member is bound once and for all: no operation on its deleter rebinds it *)
let is_reference_field tenv field =
  Tenv.resolve_field_info tenv (Fieldname.get_class_name field) field
  |> Option.exists ~f:(fun {Struct.typ} ->
      Typ.is_reference typ || Typ.is_reference_on_source typ.Typ.quals )


(** fold [f] over the value cells of the deleter at [deleter], within its parts too, with the
    accesses leading to each; reference members are left out *)
let fold_values tenv deleter astate ~init ~f =
  let rec fold_cells ~depth accesses addr acc =
    if depth > max_depth then acc
    else
      AbductiveDomain.Memory.fold_edges addr astate ~init:acc
        ~f:(fun acc (access, (cell, cell_hist)) ->
          match (access : Access.t) with
          | FieldAccess field when is_reference_field tenv field ->
              acc
          | (FieldAccess _ | ArrayAccess _) when not (Access.equal access constructed_access) ->
              let accesses = access :: accesses in
              let acc =
                match AbductiveDomain.Memory.find_edge_opt cell Dereference astate with
                | Some value ->
                    f acc accesses (cell, cell_hist) value
                | None ->
                    acc
              in
              fold_cells ~depth:(depth + 1) accesses cell acc
          | _ ->
              acc )
  in
  fold_cells ~depth:0 [] deleter init


let set_constructed path location deleter ~constructed astate =
  let astate, flag = PulseArithmetic.absval_of_int astate (IntLit.of_int constructed) in
  AbductiveDomain.Memory.add_edge path deleter constructed_access
    (flag, model_call path location forgotten_desc ValueHistory.epoch)
    location astate


let mark tenv path location deleter astate =
  fold_values tenv (fst deleter) astate ~init:astate ~f:(fun astate _accesses cell (value, hist) ->
      AbductiveDomain.Memory.add_edge path cell Dereference
        (value, model_call path location fact_desc hist)
        location astate )
  |> set_constructed path location deleter ~constructed:1


let forget tenv path location deleter astate =
  fold_values tenv deleter astate ~init:astate ~f:(fun astate' _accesses cell (_, hist) ->
      if is_fact hist then
        AbductiveDomain.Memory.add_edge path cell Dereference
          (AbstractValue.mk_fresh (), model_call path location forgotten_desc ValueHistory.epoch)
          location astate'
      else astate' )


let is_flagged astate deleter =
  match AbductiveDomain.Memory.find_edge_opt deleter constructed_access astate with
  | Some (flag, _) ->
      PulseArithmetic.is_known_zero astate flag
  | None ->
      false


let forget_if_flagged tenv path location deleter astate =
  if is_flagged astate deleter then forget tenv path location deleter astate else astate


(** the values of the deleter at [deleter] by the accesses leading to them, if they are all the
    constructor's *)
let constructor_values tenv deleter astate =
  fold_values tenv deleter astate ~init:(Some []) ~f:(fun acc accesses _cell (value, hist) ->
      match acc with
      | Some values
        when is_fact hist
             && List.for_all accesses ~f:(function Access.FieldAccess _ -> true | _ -> false) ->
          Some ((accesses, value) :: values)
      | _ ->
          None )


(** whether the deleters at [deleter1] and [deleter2] hold nothing but the constructor's values, and
    the same ones *)
let same_constructor_values tenv deleter1 deleter2 astate =
  let equal_value v1 v2 =
    AbstractValue.equal v1 v2
    ||
    match (PulseArithmetic.as_constant_q astate v1, PulseArithmetic.as_constant_q astate v2) with
    | Some q1, Some q2 ->
        Q.equal q1 q2
    | _ ->
        false
  in
  match (constructor_values tenv deleter1 astate, constructor_values tenv deleter2 astate) with
  | Some (_ :: _ as values1), Some values2 ->
      Int.equal (List.length values1) (List.length values2)
      && List.for_all values1 ~f:(fun (accesses, v1) ->
          List.exists values2 ~f:(fun (accesses', v2) ->
              List.equal Access.equal accesses accesses' && equal_value v1 v2 ) )
  | _ ->
      false


(** after a callee returned: forget what the constructor stored in the deleters the callee flagged
    as possibly changed, as the callee could not tell those values apart *)
let forget_flagged_by_callee tenv path location ~callee_summary ~subst astate =
  if not (Language.curr_language_is Clang) then astate
  else
    let post = AbductiveDomain.Summary.get_post callee_summary in
    UnsafeMemory.fold
      (fun addr_callee edges astate ->
        if Option.is_some (UnsafeMemory.Edges.find_opt constructed_access edges) then
          match AbstractValue.Map.find_opt addr_callee subst with
          | Some (deleter, _) ->
              forget_if_flagged tenv path location deleter astate
          | None ->
              astate
        else astate )
      post.BaseDomain.heap astate

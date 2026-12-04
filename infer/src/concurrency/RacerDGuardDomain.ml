(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

open! IStd
open AbstractDomain.Types
module AE = HilExp.AccessExpression
module F = Format
module Inputs = AbstractDomain.FiniteSet (AE)

(* A bit is either established here or inherited from a guard on entry. Keeping its origin
   makes a move between formal guards a simultaneous transfer, rather than an acquisition. *)
module Bit = struct
  type t = Counted | Incoming of Inputs.t

  let compare lhs rhs =
    match (lhs, rhs) with
    | Counted, Counted ->
        0
    | Counted, Incoming _ ->
        -1
    | Incoming _, Counted ->
        1
    | Incoming lhs, Incoming rhs ->
        Inputs.compare lhs rhs


  let incoming guard = Incoming (Inputs.singleton guard)

  let uncounted = Incoming Inputs.empty

  let join lhs rhs =
    match (lhs, rhs) with
    | Counted, _ | _, Counted ->
        Counted
    | Incoming lhs, Incoming rhs ->
        Incoming (Inputs.union lhs rhs)


  let leq ~lhs ~rhs =
    match (lhs, rhs) with
    | _, Counted ->
        true
    | Counted, Incoming _ ->
        false
    | Incoming lhs, Incoming rhs ->
        Inputs.subset lhs rhs


  let widen ~prev ~next ~num_iters:_ = join prev next

  let pp fmt = function
    | Counted ->
        Format.pp_print_string fmt "counted"
    | Incoming inputs ->
        Inputs.pp fmt inputs
end

module EffectMap = struct
  include AbstractDomain.Map (AE) (Bit)

  let get guard state = find_opt guard state |> Option.value ~default:(Bit.incoming guard)

  let join lhs rhs =
    let add_join guard _ state = add guard (Bit.join (get guard lhs) (get guard rhs)) state in
    fold add_join rhs (fold add_join lhs empty)


  let leq ~lhs ~rhs =
    let check guard _ = Bit.leq ~lhs:(get guard lhs) ~rhs:(get guard rhs) in
    for_all check lhs && for_all check rhs


  let widen ~prev ~next ~num_iters:_ = join prev next
end

include AbstractDomain.BottomLifted (EffectMap)

let compare = AbstractDomain.Types.compare_bottom_lifted (EffectMap.compare Bit.compare)

let initial = NonBottom EffectMap.empty

let is_empty = function Bottom -> true | NonBottom state -> EffectMap.is_empty state

let rec normalize = function
  | AE.AddressOf guard | AE.Dereference guard ->
      normalize guard
  | guard ->
      guard


let set guard ~counted =
  map ~f:(EffectMap.add (normalize guard) (if counted then Bit.Counted else Bit.uncounted))


let move ~guard ~from =
  map ~f:(fun state ->
      let guard = normalize guard and from = normalize from in
      let bit = EffectMap.get from state in
      EffectMap.add from Bit.uncounted state |> EffectMap.add guard bit )


let held_count = function
  | Bottom ->
      0
  | NonBottom state ->
      EffectMap.fold
        (fun _ bit count -> match bit with Bit.Counted -> count + 1 | Bit.Incoming _ -> count)
        state 0


(* A C++ lambda body names each capture with a pvar of its own, declared by the lambda. The capture
   of a variable by reference stands for that variable, which only a caller that built the closure
   can name: such a capture is visible like a formal, and is bound where the closure is built. *)
let capture_mode pvar =
  Pvar.get_declaring_function pvar
  |> Option.filter ~f:Procname.is_cpp_lambda
  |> Option.bind ~f:Attributes.load
  |> Option.bind ~f:(fun {ProcAttributes.captured} ->
      List.find_map captured ~f:(fun {CapturedVar.pvar= original; capture_mode} ->
          Option.some_if (Mangled.equal (Pvar.get_name pvar) (Pvar.get_name original)) capture_mode ) )


let is_by_ref_capture pvar = Option.exists (capture_mode pvar) ~f:CapturedVar.is_captured_by_ref

let is_visible formals guard =
  let ((var, _) as base) = AE.get_base guard in
  Var.is_global var || FormalMap.is_formal base formals
  || Option.exists (Var.get_pvar var) ~f:is_by_ref_capture


(* Whether a guard, as written where it is used (before [normalize]), is reached through no name
   that can alias another one used here: the address of a local object, a global or a by-value
   formal, possibly through fields, or the value of a formal or a by-reference capture, which hold
   the address their caller gave. A local pointer or reference, a pointer field, a copied capture, an
   array element and the closure object of a lambda can all alias another name. [object_local]
   tells the locals declared as objects: the type in an access expression is the type at the use,
   not the declared one. *)
let is_trusted ~object_local formals guard =
  let holds_caller_address ((var, _) as base) =
    match Var.get_pvar var with
    | Some pvar when FormalMap.is_formal base formals ->
        not
          ( Pvar.is_this pvar
          && Pvar.get_declaring_function pvar |> Option.exists ~f:Procname.is_cpp_lambda )
    | Some pvar ->
        is_by_ref_capture pvar
    | None ->
        false
  in
  let rec names_object = function
    | AE.Base ((var, _) as base) -> (
        Var.is_global var
        ||
        match Var.get_pvar var with
        | Some _ when FormalMap.is_formal base formals ->
            holds_caller_address base
        | Some pvar ->
            Option.is_none (capture_mode pvar) && object_local pvar
        | None ->
            false )
    | AE.FieldOffset (guard, _) ->
        names_object guard
    | AE.Dereference (AE.Base base) ->
        holds_caller_address base
    | AE.Dereference _ | AE.ArrayOffset _ | AE.AddressOf _ ->
        false
  in
  match guard with
  | AE.AddressOf guard ->
      names_object guard
  | AE.Base base ->
      holds_caller_address base
  | _ ->
      false


let export formals =
  map ~f:(fun state ->
      EffectMap.fold
        (fun guard bit exported ->
          if not (is_visible formals guard) then exported
          else
            let bit =
              match bit with
              | Bit.Counted ->
                  bit
              | Bit.Incoming inputs ->
                  Bit.Incoming (Inputs.filter (is_visible formals) inputs)
            in
            EffectMap.add guard bit exported )
        state EffectMap.empty )


let local_held_count formals = function
  | Bottom ->
      0
  | NonBottom state ->
      EffectMap.fold
        (fun guard bit count ->
          match bit with Bit.Counted when not (is_visible formals guard) -> count + 1 | _ -> count )
        state 0


(* The caller's guard for a guard of the callee, as written at the call (the actual for a formal)
   and normalized. [captured] gives the same for the by-reference captures of a lambda callee whose
   closure the caller built; any other capture is unbound. *)
let bind_guard ~callee_formals ~actuals ~captured guard =
  let rec access_of_actual = function
    | HilExp.AccessExpression actual ->
        Some actual
    | HilExp.Cast (_, actual) | HilExp.Exception actual ->
        access_of_actual actual
    | _ ->
        None
  in
  match FormalMap.get_formal_index (AE.get_base guard) callee_formals with
  | None ->
      if Var.is_global (fst (AE.get_base guard)) then
        AE.address_of guard |> Option.map ~f:(fun written -> (written, guard))
      else captured guard |> Option.map ~f:(fun written -> (written, normalize written))
  | Some index ->
      List.nth actuals index |> Option.bind ~f:access_of_actual
      |> Option.bind ~f:(fun actual ->
          AE.append ~onto:actual guard |> Option.map ~f:(fun guard -> (actual, normalize guard)) )


let subst_guard ~callee_formals ~actuals ~captured guard =
  bind_guard ~callee_formals ~actuals ~captured guard |> Option.map ~f:snd


let compose ~callee_formals ~actuals ~captured ~effects caller =
  match (caller, effects) with
  | NonBottom old, NonBottom effects ->
      let apply guard bit state =
        match subst_guard ~callee_formals ~actuals ~captured guard with
        | None ->
            state
        | Some guard ->
            let bit =
              match bit with
              | Bit.Counted ->
                  Bit.Counted
              | Bit.Incoming inputs ->
                  Inputs.fold
                    (fun input bit ->
                      match subst_guard ~callee_formals ~actuals ~captured input with
                      | None ->
                          bit
                      | Some actual ->
                          Bit.join bit (EffectMap.get actual old) )
                    inputs Bit.uncounted
            in
            EffectMap.add guard bit state
      in
      NonBottom (EffectMap.fold apply effects old)
  | _ ->
      caller


let keys = function
  | Bottom ->
      []
  | NonBottom state ->
      EffectMap.fold
        (fun guard bit keys ->
          let keys = guard :: keys in
          match bit with
          | Bit.Counted ->
              keys
          | Bit.Incoming inputs ->
              Inputs.elements inputs @ keys )
        state []


(* A call composes the callee's effects onto the caller's guards exactly when each callee guard is
   bound to a guard the caller tracks, and distinct callee guards to disjoint objects. Otherwise the
   order of the callee's operations on one object is lost, so the caller cannot use them. *)
let exact_binding ~object_local ~caller_formals ~callee_formals ~actuals ~captured keys =
  let rec prefix_related lhs rhs =
    AE.equal lhs rhs
    ||
    match rhs with
    | AE.Base _ ->
        false
    | AE.FieldOffset (rhs, _) | AE.ArrayOffset (rhs, _, _) | AE.AddressOf rhs | AE.Dereference rhs
      ->
        prefix_related lhs rhs
  in
  let keys = List.dedup_and_sort ~compare:AE.compare keys in
  List.map keys ~f:(bind_guard ~callee_formals ~actuals ~captured)
  |> Option.all
  |> Option.exists ~f:(fun bindings ->
      List.for_all bindings ~f:(fun (written, _) -> is_trusted ~object_local caller_formals written)
      &&
      let bound = List.map bindings ~f:snd in
      let related lhs rhs = prefix_related lhs rhs || prefix_related rhs lhs in
      let rec disjoint = function
        | [] ->
            true
        | (key, guard) :: rest ->
            List.for_all rest ~f:(fun (other_key, other) ->
                related key other_key || not (related guard other) )
            && disjoint rest
      in
      disjoint (List.zip_exn keys bound) )


(* In a summary, effects on guards callers can name come with the callee's effect on the number of
   locks held as if guards were counted like any other lock, for callers that cannot bind them. So
   does a callee that lost track of its guards, with no effects. Any other summary is stored as
   before. *)
type 'shadow summary = NoReturn | Plain of EffectMap.t | Shadowed of EffectMap.t * 'shadow

let make_summary ~shadow = function
  | Bottom ->
      NoReturn
  | NonBottom state when EffectMap.is_empty state ->
      Plain state
  | NonBottom state ->
      Shadowed (state, shadow)


let lost_summary ~shadow = Shadowed (EffectMap.empty, shadow)

let summary_lost = function
  | Shadowed (state, _) ->
      EffectMap.is_empty state
  | NoReturn | Plain _ ->
      false


let summary_effects = function
  | NoReturn ->
      Bottom
  | Plain state | Shadowed (state, _) ->
      NonBottom state


let summary_shadow = function Shadowed (_, shadow) -> Some shadow | NoReturn | Plain _ -> None

let pp_summary pp_shadow fmt summary =
  pp fmt (summary_effects summary) ;
  Option.iter (summary_shadow summary) ~f:(F.fprintf fmt " (unbound: %a)" pp_shadow)


(* Used only by the existing constructor/destructor pairing proof. A query is not a
   constructor and its symbolic ensure effect is never integrated through these counts. *)
let effect_counts = function
  | Bottom ->
      (0, 0)
  | NonBottom state ->
      EffectMap.fold
        (fun _ bit (held, released) ->
          match bit with
          | Bit.Counted ->
              (held + 1, released)
          | Bit.Incoming inputs when Inputs.is_empty inputs ->
              (held, released + 1)
          | Bit.Incoming _ ->
              (held, released) )
        state (0, 0)


let modified_guards = function
  | Bottom ->
      []
  | NonBottom state ->
      EffectMap.bindings state |> List.map ~f:fst

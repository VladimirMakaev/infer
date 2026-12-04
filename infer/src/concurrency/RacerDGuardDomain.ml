(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

open! IStd
open AbstractDomain.Types
module AE = HilExp.AccessExpression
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


(* C++ captures use a lambda-scoped pvar in the body, not a formal of operator(). A reference
   capture nevertheless acts on the original guard. Preserve its effect and resolve that identity
   at the summary boundary, using the original declaration type rather than the synthetic reference
   type used to read the capture. Attribute loads are cached and record capture dependencies. *)
let captured_guard guard =
  let var, _ = AE.get_base guard in
  Var.get_pvar var
  |> Option.bind ~f:(fun pvar ->
      Pvar.get_declaring_function pvar
      |> Option.filter ~f:Procname.is_cpp_lambda
      |> Option.bind ~f:Attributes.load
      |> Option.bind ~f:(fun {ProcAttributes.captured} ->
          List.find captured ~f:(fun {CapturedVar.pvar= original; capture_mode} ->
              CapturedVar.is_captured_by_ref capture_mode
              && Mangled.equal (Pvar.get_name pvar) (Pvar.get_name original) ) )
      |> Option.bind ~f:(fun {CapturedVar.pvar= original} ->
          Pvar.get_declaring_function original
          |> Option.bind ~f:Attributes.load
          |> Option.bind ~f:(fun {ProcAttributes.formals; locals; captured} ->
              let name = Pvar.get_name original in
              let typ =
                List.find_map formals ~f:(fun (formal, typ, _) ->
                    if Mangled.equal name formal then Some typ else None )
                |> fun formal_typ ->
                match formal_typ with
                | Some _ ->
                    formal_typ
                | None -> (
                    List.find_map locals ~f:(fun ({name= local; typ} : ProcAttributes.var_data) ->
                        if Mangled.equal name local then Some typ else None )
                    |> fun local_typ ->
                    match local_typ with
                    | Some _ ->
                        local_typ
                    | None ->
                        List.find_map captured ~f:(fun {CapturedVar.pvar; typ} ->
                            if Mangled.equal name (Pvar.get_name pvar) then Some typ else None ) )
              in
              Option.map typ ~f:(fun typ ->
                  AE.replace_base ~remove_deref_after_base:true
                    (AccessPath.base_of_pvar original typ)
                    guard
                  |> normalize ) ) ) )


let is_visible formals guard =
  let ((var, _) as base) = AE.get_base guard in
  Var.is_global var || FormalMap.is_formal base formals || Option.is_some (captured_guard guard)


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


let subst_guard ~callee_formals ~actuals guard =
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
      Some (Option.value (captured_guard guard) ~default:guard)
  | Some index ->
      List.nth actuals index |> Option.bind ~f:access_of_actual
      |> Option.bind ~f:(fun actual -> AE.append ~onto:actual guard |> Option.map ~f:normalize)


let compose ~callee_formals ~actuals ~effects caller =
  match (caller, effects) with
  | NonBottom old, NonBottom effects ->
      let apply guard bit state =
        match subst_guard ~callee_formals ~actuals guard with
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
                      match subst_guard ~callee_formals ~actuals input with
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

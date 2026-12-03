(*
 * Copyright (c) Meta Platforms, Inc. and affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

open! IStd
open PulseBasicInterface
module Domain = PulseAbductiveDomain

exception ProofBudgetExceeded

let max_range = 32

let make_budget () =
  let remaining = ref 2048 in
  fun () ->
    decr remaining ;
    if !remaining < 0 then raise ProofBudgetExceeded


let repr astate = Formula.get_var_repr astate.Domain.path_condition

let same astate lhs rhs = AbstractValue.equal (repr astate lhs) (repr astate rhs)

let rec array_path depth suffix (exp : Exp.t) =
  if depth > 4 then None
  else
    match exp with
    | Lfield ({exp= base}, field, _) ->
        array_path (depth + 1) (field :: suffix) base
    | Lindex (base, _) ->
        Some (base, suffix)
    | _ ->
        None


let root_address astate (base : Exp.t) =
  let var =
    match base with
    | Lvar pvar ->
        Some (Var.of_pvar pvar)
    | Var id ->
        Some (Var.of_id id)
    | _ ->
        None
  in
  Option.bind var ~f:(fun var ->
      Domain.Stack.find_opt var astate |> Option.map ~f:ValueOrigin.value )


let integer_index astate index =
  match Formula.as_constant_q astate.Domain.path_condition index with
  | Some q when Z.equal (Q.den q) Z.one ->
      IntLit.of_big_int (Q.num q) |> IntLit.to_int
  | _ ->
      None


let written astate address = Option.is_some (Domain.AddressAttributes.get_written_to address astate)

let follow_fields tick astate address fields =
  let rec follow address = function
    | [] ->
        tick () ;
        if Domain.AddressAttributes.has_unknown_effect address astate then None else Some address
    | field :: fields ->
        tick () ;
        if Domain.AddressAttributes.has_unknown_effect address astate || written astate address then
          None
        else
          Domain.Memory.find_edge_opt address (FieldAccess field) astate
          |> Option.bind ~f:(fun (next, _) -> follow next fields)
  in
  follow address fields


let cell_nonnull astate cell =
  written astate cell
  && (not (Domain.AddressAttributes.is_uninitialized cell astate))
  && (not (Domain.AddressAttributes.has_unknown_effect cell astate))
  && Option.exists (Domain.Memory.find_edge_opt cell Dereference astate) ~f:(fun (value, _) ->
      (not (Domain.AddressAttributes.has_unknown_effect value astate))
      && (not
            ( Domain.AddressAttributes.find_opt `Post value astate
            |> Option.exists ~f:(fun attrs -> Option.is_some (Attributes.get_invalid attrs)) ) )
      && Formula.is_known_nonzero astate.Domain.path_condition value )


let proven_root ~exp ~cell astate =
  let tick = make_budget () in
  let proof () =
    let open IOption.Let_syntax in
    let* base, fields = array_path 0 [] exp in
    let* root = root_address astate base in
    if Domain.AddressAttributes.has_unknown_effect root astate || written astate root then None
    else
      let entries =
        Domain.Memory.fold_edges root astate ~init:[] ~f:(fun entries (access, (element, _)) ->
            tick () ;
            match access with ArrayAccess (_, index) -> (index, element) :: entries | _ -> entries )
      in
      let matching =
        List.filter entries ~f:(fun (_, element) ->
            follow_fields tick astate element fields |> Option.exists ~f:(same astate cell) )
      in
      let* index = match matching with [(index, _)] -> Some index | _ -> None in
      if Option.is_some (Formula.as_constant_q astate.Domain.path_condition index) then None
      else
        let* lower, upper = Formula.finite_integer_bounds astate.Domain.path_condition index in
        let* lower = IntLit.to_int lower in
        let* upper = IntLit.to_int upper in
        if lower < 0 || upper < lower || upper - lower >= max_range then None
        else
          let concrete =
            List.filter_map entries ~f:(fun (index, element) ->
                tick () ;
                Option.map (integer_index astate index) ~f:(fun index -> (index, element)) )
          in
          let rec covered i =
            if i > upper then true
            else
              let cells = List.filter concrete ~f:(fun (index, _) -> Int.equal index i) in
              (not (List.is_empty cells))
              && List.for_all cells ~f:(fun (_, element) ->
                  follow_fields tick astate element fields |> Option.exists ~f:(cell_nonnull astate) )
              && (Int.equal i upper || covered (i + 1))
          in
          let symbolic_writes_safe =
            List.for_all entries ~f:(fun (index, element) ->
                tick () ;
                if Option.is_some (integer_index astate index) then true
                else
                  match follow_fields tick astate element fields with
                  | Some leaf ->
                      (not (written astate leaf)) || cell_nonnull astate leaf
                  | None ->
                      (* A whole-element write or opaque effect may have changed this field. A
                         missing field on an otherwise untouched symbolic element is harmless. *)
                      let rec untouched address = function
                        | [] ->
                            not (Domain.AddressAttributes.has_unknown_effect address astate)
                        | field :: rest ->
                            tick () ;
                            (not (written astate address))
                            && (not (Domain.AddressAttributes.has_unknown_effect address astate))
                            && Domain.Memory.find_edge_opt address (FieldAccess field) astate
                               |> Option.value_map ~default:true ~f:(fun (next, _) ->
                                   untouched next rest )
                      in
                      untouched element fields )
          in
          if covered lower && symbolic_writes_safe then Some root else None
  in
  try proof () with ProofBudgetExceeded -> None


let proves_nonnull ~exp ~cell astate = Option.is_some (proven_root ~exp ~cell astate)

let counted_proof = DLS.new_key (fun () -> false)

let with_proof_stats f =
  let saved = DLS.get counted_proof in
  DLS.set counted_proof false ;
  Exn.protect ~finally:(fun () -> DLS.set counted_proof saved) ~f


let count_proof () =
  if not (DLS.get counted_proof) then (
    DLS.set counted_proof true ;
    Stats.incr_pulse_array_read_procedures_with_proofs () )


let plain_unknown astate value =
  let tick = make_budget () in
  try
    List.for_all [`Pre; `Post] ~f:(fun pre_or_post ->
        Domain.AddressAttributes.find_opt pre_or_post value astate
        |> Option.value_map ~default:true ~f:Attributes.is_empty )
    && (not
          (Domain.Memory.fold_edges value astate ~init:false ~f:(fun _ _ ->
               tick () ;
               true ) ) )
    && (not
          (Formula.fold_variables astate.Domain.path_condition ~init:false ~f:(fun found var ->
               tick () ;
               found || same astate value var ) ) )
    && not
         (Domain.Stack.exists (fun _ origin -> same astate value (ValueOrigin.value origin)) astate)
  with ProofBudgetExceeded -> false


let refine ~typ ~volatile_access ~exp origin astate =
  let unchanged () = SatUnsat.Sat (PulseResult.Ok (astate, origin)) in
  match (typ.Typ.desc, origin) with
  | ( Typ.Tptr (_, Typ.Pk_pointer)
    , ValueOrigin.InMemory {src= cell, _; access= Dereference; dest= value, _} )
    when Language.curr_language_is Language.Clang && not volatile_access -> (
    match proven_root ~exp ~cell astate with
    | Some root when plain_unknown astate value ->
        let open PulseOperationResult.Import in
        let++ astate =
          PulseArithmetic.and_not_equal (PulseArithmetic.AbstractValueOperand value)
            (PulseArithmetic.ConstOperand (Const.Cint IntLit.zero)) astate
        in
        count_proof () ;
        (Domain.note_array_read_refinement root astate, origin)
    | Some _ | None ->
        unchanged () )
  | _ ->
      unchanged ()

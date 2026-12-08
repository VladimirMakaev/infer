(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

open! IStd
open PulseBasicInterface
module AbductiveDomain = PulseAbductiveDomain
module AccessResult = PulseAccessResult

let map_path_condition_common ~f astate =
  let open SatUnsat.Import in
  let* phi, new_eqs = f astate.AbductiveDomain.path_condition in
  let astate = AbductiveDomain.set_path_condition phi astate in
  let astate =
    AbductiveDomain.map_loop_header_formulas astate ~f:(fun phi ->
        match f phi with Sat (phi, _) -> phi | Unsat _ -> phi )
  in
  let+ result =
    AbductiveDomain.incorporate_new_eqs new_eqs astate >>| AccessResult.of_abductive_result
  in
  (result, new_eqs)


let map_path_condition ~f astate =
  let open SatUnsat.Import in
  map_path_condition_common ~f astate >>| fst


let map_path_condition_with_ret ~f astate ret =
  let open SatUnsat.Import in
  let+ result, new_eqs = map_path_condition_common ~f astate in
  PulseResult.map result ~f:(fun result ->
      (result, AbductiveDomain.incorporate_new_eqs_on_val new_eqs ret) )


let literal_zero = Formula.ConstOperand (Cint IntLit.zero)

let and_nonnegative v astate =
  map_path_condition astate ~f:(fun phi ->
      Formula.and_less_equal literal_zero (AbstractValueOperand v) phi )


let and_positive v astate =
  map_path_condition astate ~f:(fun phi ->
      Formula.and_less_than literal_zero (AbstractValueOperand v) phi )


let and_eq_const v c astate =
  map_path_condition astate ~f:(fun phi ->
      Formula.and_equal (AbstractValueOperand v) (ConstOperand c) phi )


let and_eq_int v i astate = and_eq_const v (Cint i) astate

type operand = Formula.operand =
  | AbstractValueOperand of AbstractValue.t
  | ConstOperand of Const.t
  | FunctionApplicationOperand of {f: PulseFormula.function_symbol; actuals: AbstractValue.t list}

let and_equal lhs rhs astate =
  map_path_condition astate ~f:(fun phi -> Formula.and_equal lhs rhs phi)


let and_not_equal lhs rhs astate =
  map_path_condition astate ~f:(fun phi -> Formula.and_not_equal lhs rhs phi)


(** The result of arithmetic is computed without wrapping and conversions are the identity, so once
    a value takes part in either, facts can be recorded about it that are not about its own value:
    [n + 1 <= 1] puts [n] at most 0 while [n] can be [UINT_MAX]. *)
let forget_exact_unsigned_range v astate =
  if Option.is_some (AbductiveDomain.AddressAttributes.get_exact_unsigned_range v astate) then
    AbductiveDomain.AddressAttributes.remove_exact_unsigned_range v astate
  else astate


let forget_exact_unsigned_range_unless_preserved typ v astate =
  match AbductiveDomain.AddressAttributes.get_exact_unsigned_range v astate with
  | Some range
    when not (PulseExactUnsignedRange.typ_preserves range.PulseExactUnsignedRange.kind typ) ->
      AbductiveDomain.AddressAttributes.remove_exact_unsigned_range v astate
  | Some _ | None ->
      astate


let forget_exact_unsigned_range_of_operand (operand : operand) astate =
  match operand with
  | AbstractValueOperand v ->
      forget_exact_unsigned_range v astate
  | ConstOperand _ | FunctionApplicationOperand _ ->
      astate


let eval_binop ret binop lhs rhs astate =
  let astate =
    match (binop : Binop.t) with
    | Lt | Gt | Le | Ge | Eq | Ne | LAnd | LOr | PlusPI | MinusPI | MinusPP ->
        (* a comparison is a fact about the values themselves, and the offset of pointer arithmetic
           does not wrap *)
        astate
    | PlusA _ | MinusA _ | Mult _ | DivI | DivF | Mod | Shiftlt | Shiftrt | BAnd | BXor | BOr ->
        forget_exact_unsigned_range_of_operand lhs astate
        |> forget_exact_unsigned_range_of_operand rhs
  in
  map_path_condition_with_ret astate ret ~f:(fun phi ->
      Formula.and_equal_binop ret binop lhs rhs phi )


let eval_binop_absval ret binop lhs rhs astate =
  eval_binop ret binop (AbstractValueOperand lhs) (AbstractValueOperand rhs) astate


let eval_unop ret unop v astate =
  let astate =
    match (unop : Unop.t) with LNot -> astate | Neg | BNot -> forget_exact_unsigned_range v astate
  in
  map_path_condition_with_ret astate ret ~f:(fun phi ->
      Formula.and_equal_unop ret unop (AbstractValueOperand v) phi )


(** Every symbolic bound of [range] on another value that is still exact, at that value's current
    interval. *)
let tighten_exact_unsigned_range astate (range : PulseExactUnsignedRange.t) =
  let range_of w = AbductiveDomain.AddressAttributes.get_exact_unsigned_range w astate in
  let plus z k = Z.add z (IntLit.to_big_int k) in
  let range =
    List.fold range.at_most ~init:range ~f:(fun range (w, k) ->
        match range_of w with
        | Some range_w ->
            PulseExactUnsignedRange.at_most (plus (PulseExactUnsignedRange.upper range_w) k) range
        | None ->
            range )
  in
  List.fold range.at_least ~init:range ~f:(fun range (w, k) ->
      match range_of w with
      | Some range_w ->
          PulseExactUnsignedRange.at_least (plus (PulseExactUnsignedRange.lower range_w) k) range
      | None ->
          range )


let set_exact_unsigned_range ?previous v range astate : _ SatUnsat.t =
  let range = tighten_exact_unsigned_range astate range in
  if PulseExactUnsignedRange.is_empty range then
    let reason () =
      Format.asprintf "%a, exact, is %a, an empty range" AbstractValue.pp v
        PulseExactUnsignedRange.pp range
    in
    Unsat {reason; source= __POS__}
  else if Option.exists previous ~f:(phys_equal range) then (* nothing learnt *) Sat astate
  else Sat (AbductiveDomain.AddressAttributes.add_one v (ExactUnsignedRange range) astate)


(** a side of a comparison that tells something of an exact value itself: the value, or a number
    that is the concrete value of the other side *)
type exact_side = Exact of (AbstractValue.t * PulseExactUnsignedRange.t) | Literal of Z.t

let exact_side astate literal (operand : operand) =
  match (literal, operand) with
  | Some i, _ | None, ConstOperand (Cint i) ->
      Some (Literal (IntLit.to_big_int i))
  | None, AbstractValueOperand v ->
      AbductiveDomain.AddressAttributes.get_exact_unsigned_range v astate
      |> Option.map ~f:(fun range -> Exact (v, range))
  | None, (ConstOperand _ | FunctionApplicationOperand _) ->
      None


let comparison ~negated (binop : Binop.t) =
  let relation =
    match binop with
    | Lt ->
        Some `Lt
    | Le ->
        Some `Le
    | Gt ->
        Some `Gt
    | Ge ->
        Some `Ge
    | Eq ->
        Some `Eq
    | Ne ->
        Some `Ne
    | _ ->
        None
  in
  if negated then
    Option.map relation ~f:(function
      | `Lt ->
          `Ge
      | `Le ->
          `Gt
      | `Gt ->
          `Le
      | `Ge ->
          `Lt
      | `Eq ->
          `Ne
      | `Ne ->
          `Eq )
  else relation


let flip = function
  | `Lt ->
      `Gt
  | `Le ->
      `Ge
  | `Gt ->
      `Lt
  | `Ge ->
      `Le
  | (`Eq | `Ne) as relation ->
      relation


let constrain_by_literal relation z r =
  let open PulseExactUnsignedRange in
  match relation with
  | `Lt ->
      at_most (Z.pred z) r
  | `Le ->
      at_most z r
  | `Gt ->
      at_least (Z.succ z) r
  | `Ge ->
      at_least z r
  | `Eq ->
      at_most z r |> at_least z
  | `Ne ->
      differs_from z r


(** [a <= b], or [a < b] when [strict] *)
let constrain_less ~strict (a, range_a) (b, range_b) =
  let open PulseExactUnsignedRange in
  let k = if strict then IntLit.minus_one else IntLit.zero in
  let z = IntLit.to_big_int k in
  ( at_most (Z.add (upper range_b) z) range_a |> add_at_most (b, k)
  , at_least (Z.sub (lower range_a) z) range_b |> add_at_least (a, IntLit.neg k) )


let constrain_exacts relation ((v, range_v) as exact_v) ((w, range_w) as exact_w) astate =
  let open SatUnsat.Import in
  let open PulseExactUnsignedRange in
  let range_v, range_w =
    match relation with
    | `Le ->
        constrain_less ~strict:false exact_v exact_w
    | `Lt ->
        constrain_less ~strict:true exact_v exact_w
    | `Ge ->
        let range_w, range_v = constrain_less ~strict:false exact_w exact_v in
        (range_v, range_w)
    | `Gt ->
        let range_w, range_v = constrain_less ~strict:true exact_w exact_v in
        (range_v, range_w)
    | `Eq ->
        let range_v, range_w = constrain_less ~strict:false exact_v exact_w in
        let range_w, range_v = constrain_less ~strict:false (w, range_w) (v, range_v) in
        (range_v, range_w)
    | `Ne ->
        let differs_from_singleton range range' =
          if Z.equal (lower range') (upper range') then differs_from (lower range') range else range
        in
        (differs_from_singleton range_v range_w, differs_from_singleton range_w range_v)
  in
  let* astate = set_exact_unsigned_range ~previous:(snd exact_v) v range_v astate in
  set_exact_unsigned_range ~previous:(snd exact_w) w range_w astate


(** {!Attribute.ExactUnsignedRange} learns from a comparison only when both sides tell something of
    the value itself; the path condition is not consulted, as it also holds facts about values that
    wrap ([n <= m - 1] with [m <= 1] makes [n] at most 0 over the integers, while [m - 1] is
    [UINT_MAX] when [m] is 0) *)
let constrain_exact_unsigned_ranges ~negated binop ~lhs_literal ~rhs_literal lhs rhs astate :
    _ SatUnsat.t =
  match comparison ~negated binop with
  | None ->
      Sat astate
  | Some relation -> (
    match (exact_side astate lhs_literal lhs, exact_side astate rhs_literal rhs) with
    | Some (Exact (v, range)), Some (Literal z) ->
        set_exact_unsigned_range ~previous:range v (constrain_by_literal relation z range) astate
    | Some (Literal z), Some (Exact (v, range)) ->
        set_exact_unsigned_range ~previous:range v
          (constrain_by_literal (flip relation) z range)
          astate
    | Some (Exact ((v, _) as exact_v)), Some (Exact ((w, _) as exact_w))
      when not (AbstractValue.equal v w) ->
        constrain_exacts relation exact_v exact_w astate
    | _ ->
        Sat astate )


let prune_binop ?depth ~negated binop ?ifkind:(need_atom = false) ?lhs_literal ?rhs_literal lhs rhs
    astate =
  let open SatUnsat.Import in
  let* result =
    map_path_condition astate ~f:(fun phi ->
        Formula.prune_binop ?depth ~negated binop ~need_atom lhs rhs phi )
  in
  match (result : _ PulseResult.t) with
  | Ok astate ->
      constrain_exact_unsigned_ranges ~negated binop ~lhs_literal ~rhs_literal lhs rhs astate
      >>| fun astate -> PulseResult.Ok astate
  | Recoverable _ | FatalError _ ->
      Sat result


let and_equal_string_concat ret lhs rhs astate =
  map_path_condition astate ~f:(fun phi -> Formula.and_equal_string_concat ret lhs rhs phi)


let literal_zero = ConstOperand (Cint IntLit.zero)

let literal_one = ConstOperand (Cint IntLit.one)

let prune_eq_zero v astate =
  prune_binop ~negated:false Eq (AbstractValueOperand v) literal_zero astate


let prune_ne_zero v astate =
  prune_binop ~negated:false Ne (AbstractValueOperand v) literal_zero astate


let prune_nonnegative ?depth v astate =
  prune_binop ?depth ~negated:false Ge (AbstractValueOperand v) literal_zero astate


let prune_positive v astate =
  prune_binop ~negated:false Gt (AbstractValueOperand v) literal_zero astate


let prune_gt_one v astate =
  prune_binop ~negated:false Gt (AbstractValueOperand v) literal_one astate


let prune_eq_one v astate =
  prune_binop ~negated:false Eq (AbstractValueOperand v) literal_one astate


let is_known_zero astate v = Formula.is_known_zero astate.AbductiveDomain.path_condition v

let occurs_in_linear_equation_rhs astate v =
  Formula.occurs_in_linear_equation_rhs astate.AbductiveDomain.path_condition v


let is_manifest summary =
  Formula.is_manifest (AbductiveDomain.Summary.get_path_condition summary) ~is_allocated:(fun v ->
      AbductiveDomain.Summary.is_heap_allocated summary v
      || AbductiveDomain.Summary.get_must_be_valid v summary |> Option.is_some )
  && not (AbductiveDomain.Summary.pre_heap_has_assumptions summary)


let and_is_int v ikind astate =
  map_path_condition astate ~f:(fun phi -> Formula.and_is_int v ikind phi)


let and_equal_instanceof v1 v2 t ?(nullable = false) astate =
  map_path_condition astate ~f:(fun phi -> Formula.and_equal_instanceof v1 v2 t ~nullable phi)


let and_dynamic_type_is v t ?source_file astate =
  map_path_condition astate ~f:(fun phi -> Formula.and_dynamic_type v t ?source_file phi)


let get_dynamic_type v astate = Formula.get_dynamic_type v astate.AbductiveDomain.path_condition

(* this is just to ease migration of previous calls to PulseOperations.add_dynamic_type, which can't fail *)
let and_dynamic_type_is_unsafe v t ?source_file location astate =
  let phi =
    Formula.add_dynamic_type_unsafe v t ?source_file location astate.AbductiveDomain.path_condition
  in
  AbductiveDomain.set_path_condition phi astate


let copy_type_constraints v_src v_target astate =
  let phi = Formula.copy_type_constraints v_src v_target astate.AbductiveDomain.path_condition in
  AbductiveDomain.set_path_condition phi astate


let absval_of_int astate i =
  let phi, v = Formula.absval_of_int astate.AbductiveDomain.path_condition i in
  let astate = AbductiveDomain.set_path_condition phi astate in
  (astate, v)


let absval_of_string astate s =
  let phi, v = Formula.absval_of_string astate.AbductiveDomain.path_condition s in
  let astate = AbductiveDomain.set_path_condition phi astate in
  (astate, v)


let as_constant_q astate v = Formula.as_constant_q astate.AbductiveDomain.path_condition v

let as_constant_string astate v = Formula.as_constant_string astate.AbductiveDomain.path_condition v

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


let eval_binop ret binop lhs rhs astate =
  map_path_condition_with_ret astate ret ~f:(fun phi ->
      Formula.and_equal_binop ret binop lhs rhs phi )


let eval_binop_absval ret binop lhs rhs astate =
  eval_binop ret binop (AbstractValueOperand lhs) (AbstractValueOperand rhs) astate


let eval_unop ret unop v astate =
  map_path_condition_with_ret astate ret ~f:(fun phi ->
      Formula.and_equal_unop ret unop (AbstractValueOperand v) phi )


let prune_binop ?depth ~negated binop ?ifkind:(need_atom = false) lhs rhs astate =
  map_path_condition astate ~f:(fun phi ->
      Formula.prune_binop ?depth ~negated binop ~need_atom lhs rhs phi )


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


let is_allocated_in_summary summary v =
  AbductiveDomain.Summary.is_heap_allocated summary v
  || AbductiveDomain.Summary.get_must_be_valid v summary |> Option.is_some


let is_manifest summary =
  Formula.is_manifest
    (AbductiveDomain.Summary.get_path_condition summary)
    ~is_allocated:(is_allocated_in_summary summary)
  && not (AbductiveDomain.Summary.pre_heap_has_assumptions summary)


module PreAccessPath = struct
  type t = Var.t * PulseAccess.t list [@@deriving compare]
end

module PreAccessPathMap = Stdlib.Map.Make (PreAccessPath)

(* the values of the pre of [summary] that exactly one access path from a variable reaches, with
   that path (accesses in reverse order) *)
let pre_access_paths summary =
  let {PulseBaseDomain.heap; stack} = AbductiveDomain.Summary.get_pre summary in
  let count v references =
    AbstractValue.Map.update v (fun n -> Some (1 + Option.value n ~default:0)) references
  in
  let references =
    PulseBaseStack.fold
      (fun _ origin references -> count (ValueOrigin.value origin) references)
      stack AbstractValue.Map.empty
    |> PulseBaseMemory.fold
         (fun _ edges references ->
           PulseBaseMemory.Edges.fold edges ~init:references ~f:(fun references (_, (v, _)) ->
               count v references ) )
         heap
  in
  let is_shared v = AbstractValue.Map.find_opt v references |> Option.exists ~f:(fun n -> n > 1) in
  let rec visit var rev_accesses v paths =
    if AbstractValue.Map.mem v paths || is_shared v then paths
    else
      let paths = AbstractValue.Map.add v (var, rev_accesses) paths in
      match PulseBaseMemory.find_opt v heap with
      | None ->
          paths
      | Some edges ->
          PulseBaseMemory.Edges.fold edges ~init:paths ~f:(fun paths (access, (v', _)) ->
              visit var (access :: rev_accesses) v' paths )
  in
  PulseBaseStack.fold
    (fun var origin paths -> visit var [] (ValueOrigin.value origin) paths)
    stack AbstractValue.Map.empty


let is_manifest_by_coverage summaries =
  (* a state whose pre heap encodes assumptions cannot help show that the error happens whatever
     the conditions *)
  match
    List.filter summaries ~f:(fun summary ->
        not (AbductiveDomain.Summary.pre_heap_has_assumptions summary) )
  with
  | [] | [_] ->
      false
  | summaries when List.length summaries > Formula.max_coverage_conjunctions ->
      false
  | summaries
    when not
           (Formula.may_cover_every_case
              (List.map summaries ~f:(fun summary ->
                   Formula.count_latent_conditions ~is_allocated:(is_allocated_in_summary summary)
                     (AbductiveDomain.Summary.get_path_condition summary) ) ) ) ->
      (* cheap check before renaming the variables of every state *)
      false
  | summaries ->
      AbstractValue.throwaway_context (fun () ->
          (* each state abduces its own value for a cell of the pre: name the value after its access
             path, with a variable that appears in none of the states; any other variable is
             shared by two states only when it is the same value, e.g. the result of one call made
             before they split *)
          let _, formulas =
            List.fold_map summaries ~init:PreAccessPathMap.empty ~f:(fun names summary ->
                let names, renaming =
                  AbstractValue.Map.fold
                    (fun v path (names, renaming) ->
                      let names, name =
                        match PreAccessPathMap.find_opt path names with
                        | Some name ->
                            (names, name)
                        | None ->
                            let name = AbstractValue.mk_fresh_same_kind v in
                            (PreAccessPathMap.add path name names, name)
                      in
                      (names, AbstractValue.Map.add v name renaming) )
                    (pre_access_paths summary) (names, AbstractValue.Map.empty)
                in
                let rename v = AbstractValue.Map.find_opt v renaming |> Option.value ~default:v in
                ( names
                , ( is_allocated_in_summary summary
                  , rename
                  , AbductiveDomain.Summary.get_path_condition summary ) ) )
          in
          Formula.is_manifest_by_coverage formulas )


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

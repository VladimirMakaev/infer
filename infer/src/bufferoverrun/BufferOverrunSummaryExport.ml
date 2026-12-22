(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

open! IStd
module C = SummaryExportCommon
module J = Jsonsummary_t
module S = Jsonsummary_j
module Dom = BufferOverrunDomain
module PO = BufferOverrunProofObligations
module Bound = Bounds.Bound

(* "section N" below refers to the format's specification, website/docs/summary-export.md *)

let unexportable = C.unexportable

let z_str = Z.to_string

(** {2 Symbols: Inferbo's symbol paths are locations (section 12.6)} *)

let rec loc_path (ctx : C.ctx) (p : Symb.SymbolPath.partial) =
  match p with
  | Prim (Pvar pvar) -> (
    match C.root_of_pvar ctx pvar with Some root -> (root, []) | None -> unexportable "symbol" )
  | Prim (Deref ((Deref_COneValuePointer | Deref_CPointer | Deref_JavaPointer), p)) ->
      let root, steps = loc_path ctx p in
      (root, steps @ [{C.empty_access with deref= true}])
  | Prim (Deref (Deref_ArrayIndex, _)) | Prim (Callsite _) | StarField _ ->
      unexportable "symbol"
  | Field {prefix; fn} ->
      let root, steps = loc_path ctx prefix in
      if
        C.is_model_field (Fieldname.get_field_name fn)
        || BufferOverrunField.is_cpp_vector_elem fn
        || Option.is_some (BufferOverrunField.get_type fn)
      then
        (* a location Inferbo models (an element of a container, strlen): no core path. The class
           check ([is_cpp_vector_elem], and [__infer_] names) is what fires in an export run;
           [BufferOverrunField.get_type] knows only the model fields made in this process, so it is
           defence in depth. *)
        unexportable "symbol"
      else
        let step =
          (* a field step the static types do not resolve (section 6.1): this symbol has no core
             path, so the obligation is omitted ([symbol], section 9.3), not the whole procedure *)
          try C.field_step ctx ~static:(C.path_type ctx root steps) fn
          with C.Unexportable_procedure _ -> unexportable "symbol"
        in
        (root, steps @ [step])


let value_path ctx p : J.path =
  let root, steps = loc_path ctx p in
  {J.root; steps= steps @ [{C.empty_access with deref= true}]}


let symbol ctx (s : Symb.Symbol.t) : J.bound =
  (* one end of the values of several elements ([Itv.of_path] when the path may stand for an
     array): the format has no "any element" bound, so the obligation is omitted (section 9.3) *)
  if Symb.Symbol.export_is_bound_end s then unexportable "symbol" ;
  match Symb.Symbol.path s with
  | Normal p ->
      {C.empty_bound with value= Some (value_path ctx p)}
  | Offset {p} ->
      {C.empty_bound with offset= Some (value_path ctx p)}
  | Length {p} ->
      {C.empty_bound with length= Some (value_path ctx p)}
  | Modeled _ ->
      unexportable "symbol"


(** {2 Bounds and intervals} *)

let bound_const z = {C.empty_bound with int= Some (z_str z)}

let sort_terms terms =
  List.map terms ~f:(fun (c, b) -> (z_str c, b))
  |> List.map ~f:(fun cb -> (C.jcs (S.string_of_lin_term S.write_bound cb), cb))
  |> List.sort ~compare:(fun (k1, _) (k2, _) -> String.compare k1 k2)
  |> List.map ~f:snd


(** [k + sum of c * b] over integer coefficients *)
let bound_lin k terms =
  match terms with
  | [] ->
      bound_const k
  | [(c, b)] when Z.equal k Z.zero && Z.equal c Z.one ->
      b
  | _ ->
      {C.empty_bound with lin= Some {J.k= z_str k; terms= sort_terms terms}}


let rec bound ctx (b : Bound.t) : J.bound =
  match Bound.view b with
  | VMInf ->
      {C.empty_bound with minf= true}
  | VPInf ->
      {C.empty_bound with pinf= true}
  | VLinear (c, terms) ->
      bound_lin c (List.map terms ~f:(fun (s, k) -> (k, symbol ctx s)))
  | VMinMax (c, sign, m, d, s) ->
      let mm = (bound_const d, symbol ctx s) in
      let mm =
        match m with
        | `Min ->
            {C.empty_bound with min= Some mm}
        | `Max ->
            {C.empty_bound with max= Some mm}
      in
      bound_lin c [((match sign with `Plus -> Z.one | `Minus -> Z.minus_one), mm)]
  | VMinMaxB (m, b1, b2) -> (
      let mm = (bound ctx b1, bound ctx b2) in
      match m with
      | `Min ->
          {C.empty_bound with min= Some mm}
      | `Max ->
          {C.empty_bound with max= Some mm} )
  | VMultB (c, b1, b2) ->
      (* [MultB (c, a, b)] is [c + a * b] *)
      bound_lin c [(Z.one, {C.empty_bound with mul= Some (bound ctx b1, bound ctx b2)})]


(** [[b]] when Inferbo's interval is exact, decided on its own bounds before they are written *)
let interval_of_bounds ctx lb ub =
  if Bound.equal lb ub then [bound ctx lb] else [bound ctx lb; bound ctx ub]


let itv_pure ctx (i : Itv.ItvPure.t) = interval_of_bounds ctx (Itv.ItvPure.lb i) (Itv.ItvPure.ub i)

let itv ctx (i : Itv.t) =
  match (Itv.get_bound i Symb.BoundEnd.LowerBound, Itv.get_bound i Symb.BoundEnd.UpperBound) with
  | AbstractDomain.Types.NonBottom lb, AbstractDomain.Types.NonBottom ub ->
      interval_of_bounds ctx lb ub
  | _ ->
      unexportable "interval"


(** the comparisons of guards: a pruning expression records only comparisons ([PruningExp.is_empty]
    asserts it), so the other operators do not occur; [None] is written as an unknown guard *)
let bo_cmp (bop : Binop.t) : J.bo_cmp option =
  match bop with
  | Lt ->
      Some `Lt
  | Gt ->
      Some `Gt
  | Le ->
      Some `Le
  | Ge ->
      Some `Ge
  | Eq ->
      Some `Eq
  | Ne ->
      Some `Ne
  | PlusA _
  | PlusPI
  | MinusA _
  | MinusPI
  | MinusPP
  | Mult _
  | DivI
  | DivF
  | Mod
  | Shiftlt
  | Shiftrt
  | BAnd
  | BXor
  | BOr
  | LAnd
  | LOr ->
      None


(** {2 Obligations} *)

let condition_of_view ctx (view : PO.Condition.view) : J.bo_condition =
  match view with
  | VArrayAccess {void_ptr= true} ->
      (* Inferbo reports an access through a [void *] only at low confidence: not exported *)
      unexportable "void_ptr"
  | VArrayAccess {row= true} ->
      (* a row index, reported only when out of range on every path: not an array access *)
      unexportable "row"
  | VArrayAccess {offset; idx; size; last_included; void_ptr= false; row= false} ->
      (* the length as the checker compares it ([ArrayAccessCondition.check]) *)
      { C.empty_bo_condition with
        array_access=
          Some
            { J.index= itv_pure ctx idx
            ; last_included
            ; length= itv_pure ctx (PO.ItvPure.make_non_negative size)
            ; offset= itv_pure ctx offset } }
  | VAllocSize {length; can_be_zero} ->
      {C.empty_bo_condition with alloc_size= Some {J.can_be_zero; length= itv_pure ctx length}}
  | VBinaryOperation {binop; typ; lhs; rhs} ->
      let op = match binop with `Plus -> `Add | `Minus -> `Sub | `Mult -> `Mul in
      { C.empty_bo_condition with
        integer_overflow=
          Some {J.kind= C.int_kind typ; lhs= itv_pure ctx lhs; op; rhs= itv_pure ctx rhs} }


(** the comparisons that pruned the path, and whether one of them cannot be written *)
let guard_of_elements ctx elements =
  let comparisons, unknown =
    List.partition_map elements ~f:(fun element ->
        match
          Option.bind element ~f:(fun (bop, lhs, rhs) ->
              Option.map (bo_cmp bop) ~f:(fun op -> (op, lhs, rhs)) )
        with
        | Some (op, lhs, rhs) -> (
          try First (op, itv ctx lhs, itv ctx rhs) with C.Unexportable _ -> Second () )
        | None ->
            Second () )
  in
  (C.sort_by S.string_of_comparison comparisons, not (List.is_empty unknown))


let export ctx (summary : BufferOverrunCheckerSummary.t) : J.bufferoverrun_section option =
  let omitted = C.Counts.create () in
  let obligations =
    PO.ConditionSet.fold_summary summary ~init:[] ~f:(fun acc cond loc reachability ->
        try
          (* a pruned value that is bottom: no call reaches the obligation. Inferbo checks this
             itself: [Reachability.subst] drops an obligation whose pruned value becomes bottom when
             it instantiates a summary, and [ConditionSet] checks reachability before it reports.
             The check here is defence in depth (a pruned value can be symbolic and bottom at once,
             so [Reachability.make] does not rule it out). *)
          if Dom.Reachability.export_is_unreachable reachability then unexportable "unreachable" ;
          let condition = condition_of_view ctx (PO.Condition.view cond) in
          let guard, unknown_guard =
            guard_of_elements ctx (Dom.Reachability.elements reachability)
          in
          {J.condition; guard; location= C.location loc; unknown_guard} :: acc
        with C.Unexportable what ->
          C.Counts.add omitted what ;
          acc )
    |> C.sort_by S.string_of_obligation
  in
  if List.is_empty obligations && C.Counts.is_empty omitted then None
  else Some {J.obligations; omitted= C.Counts.to_list omitted}


module Testing = struct
  let bound = bound

  let bo_cmp = bo_cmp

  let condition = condition_of_view

  let guard = guard_of_elements
end

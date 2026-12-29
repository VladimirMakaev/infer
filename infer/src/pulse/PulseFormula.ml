(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

open! IStd
module F = Format
module L = Logging
module CItv = PulseCItv
module SatUnsat = PulseSatUnsat
module Debug = PulseFormulaDebug
module Var = PulseFormulaVar
open SatUnsat.Import
open! PolyVariantEqual
module LinArith = PulseFormulaLinArit
module Tableau = PulseFormulaTableau
module Term = PulseFormulaTerm
module Atom = PulseFormulaAtom
module VarUF = UnionFind.Make (Var) (Var.Set) (Var.Map)
module InstanceOf = PulseFormulaInstanceOf
module Formula = PulseFormulaPhi

let pp_var_map ?filter ~arrow pp_val pp_var fmt var_map =
  Pp.collection ~sep:"@;∧ "
    ~fold:(IContainer.fold_of_pervasives_map_fold Var.Map.fold)
    ?filter
    (fun fmt (v, value) -> F.fprintf fmt "%a%s%a" pp_var v arrow pp_val value)
    fmt var_map


type new_eq = Formula.new_eq = EqZero of Var.t | Equal of Var.t * Var.t

let pp_new_eq = Formula.pp_new_eq

type new_eqs = new_eq RevList.t

module Intervals = struct
  let interval_and_var_of_operand phi = function
    | Term.AbstractValueOperand v ->
        (Some (Formula.get_repr phi v :> Var.t), Var.Map.find_opt v phi.Formula.intervals)
    | Term.ConstOperand (Cint i) ->
        (None, Some (CItv.equal_to i))
    | Term.ConstOperand (Cfun _ | Cstr _ | Cfloat _ | Cclass _) ->
        (None, None)
    | Term.FunctionApplicationOperand _ ->
        (None, None)


  let interval_of_operand phi operand = interval_and_var_of_operand phi operand |> snd

  let update_phi phi intervals = Formula.set_intervals intervals phi

  let incorporate_new_eqs new_eqs phi =
    Debug.p "Intervals.incorporate_new_eqs %a@\n" Formula.pp_new_eqs new_eqs ;
    RevList.to_list new_eqs
    |> SatUnsat.list_fold ~init:phi.Formula.intervals ~f:(fun intervals new_eq ->
        Debug.p "intervals incorporating %a@\n" Formula.pp_new_eq new_eq ;
        match new_eq with
        | Formula.EqZero v ->
            Formula.add_interval_ v (CItv.equal_to IntLit.zero) intervals
        | Formula.Equal (v_old, v_new) -> (
          match Var.Map.find_opt v_old intervals with
          | None ->
              Sat intervals
          | Some intv_old ->
              Debug.p "found old interval for %a: %a@\n" Var.pp v_old CItv.pp intv_old ;
              Var.Map.remove v_old intervals
              (* this will take care of taking the intersection of the intervals if [v_new]
                    already had an interval associated to it too *)
              |> Formula.add_interval_ v_new intv_old ) )
    >>| update_phi phi


  let and_binop ~negated binop op1 op2 (phi, new_eqs) =
    let v1_opt, i1_opt = interval_and_var_of_operand phi op1 in
    let v2_opt, i2_opt = interval_and_var_of_operand phi op2 in
    match CItv.abduce_binop_is_true ~negated binop i1_opt i2_opt with
    | Unsatisfiable ->
        let reason () =
          F.asprintf "%s(%a %a %a) UNSAT according to concrete intervals"
            (if negated then "not" else "")
            (Pp.option CItv.pp) i1_opt Binop.pp binop (Pp.option CItv.pp) i2_opt
        in
        Unsat {reason; source= __POS__}
    | Satisfiable (i1_better_opt, i2_better_opt) ->
        let refine v_opt i_better_opt phi_new_eqs =
          Option.both v_opt i_better_opt
          |> Option.fold ~init:(Sat phi_new_eqs) ~f:(fun phi_new_eqs (v, i_better) ->
              Debug.p "Refining interval for %a to %a@\n" Var.pp v CItv.pp i_better ;
              let* phi, new_eqs = phi_new_eqs in
              let* phi = Formula.add_interval v i_better phi in
              let* phi, new_eqs =
                match Var.Map.find v phi.Formula.intervals |> CItv.to_singleton with
                | None ->
                    Sat (phi, new_eqs)
                | Some i ->
                    Formula.Normalizer.and_var_term v (Term.of_intlit i) (phi, new_eqs)
              in
              let+ phi = incorporate_new_eqs new_eqs phi in
              (phi, new_eqs) )
        in
        refine v1_opt i1_better_opt (phi, new_eqs) >>= refine v2_opt i2_better_opt


  let binop v bop op_lhs op_rhs (phi : Formula.t) =
    let lhs = interval_of_operand phi op_lhs in
    let rhs = interval_of_operand phi op_rhs in
    let itv =
      match (bop : Binop.t) with
      | Mod ->
          (* a remainder is bounded by its divisor alone, so this is worth computing even when
             nothing at all is known about the dividend *)
          Option.bind rhs ~f:(fun rhs ->
              CItv.binop Mod (Option.value lhs ~default:CItv.unknown) rhs )
      | _ ->
          Option.both lhs rhs |> Option.bind ~f:(fun (lhs, rhs) -> CItv.binop bop lhs rhs)
    in
    match itv with
    | None ->
        Sat phi
    | Some binop_itv ->
        Formula.add_interval_ v binop_itv phi.intervals >>| update_phi phi


  let unop v op x (phi : Formula.t) =
    match
      let open Option.Monad_infix in
      interval_of_operand phi x >>= CItv.unop op
    with
    | None ->
        Sat phi
    | Some unop_itv ->
        Formula.add_interval_ v unop_itv phi.intervals >>| update_phi phi


  let and_callee_interval v citv_callee (phi, new_eqs) =
    let citv_caller_opt = Var.Map.find_opt v phi.Formula.intervals in
    match CItv.abduce_binop_is_true ~negated:false Eq citv_caller_opt (Some citv_callee) with
    | Unsatisfiable ->
        let reason () =
          F.asprintf "%a=%a=%a UNSAT according to concrete intervals" Var.pp v (Pp.option CItv.pp)
            citv_caller_opt CItv.pp citv_callee
        in
        Unsat {reason; source= __POS__}
    | Satisfiable (Some abduce_caller, _abduce_callee) ->
        let+ phi = Formula.add_interval v abduce_caller phi in
        (phi, new_eqs)
    | Satisfiable (None, _) ->
        Sat (phi, new_eqs)
end

type t =
  { conditions: int Atom.Map.t
        (** collection of conditions that have been assumed (via [PRUNE] CFG nodes) along the path.
            Each condition is normalized w.r.t. [phi] as it was *before* the prune (see
            [prune_atom]), or kept as written under [--pulse-eternal]. Conditions are *not*
            normalized w.r.t. the [phi] that results from the prune: that [phi] already contains
            them so normalization w.r.t. it would make them trivially true most of the time.

            Each condition is associated with the *call depth* at which the condition was added: 0
            if the condition is from the current function, 1 if it's in a direct callee, N if the
            condition appears after a call chain of length N. *)
  ; phi: Formula.t
        (** the arithmetic constraints of the current symbolic state; true in both the pre and post
            since abstract values [Var.t] have immutable semantics *)
  ; phi_no_prunes: Formula.t }
[@@deriving compare, equal, yojson_of]

let pp_conditions pp_var fmt conditions =
  (Atom.Map.pp (fun fmt (atom, depth) ->
       if Config.debug_level_analysis < 3 then
         F.fprintf fmt "{%a}" (Atom.pp_with_pp_var pp_var) atom
       else F.fprintf fmt "{%a@%d}" (Atom.pp_with_pp_var pp_var) atom depth ) )
    fmt conditions


let add_condition (atom, depth) conditions =
  Atom.Map.update atom
    (fun depth0_opt -> Some (min (Option.value depth0_opt ~default:Int.max_value) depth))
    conditions


let add_conditions (atoms, depth) conditions =
  List.fold atoms ~init:conditions ~f:(fun conditions atom ->
      add_condition (atom, depth) conditions )


let ttrue = {conditions= Atom.Map.empty; phi= Formula.ttrue; phi_no_prunes= Formula.ttrue}

let pp_with_pp_var pp_var fmt {conditions; phi; phi_no_prunes} =
  let pp_conditions fmt conditions =
    if Atom.Map.is_empty conditions then F.pp_print_string fmt "(empty)"
    else pp_conditions pp_var fmt conditions
  in
  let pp_phi_no_prunes fmt phi_no_prunes =
    if not (Formula.equal phi_no_prunes Formula.ttrue) then
      F.fprintf fmt "@;phi_no_prunes: %a" (Formula.pp_with_pp_var pp_var) phi_no_prunes
  in
  F.fprintf fmt "@[<hv>conditions: %a@;phi: %a%a@]" pp_conditions conditions
    (Formula.pp_with_pp_var pp_var) phi pp_phi_no_prunes phi_no_prunes


let pp = pp_with_pp_var Var.pp

let and_atom atom phi =
  let open SatUnsat.Import in
  let* phi, new_eqs = Formula.Normalizer.and_atom atom (phi, RevList.empty) in
  let+ phi = Intervals.incorporate_new_eqs new_eqs phi in
  (phi, new_eqs)


let mk_atom_of_binop (binop : Binop.t) =
  match binop with
  | Eq ->
      Atom.equal
  | Ne ->
      Atom.not_equal
  | Le ->
      Atom.less_equal
  | Lt ->
      Atom.less_than
  | _ ->
      L.die InternalError "wrong argument to [mk_atom_of_binop]: %a" Binop.pp binop


let map_phi formula f =
  let phi = f formula.phi in
  let phi_no_prunes =
    if Config.pulse_eternal then f formula.phi_no_prunes else formula.phi_no_prunes
  in
  {formula with phi; phi_no_prunes}


let mapfst_phi formula f =
  let phi, x = f formula.phi in
  let phi_no_prunes =
    if Config.pulse_eternal then f formula.phi_no_prunes |> fst else formula.phi_no_prunes
  in
  ({formula with phi; phi_no_prunes}, x)


let mapsatfst_phi formula f =
  let* phi, x = f formula.phi in
  let+ phi_no_prunes =
    if Config.pulse_eternal then f formula.phi_no_prunes >>| fst else Sat formula.phi_no_prunes
  in
  ({formula with phi; phi_no_prunes}, x)


let and_mk_atom binop op1 op2 formula =
  mapsatfst_phi formula
  @@ fun phi ->
  let* phi, new_eqs = Intervals.and_binop ~negated:false binop op1 op2 (phi, RevList.empty) in
  let atom = (mk_atom_of_binop binop) (Term.of_operand op1) (Term.of_operand op2) in
  let+ phi, new_eqs' = and_atom atom phi in
  (phi, RevList.append new_eqs new_eqs')


let and_equal = and_mk_atom Eq

let and_equal_vars v1 v2 formula =
  and_equal (AbstractValueOperand v1) (AbstractValueOperand v2) formula


let and_not_equal = and_mk_atom Ne

let and_is_int v ikind formula =
  let atom = Atom.equal (IsInt (Var v, ikind)) Term.one in
  mapsatfst_phi formula @@ and_atom atom


let and_less_equal = and_mk_atom Le

let and_less_than = and_mk_atom Lt

let and_equal_unop v (op : Unop.t) x formula =
  mapsatfst_phi formula
  @@ fun phi ->
  let* phi = Intervals.unop v op x phi in
  and_atom (Equal (Var v, Term.of_unop op (Term.of_operand x))) phi


let and_equal_binop v (bop : Binop.t) x y formula =
  mapsatfst_phi formula
  @@ fun phi ->
  let* phi = Intervals.binop v bop x y phi in
  and_atom (Equal (Var v, Term.of_binop bop (Term.of_operand x) (Term.of_operand y))) phi


let and_equal_string_concat v x y formula =
  mapsatfst_phi formula
  @@ and_atom (Equal (Var v, StringConcat (Term.of_operand x, Term.of_operand y)))


let prune_atom ~depth atom (formula, new_eqs) =
  (* Use [phi] to normalize [atom] here to take previous [prune]s into account. *)
  Debug.p "prune atom %a in %a@\n" (Atom.pp_with_pp_var Var.pp) atom pp formula ;
  let* normalized_atoms = Formula.Normalizer.normalize_atom formula.phi atom in
  let* phi, new_eqs =
    Formula.Normalizer.and_normalized_atoms (formula.phi, new_eqs) normalized_atoms
  in
  let conditions =
    (* avoid adding trivially-true conditions *)
    if List.is_empty normalized_atoms then formula.conditions
    else if Config.pulse_eternal then
      (* as written, so that the implication checks of [PulseEternal] can match its variables with
         the values in memory instead of the internal variables of [phi] *)
      add_condition (atom, depth) formula.conditions
    else
      (* normalized: summary creation only renames variables in conditions, so an atom on values
         defined in [phi] can lose its meaning there, e.g. [x = y] where [y] was [x + n] becomes
         [x = x] once the prune has put [x] and [y] in the same class, while [n = 0] survives;
         issues that depend on such a condition would become manifest in callers *)
      add_conditions (normalized_atoms, depth) formula.conditions
  in
  let+ phi = Intervals.incorporate_new_eqs new_eqs phi in
  ({formula with conditions; phi}, new_eqs)


let prune_atoms ~depth atoms formula_new_eqs =
  (* dont add atom on that path as it would be doubly added by prune_binop/and_binop then *)
  SatUnsat.list_fold atoms ~init:formula_new_eqs ~f:(fun formula_new_eqs atom ->
      prune_atom ~depth atom formula_new_eqs )


let prune_binop ?(depth = 0) ~negated (bop : Binop.t) x y formula =
  let tx = Term.of_operand x in
  let ty = Term.of_operand y in
  let t = Term.of_binop bop tx ty in
  let atoms =
    Option.value_exn
      (Atom.atoms_of_term ~is_neq_zero:(Formula.is_neq_zero formula.phi) ~force_to_atom:true
         ~negated t )
  in
  (* NOTE: [Intervals.and_binop] may tip off the rest of the formula about the new equality so it's
     important to do [prune_atoms] *first* otherwise it might become trivial. For instance adding [x
     = 4] would prune [4 = 4] and so not add anything to [formula.conditions] instead of adding [x =
     4]. *)
  let* formula, new_eqs = prune_atoms ~depth atoms (formula, RevList.empty) in
  let+ phi, new_eqs = Intervals.and_binop ~negated bop x y (formula.phi, new_eqs) in
  ({formula with phi}, new_eqs)


let is_known_zero_phi (phi : Formula.t) v =
  Var.Map.find_opt v phi.intervals |> Option.exists ~f:CItv.is_equal_to_zero
  || Var.Map.find_opt (VarUF.find phi.var_eqs v :> Var.t) phi.linear_eqs
     |> Option.exists ~f:LinArith.is_zero


let is_known_zero formula v = is_known_zero_phi formula.phi v

module DynamicTypes = struct
  let get_dynamic_type v (phi : Formula.t) =
    (* TODO: canonicalize more uniformly - sticking this here is almost certainly not enough since we look things up in lots of places *)
    let v_canon = (Formula.get_repr phi v :> Var.t) in
    match Var.Map.find_opt v_canon phi.type_constraints with
    | Some (InstanceOf.Known dtd) ->
        Some dtd
    | _ ->
        None


  let evaluate_instanceof (phi : Formula.t) v typ nullable =
    if is_known_zero_phi phi v then Some (Term.of_bool nullable)
    else
      let known_non_zero = Formula.is_neq_zero phi (Var v) in
      Debug.p "known non zero of %a is %b@\n" Var.pp v known_non_zero ;
      match Var.Map.find_opt v phi.type_constraints with
      | None ->
          None
      | Some (InstanceOf.Known {typ= t}) ->
          if InstanceOf.is_subtype t typ then Some Term.one
          else if (not nullable) || known_non_zero then Some Term.zero
          else None
      | Some (InstanceOf.Unknown {below; notbelow}) ->
          if
            List.exists below ~f:(fun t' -> InstanceOf.is_subtype t' typ)
            && (nullable || known_non_zero)
          then Some Term.one
          else if
            List.exists notbelow ~f:(fun t' -> InstanceOf.is_subtype typ t')
            && ((not nullable) || known_non_zero)
          then Some Term.zero
          else if
            InstanceOf.is_concrete_or_abstract typ
            && List.exists below ~f:(fun t' ->
                InstanceOf.is_concrete_or_abstract t'
                && (not (InstanceOf.is_subtype typ t'))
                && not (InstanceOf.is_subtype t' typ) )
          then (* inconsistent *) if (not nullable) || known_non_zero then Some Term.zero else None
          else None


  (* TODO: fix messy separation between (new) InstanceOf and (old) DynamicTypes - not sure where to put the next definition *)
  let and_callee_type_constraints v type_constraints_foreign (phi, new_eqs) =
    match type_constraints_foreign with
    | InstanceOf.Known {typ= t; source_file} ->
        Formula.Normalizer.and_dynamic_type v t ?source_file (phi, new_eqs)
    | InstanceOf.Unknown {below; notbelow} ->
        let* phi, new_eqs =
          PulseSatUnsat.list_fold below ~init:(phi, new_eqs) ~f:(fun (phi, new_eqs) upper_bound ->
              Formula.Normalizer.and_below v upper_bound (phi, new_eqs) )
        in
        PulseSatUnsat.list_fold notbelow ~init:(phi, new_eqs) ~f:(fun (phi, new_eqs) not_upper ->
            Formula.Normalizer.and_notbelow v not_upper (phi, new_eqs) )
end

type dynamic_type_data = InstanceOf.dynamic_type_data =
  {typ: Typ.t; source_file: SourceFile.t option}

let get_dynamic_type v {phi} = DynamicTypes.get_dynamic_type v phi

let add_dynamic_type_unsafe v t ?source_file _location {conditions; phi; phi_no_prunes} =
  let v = (Formula.get_repr phi v :> Var.t) in
  let tenv = PulseContext.tenv_exn () in
  let t = Tenv.expand_hack_alias_in_typ tenv t in
  let phi, should_zero = Formula.add_dynamic_type v t ?source_file phi in
  let phi_no_prunes =
    if Config.pulse_eternal then Formula.add_dynamic_type v t ?source_file phi_no_prunes |> fst
    else phi_no_prunes
  in
  ( if should_zero then
      (* This situation corresponds (roughly) to the ones in which we'd previously have
         returned Unsat (which was not supposed to happen in calls to the unsafe version)
         For now we keep the logging and default behaviour
         TODO: revisit this *)
      let prev_fact = Var.Map.find_opt v phi.type_constraints in
      L.d_printfln "failed to add dynamic type %a to value %a. Previous constraints were %a@\n"
        (Typ.pp_full Pp.text) t Var.pp v
        (Pp.option InstanceOf.pp_instance_fact)
        prev_fact ) ;
  {conditions; phi; phi_no_prunes}


let copy_type_constraints v_src v_target formula =
  map_phi formula @@ Formula.copy_type_constraints v_src v_target


let and_equal_instanceof v1 v2 t ~nullable formula =
  mapsatfst_phi formula
  @@ fun phi ->
  let v2 = (Formula.get_repr formula.phi v2 :> Var.t) in
  let tenv = PulseContext.tenv_exn () in
  let t = Tenv.expand_hack_alias_in_typ tenv t in
  let* phi, new_eqs' =
    and_atom (Atom.equal (Var v1) (IsInstanceOf {var= v2; typ= t; nullable})) phi
  in
  let+ phi, new_eqs' =
    match DynamicTypes.evaluate_instanceof phi v2 t nullable with
    | None ->
        Sat (phi, new_eqs')
    | Some value_term ->
        (* It might look odd to keep the instanceof around, but removing it messes up the latency calculations
             because there's then no dependency on v2 *)
        Formula.Normalizer.and_atom (Atom.equal (Var v1) value_term) (phi, new_eqs')
  in
  Debug.p "phi is %a" (Formula.pp_with_pp_var Var.pp) phi ;
  (phi, new_eqs')


let and_dynamic_type v t ?source_file formula =
  let v = (Formula.get_repr formula.phi v :> Var.t) in
  let tenv = PulseContext.tenv_exn () in
  let t = Tenv.expand_hack_alias_in_typ tenv t in
  let+ phi, new_eqns =
    Formula.Normalizer.and_dynamic_type v t ?source_file (formula.phi, RevList.empty)
  in
  (* TODO: add to phi_no_prunes *)
  ({formula with phi}, new_eqns)


let f_subst_of f_var acc v =
  let acc', v' = f_var acc v in
  (acc', Term.VarSubst v')


(* the equalities of a foreign formula, with each of its variables translated by [f_var] *)

let and_var_eqs_foreign ~sat_value_exn ~f_var var_eqs_foreign acc_phi_new_eqs =
  VarUF.fold_congruences var_eqs_foreign ~init:acc_phi_new_eqs
    ~f:(fun (acc_f, phi_new_eqs) (repr_foreign, vs_foreign) ->
      let acc_f, repr = f_var acc_f (repr_foreign :> Var.t) in
      IContainer.fold_of_pervasives_set_fold Var.Set.fold vs_foreign ~init:(acc_f, phi_new_eqs)
        ~f:(fun (acc_f, phi_new_eqs) v_foreign ->
          let acc_f, v = f_var acc_f v_foreign in
          let phi_new_eqs = Formula.Normalizer.and_var_var repr v phi_new_eqs |> sat_value_exn in
          (acc_f, phi_new_eqs) ) )


let and_linear_eqs_foreign ~sat_value_exn ~f_var linear_eqs_foreign acc_phi_new_eqs =
  IContainer.fold_of_pervasives_map_fold Var.Map.fold linear_eqs_foreign ~init:acc_phi_new_eqs
    ~f:(fun (acc_f, phi_new_eqs) (v_foreign, l_foreign) ->
      let acc_f, v = f_var acc_f v_foreign in
      let acc_f, l = LinArith.fold_subst_variables l_foreign ~init:acc_f ~f:(f_subst_of f_var) in
      let phi_new_eqs = Formula.Normalizer.and_var_linarith v l phi_new_eqs |> sat_value_exn in
      (acc_f, phi_new_eqs) )


(** [pre_symbol g] stands for the function [g] evaluated in the state at the start of the procedure:
    see [forget_function_applications_with_actual] *)
let pre_symbol g = Term.FunctionApplication {f= String "pre"; actuals= [g]}

let get_pre_symbol (g : Term.t) =
  match g with FunctionApplication {f= String "pre"; actuals= [g]} -> Some g | _ -> None


let is_pre_application (t : Term.t) =
  match t with FunctionApplication {f} -> Option.is_some (get_pre_symbol f) | _ -> false


(** [v = g@kept(x1, ..., xN)] tags a result [v = g(x1, ..., xN)] that the procedure kept across an
    unknown call that wrote the storage of its arguments: callers take that call for a write, so the
    result is not current for them. See [forget_function_applications_with_actual]. *)
let kept_symbol g = Term.FunctionApplication {f= String "kept"; actuals= [g]}

let get_kept_symbol (g : Term.t) =
  match g with FunctionApplication {f= String "kept"; actuals= [g]} -> Some g | _ -> None


let is_kept_application (t : Term.t) =
  match t with FunctionApplication {f} -> Option.is_some (get_kept_symbol f) | _ -> false


let end_of_collection_procname = Procname.from_string_c_fun "__infer_end_of_collection"

let hack_static_class_procname =
  Procname.make_hack ~class_name:None ~function_name:"hack_get_static_class" ~arity:(Some 1)


(** A model that applies a function symbol to a value to denote something that depends on the
    identity of the value, not on the contents of its storage, defines the symbol here and adds it
    to [is_identity_symbol]. Every other function application is the result of a skipped call:
    [forget_function_applications_with_actual] forgets it once its arguments' storage is written. *)
let is_identity_symbol (f : Term.t) =
  match f with
  | Procname p ->
      Procname.equal p end_of_collection_procname || Procname.equal p hack_static_class_procname
  | _ ->
      false


let is_skipped_call_symbol f =
  not
    (is_identity_symbol f || Option.is_some (get_pre_symbol f) || Option.is_some (get_kept_symbol f))


(** the results of skipped calls, current or entry-state: the callee's are imported apart, see
    [and_callee_function_applications] *)
let is_skipped_call_result (t : Term.t) =
  match t with FunctionApplication {f} -> not (is_identity_symbol f) | _ -> false


let mentions_any vars atom =
  (not (Var.Set.is_empty vars))
  && Atom.fold_variables atom ~init:false ~f:(fun found v -> found || Var.Set.mem v vars)


(** a fact [v = t] of the callee to import with the results of skipped calls [vars]: [t] is not an
    application but sorts after them, as [x+1], and mentions one of [vars], or [v] is one; in that
    order the result's application comes first, as when the callee's facts are imported together
    (see [and_term_eqs_foreign]), so that a value given by such a term is not expanded into the
    application's arguments *)
let is_term_eq_on vars (t : Term.t) v =
  (not (Var.Set.is_empty vars))
  &&
  match t with
  | Const _ | String _ | Var _ | Procname _ | FunctionApplication _ ->
      false
  | _ ->
      Var.Set.mem v vars
      || Term.fold_variables t ~init:false ~f:(fun found x -> found || Var.Set.mem x vars)


(** the variables of [actuals], and those of the terms an actual was replaced with *)
let fold_actuals_variables phi actuals ~init ~f =
  List.fold actuals ~init ~f:(fun acc (actual : Term.t) ->
      let acc =
        match actual with
        | Var _ | Const _ ->
            acc
        | _ ->
            (* the actual was a variable that got replaced by an equal term, eg [x] by [y-1] after
               learning [y=x+1] *)
            Formula.get_term_eq phi actual |> Option.fold ~init:acc ~f
      in
      Term.fold_variables actual ~init:acc ~f )


type phase = [`Entry | `Current | `Dropped]

(** the term of the caller for a callee's result [v = t]: [g(x1, ..., xN)] for [g@pre(x1, ..., xN)],
    as the state at the start of the callee is the current state of the caller *)
let entry_form (t : Term.t) =
  match t with
  | FunctionApplication {f; actuals} -> (
    match get_pre_symbol f with Some g -> Term.FunctionApplication {f= g; actuals} | None -> t )
  | _ ->
      t


(** the results [v = t] of the skipped calls of a callee's [phi] with their phase for the caller:
    [`Entry] for those of its state at the start, [g@pre(x1, ..., xN)], [`Dropped] for those it kept
    across an unknown call that wrote their storage, tagged [v = g@kept(x1, ..., xN)], and the
    others as [classify_actuals] says of the variables of their arguments *)
let skipped_call_results_with_phases ~classify_actuals phi : (Term.t * Var.t * phase) list =
  Formula.term_eqs_fold_function_applications
    (fun (t : Term.t) v results ->
      match t with
      | FunctionApplication {f; actuals}
        when not (is_identity_symbol f || Option.is_some (get_kept_symbol f)) ->
          let phase =
            if Option.is_some (get_pre_symbol f) then `Entry
            else if
              Formula.get_term_eq phi (FunctionApplication {f= kept_symbol f; actuals})
              |> Option.exists ~f:(Var.equal v)
            then `Dropped
            else
              ( classify_actuals
                  (fold_actuals_variables phi actuals ~init:[] ~f:(fun vars x -> x :: vars))
                :> phase )
          in
          (t, v, phase) :: results
      | _ ->
          results )
    phi []


(* only used to import the formulas of callees *)
let and_term_eqs_foreign ?(map = Fn.id) ~skip ~sat_value_exn ~f_var phi_foreign acc_phi_new_eqs =
  IContainer.fold_of_pervasives_map_fold Formula.term_eqs_fold phi_foreign ~init:acc_phi_new_eqs
    ~f:(fun ((acc_f, phi_new_eqs) as acc) (t_foreign, v_foreign) ->
      if skip t_foreign v_foreign then acc
      else
        let acc_f, t =
          Term.fold_subst_variables (map t_foreign) ~init:acc_f ~f_subst:(f_subst_of f_var)
        in
        let acc_f, v = f_var acc_f v_foreign in
        let phi_new_eqs = Formula.Normalizer.and_var_term v t phi_new_eqs |> sat_value_exn in
        (acc_f, phi_new_eqs) )


(** Decides whether a range fact [is_int(t)] of the callee [phi_callee] that contradicts a call may
    be dropped, i.e. is about a value of the caller that Pulse holds unconverted because it
    evaluates conversions as the identity, and the path kept. That holds when
    - [t] is a callee value that [subst] maps to a caller value satisfying [is_converted], i.e.
      stored or passed through such a conversion, as [byte] in [f((unsigned char)c, c)] or after
      [unsigned char byte = c; f(byte, c)], whatever the callee tests; or
    - [t] is false in [caller_phi] given only the equalities of [phi_callee], read with [subst] for
      the values that the caller provided and fresh unrestricted variables for the others, which
      drops the inequalities of the callee (encoded with restricted variables): the callee computed
      a value from the caller's and converted it, as [(int64_t)(s * 1e9)]. It does not hold when
      only the callee's own tests need the value outside the range that the callee assumed, as
      [if (size + n + 1 <= cap)] needs [n = -1] when [size == cap == 0] because Pulse does not wrap:
      that path of the callee is infeasible. The projection of the second case is built at most once
      per call, when a fact needs it. Of the results of the callee's skipped calls, it takes those
      that hold in the caller's state, in the caller's terms (see [entry_form]), and leaves out the
      results [later] that the callee obtained after it changed their storage or kept across such a
      change, and the tags of the latter: equating these with the caller's own results would be
      wrong. *)
let caller_range_check ~caller:(caller_phi, subst, is_converted_caller) ~later phi_callee =
  let caller_value v = Var.Map.find_opt v subst |> Option.map ~f:fst in
  let fresh = ref Var.Map.empty in
  let f_var () v_foreign =
    match caller_value v_foreign with
    | Some v ->
        ((), v)
    | None -> (
      match Var.Map.find_opt v_foreign !fresh with
      | Some v ->
          ((), v)
      | None ->
          let v = Var.mk_fresh () in
          fresh := Var.Map.add v_foreign v !fresh ;
          ((), v) )
  in
  let projection =
    lazy
      (let exception Contradiction in
       let sat_value_exn = function Sat x -> x | Unsat _ -> raise_notrace Contradiction in
       match
         ((), (caller_phi, RevList.empty))
         |> and_var_eqs_foreign ~sat_value_exn ~f_var phi_callee.Formula.var_eqs
         |> and_linear_eqs_foreign ~sat_value_exn ~f_var phi_callee.Formula.linear_eqs
         |> and_term_eqs_foreign ~map:entry_form
              ~skip:(fun t _ -> Term.Set.mem t later || is_kept_application t)
              ~sat_value_exn ~f_var phi_callee
       with
       | exception Contradiction ->
           None
       | (), phi_new_eqs ->
           Some phi_new_eqs )
  in
  let is_converted ~phi_foreign (t : Term.t) =
    let subject = match t with Var v -> Some v | _ -> Formula.get_term_eq phi_foreign t in
    Option.exists subject ~f:(fun v ->
        Var.Map.exists
          (fun c (c_caller, _) ->
            Var.equal (Formula.get_repr phi_foreign c :> Var.t) v && is_converted_caller c_caller )
          subst )
  in
  fun ~phi_foreign atom_foreign ->
    match (atom_foreign : Atom.t) with
    | Equal (IsInt (t, _), _) when is_converted ~phi_foreign t ->
        true
    | _ -> (
      match Lazy.force projection with
      | None ->
          (* cannot tell, keep the path *)
          true
      | Some phi_new_eqs -> (
          let (), atom =
            Atom.fold_subst_variables atom_foreign ~init:() ~f_subst:(f_subst_of f_var)
          in
          match Formula.Normalizer.and_atom atom phi_new_eqs with Unsat _ -> true | Sat _ -> false )
      )


(** translate each variable in [formula_foreign] according to [f] then incorporate each fact into
    [formula0], but the equalities [v = t] where [skip t], and with [skip_their_facts] the atoms and
    the equalities [is_term_eq_on] on such values [v]. A fact [is_int(t)] of [formula_foreign] that
    contradicts the result is dropped when [keep_out_of_range] holds of it (see
    [caller_range_check]), and makes the result [Unsat] otherwise. Without [keep_out_of_range],
    every such fact is dropped. *)
let and_fold_subst_variables_phi ?keep_out_of_range ?(skip_their_facts = false) ~skip
    (phi0, new_eqs) ~up_to_f:phi_foreign ~init ~f:f_var =
  let f_subst = f_subst_of f_var in
  let skipped_values =
    (* [skip] holds of function applications only *)
    if skip_their_facts then
      Formula.term_eqs_fold_function_applications
        (fun t v vars -> if skip t then Var.Set.add v vars else vars)
        phi_foreign Var.Set.empty
    else Var.Set.empty
  in
  let skip t v = skip t || is_term_eq_on skipped_values t v in
  (* propagate [Unsat] faster using this exception *)
  let exception Contradiction of unsat_info in
  let sat_value_exn (norm : 'a SatUnsat.t) =
    match norm with Unsat unsat_info -> raise_notrace (Contradiction unsat_info) | Sat x -> x
  in
  let and_var_eqs = and_var_eqs_foreign ~sat_value_exn ~f_var in
  let and_linear_eqs = and_linear_eqs_foreign ~sat_value_exn ~f_var in
  let and_term_eqs = and_term_eqs_foreign ~skip ~sat_value_exn ~f_var in
  let and_intervals intervals_foreign acc_phi_new_eqs =
    IContainer.fold_of_pervasives_map_fold Var.Map.fold intervals_foreign ~init:acc_phi_new_eqs
      ~f:(fun (acc_f, ((phi, _) as phi_new_eqs)) (v_foreign, interval_foreign) ->
        let acc_f, v = f_var acc_f v_foreign in
        let v = (Formula.get_repr phi v :> Var.t) in
        let phi_new_eqs =
          Intervals.and_callee_interval v interval_foreign phi_new_eqs |> sat_value_exn
        in
        (acc_f, phi_new_eqs) )
  in
  let and_type_constraints type_constraints_foreign acc_phi_new_eqs =
    IContainer.fold_of_pervasives_map_fold Var.Map.fold type_constraints_foreign
      ~init:acc_phi_new_eqs ~f:(fun (acc_f, phi_new_eqs) (v_foreign, type_constraints_foreign) ->
        let acc_f, v = f_var acc_f v_foreign in
        let phi_new_eqs =
          DynamicTypes.and_callee_type_constraints v type_constraints_foreign phi_new_eqs
          |> sat_value_exn
        in
        (acc_f, phi_new_eqs) )
  in
  let and_atoms atoms_foreign acc_phi_new_eqs =
    IContainer.fold_of_pervasives_set_fold Atom.Set.fold atoms_foreign ~init:acc_phi_new_eqs
      ~f:(fun ((acc_f, phi_new_eqs) as acc) atom_foreign ->
        if mentions_any skipped_values atom_foreign then acc
        else
          let acc_f, atom = Atom.fold_subst_variables atom_foreign ~init:acc_f ~f_subst in
          match (atom, Formula.Normalizer.and_atom atom phi_new_eqs) with
          | Atom.Equal (IsInt _, _), Unsat unsat_info
            when Option.for_all keep_out_of_range ~f:(fun keep -> keep ~phi_foreign atom_foreign) ->
              (* the range does not hold of the caller's value and the call happens *)
              SatUnsat.log_unsat unsat_info ;
              (acc_f, phi_new_eqs)
          | _, normalized ->
              (acc_f, sat_value_exn normalized) )
  in
  let and_ phi_foreign acc phi =
    try
      Sat
        ( and_var_eqs phi_foreign.Formula.var_eqs (acc, (phi, new_eqs))
        |> and_type_constraints phi_foreign.Formula.type_constraints
        |> and_linear_eqs phi_foreign.Formula.linear_eqs
        |> and_term_eqs phi_foreign
        |> and_intervals phi_foreign.Formula.intervals
        |> and_atoms phi_foreign.Formula.atoms )
    with Contradiction unsat_info -> Unsat unsat_info
  in
  let open SatUnsat.Import in
  let* acc, (phi, new_eqs) = and_ phi_foreign init phi0 in
  let+ phi = Intervals.incorporate_new_eqs new_eqs phi in
  (acc, phi, new_eqs)


(** translate each variable in [formula_foreign] according to [f] then incorporate each fact into
    [formula0], except the results of skipped calls and the facts on them; [keep_out_of_range] is
    from [caller_range_check] *)
let and_fold_subst_variables ~keep_out_of_range formula0 ~up_to_f:formula_foreign ~init ~f =
  let skip = is_skipped_call_result in
  let* acc, phi_no_prunes, new_eqs =
    and_fold_subst_variables_phi ~keep_out_of_range ~skip_their_facts:true ~skip
      (formula0.phi_no_prunes, RevList.empty)
      ~up_to_f:formula_foreign.phi_no_prunes ~init ~f
  in
  let+ acc, phi, new_eqs =
    and_fold_subst_variables_phi ~keep_out_of_range ~skip_their_facts:true ~skip
      (formula0.phi, new_eqs) ~up_to_f:formula_foreign.phi ~init:acc ~f
  in
  (acc, {formula0 with phi; phi_no_prunes}, new_eqs)


let and_conditions_fold_subst_variables phi0 ~up_to_f:phi_foreign ~init ~f:f_var =
  Debug.p "START and_conditions_fold_subst_variables" ;
  let f_subst acc v =
    let acc', v' = f_var acc v in
    (acc', Term.VarSubst v')
  in
  (* propagate [Unsat] faster using this exception *)
  let exception Contradiction of unsat_info in
  let sat_value_exn (norm : 'a SatUnsat.t) =
    match norm with Unsat unsat_info -> raise_notrace (Contradiction unsat_info) | Sat x -> x
  in
  let add_conditions conditions_foreign init =
    IContainer.fold_of_pervasives_map_fold Atom.Map.fold conditions_foreign ~init
      ~f:(fun (acc_f, phi_new_eqs) (atom_foreign, depth) ->
        let acc_f, atom = Atom.fold_subst_variables atom_foreign ~init:acc_f ~f_subst in
        let phi_new_eqs = prune_atom ~depth:(depth + 1) atom phi_new_eqs |> sat_value_exn in
        (acc_f, phi_new_eqs) )
  in
  try
    let acc, (phi, new_eqs) = add_conditions phi_foreign.conditions (init, (phi0, RevList.empty)) in
    Debug.p "END and_conditions_fold_subst_variables" ;
    Sat (acc, phi, new_eqs)
  with Contradiction unsat_info -> Unsat unsat_info


module QuantifierElimination : sig
  val eliminate_vars : precondition_vocabulary:Var.Set.t -> keep:Var.Set.t -> t -> t SatUnsat.t
  (** [eliminate_vars ~precondition_vocabulary ~keep formula] substitutes every variable [x] in
      [formula.phi] with [x'] whenever [x'] is a distinguished representative of the equivalence
      class of [x] in [formula.phi] such that [x' ∈ keep_pre ∪ keep_post]. It also similarly
      substitutes variables in [formula.conditions] that are not in [precondition_vocabulary]. *)
end = struct
  exception Contradiction of unsat_info

  let subst_var_linear_eqs subst linear_eqs =
    Var.Map.fold
      (fun x l new_map ->
        let x' = Term.subst_f subst x in
        let l' = LinArith.subst_variables ~f:(Term.targetted_subst_var subst) l in
        match LinArith.solve_eq (LinArith.of_var x') l' with
        | Unsat unsat_info ->
            L.d_printfln "Contradiction found: %a=%a became %a=%a with is Unsat" Var.pp x
              (LinArith.pp Var.pp) l Var.pp x' (LinArith.pp Var.pp) l' ;
            raise_notrace (Contradiction unsat_info)
        | Sat None ->
            new_map
        | Sat (Some (x'', l'')) ->
            Var.Map.add x'' l'' new_map )
      linear_eqs Var.Map.empty


  (* used for both intervals and type constraints *)
  let subst_key_var_only subst intervals =
    Var.Map.fold
      (fun x citv new_map ->
        let x' = Term.subst_f subst x in
        (* concrete intervals/types have no variables inside them *)
        Var.Map.add x' citv new_map )
      intervals Var.Map.empty


  let subst_var_atoms subst atoms =
    Atom.Set.map (fun atom -> Atom.subst_variables ~f:(Term.targetted_subst_var subst) atom) atoms


  let subst_var_atoms_for_conditions ~precondition_vocabulary subst atoms =
    Atom.Map.fold
      (fun atom depth atoms' ->
        let changed, atom' =
          Atom.fold_subst_variables atom ~init:false ~f_subst:(fun changed v ->
              if Var.Set.mem v precondition_vocabulary then (changed, VarSubst v)
              else
                (* [v] is not mentioned in the precondition but maybe call sites can still affect its
                   truth value if it is related to other values from the precondition via other
                   atoms. Substitute [v] by its canonical representative otherwise the atom will
                   become truly dead as it will mention a variable that is not to be kept. *)
                let v' = Term.subst_f subst v in
                ((not (Var.equal v v')) || changed, VarSubst v') )
        in
        if changed then
          match Atom.eval ~is_neq_zero:(fun _ -> false) atom' with
          | Unsat unsat_info ->
              raise_notrace (Contradiction unsat_info)
          | Sat atoms'' ->
              add_conditions (atoms'', depth) atoms'
        else add_condition (atom', depth) atoms' )
      atoms Atom.Map.empty


  let subst_var_phi subst
      ( {Formula.var_eqs; type_constraints; linear_eqs; tableau; term_eqs= _; intervals; atoms} as
        phi ) =
    Formula.unsafe_mk ~var_eqs:(VarUF.apply_subst subst var_eqs)
      ~const_eqs:(* trust that rebuilding [term_eqs] will re-generate this map *) Var.Map.empty
      ~type_constraints:(subst_key_var_only subst type_constraints)
      ~linear_eqs:(subst_var_linear_eqs subst linear_eqs)
      ~term_eqs:(Formula.subst_term_eqs subst phi)
      ~tableau:(subst_var_linear_eqs subst tableau)
      ~intervals:(subst_key_var_only subst intervals)
      ~atoms:(subst_var_atoms subst atoms)
        (* this is only ever called during summary creation, it's safe to ditch the occurrence maps
           at this point since they will be reconstructed by callers *)
      ~linear_eqs_occurrences:Var.Map.empty ~tableau_occurrences:Var.Map.empty
      ~term_eqs_occurrences:Var.Map.empty ~atoms_occurrences:Var.Map.empty


  let extend_with_restricted_reps_of keep (phi : Formula.t) =
    (* extending [keep] with a restricted variable [a] when there is [x∈keep] such that [x=a] so
       that we remember that [x≥0] is not interesting if we know the more precise fact that [x=c]
       for some constant [c≥0]. Furthermore, we don't need to check that [c≥0] when we find that
       [x=a=c] because [c<0] would be a contradiction already detected by the tableau at an earlier
       step. *)
    let is_constant repr =
      Var.Map.find_opt repr phi.linear_eqs
      |> Option.exists ~f:(fun linear -> LinArith.get_as_const linear |> Option.is_some)
    in
    VarUF.fold_congruences phi.var_eqs ~init:keep ~f:(fun acc (repr, vs) ->
        let repr = (repr :> Var.t) in
        if
          Var.is_restricted repr
          && (not (is_constant repr))
          && Var.Set.exists (fun v -> Var.is_unrestricted v && Var.Set.mem v keep) vs
        then Var.Set.add repr acc
        else acc )


  let eliminate_vars ~precondition_vocabulary ~keep formula =
    try
      (* do variable elimination separately for each sub-formulas ([phi] and [phi_no_prunes]) and
         apply [phi]'s substitution to [conditions] *)
      let formula, subst =
        mapfst_phi formula
        @@ fun phi ->
        (* Beware of not losing information: if [x=u] with [u] is restricted then [x≥0], so extend
           [keep] accordingly. *)
        let keep = extend_with_restricted_reps_of keep phi in
        let subst = VarUF.reorient phi.var_eqs ~should_keep:(fun x -> Var.Set.mem x keep) in
        (subst_var_phi subst phi, subst)
      in
      Sat
        { formula with
          conditions=
            subst_var_atoms_for_conditions ~precondition_vocabulary subst formula.conditions }
    with Contradiction unsat_info -> Unsat unsat_info
end

module DeadVariables = struct
  (** The variables equal to ground terms such as [f()], [g(f(), 0)] or [f() - 1], seen through the
      term and linear equalities of [phi]. Like constants, callers can relate them to other
      occurrences of the same terms, e.g. when applying the same summary twice. *)
  let ground_vars phi =
    let add_term_var t v ground =
      if Var.Set.mem v ground || Term.has_var_notin ground t then ground else Var.Set.add v ground
    in
    let add_linear_var v l ground =
      let not_ground =
        Seq.fold_left
          (fun not_ground x -> if Var.Set.mem x ground then not_ground else x :: not_ground)
          []
          (Seq.cons v (LinArith.get_variables l))
      in
      match not_ground with [x] -> Var.Set.add x ground | _ -> ground
    in
    let rec fixpoint ground =
      let ground' =
        Formula.term_eqs_fold add_term_var phi ground
        |> Var.Map.fold add_linear_var phi.Formula.linear_eqs
      in
      if phys_equal ground' ground then ground else fixpoint ground'
    in
    fixpoint Var.Set.empty


  (** Intermediate step of [simplify]: build a directed graph between variables:

      - when two variables are in an atom or a linear equation, there are bi-directional edges
        between them,
      - when a restricted variable is a representative of a unrestricted variable, there is an edge
        from the variable to representative,
      - for a term equality [t = v] where [t] is the application of an uninterpreted function and
        some variables of [t] are not in [ground_vars phi], there are edges from each of these to
        [v] and to the ground variables of [t], and no other edges: if they are not live otherwise
        then callers cannot refer to them, nor use the equality. *)
  let build_var_graph phi =
    (* a map where a vertex maps to the set of destination vertices *)
    (* unused but can be useful for debugging *)
    let _pp_graph fmt graph =
      Stdlib.Hashtbl.iter (fun v vs -> F.fprintf fmt "%a->{%a}" Var.pp v Var.Set.pp vs) graph
    in
    (* 16 because why not *)
    let graph = Stdlib.Hashtbl.create 16 in
    (* add [src->vs] to [graph] (but not the symmetric edges) *)
    let add_set src vs =
      let dest =
        match Stdlib.Hashtbl.find_opt graph src with
        | None ->
            vs
        | Some dest0 ->
            Var.Set.union vs dest0
      in
      Stdlib.Hashtbl.replace graph src dest
    in
    (* add edges between all pairs of [vs] *)
    let add_all vs = Var.Set.iter (fun v -> add_set v vs) vs in
    (* add an edge *)
    let add src v = add_set src (Var.Set.singleton v) in
    Container.iter ~fold:VarUF.fold_congruences phi.Formula.var_eqs
      ~f:(fun ((repr : VarUF.repr), vs) ->
        let repr = (repr :> Var.t) in
        Var.Set.iter
          (fun v ->
            (* HACK: no need to check the converse ([v] restricted and [repr] unrestricted) since
               restricted variables always come before unrestricted ones in the [Var] order and
               [repr] comes before [v] by construction *)
            if Var.is_unrestricted v && Var.is_restricted repr then add v repr )
          vs ) ;
    Var.Map.iter
      (fun v l ->
        LinArith.get_variables l
        |> Seq.fold_left (fun vs v -> Var.Set.add v vs) (Var.Set.singleton v)
        |> add_all )
      phi.Formula.linear_eqs ;
    (* helper function: compute [vs U vars(t)] *)
    let union_vars_of_term t vs =
      Term.fold_variables t ~init:vs ~f:(fun vs v -> Var.Set.add v vs)
    in
    (* add edges between all pairs of variables appearing in [t1] or [t2] (yes this is quadratic in
       the number of variables of these terms) *)
    let add_from_terms t1 t2 =
      union_vars_of_term t1 Var.Set.empty |> union_vars_of_term t2 |> add_all
    in
    let ground_vars = ground_vars phi in
    Formula.term_eqs_iter
      (fun t v ->
        match (t : Term.t) with
        | FunctionApplication _ when Term.has_var_notin ground_vars t ->
            let v_and_ground_vars =
              Term.fold_variables t ~init:(Var.Set.singleton v) ~f:(fun vs x ->
                  if Var.Set.mem x ground_vars then Var.Set.add x vs else vs )
            in
            Term.iter_variables t ~f:(fun x ->
                if not (Var.Set.mem x ground_vars) then add_set x v_and_ground_vars )
        | _ ->
            union_vars_of_term t (Var.Set.singleton v) |> add_all )
      phi ;
    Atom.Set.iter
      (fun atom ->
        let t1, t2 = Atom.get_terms atom in
        add_from_terms t1 t2 )
      phi.Formula.atoms ;
    graph


  (** Intermediate step of [simplify]: construct transitive closure of variables reachable from [vs]
      in [graph]. *)
  let get_reachable_from graph vs =
    (* HashSet represented as a [Hashtbl.t] mapping items to [()], start with the variables in [vs] *)
    let reachable = Stdlib.Hashtbl.create (Var.Set.cardinal vs) in
    Var.Set.iter (fun v -> Stdlib.Hashtbl.add reachable v ()) vs ;
    (* Do a Dijkstra-style graph transitive closure in [graph] starting from [vs]. At each step,
       [new_vs] contains the variables to explore next. Iterative to avoid blowing the stack. *)
    let new_vs = ref (Var.Set.elements vs) in
    while not (List.is_empty !new_vs) do
      (* pop [new_vs] *)
      let[@warning "-partial-match"] (v :: rest) = !new_vs in
      new_vs := rest ;
      Stdlib.Hashtbl.find_opt graph v
      |> Option.iter ~f:(fun vs' ->
          Var.Set.iter
            (fun v' ->
              if not (Stdlib.Hashtbl.mem reachable v') then (
                (* [v'] seen for the first time: we need to explore it *)
                Stdlib.Hashtbl.replace reachable v' () ;
                new_vs := v' :: !new_vs ) )
            vs' )
    done ;
    Stdlib.Hashtbl.to_seq_keys reachable |> Var.Set.of_seq


  (** Get rid of atoms when they contain only variables that do not appear in atoms mentioning
      variables in [keep], or variables appearing in atoms together with variables in these sets,
      and so on. In other words, the variables to keep are all the ones transitively reachable from
      variables in [keep] in the graph connecting two variables whenever they appear together in a
      same atom of the formula.

      HACK: since this only used for summary creation we take the opportunity to also get rid of
      redundant facts in the formula. *)
  let eliminate ~precondition_vocabulary ~keep formula =
    let var_graph = build_var_graph formula.phi in
    let var_graph' = build_var_graph formula.phi_no_prunes in
    (* INVARIANT: [vars_to_keep] contains a var in an atom of the formula (a linear eq or term eq
       or actual atom) iff it contains all vars in that atom, except for term eqs [t = v] where [t]
       is a function application: [v] and some vars of [t] can be in [vars_to_keep] without the
       others *)
    let vars_to_keep = get_reachable_from var_graph keep |> get_reachable_from var_graph' in
    L.d_printfln "Reachable vars: %a" Var.Set.pp_hov vars_to_keep ;
    let simplify_phi phi =
      let var_eqs = VarUF.filter ~f:(fun x -> Var.Set.mem x vars_to_keep) phi.Formula.var_eqs in
      let type_constraints =
        Var.Map.filter (fun x _ -> Var.Set.mem x vars_to_keep) phi.Formula.type_constraints
      in
      (* all linear equalities have a counterpart in [term_eqs] so it's safe to drop them here to
         save space in summaries *)
      let linear_eqs = Var.Map.empty in
      let tableau =
        Var.Map.filter
          (fun v _ ->
            (* by INVARIANT it's enough to check membership of only one variable, eg [v] which is
               readily available *)
            Var.Set.mem v vars_to_keep )
          phi.Formula.tableau
      in
      let term_eqs =
        Formula.term_eqs_filter
          (fun t v -> Var.Set.mem v vars_to_keep && not (Term.has_var_notin vars_to_keep t))
          phi
      in
      (* discard atoms which have variables *not* in [vars_to_keep], which in particular is enough
         to guarantee that *none* of their variables are in [vars_to_keep] thanks to transitive
         closure on the graph above *)
      let atoms =
        Atom.Set.filter
          (fun atom ->
            (* by INVARIANT it's enough to check membership of only one variable, pick whatever
               first one we come across in [Atom.fold_variables] *)
            let exception FirstVar of Var.t in
            match Atom.fold_variables atom ~init:() ~f:(fun () v -> raise (FirstVar v)) with
            | () ->
                (* only constants, should never get there but let's not crash in case something
                   else went wrong *)
                false
            | exception FirstVar v ->
                Var.Set.mem v vars_to_keep )
          phi.Formula.atoms
      in
      let intervals =
        Var.Map.filter
          (fun v interval ->
            (* some intervals will have been propagated to the rest of the formula and we don't
               need to keep them around *)
            CItv.requires_integer_reasoning interval && Var.Set.mem v vars_to_keep )
          phi.Formula.intervals
      in
      Formula.unsafe_mk ~var_eqs
        ~const_eqs:
          (* we simplify for summaries creation, this information is already present in
             [term_eqs] *)
          Var.Map.empty ~linear_eqs ~term_eqs ~tableau ~intervals ~type_constraints
        ~atoms
          (* we simplify for summaries creation, it's safe to ditch the occurrence maps at this
             point since they will be reconstructed by callers *)
        ~linear_eqs_occurrences:Var.Map.empty ~tableau_occurrences:Var.Map.empty
        ~term_eqs_occurrences:Var.Map.empty ~atoms_occurrences:Var.Map.empty
    in
    let phi = simplify_phi formula.phi in
    let phi_no_prunes = simplify_phi formula.phi_no_prunes in
    let conditions =
      (* discard atoms that callers have no way of influencing, i.e. more or less those that do not
         contain variables related to variables in the pre *)
      let closed_prunable_vars = get_reachable_from var_graph precondition_vocabulary in
      L.d_printfln "closed_prunable_vars: %a" Var.Set.pp_hov closed_prunable_vars ;
      Atom.Map.filter
        (fun atom _depth -> not (Atom.has_var_notin closed_prunable_vars atom))
        formula.conditions
    in
    ({conditions; phi; phi_no_prunes}, vars_to_keep)
end

let simplify ~precondition_vocabulary ~keep formula =
  let open SatUnsat.Import in
  L.d_printfln_escaped "@[Simplifying %a@ wrt %a (keep),@ with prunables=%a@]" pp formula
    Var.Set.pp_hov keep Var.Set.pp_hov precondition_vocabulary ;
  (* get rid of as many variables as possible *)
  let+ formula = QuantifierElimination.eliminate_vars ~precondition_vocabulary ~keep formula in
  (* TODO: doing [QuantifierElimination.eliminate_vars; DeadVariables.eliminate] a few times may
     eliminate even more variables *)
  let formula, live_vars = DeadVariables.eliminate ~precondition_vocabulary ~keep formula in
  (formula, live_vars, RevList.empty)


module Implication : sig
  (* declare a signature to make sure OCaml is aware the exceptions are internal and can be erased *)

  val implies_conditions_up_to :
       subst:Var.t Var.Map.t
    -> t
    -> implies:t
    -> (unit, [> `Contradiction of SatUnsat.unsat_info | `NotImplied of Formula.t * Atom.t]) result

  val compatible_conditions : t -> t -> (unit, [> `Contradiction of SatUnsat.unsat_info]) result
end = struct
  (* propagate non-implication and contradictions faster using these exceptions *)
  exception NotImplied of Formula.t * Atom.t

  exception Contradiction of unsat_info

  let sat_value_exn (norm : 'a SatUnsat.t) =
    match norm with Unsat unsat_info -> raise_notrace (Contradiction unsat_info) | Sat x -> x


  (** prove that each condition in [formula_foreign] is implied by [formula0] when conjoined with
      the "non pruned" facts of [formula_foreign] ([formula_foreign.phi_no_prunes]). Moreover,
      [formula_foreign] is interpreted after translation with [subst]. *)
  let implies_conditions_up_to ~subst:subst0 formula0 ~implies:formula_foreign =
    let subst_map = ref subst0 in
    let subst v =
      match Var.Map.find_opt v !subst_map with
      | Some v' ->
          v'
      | None ->
          let v' = Var.mk_fresh () in
          subst_map := Var.Map.add v v' !subst_map ;
          v'
    in
    let f_subst v =
      let v' = subst v in
      Term.VarSubst v'
    in
    let assert_atom phi atom =
      match Formula.Normalizer.and_atom (Atom.nnot atom) (phi, RevList.empty) with
      | Unsat unsat_info ->
          L.d_printfln_escaped "implies %a by %a" (Atom.pp_with_pp_var Var.pp) atom
            SatUnsat.pp_unsat_info unsat_info ;
          ()
      | Sat _ ->
          raise (NotImplied (phi, atom))
    in
    let implies_atoms phi atoms_foreign =
      Stdlib.Seq.iter
        (fun atom_foreign -> Atom.subst_variables atom_foreign ~f:f_subst |> assert_atom phi)
        atoms_foreign
    in
    try
      (* first add the "non-pruned" facts of [formula_foreign] *)
      let (), phi, _new_eqs =
        and_fold_subst_variables_phi
          ~skip:(fun t -> is_pre_application t || is_kept_application t)
          (formula0.phi, RevList.empty) ~up_to_f:formula_foreign.phi_no_prunes ~init:()
          ~f:(fun () v -> ((), subst v))
        |> sat_value_exn
      in
      (* try to imply each atom in the conditions *)
      L.d_printfln_escaped "implies_atoms on conditions" ;
      implies_atoms phi (formula_foreign.conditions |> Atom.Map.to_seq |> Seq.map fst) ;
      Ok ()
    with
    | NotImplied (phi, atom) ->
        Error (`NotImplied (phi, atom))
    | Contradiction unsat_info ->
        Error (`Contradiction unsat_info)


  let compatible_conditions formula1 formula2 =
    let and_term_eqs phi' phi =
      IContainer.fold_of_pervasives_map_fold Formula.term_eqs_fold phi' ~init:phi
        ~f:(fun phi (t, v) ->
          let phi, _new_eqs =
            Formula.Normalizer.and_var_term v t (phi, RevList.empty) |> sat_value_exn
          in
          phi )
    in
    let and_atoms atoms phi =
      Seq.fold_left
        (fun phi atom ->
          let phi, _new_eqs =
            Formula.Normalizer.and_atom atom (phi, RevList.empty) |> sat_value_exn
          in
          phi )
        phi atoms
    in
    try
      let phi =
        and_term_eqs formula2.phi formula1.phi
        |> and_atoms (formula2.phi.atoms |> Atom.Set.to_seq)
        |> and_atoms (formula2.conditions |> Atom.Map.to_seq |> Seq.map fst)
      in
      L.d_printfln "result is SAT: @[%a@]" (Formula.pp_with_pp_var Var.pp) phi ;
      Ok ()
    with Contradiction unsat_info -> Error (`Contradiction unsat_info)
end

include Implication

let is_known_non_pointer formula v = Formula.is_non_pointer formula.phi v

let is_manifest ~is_allocated formula =
  Atom.Map.for_all
    (fun atom depth ->
      let is_ground = not @@ Term.has_var_notin Var.Set.empty @@ Atom.to_term atom in
      is_ground
      || ((not (Language.curr_language_is Erlang)) && Int.equal depth 0)
      ||
      match Atom.get_as_var_neq_zero atom with
      | Some x ->
          (* ignore [x≠0] when [x] is known to be allocated: pointers being allocated doesn't make
             an issue latent and we still need to remember that [x≠0] was tested by the program
             explicitly *)
          is_allocated x
      | None -> (
        match Atom.get_as_disequal_vars atom with
        | Some (x, y) ->
            (* ignore [x≠y] when [x] and [y] are both known to be allocated since it already
               implies they are different (the heap uses separation logic implicitly) *)
            is_allocated x && is_allocated y
        | None ->
            false ) )
    formula.conditions


let get_var_repr formula v = (Formula.get_repr formula.phi v :> Var.t)

let occurs_in_linear_equation_rhs formula v =
  Var.Map.find_opt (get_var_repr formula v) formula.phi.linear_eqs_occurrences
  |> Option.exists ~f:(fun occurrences -> not (Var.Set.is_empty occurrences))


let as_constant_q formula v =
  Var.Map.find_opt (get_var_repr formula v) formula.phi.linear_eqs
  |> Option.bind ~f:LinArith.get_as_const


let as_constant_string formula v =
  match Var.Map.find_opt (get_var_repr formula v) formula.phi.const_eqs with
  | Some (String s) ->
      Some s
  | _ ->
      None


let get_constant_condition_depth formula v =
  let is_linear (t : Term.t) =
    match t with Const _ | String _ | Var _ | Linear _ -> true | _ -> false
  in
  Atom.Map.fold
    (fun atom depth depth_opt ->
      match (atom : Atom.t) with
      | Equal (t1, t2)
        when is_linear t1 && is_linear t2
             && Var.Set.equal
                  (Atom.fold_variables atom ~init:Var.Set.empty ~f:(Fn.flip Var.Set.add))
                  (Var.Set.singleton v) ->
          Some (Option.value_map depth_opt ~default:depth ~f:(Int.min depth))
      | _ ->
          depth_opt )
    formula.conditions None


let raise_depth_of_conditions_on v ~depth formula =
  let mentions_v atom = Atom.fold_variables atom ~init:false ~f:(fun b v' -> b || Var.equal v v') in
  { formula with
    conditions=
      Atom.Map.mapi
        (fun atom depth' -> if mentions_v atom then Int.max depth depth' else depth')
        formula.conditions }


(** for use in applying callee path conditions: we need to translate callee variables to make sense
    for the caller, thereby possibly extending the current substitution *)
let subst_find_or_new ~default subst addr_callee =
  match Var.Map.find_opt addr_callee subst with
  | None ->
      (* map restricted (≥0) values to restricted values to preserve their semantics *)
      let addr_caller = Var.mk_fresh_same_kind addr_callee in
      L.d_printfln "new subst %a <-> %a (fresh)" Var.pp addr_callee Var.pp addr_caller ;
      let addr_hist_fresh = (addr_caller, default) in
      (Var.Map.add addr_callee addr_hist_fresh subst, fst addr_hist_fresh)
  | Some addr_hist_caller ->
      (subst, fst addr_hist_caller)


type callee_import =
  { callee: t
  ; results: (Term.t * Var.t * phase) list Lazy.t
        (** the results of the skipped calls of the callee's [phi], in term order *)
  ; results_no_prunes: (Term.t * Var.t * phase) list Lazy.t
        (** likewise of the callee's [phi_no_prunes] *)
  ; keep_out_of_range: phi_foreign:Formula.t -> Atom.t -> bool  (** see [caller_range_check] *) }

let callee_import ~is_converted ~classify_actuals ~subst formula ~callee =
  let results_of phi = lazy (skipped_call_results_with_phases ~classify_actuals phi |> List.rev) in
  let results = results_of callee.phi in
  let later =
    lazy
      (List.fold (Lazy.force results) ~init:Term.Set.empty ~f:(fun later (t, _, phase) ->
           match phase with `Entry -> later | `Current | `Dropped -> Term.Set.add t later ) )
  in
  (* the caller's state before the callee's conditions, which are its own tests, are added *)
  let keep_out_of_range =
    let keep =
      lazy
        (caller_range_check
           ~caller:(formula.phi, subst, is_converted)
           ~later:(Lazy.force later) callee.phi )
    in
    fun ~phi_foreign atom -> (Lazy.force keep) ~phi_foreign atom
  in
  {callee; results; results_no_prunes= results_of callee.phi_no_prunes; keep_out_of_range}


let and_callee_formula ~default ~subst formula {callee= formula_callee; keep_out_of_range} =
  let* subst, formula, new_eqs =
    and_conditions_fold_subst_variables formula ~up_to_f:formula_callee
      ~f:(subst_find_or_new ~default) ~init:subst
  in
  let+ subst, formula, new_eqs' =
    and_fold_subst_variables ~keep_out_of_range ~up_to_f:formula_callee
      ~f:(subst_find_or_new ~default) ~init:subst formula
  in
  (subst, formula, RevList.append new_eqs' new_eqs)


let and_callee_function_applications ~entry ~default ~subst formula
    {callee= formula_callee; results; results_no_prunes; keep_out_of_range} =
  let f_subst subst v =
    let subst, v' = subst_find_or_new ~default subst v in
    (subst, Term.VarSubst v')
  in
  let is_of_this_import (phase : phase) =
    match phase with `Entry -> entry | `Current -> not entry | `Dropped -> false
  in
  let and_var_term v_callee t acc =
    let* subst, phi, new_eqs = acc in
    let subst, t = Term.fold_subst_variables t ~init:subst ~f_subst in
    let subst, v = subst_find_or_new ~default subst v_callee in
    let+ phi, new_eqs = Formula.Normalizer.and_var_term v t (phi, new_eqs) in
    (subst, phi, new_eqs)
  in
  (* the facts on the results that [and_fold_subst_variables] left out, in its order: equalities
     then atoms, after the results. Before them, an atom on a result would be rewritten on its
     term, out of reach of the later facts about the result, and a result's argument given by such
     an equality would be expanded in the application, unlike the same application imported from
     another call. The facts on a result obtained after the callee's writes or of unknown phase
     come with those results, after the writes. *)
  let and_facts phi_callee results acc =
    let entry_values, later_values =
      List.fold results ~init:(Var.Set.empty, Var.Set.empty)
        ~f:(fun (entry_values, later_values) (_, v, (phase : phase)) ->
          match phase with
          | `Entry ->
              (Var.Set.add v entry_values, later_values)
          | `Current | `Dropped ->
              (entry_values, Var.Set.add v later_values) )
    in
    let is_of_this_import mentions =
      if entry then mentions entry_values && not (mentions later_values) else mentions later_values
    in
    if Var.Set.is_empty (if entry then entry_values else later_values) then acc
    else
      Formula.term_eqs_fold
        (fun t_callee v_callee acc ->
          if is_of_this_import (fun vars -> is_term_eq_on vars t_callee v_callee) then
            and_var_term v_callee t_callee acc
          else acc )
        phi_callee acc
      |> Atom.Set.fold
           (fun atom_callee acc ->
             if is_of_this_import (fun vars -> mentions_any vars atom_callee) then
               let* subst, phi, new_eqs = acc in
               let subst, atom = Atom.fold_subst_variables atom_callee ~init:subst ~f_subst in
               match (atom, Formula.Normalizer.and_atom atom (phi, new_eqs)) with
               | Atom.Equal (IsInt _, _), Unsat unsat_info
                 when keep_out_of_range ~phi_foreign:phi_callee atom_callee ->
                   (* as in [and_fold_subst_variables_phi] *)
                   SatUnsat.log_unsat unsat_info ;
                   Sat (subst, phi, new_eqs)
               | _, normalized ->
                   let+ phi, new_eqs = normalized in
                   (subst, phi, new_eqs)
             else acc )
           phi_callee.Formula.atoms
  in
  let and_phi phi_callee results (subst, phi, new_eqs) =
    let results = Lazy.force results in
    List.fold results
      ~init:(Sat (subst, phi, new_eqs))
      ~f:(fun acc (t_callee, v_callee, phase) ->
        if is_of_this_import phase then and_var_term v_callee (entry_form t_callee) acc else acc )
    |> and_facts phi_callee results
  in
  (* as [and_fold_subst_variables]: [phi_no_prunes] first, then [phi] *)
  let* subst, phi_no_prunes, new_eqs_no_prunes =
    and_phi formula_callee.phi_no_prunes results_no_prunes
      (subst, formula.phi_no_prunes, RevList.empty)
  in
  let* subst, phi, new_eqs =
    and_phi formula_callee.phi results (subst, formula.phi, new_eqs_no_prunes)
  in
  if phys_equal phi formula.phi && phys_equal phi_no_prunes formula.phi_no_prunes then
    Sat (subst, formula, new_eqs)
  else
    let* phi_no_prunes = Intervals.incorporate_new_eqs new_eqs_no_prunes phi_no_prunes in
    let+ phi = Intervals.incorporate_new_eqs new_eqs phi in
    (subst, {formula with phi; phi_no_prunes}, new_eqs)


let fold_variables {conditions; phi} ~init ~f =
  let init =
    let f atom _depth acc = Atom.fold_variables atom ~init:acc ~f in
    Atom.Map.fold f conditions init
  in
  (* TODO: what about [phi_no_prunes]? *)
  Formula.fold_variables phi ~init ~f


(** careful with the axe! *)
let assert_sat = function
  | Sat x ->
      x
  | Unsat unsat_info ->
      SatUnsat.log_unsat unsat_info ;
      L.die InternalError "did not expect UNSAT here: %s" (unsat_info.reason ())


let absval_of_int formula i =
  match Formula.get_term_eq formula.phi (Term.of_intlit i) with
  | Some v ->
      (formula, v)
  | None ->
      let v = Var.mk_fresh () in
      let formula =
        and_equal (AbstractValueOperand v) (ConstOperand (Cint i)) formula |> assert_sat |> fst
      in
      (formula, v)


let absval_of_string formula s =
  match Formula.get_term_eq formula.phi (String s) with
  | Some v ->
      (formula, v)
  | None ->
      let v = Var.mk_fresh () in
      let formula =
        and_equal (AbstractValueOperand v) (ConstOperand (Cstr s)) formula |> assert_sat |> fst
      in
      (formula, v)


type term = Term.t

let explain_as_term formula x =
  Option.first_some
    (as_constant_q formula x |> Option.map ~f:(fun q -> Term.Const q))
    (as_constant_string formula x |> Option.map ~f:(fun s -> Term.String s))


let pp_term = Term.pp

let pp_formula_explained pp_var fmt {phi} =
  let ({ Formula.var_eqs= _
       ; const_eqs= _
       ; type_constraints
       ; linear_eqs
       ; term_eqs= _ (* still get printed but the API doesn't use [term_eqs] directly *)
       ; tableau
       ; intervals= _
       ; atoms
       ; linear_eqs_occurrences= _
       ; tableau_occurrences= _
       ; term_eqs_occurrences= _
       ; atoms_occurrences= _ }
       [@warning "+missing-record-field-pattern"] ) =
    phi
  in
  let is_map_non_empty m = not (Var.Map.is_empty m) in
  let should_print_linear linear = Option.is_none @@ LinArith.get_as_const linear in
  let should_print_term_eq term _ =
    match Term.linearize term with Term.Linear _ -> false | _ -> true
  in
  let should_print_atom atom =
    match atom with Atom.Equal (IsInt _, Const _) -> false | _ -> true
  in
  let pp_if should_print pp fmt x = if should_print x then F.fprintf fmt "@;∧ %a" pp x in
  pp_if is_map_non_empty (InstanceOf.pp_with_pp_var pp_var) fmt type_constraints ;
  pp_if
    (Var.Map.exists (fun _ linear -> should_print_linear linear))
    (pp_var_map
       ~filter:(fun (_, linear) -> should_print_linear linear)
       ~arrow:" = " (LinArith.pp pp_var) pp_var )
    fmt linear_eqs ;
  pp_if is_map_non_empty (Tableau.pp pp_var) fmt tableau ;
  pp_if
    (Formula.term_eqs_exists should_print_term_eq)
    (Formula.pp_term_eqs_with_pp_var ~filter:should_print_term_eq pp_var)
    fmt phi ;
  pp_if
    (fun atoms -> Atom.Set.exists should_print_atom atoms)
    (Atom.Set.pp_with_pp_var ~filter:should_print_atom pp_var)
    fmt atoms


let pp_conditions_explained pp_var fmt {conditions} =
  if not (Atom.Map.is_empty conditions) then
    F.fprintf fmt "@;∧ %a" (pp_conditions pp_var) conditions


let join_conditions conditions_lhs conditions_rhs =
  let conditions_join =
    Atom.Map.merge
      (fun _atom depth1 depth2 ->
        (* keep only atoms present on both sides, with the min of their call depths *)
        Option.both depth1 depth2 |> Option.map ~f:(fun (depth1, depth2) -> Int.min depth1 depth2) )
      conditions_lhs conditions_rhs
  in
  let atoms_not_in ~not_in:atoms_not_in atoms =
    Atom.Map.merge
      (fun _atom atom_depth not_in ->
        match (atom_depth, not_in) with
        | Some _, None ->
            atom_depth
        | None, _ | Some _, Some _ ->
            None )
      atoms atoms_not_in
    |> Atom.Map.bindings |> List.map ~f:fst
  in
  let kill_conditions_lhs = atoms_not_in ~not_in:conditions_join conditions_lhs in
  let kill_conditions_rhs = atoms_not_in ~not_in:conditions_join conditions_rhs in
  (conditions_join, kill_conditions_lhs, kill_conditions_rhs)


let forget_function_applications_equal_to v formula =
  let v = (Formula.get_repr formula.phi v :> Var.t) in
  let phi =
    Formula.term_eqs_fold
      (fun t v' phi ->
        match (t : Term.t) with
        | FunctionApplication _ when Var.equal v v' ->
            Formula.remove_term_eq t v' phi
        | _ ->
            phi )
      formula.phi formula.phi
  in
  if phys_equal phi formula.phi then formula else {formula with phi}


let memo_actuals {phi} =
  (* the entry-state results, higher order, are not current results: not visited *)
  Formula.term_eqs_fold_function_applications ~only:`FirstOrder
    (fun (t : Term.t) _ vars ->
      match t with
      | FunctionApplication {f; actuals} when is_skipped_call_symbol f ->
          fold_actuals_variables phi actuals ~init:vars ~f:(Fn.flip Var.Set.add)
      | _ ->
          vars )
    phi Var.Set.empty


let forget_function_applications_with_actual ?(keep_current = false) ?(keep_pre = fun _ -> false)
    formula ~f:is_written =
  let forget phi =
    Formula.term_eqs_fold_function_applications ~only:`FirstOrder
      (fun (t : Term.t) v phi' ->
        match t with
        | FunctionApplication {f= g; actuals} when is_skipped_call_symbol g ->
            let vars = fold_actuals_variables phi actuals ~init:[] ~f:(fun vars x -> x :: vars) in
            if List.exists vars ~f:is_written then
              let t_kept = Term.FunctionApplication {f= kept_symbol g; actuals} in
              let phi' =
                match Formula.get_term_eq phi' t_kept with
                | None when keep_current ->
                    Formula.add_term_eq t_kept v phi' |> fst
                | Some _ when keep_current ->
                    phi'
                | None ->
                    Formula.remove_term_eq t v phi'
                | Some v_kept ->
                    Formula.remove_term_eq t v phi' |> Formula.remove_term_eq t_kept v_kept
              in
              let t_pre = Term.FunctionApplication {f= pre_symbol g; actuals} in
              if Option.is_none (Formula.get_term_eq phi' t_pre) && keep_pre vars then
                Formula.add_term_eq t_pre v phi' |> fst
              else phi'
            else phi'
        | _ ->
            phi' )
      phi phi
  in
  let formula' = map_phi formula forget in
  if phys_equal formula'.phi formula.phi && phys_equal formula'.phi_no_prunes formula.phi_no_prunes
  then formula
  else formula'


(* This relies on the idea that two formulas for the same procedure must be different only because
   the path conditions are different. All other variables not involved in the path conditions are
   the results of being created fresh to hold some intermediate values created by the program and so
   can be handled with a conjunction (since they will appear only on one side).

   Given that, the strategy is to compute the conditions that are common to both sides, and those
   that are present only on one side need to be removed from the formulas. The removal of facts is
   done brutally by forgetting all facts involving any variable present in these conditions. This
   should be a valid over-approximation.

   NOTE: It would be good to know which variables were created fresh in [phi1] and in [phi2] and
   automatically keep information about these, since they cannot appear in the other formula and
   their valuation doesn't matter for the formula where they don't belong. Instead, we rely on
   conditions to tell which variables need to be forgotten about but that is over-approximate (and
   fragile: it could be that some consequences are not completely cleaned up this way). *)
let join {conditions= conditions_lhs; phi= phi_lhs; phi_no_prunes= phi_no_prunes_lhs}
    {conditions= conditions_rhs; phi= phi_rhs; phi_no_prunes= phi_no_prunes_rhs} =
  let conditions_join, killed_conditions_lhs, killed_conditions_rhs =
    join_conditions conditions_lhs conditions_rhs
  in
  let phi_lhs = Formula.remove_conditions_for_join killed_conditions_lhs phi_lhs phi_rhs in
  let phi_rhs = Formula.remove_conditions_for_join killed_conditions_rhs phi_rhs phi_lhs in
  let phi_join = Formula.join phi_lhs phi_rhs in
  (* [phi_no_prunes]'s already have no path information in them so should be safe to conjoin, but
     let's not think too hard about that for now and join them... *)
  let phi_no_prunes_join = Formula.join phi_no_prunes_lhs phi_no_prunes_rhs in
  {conditions= conditions_join; phi= phi_join; phi_no_prunes= phi_no_prunes_join}


type path_stamp = {path_cond: int Atom.Map.t} [@@deriving compare, equal]

let extract_path_stamp formula = {path_cond= formula.conditions}

let pp_path_cond fmt cond =
  if Atom.Map.is_empty cond then F.pp_print_string fmt "(empty)" else pp_conditions Var.pp fmt cond


let pp_path_stamp fmt {path_cond} = F.fprintf fmt "{@[<v>path_cond=%a@@]}" pp_path_cond path_cond

type function_symbol = Term.function_symbol = Unknown of Var.t | Procname of Procname.t
[@@deriving compare, equal]

type operand = Term.operand =
  | AbstractValueOperand of Var.t
  | ConstOperand of Const.t
  | FunctionApplicationOperand of {f: function_symbol; actuals: Var.t list}
[@@deriving compare, equal]

let pp_operand = Term.pp_operand

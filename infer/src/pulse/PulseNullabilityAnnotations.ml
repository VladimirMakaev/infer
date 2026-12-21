(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

open! IStd
open PulseBasicInterface
open PulseDomainInterface

type t = Nullable | Nonnull | Unspecified

let applies_to proc_name =
  Config.pulse_nullability_annotations && Language.curr_language_is Clang
  && (Procname.is_c proc_name || Procname.is_cpp_method proc_name)


let of_annot typ annot =
  if not (Typ.is_pointer typ) then Unspecified
  else if Annotations.ia_is_nullable annot then Nullable
  else if Annotations.ia_is_nonnull annot then Nonnull
  else Unspecified


let of_return {ProcAttributes.ret_type; ret_annots} = of_annot ret_type ret_annots

let is_nullable typ annot =
  match of_annot typ annot with Nullable -> true | Nonnull | Unspecified -> false


(** a pointer that the procedure read from a [_Nullable] field, with how the source code names it
    and where it was read *)
type field_read = {name: DecompilerExpr.t; location: Location.t}

(** what the analysis of the current procedure knows about its [_Nullable] parameters and fields *)
type state =
  { proc_location: Location.t
  ; tenv: Tenv.t
  ; nullable_formals: Pvar.t list
  ; nullable_fields: bool Fieldname.Map.t  (** memo of the declarations of the fields *)
  ; nullable_cells: AbstractValue.Set.t
        (** addresses of [_Nullable] fields that the procedure took, e.g. [int **slot = &b->item] *)
  ; self_stores: AbstractValue.Set.t AbstractValue.Map.t
        (** the values that the procedure stored into each [_Nullable] field cell *)
  ; field_reads: field_read AbstractValue.Map.t
        (** the values read from [_Nullable] fields that the path did not store there itself *)
  ; reported: AbstractValue.Set.t
  ; pending: Diagnostic.t list  (** reports to make at the current instruction *) }

(* [DLS.new_key] rather than [AnalysisGlobalState.make_dls], whose own initialisation would reset
   the state set up below *)
let state_key : state option DLS.key = DLS.new_key (fun () -> None)

let () =
  if Config.is_checker_enabled Pulse && Config.pulse_nullability_annotations then
    AnalysisGlobalState.register_dls_with_proc_desc_and_tenv state_key ~init:(fun proc_desc tenv ->
        let proc_name = Procdesc.get_proc_name proc_desc in
        if Procname.is_c proc_name || Procname.is_cpp_method proc_name then
          let nullable_formals =
            List.filter_map (Procdesc.get_attributes proc_desc).ProcAttributes.formals
              ~f:(fun (mangled, typ, annot) ->
                Option.some_if (is_nullable typ annot) (Pvar.mk mangled proc_name) )
          in
          Some
            { proc_location= Procdesc.get_loc proc_desc
            ; tenv
            ; nullable_formals
            ; nullable_fields= Fieldname.Map.empty
            ; nullable_cells= AbstractValue.Set.empty
            ; self_stores= AbstractValue.Map.empty
            ; field_reads= AbstractValue.Map.empty
            ; reported= AbstractValue.Set.empty
            ; pending= [] }
        else None )


(** The state of the current procedure if it is concerned and [astate] is a path of the program:
    neither the over-approximate execution of the non-disjunctive domain nor a state abstracted to
    infer a loop invariant with [--pulse-eternal], whose path condition is forgotten. *)
let get_state (path : PathContext.t) (astate : AbductiveDomain.t) =
  if
    path.is_non_disj
    || Option.is_some astate.loop_invariant_under_inference
    || not (Language.curr_language_is Clang)
  then None
  else DLS.get state_key


let is_nullable_field state field =
  match Fieldname.Map.find_opt field state.nullable_fields with
  | Some nullable ->
      (state, nullable)
  | None ->
      let nullable =
        Tenv.resolve_field_info state.tenv (Fieldname.get_class_name field) field
        |> Option.exists ~f:(fun {Struct.typ; annotations} -> is_nullable typ annotations)
      in
      ( {state with nullable_fields= Fieldname.Map.add field nullable state.nullable_fields}
      , nullable )


let canon_value astate value = CanonValue.downcast (CanonValue.canon' astate value)

let mem_value astate value set =
  AbstractValue.Set.mem value set || AbstractValue.Set.mem (canon_value astate value) set


let find_value astate value map =
  match AbstractValue.Map.find_opt value map with
  | Some _ as found ->
      found
  | None ->
      AbstractValue.Map.find_opt (canon_value astate value) map


(** whether [cell], the address that the lvalue [exp] evaluates to, is a [_Nullable] field: the
    lvalue names the field, or the procedure took the address of the field before, e.g. [*slot]
    after [int **slot = &b->item] *)
let is_nullable_cell state astate (exp : Exp.t) cell =
  match exp with
  | Lfield (_, field, _) ->
      is_nullable_field state field
  | _ ->
      (state, mem_value astate cell state.nullable_cells)


(** [value] is one that the procedure stored into [cell] itself *)
let is_self_store state astate cell value =
  match find_value astate cell state.self_stores with
  | Some values ->
      mem_value astate value values
  | None ->
      false


let record_load path location exp (value_origin : ValueOrigin.t) astate =
  match (get_state path astate, value_origin) with
  | Some state, InMemory {src= cell, _; access= Dereference; dest= value, _} ->
      let state, from_field = is_nullable_cell state astate exp cell in
      let state =
        if
          from_field
          && Option.is_none (find_value astate value state.field_reads)
          && not (is_self_store state astate cell value)
        then
          let read = {name= Decompiler.find value astate; location} in
          {state with field_reads= AbstractValue.Map.add value read state.field_reads}
        else state
      in
      DLS.set state_key (Some state)
  | _ ->
      ()


let record_store path ~lhs:(lhs_exp, cell) ~rhs:((rhs_exp : Exp.t), value) astate =
  match get_state path astate with
  | None ->
      ()
  | Some state ->
      (* taking the address of a [_Nullable] field *)
      let state =
        match rhs_exp with
        | Lfield (_, field, _) ->
            let state, nullable = is_nullable_field state field in
            if nullable then
              { state with
                nullable_cells=
                  AbstractValue.Set.add (canon_value astate value) state.nullable_cells }
            else state
        | _ ->
            state
      in
      (* storing into a [_Nullable] field *)
      let state, into_field = is_nullable_cell state astate lhs_exp cell in
      let state =
        if into_field then
          let cell = canon_value astate cell in
          let values =
            AbstractValue.Map.find_opt cell state.self_stores
            |> Option.value ~default:AbstractValue.Set.empty
            |> AbstractValue.Set.add (canon_value astate value)
          in
          {state with self_stores= AbstractValue.Map.add cell values state.self_stores}
        else state
      in
      DLS.set state_key (Some state)


(** the [_Nullable] parameter whose value on entry is [address], if any *)
let formal_of_value state astate address =
  let pre = (astate.AbductiveDomain.pre :> BaseDomain.t) in
  let canon v = CanonValue.canon astate v in
  let address = CanonValue.canon' astate address in
  List.find state.nullable_formals ~f:(fun pvar ->
      BaseStack.find_opt (Var.of_pvar pvar) pre.stack
      |> Option.bind ~f:(fun vo ->
          BaseMemory.find_edge_opt (canon (ValueOrigin.value vo)) Dereference pre.heap )
      |> Option.exists ~f:(fun (value, _) -> CanonValue.equal (canon value) address) )


(** The path condition does not exclude that [value] is null. A comparison with null leaves
    [value≠0] or [value>0] in the path condition. A value that the path has accessed already is
    still treated as possibly null: the access is an assumption made by the analysis, not a test
    made by the program. *)
let may_be_null value astate =
  match PulseArithmetic.prune_eq_zero value astate with Unsat _ -> false | Sat _ -> true


(** [address] is that of a variable or of a live allocation, or of a field or element of one, at any
    depth, so it is not null. [prune_eq_zero] knows this only for the variables still in the stack
    and compares addresses as they are, while a guard such as [p == &local.field] makes the address
    equal to [p]'s value, and the variable leaves the stack as soon as it is dead. *)
let is_object_address astate address =
  let post = (astate.AbductiveDomain.post :> BaseDomain.t) in
  let canon v = CanonValue.canon astate v in
  let target = CanonValue.canon' astate address in
  let roots =
    BaseAddressAttributes.fold
      (fun addr attrs roots ->
        if
          Option.is_some (Attributes.get_address_of_stack_variable attrs)
          || Option.is_some (Attributes.get_allocation attrs)
             && Option.is_none (Attributes.get_invalid attrs)
        then CanonValue.canon' astate (CanonValue.downcast addr) :: roots
        else roots )
      post.attrs []
  in
  let roots =
    BaseStack.fold
      (fun var vo roots -> if Var.is_pvar var then canon (ValueOrigin.value vo) :: roots else roots)
      post.stack roots
  in
  let rec visit visited = function
    | [] ->
        false
    | v :: _ when CanonValue.equal v target ->
        true
    | v :: todo when CanonValue.Set.mem v visited ->
        visit visited todo
    | v :: todo ->
        let todo =
          match BaseMemory.find_opt v post.heap with
          | None ->
              todo
          | Some edges ->
              BaseMemory.Edges.fold edges ~init:todo ~f:(fun todo (access, (dest, _)) ->
                  match (access : CanonAccess.t) with
                  | FieldAccess field when not (Fieldname.is_internal field) ->
                      canon dest :: todo
                  | ArrayAccess _ ->
                      canon dest :: todo
                  | FieldAccess _ | Dereference ->
                      todo )
        in
        visit (CanonValue.Set.add v visited) todo
  in
  visit CanonValue.Set.empty roots


let check_access path ~must_be_valid_reason access_trace address astate =
  match get_state path astate with
  | Some state
    when not (List.is_empty state.nullable_formals && AbstractValue.Map.is_empty state.field_reads)
    -> (
      let key = canon_value astate address in
      let origin =
        match find_value astate address state.field_reads with
        | Some {name; location} ->
            Some (name, Trace.Immediate {location; history= ValueHistory.epoch})
        | None ->
            formal_of_value state astate address
            |> Option.map ~f:(fun pvar ->
                ( DecompilerExpr.SourceExpr ((PVar pvar, [Dereference]), Some key)
                , Trace.Immediate
                    { location= state.proc_location
                    ; history=
                        ValueHistory.singleton
                          (FormalDeclared (pvar, state.proc_location, Timestamp.t0)) } ) )
      in
      match origin with
      | Some (invalid_address, invalidation_trace)
        when (not (AbstractValue.Set.mem key state.reported))
             && may_be_null address astate
             && not (is_object_address astate address) ->
          let diagnostic =
            Diagnostic.AccessToInvalidAddress
              { calling_context= []
              ; invalid_address
              ; invalidation= ConstantDereference IntLit.zero
              ; invalidation_trace
              ; access_trace
              ; may_depend_on_an_unknown_value= astate.AbductiveDomain.unknown_values
              ; must_be_valid_reason }
          in
          DLS.set state_key
            (Some
               { state with
                 reported= AbstractValue.Set.add key state.reported
               ; pending= diagnostic :: state.pending } )
      | _ ->
          () )
  | _ ->
      ()


let take_pending () =
  match DLS.get state_key with
  | Some ({pending= _ :: _ as pending} as state) ->
      DLS.set state_key (Some {state with pending= []}) ;
      List.rev pending
  | _ ->
      []

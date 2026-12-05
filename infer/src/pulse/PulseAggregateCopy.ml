(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

open! IStd
open PulseBasicInterface
open PulseDomainInterface

(* the number of fields and array elements one copy visits, and how deep it nests *)
let max_visited = 64

let max_depth = 16

let is_c_aggregate (typ : Typ.t) =
  match typ.desc with Tstruct (CStruct _ | CUnion _) -> true | _ -> false


(* C assignment does not copy a flexible array member *)
let is_flexible_array_member ~is_last (typ : Typ.t) =
  is_last
  &&
  match typ.desc with
  | Tarray {length= None} ->
      true
  | Tarray {length= Some n} ->
      IntLit.iszero n
  | _ ->
      false


(* the fields of [name] that its assignment copies, with their types; both walks below use it, so
   they agree on the layout *)
let assigned_fields tenv name =
  Tenv.lookup tenv name
  |> Option.map ~f:(fun {Struct.fields} ->
      let last = List.length fields - 1 in
      List.foldi fields ~init:Fieldname.Map.empty ~f:(fun i map ({name; typ} : Struct.field) ->
          if is_flexible_array_member ~is_last:(Int.equal i last) typ then map
          else Fieldname.Map.add name typ map ) )


let field_edges addr astate =
  Memory.fold_edges addr astate ~init:[] ~f:(fun acc (access, value) ->
      match (access : Access.t) with FieldAccess field -> (field, value) :: acc | _ -> acc )


let element_edges addr astate =
  Memory.fold_edges addr astate ~init:[] ~f:(fun acc (access, value) ->
      match (access : Access.t) with ArrayAccess _ -> (access, value) :: acc | _ -> acc )


let copy tenv ({PathContext.timestamp} as path) location typ ~src ~dst astate =
  let event = ValueHistory.Assignment (location, timestamp) in
  let visited = ref 0 in
  (* the budget is checked before any lookup, so the work per copy is bounded too *)
  let can_visit () = Int.( < ) !visited max_visited in
  let fold_visiting items ~init ~f =
    List.fold items ~init ~f:(fun acc item ->
        if can_visit () then (
          incr visited ;
          f acc item )
        else acc )
  in
  (* each struct's layout is looked up once per copy *)
  let layouts = ref [] in
  let assigned_fields name =
    match List.Assoc.find !layouts ~equal:Typ.Name.equal name with
    | Some fields ->
        fields
    | None ->
        let fields = assigned_fields tenv name in
        layouts := (name, fields) :: !layouts ;
        fields
  in
  let write_scalar dst value astate =
    Memory.add_edge path dst Dereference value location astate
    |> AddressAttributes.initialize (fst dst)
  in
  let unknown () = (AbstractValue.mk_fresh (), ValueHistory.singleton event) in
  (* what [dst] already holds becomes unknown; nothing is created *)
  let rec forget ~depth (typ : Typ.t) dst astate =
    match typ.desc with
    | Tstruct name when Int.( < ) depth max_depth && can_visit () -> (
      match assigned_fields name with
      | None ->
          astate
      | Some fields ->
          fold_visiting
            (field_edges (fst dst) astate)
            ~init:astate
            ~f:(fun astate (field, dst_field) ->
              match Fieldname.Map.find_opt field fields with
              | Some field_typ ->
                  forget ~depth:(depth + 1) field_typ dst_field astate
              | None ->
                  astate ) )
    | Tarray {elt} when Int.( < ) depth max_depth && can_visit () ->
        fold_visiting
          (element_edges (fst dst) astate)
          ~init:astate
          ~f:(fun astate (_, dst_element) -> forget ~depth:(depth + 1) elt dst_element astate)
    | Tstruct _ | Tarray _ ->
        astate
    | _ ->
        write_scalar dst (unknown ()) astate
  in
  let rec copy ~depth (typ : Typ.t) src dst astate =
    match typ.desc with
    | Tstruct name when Int.( < ) depth max_depth && can_visit () -> (
      match assigned_fields name with
      | None ->
          astate
      | Some fields ->
          let src_edges = field_edges (fst src) astate in
          let astate =
            fold_visiting src_edges ~init:astate ~f:(fun astate (field, src_field) ->
                match Fieldname.Map.find_opt field fields with
                | Some field_typ ->
                    let astate, dst_field = Memory.eval_edge dst (FieldAccess field) astate in
                    copy ~depth:(depth + 1) field_typ src_field dst_field astate
                | None ->
                    astate )
          in
          if not (can_visit ()) then astate
          else
            let src_fields = Fieldname.Set.of_list (List.map src_edges ~f:fst) in
            let dst_only =
              List.filter
                (field_edges (fst dst) astate)
                ~f:(fun (field, _) -> not (Fieldname.Set.mem field src_fields))
            in
            fold_visiting dst_only ~init:astate ~f:(fun astate (field, dst_field) ->
                match Fieldname.Map.find_opt field fields with
                | Some field_typ ->
                    forget ~depth:(depth + 1) field_typ dst_field astate
                | None ->
                    astate ) )
    | Tarray {elt} when Int.( < ) depth max_depth && can_visit () ->
        let src_elements = element_edges (fst src) astate in
        let astate =
          fold_visiting src_elements ~init:astate ~f:(fun astate (access, src_element) ->
              let astate, dst_element = Memory.eval_edge dst access astate in
              copy ~depth:(depth + 1) elt src_element dst_element astate )
        in
        if not (can_visit ()) then astate
        else
          let src_accesses = Access.Set.of_list (List.map src_elements ~f:fst) in
          let dst_only =
            List.filter
              (element_edges (fst dst) astate)
              ~f:(fun (access, _) -> not (Access.Set.mem access src_accesses))
          in
          fold_visiting dst_only ~init:astate ~f:(fun astate (_, dst_element) ->
              forget ~depth:(depth + 1) elt dst_element astate )
    | Tstruct _ | Tarray _ ->
        astate
    | _ ->
        if AddressAttributes.is_uninitialized (fst src) astate then
          AddressAttributes.uninitialize (fst dst) Value astate
        else
          let astate, (value, hist) = Memory.eval_edge src Dereference astate in
          write_scalar dst (value, ValueHistory.sequence event hist) astate
  in
  copy ~depth:0 typ src dst astate


(* The type of the destination's object as declared, where the store's own type may have lost its
   qualifiers: a C assignment expression has the unqualified type of its left operand. [None] when
   it cannot be recovered. *)
let declared_destination_typ proc_desc (lhs_exp : Exp.t) =
  match lhs_exp with
  | Lvar pvar when not (Pvar.is_global pvar) ->
      let name = Pvar.get_name pvar in
      let local =
        List.find_map (Procdesc.get_locals proc_desc)
          ~f:(fun ({name= var_name; typ} : ProcAttributes.var_data) ->
            Option.some_if (Mangled.equal name var_name) typ )
      in
      Option.first_some local
        (List.find_map (Procdesc.get_formals proc_desc) ~f:(fun (var_name, typ, _) ->
             Option.some_if (Mangled.equal name var_name) typ ) )
  | Var id ->
      (* [*p = f()]: the pointer's type is on the load of [p] *)
      Procdesc.find_map_instrs proc_desc ~f:(function
        | Sil.Load {id= load_id; typ= {desc= Tptr (pointee, _)}} when Ident.equal id load_id ->
            Some pointee
        | _ ->
            None )
  | _ ->
      None


let copy_at_store tenv proc_desc path location typ ~is_volatile ~lhs_exp ~rhs_exp ~rhs_value_origin
    ~dst astate =
  match rhs_exp with
  | Exp.Lvar _ when is_c_aggregate typ -> (
      let src = ValueOrigin.addr_hist rhs_value_origin in
      let declared_typ =
        match lhs_exp with
        | Exp.Lvar _ | Exp.Var _ ->
            declared_destination_typ proc_desc lhs_exp
        | _ ->
            (* a field or an element: [is_volatile] covers it *)
            Some typ
      in
      match declared_typ with
      | Some (declared_typ : Typ.t)
        when (not is_volatile)
             && (not (Typ.is_volatile declared_typ.quals))
             && not (AbstractValue.equal (fst src) (fst dst)) ->
          copy tenv path location typ ~src ~dst astate
      | _ ->
          astate )
  | _ ->
      astate

(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

open! IStd
module F = Format
module L = Logging
module AbstractValue = PulseAbstractValue
module Access = PulseAccess
module CallEvent = PulseCallEvent
module DecompilerExpr = PulseDecompilerExpr
module ValueHistory = PulseValueHistory

type key = AbstractValue.t

module Map : sig
  type t

  val empty : t

  val add : AbstractValue.t -> DecompilerExpr.source_expr -> t -> t

  val find : AbstractValue.t -> t -> DecompilerExpr.t

  val pp : F.formatter -> t -> unit
end = struct
  type t = DecompilerExpr.source_expr AbstractValue.Map.t

  let empty = AbstractValue.Map.empty

  let add = AbstractValue.Map.add

  let find v m =
    match AbstractValue.Map.find_opt v m with
    | None ->
        DecompilerExpr.Unknown (Some v)
    | Some source_expr ->
        DecompilerExpr.SourceExpr (source_expr, Some v)


  let pp fmt m = AbstractValue.Map.pp ~pp_value:DecompilerExpr.pp_source_expr fmt m
end

type t =
  | Invalid  (** to store in summaries *)
  | Map of
      { exprs: Map.t
      ; borrowed: (Ident.t * DecompilerExpr.source_expr) list
            (** expressions given by [keep_source] to the values held by identifiers *) }

let pp fmt = function
  | Invalid ->
      F.pp_print_string fmt "Invalid"
  | Map {exprs; borrowed= []} ->
      F.fprintf fmt "Map %a" Map.pp exprs
  | Map {exprs; borrowed} ->
      let pp_borrowed fmt (ident, source_expr) =
        F.fprintf fmt "%a=%a" Ident.pp ident DecompilerExpr.pp_source_expr source_expr
      in
      F.fprintf fmt "Map %a borrowed [%a]" Map.pp exprs (Pp.seq ~sep:"; " pp_borrowed) borrowed


let empty = Map {exprs= Map.empty; borrowed= []}

let invalid = Invalid

let assert_valid = function
  | Invalid ->
      L.die InternalError "Invalid decompiler found!"
  | Map {exprs} ->
      exprs


let map_valid decompiler f =
  match decompiler with
  | Invalid ->
      L.die InternalError "Invalid decompiler found!"
  | Map {exprs; borrowed} ->
      Map {exprs= f exprs; borrowed}


let ( let+ ) = map_valid

let find v decompiler =
  let decompiler = assert_valid decompiler in
  Map.find v decompiler


let keep_source ~src ~held_by v decompiler =
  match decompiler with
  | Invalid ->
      L.die InternalError "Invalid decompiler found!"
  | Map {exprs; borrowed} -> (
    match (Map.find v exprs, Map.find src exprs) with
    | Unknown _, SourceExpr (source_expr, _) ->
        let borrowed =
          (held_by, source_expr)
          :: List.filter borrowed ~f:(fun (ident, _) -> not (Ident.equal ident held_by))
        in
        Map {exprs; borrowed}
    | _ ->
        decompiler )


let find_held_by ident v decompiler =
  match decompiler with
  | Invalid | Map {borrowed= []} ->
      None
  | Map {borrowed} ->
      List.Assoc.find borrowed ~equal:Ident.equal ident
      |> Option.map ~f:(fun source_expr -> DecompilerExpr.SourceExpr (source_expr, Some v))


let has_borrowed = function Invalid | Map {borrowed= []} -> false | Map _ -> true

let drop_borrowed idents decompiler =
  match decompiler with
  | Invalid | Map {borrowed= []} ->
      decompiler
  | Map {exprs; borrowed} ->
      Map
        { exprs
        ; borrowed=
            List.filter borrowed ~f:(fun (ident, _) ->
                not (List.mem idents ident ~equal:Ident.equal) ) }


let add_var_source v var decompiler =
  let+ decompiler in
  if Var.appears_in_source_code var then
    let[@warning "-partial-match"] (Var.ProgramVar pvar) = var in
    (* a range-based [for] binds its range to a variable the reader never wrote, so naming it
       loses the range expression and says nothing in its place *)
    if Pvar.is_range_for_range pvar then decompiler
    else Map.add v (DecompilerExpr.PVar pvar, []) decompiler
  else decompiler


let add_block_source v block decompiler =
  let+ decompiler in
  Map.add v (DecompilerExpr.Block block, [Dereference]) decompiler


let access_of_field_access field =
  if Fieldname.is_capture_field_in_closure field then
    DecompilerExpr.CaptureFieldAccess (Fieldname.get_field_name field)
  else DecompilerExpr.FieldAccess field


let access_of_memory_access decompiler (access : Access.t) : DecompilerExpr.access =
  match access with
  | ArrayAccess (_, index) ->
      let index_expr =
        match Map.find index decompiler with Unknown _ -> None | SourceExpr (expr, _) -> Some expr
      in
      ArrayAccess index_expr
  | FieldAccess field ->
      access_of_field_access field
  | Dereference ->
      Dereference


let add_access_source v (access : Access.t) ~src decompiler =
  let+ decompiler in
  match Map.find src decompiler with
  | Unknown _ -> (
    match (Map.find v decompiler, access) with
    | SourceExpr ((base, [Dereference]), _), Dereference ->
        Map.add src (base, []) decompiler
    | _ ->
        decompiler )
  | SourceExpr ((base, accesses), _) ->
      Map.add v (base, access_of_memory_access decompiler access :: accesses) decompiler


let find_access v (access : Access.t) ~src decompiler =
  let decompiler = assert_valid decompiler in
  match Map.find src decompiler with
  | Unknown _ ->
      None
  | SourceExpr ((base, accesses), _) ->
      Some
        (DecompilerExpr.SourceExpr
           ((base, access_of_memory_access decompiler access :: accesses), Some v) )


let add_iterator_source v call ~src ~is_reference_receiver decompiler =
  let+ decompiler in
  match Map.find src decompiler with
  | Unknown _ ->
      decompiler
  | SourceExpr ((base, accesses), _) ->
      let accesses =
        match accesses with
        | DecompilerExpr.Dereference :: rest when is_reference_receiver ->
            (* Loading a source reference binds the object, not a pointer receiver. *)
            rest
        | _ ->
            accesses
      in
      let accesses = DecompilerExpr.MethodCall call :: accesses in
      let accesses =
        match (call : CallEvent.t) with
        | (Call procname | ModelName procname | SkippedKnownCall (procname, _))
          when String.equal (Procname.get_method procname) "operator->" ->
            (* The arrow operator returns a pointer; its member access must use [->]. *)
            DecompilerExpr.Dereference :: accesses
        | _ ->
            accesses
      in
      Map.add v (base, accesses) decompiler


let replace_getter_call_with_property_access procname v call actuals decompiler =
  if List.is_empty actuals then Map.add v (ReturnValue call, []) decompiler
  else
    let (fst, _), typ = List.hd_exn actuals in
    let typ_struct = match typ.Typ.desc with Typ.Tptr (typ, _) -> typ | _ -> typ in
    let typ_name = Option.value (Typ.name typ_struct) ~default:StdTyp.Name.Objc.ns_object in
    let procname_str = Procname.to_simplified_string procname in
    match Map.find fst decompiler with
    | Unknown _ ->
        Map.add v (ReturnValue call, []) decompiler
    | SourceExpr ((base, accesses), _) ->
        let accesses =
          match accesses with
          | Dereference :: accesses ->
              (* HACK: obj-c uses [.] for field accesses even though objects are pointers, so eg
                 [obj.f] really means [obj->f] in C but obj-c writes it [obj.f]. To get the same
                 behaviour, let's ignore the latest [Dereference] before a field access so it looks
                 like a (C) [.f] access to the decompiler instead of a [->f] one *)
              accesses
          | _ ->
              accesses
        in
        Map.add v
          ( base
          , access_of_memory_access decompiler (FieldAccess (Fieldname.make typ_name procname_str))
            :: accesses )
          decompiler


let add_call_source v (call : CallEvent.t) actuals decompiler =
  let+ decompiler in
  match call with
  | (Call procname | ModelName procname | SkippedKnownCall (procname, _))
    when Procname.is_std_forward procname -> (
    (* Forwarding only changes the value category of its argument, so the result is still the
       same object. Naming it after the call loses that, and whoever asks the decompiler where a
       value came from, the unnecessary-copy checks among them, then no longer sees the variable
       it was forwarded from. *)
    match List.hd actuals with
    | Some ((arg, _), _) -> (
      match Map.find arg decompiler with
      | SourceExpr (source_expr, _) ->
          Map.add v source_expr decompiler
      | Unknown _ ->
          Map.add v (ReturnValue call, []) decompiler )
    | None ->
        Map.add v (ReturnValue call, []) decompiler )
  | Call procname | SkippedKnownCall (procname, _) -> (
    match (Attributes.load procname, actuals) with
    | Some {objc_accessor= Some (Objc_getter _)}, _ ->
        replace_getter_call_with_property_access procname v call actuals decompiler
    | Some {formals= (first_formal, _, _) :: _}, ((this_v, _), _) :: _
      when Procname.is_cpp_method procname && Mangled.is_this first_formal ->
        let source_expr =
          match Map.find this_v decompiler with
          | SourceExpr ((base, (Dereference :: access | access)), _) ->
              (base, DecompilerExpr.MethodCall call :: access)
          | Unknown _ ->
              (DecompilerExpr.ReturnValue call, [])
        in
        Map.add v source_expr decompiler
    | _, _ ->
        Map.add v (ReturnValue call, []) decompiler )
  | Model _ | ModelName _ | SkippedUnknownCall _ ->
      Map.add v (ReturnValue call, []) decompiler

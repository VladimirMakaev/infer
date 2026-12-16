(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

open! IStd

let unrolled_array_length (typ : Typ.t) =
  let limit = IntLit.of_int Config.clang_compound_literal_init_limit in
  (* a zero-length dimension makes the total number of elements zero: check every dimension *)
  let rec num_elements (typ : Typ.t) =
    match typ.desc with
    | Tarray {elt; length= Some length} when IntLit.leq length limit ->
        Option.map (num_elements elt) ~f:(IntLit.mul length)
    | Tarray _ ->
        None
    | _ ->
        Some IntLit.one
  in
  match (typ.desc, num_elements typ) with
  | Tarray {length= Some length}, Some n when IntLit.leq n limit ->
      Some (IntLit.to_int_exn length)
  | _ ->
      None


(* nested structs and arrays of structs multiply the number of copies: bound the size of the
   unrolled copy *)
let max_scalar_copies = 16

(** the number of scalar copies of an unrolled copy of [typ], at most [max_scalar_copies + 1] *)
let rec count_scalar_copies tenv (typ : Typ.t) =
  let saturate n = Int.min n (max_scalar_copies + 1) in
  match (typ.desc, unrolled_array_length typ) with
  | Tstruct ((CStruct _ | CUnion _ | CppClass _) as struct_name), _ -> (
    match Tenv.lookup tenv struct_name with
    | Some {Struct.fields} ->
        List.fold fields ~init:0 ~f:(fun n (field : Struct.field) ->
            saturate (n + count_scalar_copies tenv field.typ) )
    | None ->
        1 )
  | Tarray {elt}, Some length ->
      saturate (length * count_scalar_copies tenv elt)
  | _ ->
      1


let is_copy_unrolled tenv typ = count_scalar_copies tenv typ <= max_scalar_copies

(** the copies of the array members of a class add up in its copy constructors and assignment
    operators: they are unrolled only if they copy at most [max_scalar_copies] values together *)
let are_array_members_unrolled tenv class_name =
  Tenv.lookup tenv class_name
  |> Option.for_all ~f:(fun {Struct.fields} ->
      List.sum
        (module Int)
        fields
        ~f:(fun ({typ} : Struct.field) ->
          if Option.is_some (unrolled_array_length typ) then count_scalar_copies tenv typ else 0 )
      <= max_scalar_copies )


let rec member_class_name (exp : Exp.t) =
  match exp with
  | Lindex (exp, _) ->
      member_class_name exp
  | Lfield (_, field_name, _) ->
      Some (Fieldname.get_class_name field_name)
  | _ ->
      None


let unrolled_copy_length tenv ?dest typ =
  Option.filter (unrolled_array_length typ) ~f:(fun _ ->
      is_copy_unrolled tenv typ
      && Option.for_all (Option.bind dest ~f:member_class_name) ~f:(are_array_members_unrolled tenv) )


let unrolled_member_array_length tenv exp typ =
  if Option.is_some (member_class_name exp) then unrolled_copy_length tenv ~dest:exp typ else None


let rec copy tenv ~unroll loc e1 e2 (typ : Typ.t) rev_acc =
  let copy_whole rev_acc =
    let id = Ident.create_fresh Ident.knormal in
    Sil.Store {e1; typ; e2= Exp.Var id; loc} :: Sil.Load {id; e= e2; typ; loc} :: rev_acc
  in
  match (typ.desc, unrolled_array_length typ) with
  | Tstruct ((CStruct _ | CUnion _ | CppClass _) as struct_name), _ ->
      copy_fields tenv ~unroll loc e1 e2 typ struct_name rev_acc
  | Tarray {elt}, Some length when unroll ->
      (* copying an array as a whole does not copy its elements, which are separate from it, but
         some analyses, such as bufferoverrun, model arrays as a whole *)
      List.fold (List.init length ~f:Fn.id) ~init:(copy_whole rev_acc) ~f:(fun rev_acc i ->
          let mk_index e = Exp.Lindex (e, Exp.int (IntLit.of_int i)) in
          copy tenv ~unroll loc (mk_index e1) (mk_index e2) elt rev_acc )
  | _ ->
      copy_whole rev_acc


and copy_fields tenv ~unroll loc e1 e2 typ struct_name rev_acc =
  let {Struct.fields} = Option.value_exn (Tenv.lookup tenv struct_name) in
  List.fold fields ~init:rev_acc ~f:(fun rev_acc {Struct.name= field_name; typ= field_typ} ->
      let mk_field e = Exp.Lfield ({exp= e; is_implicit= false}, field_name, typ) in
      copy tenv ~unroll loc (mk_field e1) (mk_field e2) field_typ rev_acc )


let struct_copy tenv loc e1 e2 ~typ ~struct_name =
  if Exp.equal e1 e2 then []
  else copy_fields tenv ~unroll:(is_copy_unrolled tenv typ) loc e1 e2 typ struct_name [] |> List.rev


let array_copy tenv loc e1 e2 ~typ =
  if Exp.equal e1 e2 then []
  else copy tenv ~unroll:(is_copy_unrolled tenv typ) loc e1 e2 typ [] |> List.rev


let copies_pointer_array_whole tenv typ =
  let rec may_hold_pointer (typ : Typ.t) =
    match typ.desc with
    | Tptr _ | TVar _ ->
        true
    | Tarray {elt} ->
        may_hold_pointer elt
    | Tstruct struct_name ->
        Tenv.lookup tenv struct_name
        |> Option.for_all ~f:(fun {Struct.fields} ->
            List.exists fields ~f:(fun ({typ} : Struct.field) -> may_hold_pointer typ) )
    | Tint (IChar | ISChar | IUChar | IBool | IShort | IUShort) | Tfloat _ | Tvoid | Tfun _ ->
        false
    | Tint _ ->
        (* a pointer converted to [uintptr_t], or to [int] where it is as wide *)
        true
  in
  let unroll = is_copy_unrolled tenv typ in
  (* follows [copy] *)
  let rec copies_whole (typ : Typ.t) =
    match (typ.desc, unrolled_array_length typ) with
    | Tstruct ((CStruct _ | CUnion _ | CppClass _) as struct_name), _ ->
        Tenv.lookup tenv struct_name
        |> Option.exists ~f:(fun {Struct.fields} ->
            List.exists fields ~f:(fun ({typ} : Struct.field) -> copies_whole typ) )
    | Tarray {elt}, Some _ when unroll ->
        copies_whole elt
    | Tarray {elt}, _ ->
        may_hold_pointer elt
    | _ ->
        false
  in
  copies_whole typ


(* The copy and move operations of a union copy its object representation, while Infer models each
   member as a separate field: a member-wise copy also transfers what the inactive members last held.
   That is wrong where a member may be read through another one, as two structs may be in their
   common initial sequence, and where an inactive member holds an address, as the destination would
   then keep alive what it points to. It is also costly, as every member is then tracked in both
   objects, and empty records, which load nothing, may still nest many subobjects. *)
type union_copy_budget = {loads: int; subobjects: int}

let union_copy_budget = {loads= 4; subobjects= 16}

(** integers narrower than [long] are taken not to hold addresses *)
let may_hold_address integer_widths (typ : Typ.t) =
  match typ.desc with
  | Tint ikind ->
      IntegerWidths.width_of_ikind integer_widths ikind >= integer_widths.IntegerWidths.long_width
  | Tfloat _ ->
      false
  | _ ->
      true


(** the scalars that a value of type [typ] may begin with: the first one of a struct, after its
    empty members, and those of every member of a union *)
let rec first_scalars tenv (typ : Typ.t) =
  match typ.desc with
  | Tstruct struct_name -> (
    match Tenv.lookup tenv struct_name with
    | Some {Struct.fields} when Typ.Name.is_union struct_name ->
        List.concat_map fields ~f:(fun ({typ} : Struct.field) -> first_scalars tenv typ)
    | Some {Struct.fields} ->
        List.find_map fields ~f:(fun ({typ} : Struct.field) ->
            match first_scalars tenv typ with [] -> None | scalars -> Some scalars )
        |> Option.value ~default:[]
    | None ->
        [] )
  | Tarray {elt} ->
      first_scalars tenv elt
  | _ ->
      [typ]


let members_begin_alike tenv fields =
  let rec begin_alike seen = function
    | [] ->
        false
    | ({typ} : Struct.field) :: fields ->
        let scalars = first_scalars tenv typ in
        List.exists scalars ~f:(List.mem seen ~equal:Typ.equal_ignore_quals)
        || begin_alike (scalars @ seen) fields
  in
  begin_alike [] fields


(** follows [copy] with [~unroll:true]: what is left of [budget] after copying [typ], unless the
    copy loads more values or goes through more fields and array elements, copies an array whole,
    which keeps the elements of the destination, loads a value that may hold an address, or copies a
    union two of whose members begin with the same type. The walk stops as soon as one of these
    holds. *)
let rec union_copy_budget_left tenv integer_widths budget (typ : Typ.t) =
  let subobject budget typ =
    if budget.subobjects > 0 then
      union_copy_budget_left tenv integer_widths {budget with subobjects= budget.subobjects - 1} typ
    else None
  in
  match (typ.desc, unrolled_array_length typ) with
  | Tstruct ((CStruct _ | CUnion _ | CppClass _) as struct_name), _ ->
      Option.bind (Tenv.lookup tenv struct_name) ~f:(fun {Struct.fields} ->
          List.fold_until fields ~init:budget ~finish:Option.some
            ~f:(fun budget ({typ} : Struct.field) ->
              match subobject budget typ with Some budget -> Continue budget | None -> Stop None )
          |> Option.filter ~f:(fun _ ->
              not (Typ.Name.is_union struct_name && members_begin_alike tenv fields) ) )
  | Tarray {elt}, Some length ->
      let rec copy_elements i budget =
        if i >= length then Some budget
        else Option.bind (subobject budget elt) ~f:(copy_elements (i + 1))
      in
      (* the array is loaded as a whole before its elements *)
      if budget.loads > 0 then copy_elements 0 {budget with loads= budget.loads - 1} else None
  | Tarray _, None ->
      None
  | _ ->
      if budget.loads > 0 && not (may_hold_address integer_widths typ) then
        Some {budget with loads= budget.loads - 1}
      else None


(* within the budget, [struct_copy] unrolls the copy, which then copies at most as many values and
   goes through as many subobjects; the members of [union_name] are compared whether or not the name
   says it is a union *)
let is_union_copied_member_wise tenv integer_widths union_name =
  Option.is_some
    (union_copy_budget_left tenv integer_widths union_copy_budget (Typ.mk_struct union_name))
  && Option.exists (Tenv.lookup tenv union_name) ~f:(fun {Struct.fields} ->
      not (members_begin_alike tenv fields) )

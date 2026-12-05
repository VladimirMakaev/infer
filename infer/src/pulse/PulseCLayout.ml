(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

open! IStd

type t = {size: int; align: int}

type field = {field: Struct.field; offset: int; size: int}

type cache =
  {widths: IntegerWidths.t; tenv: Tenv.t; records: (field list * t) option Typ.Name.Hash.t}

(* The rules are those of x86-64 and AArch64 outside Windows, the only targets whose records the
   capture marks: a scalar is aligned to its size, a pointer is 8 bytes, and a record is aligned to
   its most aligned field. Other LP64 targets may align differently, eg s390x aligns [__int128] to
   8, and nothing is computed for an integer model other than LP64. *)
let create widths tenv =
  if Int.equal widths.IntegerWidths.long_width 64 then
    Some {widths; tenv; records= Typ.Name.Hash.create 8}
  else None


let align_up n ~align = if Int.equal align 0 then n else (n + align - 1) / align * align

let scalar size = Some {size; align= size}

let rec of_typ cache (typ : Typ.t) =
  match typ.desc with
  | Tint ikind ->
      scalar (IntegerWidths.width_of_ikind cache.widths ikind / 8)
  | Tfloat FFloat ->
      scalar 4
  | Tfloat FDouble ->
      scalar 8
  | Tptr _ ->
      scalar 8
  | Tarray {elt; length} -> (
      let open IOption.Let_syntax in
      let* {size; align} = of_typ cache elt in
      match length with
      | None ->
          Some {size= 0; align}
      | Some length ->
          let+ length = IntLit.to_int length in
          {size= size * length; align} )
  | Tstruct name ->
      Option.map (fields_of cache name) ~f:snd
  | Tfloat FLongDouble | Tvoid | Tfun _ | TVar _ ->
      None


(** the fields of the C record [name] with their offsets and sizes, and the layout of the record,
    when the capture proved that the layout follows from the field types; each record is computed
    once per cache *)
and fields_of cache (name : Typ.Name.t) =
  match Typ.Name.Hash.find_opt cache.records name with
  | Some result ->
      result
  | None ->
      (* a record cannot contain itself by value; the entry guards against a malformed tenv *)
      Typ.Name.Hash.replace cache.records name None ;
      let result = compute_fields cache name in
      Typ.Name.Hash.replace cache.records name result ;
      result


and compute_fields cache (name : Typ.Name.t) =
  match name with
  | CStruct _ | CUnion _ -> (
    match Tenv.lookup cache.tenv name with
    | Some ({fields} as struct_) when Struct.has_standard_layout struct_ ->
        let is_union = match name with CUnion _ -> true | _ -> false in
        let open IOption.Let_syntax in
        let+ rev_fields, end_, align =
          List.fold fields
            ~init:(Some ([], 0, 1))
            ~f:(fun acc (field : Struct.field) ->
              let* rev_fields, end_, align = acc in
              let+ ({size= field_size; align= field_align} : t) = of_typ cache field.typ in
              let offset = if is_union then 0 else align_up end_ ~align:field_align in
              ( {field; offset; size= field_size} :: rev_fields
              , Int.max end_ (offset + field_size)
              , Int.max align field_align ) )
        in
        (List.rev rev_fields, {size= align_up end_ ~align; align})
    | _ ->
        None )
  | _ ->
      None

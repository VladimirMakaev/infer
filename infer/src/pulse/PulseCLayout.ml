(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

open! IStd

type t = {size: int; align: int}

(* The rules are those of the LP64 targets (x86-64, AArch64): a scalar is aligned to its size, a
   pointer is 8 bytes, and a record is aligned to its most aligned field. Elsewhere, eg on 32-bit
   targets where an 8-byte scalar may be aligned to 4, nothing is computed. *)
let is_lp64 (widths : IntegerWidths.t) = Int.equal widths.long_width 64

let align_up n ~align = if Int.equal align 0 then n else (n + align - 1) / align * align

let scalar size = Some {size; align= size}

let rec of_typ widths tenv (typ : Typ.t) =
  match typ.desc with
  | Tint ikind ->
      scalar (IntegerWidths.width_of_ikind widths ikind / 8)
  | Tfloat FFloat ->
      scalar 4
  | Tfloat FDouble ->
      scalar 8
  | Tptr _ ->
      scalar 8
  | Tarray {elt; length} -> (
      let open IOption.Let_syntax in
      let* {size; align} = of_typ widths tenv elt in
      match length with
      | None ->
          Some {size= 0; align}
      | Some length ->
          let+ length = IntLit.to_int length in
          {size= size * length; align} )
  | Tstruct name ->
      Option.map (fields_of widths tenv name) ~f:snd
  | Tfloat FLongDouble | Tvoid | Tfun _ | TVar _ ->
      None


(** the fields of the C record [name] with their offsets and sizes, and the layout of the record,
    when the capture proved that the layout follows from the field types *)
and fields_of widths tenv (name : Typ.Name.t) =
  match name with
  | CStruct _ | CUnion _ -> (
    match Tenv.lookup tenv name with
    | Some ({fields} as struct_) when Struct.has_standard_layout struct_ ->
        let is_union = match name with CUnion _ -> true | _ -> false in
        let open IOption.Let_syntax in
        let+ rev_fields, end_, align =
          List.fold fields
            ~init:(Some ([], 0, 1))
            ~f:(fun acc (field : Struct.field) ->
              let* rev_fields, end_, align = acc in
              let+ layout = of_typ widths tenv field.typ in
              let offset = if is_union then 0 else align_up end_ ~align:layout.align in
              ( (field, offset, layout.size) :: rev_fields
              , Int.max end_ (offset + layout.size)
              , Int.max align layout.align ) )
        in
        (List.rev rev_fields, {size= align_up end_ ~align; align})
    | _ ->
        None )
  | _ ->
      None


let fields_of widths tenv name = if is_lp64 widths then fields_of widths tenv name else None

let of_typ widths tenv typ = if is_lp64 widths then of_typ widths tenv typ else None

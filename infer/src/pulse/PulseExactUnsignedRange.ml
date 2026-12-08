(*
 * Copyright (c) Meta Platforms, Inc. and affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

open! IStd
module F = Format
module AbstractValue = PulseAbstractValue

type bound = AbstractValue.t * IntLit.t [@@deriving compare, equal, yojson_of]

type t =
  {kind: Typ.ikind; lower: IntLit.t; upper: IntLit.t; at_most: bound list; at_least: bound list}
[@@deriving compare, equal, yojson_of]

type view = {view_kind: Typ.ikind; value: AbstractValue.t; literal: IntLit.t option}
[@@deriving compare, equal, yojson_of]

let pp_bounds relation f bounds =
  List.iter bounds ~f:(fun (w, k) ->
      if IntLit.iszero k then F.fprintf f " %s%a" relation AbstractValue.pp w
      else F.fprintf f " %s%a+%a" relation AbstractValue.pp w IntLit.pp k )


let pp f {kind; lower; upper; at_most; at_least} =
  F.fprintf f "%s[%a,%a]%a%a" (Typ.ikind_to_string kind) IntLit.pp lower IntLit.pp upper
    (pp_bounds "<=") at_most (pp_bounds ">=") at_least


let pp_view f {view_kind; value; literal} =
  F.fprintf f "%s:%a" (Typ.ikind_to_string view_kind) AbstractValue.pp value ;
  Option.iter literal ~f:(F.fprintf f "=%a" IntLit.pp)


let kind_of_typ (typ : Typ.t) =
  match typ.desc with
  | Tint ((IUChar | IUShort | IUInt | IULong | IULongLong | IU128) as ikind)
    when Language.curr_language_is Clang ->
      Some ikind
  | _ ->
      None


let view_kind_of_typ (typ : Typ.t) =
  match typ.desc with
  | Tint IBool ->
      None
  | Tint ikind when Language.curr_language_is Clang ->
      Some ikind
  | _ ->
      None


let range ikind =
  PulseContext.integer_widths ()
  |> Option.map ~f:(fun widths -> IntegerWidths.range_of_ikind widths ikind)


let contains ~outer ~inner =
  match (range outer, range inner) with
  | Some (lower, upper), Some (lower', upper') ->
      Z.leq lower lower' && Z.geq upper upper'
  | _ ->
      false


let same_range ikind ikind' =
  contains ~outer:ikind ~inner:ikind' && contains ~outer:ikind' ~inner:ikind


let typ_preserves ikind (typ : Typ.t) =
  match typ.desc with
  | Tint IBool ->
      false
  | Tint ikind' ->
      contains ~outer:ikind' ~inner:ikind
  | _ ->
      false


let full kind =
  range kind
  |> Option.map ~f:(fun (lower, upper) ->
      { kind
      ; lower= IntLit.of_big_int lower
      ; upper= IntLit.of_big_int upper
      ; at_most= []
      ; at_least= [] } )


let literal_in kind i =
  match range kind with
  | Some (lower, upper) ->
      let z = IntLit.to_big_int i in
      Z.leq lower z && Z.leq z upper
  | None ->
      false


let lower r = IntLit.to_big_int r.lower

let upper r = IntLit.to_big_int r.upper

let is_empty r = Z.gt (lower r) (upper r)

let at_most z r = if Z.lt z (upper r) then {r with upper= IntLit.of_big_int z} else r

let at_least z r = if Z.gt z (lower r) then {r with lower= IntLit.of_big_int z} else r

let differs_from z r =
  if Z.equal z (lower r) then {r with lower= IntLit.of_big_int (Z.succ z)}
  else if Z.equal z (upper r) then {r with upper= IntLit.of_big_int (Z.pred z)}
  else r


(* a few symbolic bounds are enough for the comparisons a procedure makes on one value, and the
   lists must not grow along a loop *)
let max_bounds = 4

let add_bound bound bounds =
  if List.mem bounds bound ~equal:equal_bound then bounds
  else List.take (bound :: bounds) max_bounds


let add_at_most bound r =
  let at_most = add_bound bound r.at_most in
  if phys_equal at_most r.at_most then r else {r with at_most}


let add_at_least bound r =
  let at_least = add_bound bound r.at_least in
  if phys_equal at_least r.at_least then r else {r with at_least}


let meet r r' =
  at_most (upper r') r
  |> at_least (lower r')
  |> fun r ->
  {r with at_most= List.fold r'.at_most ~init:r.at_most ~f:(Fn.flip add_bound)}
  |> fun r -> {r with at_least= List.fold r'.at_least ~init:r.at_least ~f:(Fn.flip add_bound)}


let hull ~kind r r' =
  { kind
  ; lower= IntLit.of_big_int (Z.min (lower r) (lower r'))
  ; upper= IntLit.of_big_int (Z.max (upper r) (upper r'))
  ; at_most= []
  ; at_least= [] }


let wider ikind1 ikind2 =
  if contains ~outer:ikind1 ~inner:ikind2 then Some ikind1
  else if contains ~outer:ikind2 ~inner:ikind1 then Some ikind2
  else None

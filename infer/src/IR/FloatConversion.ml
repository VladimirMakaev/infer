(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

open! IStd

type t = ToFloating of Typ.fkind | ToIntegral [@@deriving compare]

let equal = [%compare.equal: t]

(** an IEEE 754 binary format: bits of the significand, smallest and largest normal exponents *)
type format = {precision: int; emin: int; emax: int}

let binary32 = {precision= 24; emin= -126; emax= 127}

let binary64 = {precision= 53; emin= -1022; emax= 1023}

type direction = Down | Up

let pow2 k = Z.shift_left Z.one k

(** [q], positive, rounded in [direction] to a value of [format]; [None] for an infinity *)
let round_positive {precision; emin; emax} direction q =
  let num = Q.num q and den = Q.den q in
  (* [2^e <= q < 2^(e+1)] *)
  let e =
    let e = Z.numbits num - Z.numbits den in
    if Z.lt (Z.shift_left num (Int.max 0 (-e))) (Z.shift_left den (Int.max 0 e)) then e - 1 else e
  in
  (* the value of the last bit of the significand, smaller for subnormal values *)
  let k = Int.max (e - precision + 1) (emin - precision + 1) in
  (* [q = num' / den'] in units of [2^k] *)
  let num' = Z.shift_left num (Int.max 0 (-k)) and den' = Z.shift_left den (Int.max 0 k) in
  let m, r = Z.div_rem num' den' in
  let m = match direction with Down -> m | Up -> if Z.equal r Z.zero then m else Z.succ m in
  let rounded = if k >= 0 then Q.of_bigint (Z.shift_left m k) else Q.make m (pow2 (-k)) in
  let largest = Q.of_bigint (Z.shift_left (Z.pred (pow2 precision)) (emax - precision + 1)) in
  if Q.leq rounded largest then Some rounded
  else match direction with Down -> Some largest | Up -> None


let round format direction q =
  match Q.classify q with
  | ZERO ->
      Some q
  | NZERO ->
      if Q.sign q > 0 then round_positive format direction q
      else
        let opposite = match direction with Down -> Up | Up -> Down in
        round_positive format opposite (Q.neg q) |> Option.map ~f:Q.neg
  | INF | MINF | UNDEF ->
      None


let format_of_fkind (fkind : Typ.fkind) =
  match fkind with FFloat -> Some binary32 | FDouble -> Some binary64 | FLongDouble -> None


let roundings fkind q =
  let open IOption.Let_syntax in
  let* format = format_of_fkind fkind in
  let* down = round format Down q in
  let+ up = round format Up q in
  (down, up)


let truncate q = Q.of_bigint (Z.div (Q.num q) (Q.den q))

let is_integer q = Z.equal (Q.den q) Z.one

let bound_above conversion ~strict c =
  match conversion with
  | ToFloating fkind ->
      Option.map (roundings fkind c) ~f:fst
  | ToIntegral ->
      (* the truncations of the values above [c]: above [-1], they are at least [0] *)
      if strict && is_integer c && Q.sign c < 0 then Some (Q.add c Q.one) else Some (truncate c)


let bound_below conversion ~strict c =
  match conversion with
  | ToFloating fkind ->
      Option.map (roundings fkind c) ~f:snd
  | ToIntegral ->
      if strict && is_integer c && Q.sign c > 0 then Some (Q.sub c Q.one) else Some (truncate c)


let is_exact integer_widths ikind fkind =
  match format_of_fkind fkind with
  | Some {precision} ->
      (* every integer of magnitude at most [2^precision] is a value of the floating type *)
      let lower, upper = IntegerWidths.range_of_ikind integer_widths ikind in
      let bound = pow2 precision in
      Z.(leq upper bound && leq (neg lower) bound)
  | None ->
      false


let is_widening (from : Typ.fkind) (to_ : Typ.fkind) =
  match (from, to_) with
  | FFloat, _ | FDouble, (FDouble | FLongDouble) | FLongDouble, FLongDouble ->
      true
  | FDouble, FFloat | FLongDouble, (FFloat | FDouble) ->
      false

(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

open! IStd
module F = Format
module C = SummaryExportCommon
module J = Jsonsummary_t
module S = Jsonsummary_j
open PulseBasicInterface
open PulseDomainInterface
module Phi = PulseFormula.Formula
module Term = PulseFormulaTerm
module Atom = PulseFormulaAtom
module LinArith = PulseFormulaLinArit
module VMap = AbstractValue.Map
module VSet = AbstractValue.Set

module VTbl = Stdlib.Hashtbl.Make (struct
  type t = AbstractValue.t

  let equal = AbstractValue.equal

  let hash = AbstractValue.hash
end)

let find_all tbl v = VTbl.find_all tbl v

(* "section N" below refers to the format's specification, website/docs/summary-export.md *)

let unexportable = C.unexportable

(** {2 Raw order}

    Nothing in the export may depend on Pulse's raw value ids. Every list of values is ordered
    through [raw_compare] before structural sorting, and every list of edges through [raw_list], so
    that a test can reverse both ([--summary-export-reverse-raw-order]) and check that the output
    does not change. *)

(* set by [Testing.with_raw_order_reversed], so that a unit test can reverse the raw order within
   one process *)
let raw_order_reversed_in_test = ref false

let raw_order_reversed () = Config.summary_export_reverse_raw_order || !raw_order_reversed_in_test

let raw_compare v1 v2 =
  if raw_order_reversed () then AbstractValue.compare v2 v1 else AbstractValue.compare v1 v2


let raw_elements set = VSet.elements set |> List.sort ~compare:raw_compare

let raw_list l = if raw_order_reversed () then List.rev l else l

(** {2 Terms and atoms} *)

let z_str = Z.to_string

let const_term (q : Q.t) : J.term =
  if Z.equal (Q.den q) Z.one then {C.empty_term with int= Some (z_str (Q.num q))}
  else unexportable "rational"


let lcm a b = Z.(div (abs (a * b)) (gcd a b))

(* linear terms are sorted by the JCS of each [coefficient, term] pair, keeping duplicates *)
let sort_lin_terms terms =
  List.filter terms ~f:(fun (c, _) -> not (String.equal c "0"))
  |> List.map ~f:(fun ct -> (C.jcs (S.string_of_lin_term S.write_term ct), ct))
  |> List.sort ~compare:(fun (k1, _) (k2, _) -> String.compare k1 k2)
  |> List.map ~f:snd


(** [(sum of c * name v) + k], with integer coefficients *)
let linear_term ~name (coeffs : (AbstractValue.t * Q.t) list) (k : Q.t) : J.term =
  let coeffs = List.filter coeffs ~f:(fun (_, c) -> not (Q.equal c Q.zero)) in
  let den = List.fold coeffs ~init:(Q.den k) ~f:(fun acc (_, c) -> lcm acc (Q.den c)) in
  match coeffs with
  | [] ->
      const_term k
  | [(v, c)] when Q.equal c Q.one && Q.equal k Q.zero ->
      name v
  | _ ->
      if not (Z.equal den Z.one) then unexportable "rational" ;
      let terms = List.map coeffs ~f:(fun (v, c) -> (z_str (Q.num c), name v)) |> sort_lin_terms in
      {C.empty_term with lin= Some {J.k= z_str (Q.num k); terms}}


let linarith_parts (l : LinArith.t) =
  (LinArith.fold l ~init:[] ~f:(fun acc (v, c) -> (v, c) :: acc), LinArith.get_constant_part l)


(** the two operands of a commutative operator in JCS order: Pulse orients them by its raw ids
    (section 12.2) *)
let commutative (a, b) =
  if String.compare (C.jcs (S.string_of_term a)) (C.jcs (S.string_of_term b)) <= 0 then (a, b)
  else (b, a)


let rec term ~name (t : Term.t) : J.term =
  let bin x y = (term ~name x, term ~name y) in
  let comm x y = commutative (bin x y) in
  match t with
  | Const q ->
      const_term q
  | Var v ->
      name v
  | Linear l ->
      let coeffs, k = linarith_parts l in
      linear_term ~name coeffs k
  | Add (x, y) ->
      { C.empty_term with
        lin= Some {J.k= "0"; terms= sort_lin_terms [("1", term ~name x); ("1", term ~name y)]} }
  | Minus x ->
      {C.empty_term with lin= Some {J.k= "0"; terms= [("-1", term ~name x)]}}
  | Mult (x, y) ->
      {C.empty_term with mul= Some (comm x y)}
  | DivI (x, y) ->
      {C.empty_term with div= Some (bin x y)}
  | Mod (x, y) ->
      {C.empty_term with rem= Some (bin x y)}
  | BitAnd (x, y) ->
      {C.empty_term with band= Some (comm x y)}
  | BitOr (x, y) ->
      {C.empty_term with bor= Some (comm x y)}
  | BitXor (x, y) ->
      {C.empty_term with bxor= Some (comm x y)}
  | BitNot x ->
      {C.empty_term with bnot= Some (term ~name x)}
  | BitShiftLeft (x, y) ->
      {C.empty_term with shl= Some (bin x y)}
  | BitShiftRight (x, y) ->
      {C.empty_term with shr= Some (bin x y)}
  | LessThan (x, y) ->
      {C.empty_term with lt= Some (bin x y)}
  | LessEqual (x, y) ->
      {C.empty_term with le= Some (bin x y)}
  | Equal (x, y) ->
      {C.empty_term with eq= Some (comm x y)}
  | NotEqual (x, y) ->
      {C.empty_term with ne= Some (comm x y)}
  | And (x, y) ->
      {C.empty_term with and_= Some (comm x y)}
  | Or (x, y) ->
      {C.empty_term with or_= Some (comm x y)}
  | Not x ->
      {C.empty_term with not= Some (term ~name x)}
  | FunctionApplication {f= Procname pname; actuals} ->
      {C.empty_term with app= Some (Procname.to_string pname, List.map actuals ~f:(term ~name))}
  | FunctionApplication {f= NonNullResult pname; actuals} ->
      (* an uninterpreted function too, named so that no procedure has its name and two overloads
         do not share one *)
      { C.empty_term with
        app= Some ("nonnull " ^ Procname.to_unique_id pname, List.map actuals ~f:(term ~name)) }
  | FunctionApplication {f; actuals} ->
      {C.empty_term with app_fn= Some (term ~name f, List.map actuals ~f:(term ~name))}
  | DivF _ ->
      unexportable "float_division"
  | String _ | StringConcat _ ->
      unexportable "string"
  | Procname _ | NonNullResult _ ->
      unexportable "procedure_value"
  | IsInstanceOf _ ->
      unexportable "instanceof"
  | IsInt _ ->
      unexportable "nested_int_kind"
  | Opaque _ ->
      (* a value this base's Pulse keeps but does not compute (numeric representation limits, an
         operand outside Int64): writing the payload would apply section 7.1's rules, under which
         such an atom is false, so the export would be stronger than the path *)
      unexportable "opaque"


let lin_side (t : Term.t) =
  match t with
  | Var v ->
      Some ([(v, Q.one)], Q.zero)
  | Const q ->
      Some ([], q)
  | Linear l ->
      Some (linarith_parts l)
  | _ ->
      None


(** a constraint of the path condition, kept in Pulse's values until values are numbered *)
type fact = Atom of Atom.t | Kind of Term.t * Typ.ikind [@@deriving compare]

(** a fact's size for the work bound (section 12.3): its terms, and the bits of its coefficients and
    constants; it does not depend on Pulse's ids or on the order it keeps variables in *)
let fact_size fact =
  let qbits q = Z.numbits (Q.num q) + Z.numbits (Q.den q) in
  let rec term_size (t : Term.t) =
    let own =
      match t with
      | Const q ->
          1 + qbits q
      | Linear l ->
          let vs, k = linarith_parts l in
          1 + qbits k + List.fold vs ~init:0 ~f:(fun acc (_, c) -> acc + 1 + qbits c)
      | String str ->
          1 + String.length str
      | _ ->
          1
    in
    Term.fold_map_direct_subterms t ~init:own ~f:(fun acc t' -> (acc + term_size t', t')) |> fst
  in
  match fact with
  | Atom a ->
      Atom.fold_terms a ~init:1 ~f:(fun acc t -> acc + term_size t)
  | Kind (t, _) ->
      1 + term_size t


let atom ~name (a : Atom.t) : J.atom =
  let mk op l r =
    match op with
    | `Eq ->
        {C.empty_atom with eq= Some (commutative (l, r))}
    | `Ne ->
        {C.empty_atom with ne= Some (commutative (l, r))}
    | `Lt ->
        {C.empty_atom with lt= Some (l, r)}
    | `Le ->
        {C.empty_atom with le= Some (l, r)}
  in
  let op, l, r =
    match a with
    | Equal (l, r) ->
        (`Eq, l, r)
    | NotEqual (l, r) ->
        (`Ne, l, r)
    | LessThan (l, r) ->
        (`Lt, l, r)
    | LessEqual (l, r) ->
        (`Le, l, r)
  in
  match (lin_side l, lin_side r) with
  | Some (cl, kl), Some (cr, kr) when match op with `Eq | `Ne -> true | `Lt | `Le -> false -> (
      (* an equation or disequation as a primitive affine row: the terms on one side with integer
         coefficients of gcd 1 and the sign of the term whose name comes first made positive, the
         constant on the other, the two sides in JCS order. Pulse solves a linear equality for the
         variable its raw ids pick, so [x = 3 - y] and [y = 3 - x] are written alike (section
         12.4). *)
      (* a value written as its constant joins the constant *)
      let constant v =
        match (name v : J.term) with {int= Some q} -> Some (Q.of_string q) | _ -> None
      in
      let terms, folded =
        List.partition_map
          (cl @ List.map cr ~f:(fun (v, c) -> (v, Q.neg c)))
          ~f:(fun (v, c) ->
            match constant v with Some q -> Second (Q.mul c q) | None -> First (v, c) )
      in
      let coeffs =
        List.fold terms ~init:[] ~f:(fun acc (v, c) ->
            match List.Assoc.find acc ~equal:AbstractValue.equal v with
            | Some c' ->
                List.Assoc.add acc ~equal:AbstractValue.equal v (Q.add c c')
            | None ->
                (v, c) :: acc )
        |> List.filter ~f:(fun (_, c) -> not (Q.equal c Q.zero))
      in
      let k = List.fold folded ~init:(Q.sub kr kl) ~f:Q.sub in
      match coeffs with
      | [] ->
          mk op (const_term kl) (const_term kr)
      | _ ->
          let den = List.fold coeffs ~init:(Q.den k) ~f:(fun acc (_, c) -> lcm acc (Q.den c)) in
          let scaled q = Q.mul q (Q.of_bigint den) in
          let gcd =
            List.fold coeffs
              ~init:(Q.num (scaled k))
              ~f:(fun acc (_, c) -> Z.gcd acc (Q.num (scaled c)))
          in
          let primitive q = Q.div (scaled q) (Q.of_bigint gcd) in
          let named =
            List.map coeffs ~f:(fun (v, c) -> (C.jcs (S.string_of_term (name v)), (v, primitive c)))
            |> List.sort ~compare:(fun (n1, _) (n2, _) -> String.compare n1 n2)
          in
          let sign =
            match named with (_, (_, c)) :: _ when Q.lt c Q.zero -> Q.minus_one | _ -> Q.one
          in
          mk op
            (linear_term ~name (List.map named ~f:(fun (_, (v, c)) -> (v, Q.mul sign c))) Q.zero)
            (const_term (Q.mul sign (primitive k))) )
  | Some (cl, kl), Some (cr, kr) ->
      (* scaling both sides by a positive integer is exact over the rationals (section 7.1) *)
      let den =
        List.fold (cl @ cr)
          ~init:(lcm (Q.den kl) (Q.den kr))
          ~f:(fun acc (_, c) -> lcm acc (Q.den c))
      in
      let scale = List.map ~f:(fun (v, c) -> (v, Q.mul c (Q.of_bigint den))) in
      mk op
        (linear_term ~name (scale cl) (Q.mul kl (Q.of_bigint den)))
        (linear_term ~name (scale cr) (Q.mul kr (Q.of_bigint den)))
  | _ ->
      mk op (term ~name l) (term ~name r)


(** {2 Systems of linear equalities (section 12.4)} *)

(** [sum of c * v = k], over the values not written as constants *)
type row = {coeffs: Q.t VMap.t; k: Q.t}

let row_is_zero r = VMap.is_empty r.coeffs

let row_is_null r = row_is_zero r && Q.equal r.k Q.zero

(** for the tests only: the work the reductions do, each rational operation weighed by the product
    of its operands' sizes in 64-bit words (section 12.3's work units are checked against it) *)
let counted_work : int ref option ref = ref None

(** for the tests only: the most bits of a numerator or denominator an operation met *)
let widest_operand = ref 0

let words q = 1 + ((Z.numbits (Q.num q) + Z.numbits (Q.den q)) / 64)

(** work units add up without overflow: past [max_int] they stay there *)
let ( +| ) a b = if a > Int.max_value - b then Int.max_value else a + b

let count a b =
  match !counted_work with
  | Some n ->
      n := !n + (words a * words b) ;
      List.iter [a; b] ~f:(fun q ->
          widest_operand := max !widest_operand (max (Z.numbits (Q.num q)) (Z.numbits (Q.den q))) )
  | None ->
      ()


let row_scale c r =
  let mul x =
    count c x ;
    Q.mul c x
  in
  {coeffs= VMap.map mul r.coeffs; k= mul r.k}


let row_sub r1 r2 =
  let sub a b =
    count a b ;
    Q.sub a b
  in
  { coeffs=
      VMap.merge
        (fun _ c1 c2 ->
          let c = sub (Option.value c1 ~default:Q.zero) (Option.value c2 ~default:Q.zero) in
          if Q.equal c Q.zero then None else Some c )
        r1.coeffs r2.coeffs
  ; k= sub r1.k r2.k }


let row_coeff r v = VMap.find_opt v r.coeffs |> Option.value ~default:Q.zero

(** a row multiplied by the least common multiple of its denominators: integer entries, the same
    equation *)
let row_cleared r =
  let lcm acc q =
    count (Q.of_bigint acc) (Q.of_bigint (Q.den q)) ;
    Z.lcm acc (Q.den q)
  in
  let m = VMap.fold (fun _ c acc -> lcm acc c) r.coeffs (lcm Z.one r.k) in
  if Z.equal m Z.one then r else row_scale (Q.of_bigint m) r


(** the linear equality a fact states, if it states one between two linear sides: the values written
    as constants ([consts]) are folded into the constant *)
let row_of_fact ~consts fact =
  match fact with
  | Atom (Equal (l, r)) -> (
    match (lin_side l, lin_side r) with
    | Some (cl, kl), Some (cr, kr) ->
        let row =
          List.fold
            (cl @ List.map cr ~f:(fun (v, c) -> (v, Q.neg c)))
            ~init:
              ( count kr kl ;
                {coeffs= VMap.empty; k= Q.sub kr kl} )
            ~f:(fun row (v, c) ->
              match VMap.find_opt v consts with
              | Some q ->
                  count c q ;
                  let cq = Q.mul c q in
                  count row.k cq ;
                  {row with k= Q.sub row.k cq}
              | None ->
                  row_sub row {coeffs= VMap.singleton v (Q.neg c); k= Q.zero} )
        in
        if row_is_zero row then None else Some row
    | _ ->
        None )
  | Atom (NotEqual _ | LessThan _ | LessEqual _) | Kind _ ->
      None


(** the reduced row echelon form of [rows] with the values in the order [key] gives them, and the
    constant as the last column: unique for the row space and the order, whatever basis Pulse keeps
    the system in. (A row with no value, [0 = c], occurs only in projections: it becomes [0 = 1] and
    clears the constant of the other rows.) *)
let rref ~key rows =
  let vars =
    List.fold rows ~init:VSet.empty ~f:(fun acc r ->
        VMap.fold (fun v _ acc -> VSet.add v acc) r.coeffs acc )
    |> VSet.elements
    |> List.map ~f:(fun v -> (key v, v))
    |> List.sort ~compare:(fun (k1, v1) (k2, v2) ->
        match String.compare k1 k2 with 0 -> raw_compare v1 v2 | c -> c )
    |> List.map ~f:snd
  in
  let eliminate v pivot r =
    let c = row_coeff r v in
    if Q.equal c Q.zero then r else row_sub r (row_scale c pivot)
  in
  let pivots, remaining =
    List.fold vars ~init:([], rows) ~f:(fun (pivots, remaining) v ->
        match List.findi remaining ~f:(fun _ r -> not (Q.equal (row_coeff r v) Q.zero)) with
        | None ->
            (pivots, remaining)
        | Some (i, r) ->
            let c = row_coeff r v in
            count c c ;
            let pivot = row_scale (Q.inv c) r in
            let remaining =
              List.filteri remaining ~f:(fun j _ -> not (Int.equal i j))
              |> List.map ~f:(eliminate v pivot)
              |> List.filter ~f:(fun r -> not (row_is_null r))
            in
            (List.map pivots ~f:(eliminate v pivot) @ [pivot], remaining) )
  in
  if List.exists remaining ~f:(fun r -> not (row_is_null r)) then
    List.map pivots ~f:(fun r -> {r with k= Q.zero}) @ [{coeffs= VMap.empty; k= Q.one}]
  else pivots


(** the rows grouped by shared values (the components of the rows: a reduction never joins two), in
    the order of their first rows, and the rows with no value *)
let row_groups rows =
  let parent = VTbl.create 16 in
  let rec find v =
    match VTbl.find_opt parent v with
    | Some p when not (AbstractValue.equal p v) ->
        let r = find p in
        VTbl.replace parent v r ;
        r
    | _ ->
        v
  in
  let union a b =
    let ra = find a and rb = find b in
    if not (AbstractValue.equal ra rb) then VTbl.replace parent ra rb
  in
  List.iter rows ~f:(fun row ->
      match VMap.min_binding_opt row.coeffs with
      | None ->
          ()
      | Some (v0, _) ->
          VMap.iter (fun v _ -> union v0 v) row.coeffs ) ;
  let groups = VTbl.create 16 and order = ref [] and constant = ref [] in
  List.iter rows ~f:(fun row ->
      match VMap.min_binding_opt row.coeffs with
      | None ->
          constant := row :: !constant
      | Some (v0, _) ->
          let r = find v0 in
          if not (VTbl.mem groups r) then order := r :: !order ;
          VTbl.add groups r row ) ;
  (List.rev_map !order ~f:(fun r -> List.rev (VTbl.find_all groups r)), List.rev !constant)


(** a number of the facts wider than this many bits, in its numerator or denominator, keeps the
    whole disjunct in the analysis's order before any arithmetic is done on it (section 12.3) *)
let input_too_wide ~max_bits ~consts facts =
  let wide q = Z.numbits (Q.num q) > max_bits || Z.numbits (Q.den q) > max_bits in
  let rec term_wide (t : Term.t) =
    ( match t with
      | Const q ->
          wide q
      | Linear l ->
          let vs, k = linarith_parts l in
          wide k || List.exists vs ~f:(fun (_, c) -> wide c)
      | _ ->
          false )
    || Term.fold_map_direct_subterms t ~init:false ~f:(fun acc t' -> (acc || term_wide t', t'))
       |> fst
  in
  (* reading an equality into a row adds and multiplies its numbers (and the constants of the values
     written as constants) and clears its denominators: no number it meets has more bits than all of
     them together *)
  let bits q = Z.numbits (Q.num q) + Z.numbits (Q.den q) in
  let equality_too_wide = function
    | Atom (Equal (l, r)) -> (
      match (lin_side l, lin_side r) with
      | Some (cl, kl), Some (cr, kr) ->
          List.fold (cl @ cr)
            ~init:(bits kl + bits kr)
            ~f:(fun acc (v, c) ->
              acc + bits c + (VMap.find_opt v consts |> Option.value_map ~default:0 ~f:bits) )
          > max_bits
      | _ ->
          false )
    | _ ->
        false
  in
  VMap.exists (fun _ q -> wide q) consts
  || List.exists facts ~f:(fun fact ->
      equality_too_wide fact
      ||
      match fact with
      | Atom a ->
          Atom.fold_terms a ~init:false ~f:(fun acc t -> acc || term_wide t)
      | Kind (t, _) ->
          term_wide t )


(** the equality rows of the facts, read once for the gates, the work charged before the search, the
    search and the file *)
type row_reading =
  { cleared: row list  (** every equality row, cleared of its denominators *)
  ; others: fact list  (** the other facts *)
  ; max_vars: int  (** the most values of a component of the rows (joined by shared values) *)
  ; max_rows: int  (** the most rows of such a component *)
  ; max_hadamard: int  (** the most Hadamard bits of such a component *)
  ; hadamard_of: AbstractValue.t -> int  (** the Hadamard bits of a value's component *)
  ; components: (int * int * int) list  (** each component's values, rows and Hadamard bits *)
  ; reading: int
        (** the work of reading them, whatever they hold: for each equality, (terms + 2)^2 times
            (the words of its numbers + 1)^2, times 8 (building the row, its denominators' lcm, the
            clearing) *) }

let read_rows ~consts facts =
  let rows, others, reading =
    List.fold facts ~init:([], [], 0) ~f:(fun (rows, others, reading) fact ->
        match row_of_fact ~consts fact with
        | None ->
            (rows, fact :: others, reading)
        | Some row ->
            let terms, words_in =
              match fact with
              | Atom (Equal (l, r)) ->
                  let parts t =
                    match lin_side t with Some (vs, k) -> (vs, k) | None -> ([], Q.zero)
                  in
                  let vl, kl = parts l and vr, kr = parts r in
                  let vs = vl @ vr in
                  ( List.length vs
                  , words kl + words kr
                    + List.fold vs ~init:0 ~f:(fun acc (v, c) ->
                        acc + words c
                        + (VMap.find_opt v consts |> Option.value_map ~default:0 ~f:words) ) )
              | _ ->
                  (0, 0)
            in
            let m = terms + 2 and w = words_in + 1 in
            (row_cleared row :: rows, others, reading +| (8 * m * m * w * w)) )
  in
  let rows = List.rev rows and others = List.rev others in
  let parent = VTbl.create 16 in
  let rec find v =
    match VTbl.find_opt parent v with
    | Some p when not (AbstractValue.equal p v) ->
        let r = find p in
        VTbl.replace parent v r ;
        r
    | _ ->
        v
  in
  let union a b =
    let ra = find a and rb = find b in
    if not (AbstractValue.equal ra rb) then VTbl.replace parent ra rb
  in
  List.iter rows ~f:(fun row ->
      match VMap.min_binding_opt row.coeffs with
      | None ->
          ()
      | Some (v0, _) ->
          VMap.iter (fun v _ -> union v0 v) row.coeffs ) ;
  let vars = VTbl.create 16 and nrows = VTbl.create 16 and hadamard = VTbl.create 16 in
  (* a bound of the bits of every minor of a component's rows, all integers now (Hadamard): each row
     adds the bits of its largest entry and half the bits of its length *)
  List.iter rows ~f:(fun row ->
      match VMap.min_binding_opt row.coeffs with
      | None ->
          ()
      | Some (v0, _) ->
          let r = find v0 in
          VTbl.replace nrows r (1 + (VTbl.find_opt nrows r |> Option.value ~default:0)) ;
          VMap.iter (fun v _ -> VTbl.replace vars v r) row.coeffs ;
          let top =
            VMap.fold
              (fun _ c m -> max m (Z.numbits (Q.num c)))
              row.coeffs
              (Z.numbits (Q.num row.k))
          in
          let len = 1 + VMap.cardinal row.coeffs in
          let row_bits = top + ((Z.numbits (Z.of_int len) + 1) / 2) + 1 in
          VTbl.replace hadamard r (row_bits + (VTbl.find_opt hadamard r |> Option.value ~default:0)) ) ;
  let size = VTbl.create 16 in
  VTbl.iter
    (fun _ r -> VTbl.replace size r (1 + (VTbl.find_opt size r |> Option.value ~default:0)))
    vars ;
  let get tbl r = VTbl.find_opt tbl r |> Option.value ~default:0 in
  { cleared= rows
  ; others
  ; max_vars= VTbl.fold (fun _ n m -> max m n) size 0
  ; max_rows= VTbl.fold (fun _ n m -> max m n) nrows 0
  ; max_hadamard= VTbl.fold (fun _ n m -> max m n) hadamard 0
  ; hadamard_of= (fun v -> match VTbl.find_opt vars v with Some r -> get hadamard r | None -> 0)
  ; components= VTbl.fold (fun r n acc -> (n, get nrows r, get hadamard r) :: acc) size []
  ; reading }


(** the systems of the path condition: the linear equalities between linear sides, as the blocks of
    their row space (a block's values occur in no other block's rows; the blocks do not depend on
    the basis), each given by its rows. The other facts are returned apart. *)
let linear_systems_of reading =
  let rows = reading.cleared and others = reading.others in
  (* the reduced form of a direct sum is the union of the reduced forms of its summands: each
     component of the rows is reduced alone, so a reduction costs its component's size, not the
     whole system's; an inconsistent component, or a row 0 = c with c <> 0, makes the whole system
     0 = 1 as a reduction of all the rows together would *)
  let groups, constant = row_groups rows in
  (* the rows are cleared of their denominators (read_rows): the reduced form of a row space is the
     same for every basis of it, and integer rows keep every number within the Hadamard bound *)
  let reduced = List.map groups ~f:(fun rows -> rref ~key:(fun _ -> "") rows) in
  let inconsistent =
    List.exists constant ~f:(fun row -> not (row_is_null row))
    || List.exists reduced ~f:(List.exists ~f:(fun row -> VMap.is_empty row.coeffs))
  in
  let blocks_of reduced =
    List.fold reduced ~init:[] ~f:(fun blocks row ->
        let vars = VMap.fold (fun v _ acc -> VSet.add v acc) row.coeffs VSet.empty in
        let joined, apart =
          List.partition_tf blocks ~f:(fun (bvars, _) ->
              not (VSet.is_empty (VSet.inter bvars vars)) )
        in
        List.fold joined ~init:(vars, [row]) ~f:(fun (vs, rs) (bvs, brs) ->
            (VSet.union vs bvs, brs @ rs) )
        :: apart )
  in
  let blocks =
    if inconsistent then
      List.concat_map reduced ~f:(fun part ->
          List.filter_map part ~f:(fun row ->
              if VMap.is_empty row.coeffs then None else Some {row with k= Q.zero} )
          |> blocks_of )
      @ [(VSet.empty, [{coeffs= VMap.empty; k= Q.one}])]
    else List.concat_map reduced ~f:blocks_of
  in
  (blocks, others)


let linear_systems ~consts facts = linear_systems_of (read_rows ~consts facts)

(** a system's rows as atoms, reduced with the values in the order of their names: the same atoms
    for the same row space, so the same output whatever basis Pulse keeps it in *)
let rec system_atoms ~name rows =
  (* a value's name is an id or a constant: its serialization is already the JCS one *)
  let key v = S.string_of_term (name v) in
  reduced_atoms ~name (rref ~key rows)


(** reduced rows as atoms, each with integer coefficients of gcd 1 *)
and reduced_atoms ~name reduced =
  List.map reduced ~f:(fun row ->
      let den = VMap.fold (fun _ c acc -> lcm acc (Q.den c)) row.coeffs (Q.den row.k) in
      let scaled q = Q.mul q (Q.of_bigint den) in
      let gcd =
        VMap.fold (fun _ c acc -> Z.gcd acc (Q.num (scaled c))) row.coeffs (Q.num (scaled row.k))
      in
      let primitive q = Q.div (scaled q) (Q.of_bigint gcd) in
      (* the pivot, the first value in the order, has coefficient 1 before scaling: positive *)
      let lhs =
        linear_term ~name
          (VMap.bindings row.coeffs |> List.map ~f:(fun (v, c) -> (v, primitive c)))
          Q.zero
      in
      {C.empty_atom with eq= Some (commutative (lhs, const_term (primitive row.k)))} )


let rec term_vars acc (t : Term.t) =
  match t with
  | Var v ->
      VSet.add v acc
  | Const _ | String _ | Procname _ | NonNullResult _ ->
      acc
  | Linear l ->
      List.fold (fst (linarith_parts l)) ~init:acc ~f:(fun acc (v, _) -> VSet.add v acc)
  | Minus x | BitNot x | Not x | IsInt (x, _) | Opaque x ->
      (* the values in an opaque payload are this base's Pulse's own values: its variable folds and
         substitutions visit them *)
      term_vars acc x
  | IsInstanceOf {var} ->
      VSet.add var acc
  | FunctionApplication {f; actuals} ->
      List.fold actuals ~init:(term_vars acc f) ~f:term_vars
  | Add (x, y)
  | LessThan (x, y)
  | LessEqual (x, y)
  | Equal (x, y)
  | NotEqual (x, y)
  | Mult (x, y)
  | DivI (x, y)
  | DivF (x, y)
  | And (x, y)
  | Or (x, y)
  | Mod (x, y)
  | BitAnd (x, y)
  | BitOr (x, y)
  | BitShiftLeft (x, y)
  | BitShiftRight (x, y)
  | BitXor (x, y)
  | StringConcat (x, y) ->
      term_vars (term_vars acc x) y


let fact_vars acc = function
  | Atom (Equal (x, y) | NotEqual (x, y) | LessThan (x, y) | LessEqual (x, y)) ->
      term_vars (term_vars acc x) y
  | Kind (t, _) ->
      term_vars acc t


(** a value is an integer when all the values a rule lists are (sections 7.1 and 12.4) *)
type integral_rule = {target: AbstractValue.t; sources: AbstractValue.t list}

(** an integer-valued operation of Pulse's terms *)
let integral_term_sources (t : Term.t) =
  match t with
  | DivI _
  | Mod _
  | BitAnd _
  | BitOr _
  | BitXor _
  | BitNot _
  | BitShiftLeft _
  | BitShiftRight _
  | LessThan _
  | LessEqual _
  | Equal _
  | NotEqual _
  | And _
  | Or _
  | Not _ ->
      Some []
  | Const q when Z.equal (Q.den q) Z.one ->
      Some []
  | Mult _ | Add _ | Minus _ | Var _ ->
      Some (VSet.elements (term_vars VSet.empty t))
  | Linear l ->
      let coeffs, k = linarith_parts l in
      if Z.equal (Q.den k) Z.one && List.for_all coeffs ~f:(fun (_, c) -> Z.equal (Q.den c) Z.one)
      then Some (List.map coeffs ~f:fst)
      else None
  | _ ->
      None


(** the integrality rules of a linear equation [sum c.v + k = 0]: scaled to integer coefficients,
    each value is an integer when the others are and its coefficient divides every other coefficient
    and the constant *)
let equation_rules (coeffs : (AbstractValue.t * Q.t) list) (k : Q.t) =
  let den = List.fold coeffs ~init:(Q.den k) ~f:(fun acc (_, c) -> lcm acc (Q.den c)) in
  let scale q = Q.num (Q.mul q (Q.of_bigint den)) in
  let coeffs =
    List.map coeffs ~f:(fun (v, c) -> (v, scale c))
    |> List.filter ~f:(fun (_, c) -> not (Z.equal c Z.zero))
  in
  let k = scale k in
  let divides c z = Z.equal (Z.rem z c) Z.zero in
  List.filter_map coeffs ~f:(fun (y, c) ->
      let others = List.filter coeffs ~f:(fun (y', _) -> not (AbstractValue.equal y y')) in
      if divides c k && List.for_all others ~f:(fun (_, c') -> divides c c') then
        Some {target= y; sources= List.map others ~f:fst}
      else None )


(** [x = l] *)
let linear_rules x (l : LinArith.t) =
  let coeffs, k = linarith_parts l in
  equation_rules ((x, Q.minus_one) :: coeffs) k


(** an atom [l1 = l2] between linear sides *)
let equality_rules (a : Atom.t) =
  match a with
  | Equal (l, r) -> (
    match (lin_side l, lin_side r) with
    | Some (cl, kl), Some (cr, kr) ->
        equation_rules (cl @ List.map cr ~f:(fun (v, c) -> (v, Q.neg c))) (Q.sub kl kr)
    | _ ->
        [] )
  | _ ->
      []


(** [l] is an integer: each of its values is one when the others are and its coefficient divides the
    rest *)
let integral_combination_rules (l : LinArith.t) =
  let coeffs, k = linarith_parts l in
  let integer q = Z.equal (Q.den q) Z.one in
  List.filter_map coeffs ~f:(fun (y, c) ->
      let inv = Q.inv c in
      let others = List.filter coeffs ~f:(fun (y', _) -> not (AbstractValue.equal y y')) in
      if
        integer inv
        && integer (Q.mul k inv)
        && List.for_all others ~f:(fun (_, c') -> integer (Q.mul c' inv))
      then Some {target= y; sources= List.map others ~f:fst}
      else None )


(** the value operands of C's integer-only operations (division, remainder, bitwise) are integers *)
let rec integer_operand_rules ~rule (t : Term.t) =
  let operand (x : Term.t) = match x with Var v -> rule {target= v; sources= []} | _ -> () in
  match t with
  | DivI (x, y)
  | Mod (x, y)
  | BitAnd (x, y)
  | BitOr (x, y)
  | BitXor (x, y)
  | BitShiftLeft (x, y)
  | BitShiftRight (x, y) ->
      operand x ;
      operand y ;
      integer_operand_rules ~rule x ;
      integer_operand_rules ~rule y
  | BitNot x ->
      operand x ;
      integer_operand_rules ~rule x
  | Add (x, y)
  | Mult (x, y)
  | DivF (x, y)
  | LessThan (x, y)
  | LessEqual (x, y)
  | Equal (x, y)
  | NotEqual (x, y)
  | And (x, y)
  | Or (x, y)
  | StringConcat (x, y) ->
      integer_operand_rules ~rule x ;
      integer_operand_rules ~rule y
  | Minus x | Not x | IsInt (x, _) | Opaque x ->
      integer_operand_rules ~rule x
  | FunctionApplication {actuals} ->
      List.iter actuals ~f:(integer_operand_rules ~rule)
  | Var _ | Const _ | Linear _ | String _ | Procname _ | NonNullResult _ | IsInstanceOf _ ->
      ()


(** a callee declared to return an integer or a pointer *)
let returns_integer pname =
  match IR.Attributes.load pname with
  | Some {ret_type= {desc= Tint _ | Tptr _}} ->
      true
  | _ ->
      false


(** every constraint of the path condition, as facts (section 12.4), and the integrality rules *)
let facts_of_formula ~omitted (formula : PulseFormula.t) =
  let phi = formula.phi in
  (* every part of the formula is read below or counted in [omitted]: a new part does not compile
     until it is *)
  let ({ var_eqs
       ; const_eqs
       ; type_constraints
       ; linear_eqs
       ; term_eqs= _ (* read through [Phi.term_eqs_iter] *)
       ; tableau
       ; intervals
       ; atoms
       ; linear_eqs_occurrences= _
       ; tableau_occurrences= _
       ; term_eqs_occurrences= _
       ; atoms_occurrences= _
       ; term_conditions
       ; term_conditions2 }
       [@warning "+missing-record-field-pattern"] ) : Phi.t =
    phi
  in
  let facts = ref [] in
  let rules = ref [] in
  let add f = facts := f :: !facts in
  let rule r = rules := r :: !rules in
  let eq x t = add (Atom (Equal (Term.Var x, t))) in
  Phi.VarUF.fold_congruences var_eqs ~init:() ~f:(fun () (repr, set) ->
      let repr = (repr :> AbstractValue.t) in
      VSet.iter
        (fun x ->
          if not (AbstractValue.equal x repr) then (
            eq x (Var repr) ;
            rule {target= x; sources= [repr]} ;
            rule {target= repr; sources= [x]} ) )
        set ) ;
  AbstractValue.Map.iter
    (fun x t ->
      eq x t ;
      Option.iter (integral_term_sources t) ~f:(fun sources -> rule {target= x; sources}) )
    const_eqs ;
  AbstractValue.Map.iter
    (fun x l ->
      eq x (Linear l) ;
      List.iter (linear_rules x l) ~f:rule )
    linear_eqs ;
  Phi.term_eqs_iter
    (fun t x ->
      eq x t ;
      match t with
      | Linear l ->
          List.iter (linear_rules x l) ~f:rule
      | FunctionApplication {f= Procname pname} when returns_integer pname ->
          (* the result of a callee declared to return an integer or a pointer *)
          rule {target= x; sources= []}
      | _ ->
          Option.iter (integral_term_sources t) ~f:(fun sources -> rule {target= x; sources}) )
    phi ;
  AbstractValue.Map.iter
    (fun x l ->
      eq x (Linear l) ;
      List.iter (linear_rules x l) ~f:rule )
    tableau ;
  AbstractValue.Map.iter
    (fun x itv ->
      let c i = Term.Const (Q.of_bigint (IntLit.to_big_int i)) in
      match PulseCItv.view itv with
      | Between (lo, hi) ->
          Option.iter lo ~f:(fun lo -> add (Atom (LessEqual (c lo, Var x)))) ;
          Option.iter hi ~f:(fun hi -> add (Atom (LessEqual (Var x, c hi)))) ;
          (* Pulse's intervals are over the integers *)
          rule {target= x; sources= []}
      | Outside (lo, hi) ->
          add (Atom (Equal (Or (LessThan (Var x, c lo), LessThan (c hi, Var x)), Term.Const Q.one))) ;
          rule {target= x; sources= []} )
    intervals ;
  Atom.Set.iter
    (fun (a : Atom.t) ->
      match a with
      | (Equal (IsInt (t, ik), Const q) | Equal (Const q, IsInt (t, ik))) when Q.equal q Q.one ->
          (* a fact on a term Pulse also names by a value is written on that value *)
          let t = match Phi.get_term_eq phi t with Some x -> Term.Var x | None -> t in
          ( match t with
          | Var x ->
              rule {target= x; sources= []}
          | Linear l ->
              (* the combination is an integer: solve it for each of its values *)
              List.iter (integral_combination_rules l) ~f:rule
          | _ ->
              () ) ;
          add (Kind (t, ik))
      | _ ->
          List.iter (equality_rules a) ~f:rule ;
          add (Atom a) )
    atoms ;
  if not (AbstractValue.Map.is_empty type_constraints) then C.Counts.add omitted "type_constraint" ;
  if not (Atom.Set.is_empty term_conditions && Term.Set.is_empty term_conditions2) then
    C.Counts.add omitted "termination_condition" ;
  (* the operands of integer-only operations are integers *)
  List.iter !facts ~f:(fun fact ->
      let terms =
        match fact with
        | Atom (Equal (x, y) | NotEqual (x, y) | LessThan (x, y) | LessEqual (x, y)) ->
            [x; y]
        | Kind (t, _) ->
            [t]
      in
      List.iter terms ~f:(integer_operand_rules ~rule) ) ;
  (* restricted (slack) values of the tableau are non-negative *)
  let vars = List.fold !facts ~init:VSet.empty ~f:fact_vars in
  VSet.iter
    (fun v -> if AbstractValue.is_restricted v then add (Atom (LessEqual (Const Q.zero, Var v))))
    vars ;
  (raw_list !facts, !rules)


let integral_values ~seeds rules =
  let integral = ref seeds in
  let changed = ref true in
  while !changed do
    changed := false ;
    List.iter rules ~f:(fun {target; sources} ->
        if
          (not (VSet.mem target !integral))
          && List.for_all sources ~f:(fun v -> VSet.mem v !integral)
        then (
          integral := VSet.add target !integral ;
          changed := true ) )
  done ;
  !integral


(** the values the formula pins to an integer: [PulseFormula.as_constant_q] (linear equalities,
    through variable equalities) and constant term equalities, shared by each class of equal
    variables *)
let integer_constants (formula : PulseFormula.t) mentioned =
  let phi = formula.phi in
  let integer q = Z.equal (Q.den q) Z.one in
  let direct = ref VMap.empty in
  Phi.term_eqs_iter
    (fun t x -> match t with Const q when integer q -> direct := VMap.add x q !direct | _ -> ())
    phi ;
  Phi.VarUF.fold_congruences phi.var_eqs ~init:() ~f:(fun () (repr, set) ->
      let members = VSet.add (repr :> AbstractValue.t) set in
      let q =
        VSet.fold
          (fun v acc -> match acc with Some _ -> acc | None -> VMap.find_opt v !direct)
          members None
      in
      Option.iter q ~f:(fun q -> VSet.iter (fun v -> direct := VMap.add v q !direct) members) ) ;
  VSet.fold
    (fun v acc ->
      match VMap.find_opt v !direct with
      | Some q ->
          VMap.add v q acc
      | None -> (
        match PulseFormula.as_constant_q formula v with
        | Some q when integer q ->
            VMap.add v q acc
        | _ ->
            acc ) )
    mentioned VMap.empty


(** {2 The value graph} *)

type node_state = Pre | Post

type graph =
  { pre_heap: (Access.t * AbstractValue.t) list VMap.t
  ; post_heap: (Access.t * AbstractValue.t) list VMap.t
  ; roots: (J.root * AbstractValue.t * node_state) list
  ; facts: fact list
  ; consts: Q.t VMap.t  (** internal values replaced by their constant *) }

let heap_of (heap : UnsafeMemory.t) =
  UnsafeMemory.fold
    (fun src edges acc ->
      let l =
        UnsafeMemory.Edges.fold edges ~init:[] ~f:(fun acc (access, (dst, _hist)) ->
            (access, dst) :: acc )
      in
      VMap.add src (raw_list l) acc )
    heap VMap.empty


(** The cells of Pulse's ghost world epoch ([AbductiveDomain.materialize_world_epoch]): no program
    has them, so they are not roots and their edges are not in the graph, and the epochs they hold
    stay internal values of the facts that compare calls made in one epoch. Nothing is lost for a
    consumer: no code can read or write the epoch. *)
let ghost_cells stacks =
  List.filter_map stacks ~f:(fun (stack : UnsafeStack.t) ->
      UnsafeStack.fold
        (fun var vo found ->
          if AbductiveDomain.is_world_epoch_var var then Some (ValueOrigin.value vo) else found )
        stack None )


let stack_roots (ctx : C.ctx) state (stack : UnsafeStack.t) =
  UnsafeStack.fold
    (fun var vo acc ->
      match (var : Var.t) with
      | ProgramVar _ when AbductiveDomain.is_world_epoch_var var ->
          (* Pulse's ghost global: no program has it, see [ghost_cells] *)
          acc
      | ProgramVar pvar -> (
        match C.root_of_pvar ctx pvar with
        | Some root ->
            (root, ValueOrigin.value vo, state) :: acc
        | None ->
            acc )
      | LogicalVar _ ->
          acc )
    stack []


(** [field] writes a field step: [C.field_label] for orderings and keys, [C.field_step] with the
    static type for what goes into the file *)
let render_access ?(field = C.field_label) ~name (access : Access.t) : J.access =
  match access with
  | Dereference ->
      {C.empty_access with deref= true}
  | FieldAccess fn ->
      field fn
  | ArrayAccess (_, idx) ->
      {C.empty_access with index= Some (name idx)}


let index_label (access : Access.t) = match access with ArrayAccess (_, i) -> Some i | _ -> None

(** edges by label, then by the rank of their target: never by the order Pulse stores them in *)
let sorted_edges ?(rank = fun _ -> 0) ~name edges =
  List.map edges ~f:(fun (a, dst) -> (C.jcs (S.string_of_access (render_access ~name a)), (a, dst)))
  |> List.sort ~compare:(fun (k1, (_, d1)) (k2, (_, d2)) ->
      match String.compare k1 k2 with 0 -> Int.compare (rank d1) (rank d2) | c -> c )
  |> List.map ~f:snd


(** a path's steps as the file writes them, each field step checked against the static type where it
    stands, and the static type of the node the path reaches *)
let render_path ctx ~name (root : J.root) steps =
  let rev_steps, typ =
    List.fold steps
      ~init:([], C.root_type ctx root)
      ~f:(fun (acc, static) access ->
        let step = render_access ~field:(C.field_step ctx ~static) ~name access in
        (step :: acc, C.step_type ctx static step) )
  in
  (List.rev rev_steps, typ)


let sort_roots roots =
  List.map roots ~f:(fun ((root, _, _) as r) -> (C.jcs (S.string_of_root root), r))
  |> List.sort ~compare:(fun (k1, _) (k2, _) -> String.compare k1 k2)
  |> List.map ~f:snd


(** breadth-first walk from the roots: pre heap first, then post heap (section 12.3). Each value
    gets the path of its first visit. With a total order of ranks, which [render] has, no choice
    depends on the order Pulse stores edges in; [min_paths] is the walk for ranks with ties. *)
let bfs ?rank ~name graph =
  let visited = ref VMap.empty in
  let order = ref [] in
  let run state heap roots =
    let run_paths = ref VMap.empty in
    let queue = Queue.create () in
    let reach v path =
      if not (VMap.mem v !visited) then (
        visited := VMap.add v (path, state) !visited ;
        order := v :: !order ) ;
      if not (VMap.mem v !run_paths) then (
        run_paths := VMap.add v path !run_paths ;
        Queue.enqueue queue v )
    in
    List.iter roots ~f:(fun (root, v, _) -> reach v (root, [])) ;
    while not (Queue.is_empty queue) do
      let v = Queue.dequeue_exn queue in
      let root, steps = VMap.find v !run_paths in
      VMap.find_opt v heap |> Option.value ~default:[] |> sorted_edges ?rank ~name
      |> List.iter ~f:(fun (access, dst) -> reach dst (root, steps @ [access]))
    done
  in
  let pre_roots =
    List.filter graph.roots ~f:(fun (_, _, s) -> match s with Pre -> true | Post -> false)
  in
  run Pre graph.pre_heap (sort_roots pre_roots) ;
  run Post graph.post_heap (sort_roots graph.roots) ;
  (List.rev !order, !visited)


(** the path of each named value for the signatures of section 12.3: at the smallest depth a walk
    reaches the value (pre heap first, then post heap), the least of all the label sequences that
    reach it there. No choice depends on the order of the edges, or on which of two equally labelled
    edges is followed first, so ranks with ties give the same paths under any raw order. *)
let min_paths ~name graph =
  let visited = ref VMap.empty in
  let key (root, steps) =
    String.concat ~sep:"\x00"
      ( C.jcs (S.string_of_root root)
      :: List.map steps ~f:(fun a -> C.jcs (S.string_of_access (render_access ~name a))) )
  in
  let run state heap roots =
    let reached = ref VSet.empty in
    let rec level candidates =
      let chosen =
        List.fold candidates ~init:VMap.empty ~f:(fun acc (v, path) ->
            if VSet.mem v !reached then acc
            else
              let k = key path in
              match VMap.find_opt v acc with
              | Some (k', _) when String.compare k' k <= 0 ->
                  acc
              | _ ->
                  VMap.add v (k, path) acc )
      in
      if not (VMap.is_empty chosen) then (
        VMap.iter
          (fun v (_, path) ->
            reached := VSet.add v !reached ;
            if not (VMap.mem v !visited) then visited := VMap.add v (path, state) !visited )
          chosen ;
        level
          (VMap.fold
             (fun v (_, (root, steps)) acc ->
               VMap.find_opt v heap |> Option.value ~default:[]
               |> List.fold ~init:acc ~f:(fun acc (access, dst) ->
                   (dst, (root, steps @ [access])) :: acc ) )
             chosen [] ) )
    in
    level (List.map roots ~f:(fun (root, v, _) -> (v, (root, []))))
  in
  run Pre graph.pre_heap
    (List.filter graph.roots ~f:(fun (_, _, s) -> match s with Pre -> true | Post -> false)) ;
  run Post graph.post_heap graph.roots ;
  !visited


(** {2 Structural ranks (section 12.3)} *)

let compare_rank_key (r1, s1) (r2, s2) =
  match Int.compare r1 r2 with 0 -> String.compare s1 s2 | c -> c


(** ranks renumbered 1..n by a structural key; equal keys get equal ranks *)
let renumber keyed =
  let distinct = List.map keyed ~f:snd |> List.dedup_and_sort ~compare:compare_rank_key in
  let str (r, sg) = Int.to_string r ^ "\x00" ^ sg in
  let tbl = Hashtbl.create (module String) in
  List.iteri distinct ~f:(fun i k -> Hashtbl.set tbl ~key:(str k) ~data:(i + 1)) ;
  ( List.fold keyed ~init:VMap.empty ~f:(fun acc (v, k) ->
        VMap.add v (Hashtbl.find_exn tbl (str k)) acc )
  , List.length distinct )


type edge_entry = {state: string; src: AbstractValue.t; access: Access.t; dst: AbstractValue.t}
[@@deriving compare]

type ranker =
  { all: AbstractValue.t list  (** every value to number, in raw order *)
  ; refine: only:VSet.t -> int VMap.t -> int VMap.t
        (** refine the ranks of [only] by their signatures until the partition is stable; the other
            values keep their relative order *)
  ; facts_of: AbstractValue.t -> fact list  (** the facts besides the systems *)
  ; systems: (VSet.t * row list) list  (** the systems of linear equalities, by block *)
  ; edges_of: AbstractValue.t -> edge_entry list  (** in, out and labelled edges *)
  ; work: int ref  (** the work units spent so far (section 12.3) *)
  ; block_cost: AbstractValue.t -> int  (** a signature's work on [v]'s block, 0 outside one *)
  ; fact_cost: AbstractValue.t -> int  (** the size of [v]'s facts *)
  ; block_of: AbstractValue.t -> (VSet.t * row list) option  (** [v]'s block, if any *)
  ; hadamard_of: AbstractValue.t -> int
        (** the Hadamard bits of [v]'s row component, read off Pulse's rows *) }

(** a reduction's work, whatever the memos hold: its elimination steps, the rank (a reduced block's
    rows) times the rows times the columns (the values and the constant), each weighed by the
    Hadamard bits of the block's row component in 64-bit words (they bound every number the
    reduction meets, and are read off Pulse's own rows, so they do not depend on the raw order) *)
let elimination_cost ~hadamard ~rows ~rank ~columns =
  (* at most [rank] pivots, each scaled and eliminated from every other row (a scaling and a
     subtraction per column); every number met has at most 2H bits per numerator and denominator,
     and a product before reduction twice that, so an operation costs at most twice the square of
     the words of 2H bits *)
  let w = 1 + (2 * hadamard / 64) in
  2 * rank * columns * (1 + (2 * rows) + (2 * rank)) * w * w


let reduction_cost ~hadamard_of (vars, rows) =
  let r = List.length rows in
  elimination_cost
    ~hadamard:(hadamard_of (VSet.min_elt vars))
    ~rows:r ~rank:r
    ~columns:(VSet.cardinal vars + 1)


(** the blocks the values touch, each once *)
let touched_blocks ranker values =
  let seen = VTbl.create 16 in
  List.filter_map values ~f:(fun v ->
      match ranker.block_of v with
      | Some ((vars, _) as block) ->
          let key = VSet.min_elt vars in
          if VTbl.mem seen key then None
          else (
            VTbl.replace seen key () ;
            Some block )
      | None ->
          None )


(** {2 Bounds of the canonical numbering (section 12.3)}

    The search is bounded by structural work and gated by size; a disjunct over a bound is numbered
    in the analysis's order and marked [analysis_order]. A work unit is a value ranked or a step of
    a named value's minimal path (squared), per refinement; a value, a unit of a fact's size or an
    edge read by a signature; and an elimination step of a block's reduction (rank times rows times
    columns, weighed by the Hadamard bits of the block's row component), two per signature and one
    per block a leaf key touches; memo hits included; and the work before the search (the gate's
    reading, each row component reduced twice: once shared, once written). The work bound is the
    largest canonical disjunct of the measured corpus, the size gates at least four times it
    (section 15). *)

type bounds =
  { max_work: int  (** work units per disjunct *)
  ; max_values: int  (** values to number *)
  ; max_block_vars: int  (** values of a component of the linear equalities' rows *)
  ; max_block_rows: int  (** rows of such a component *)
  ; max_hadamard: int  (** bits of a Hadamard bound of such a component's minors *)
  ; max_component: int  (** values of a tied component *)
  ; max_memo: int  (** bytes of the memos, as estimated *)
  ; max_input_bits: int  (** bits of a number of the facts, numerator or denominator *) }

let default_bounds =
  { max_work= 3_260_000_000_000
  ; max_values= 16_384
  ; max_block_vars= 320
  ; max_block_rows= 320
  ; max_hadamard= 16_384
  ; max_component= 160
  ; max_memo= 512 * 1024 * 1024
  ; max_input_bits= 16_384 }


let bounds = ref default_bounds

exception Out_of_work

(** the work done before the search, charged to the same budget: the gate's reading of the facts and
    values, the clearing of every row's denominators, and each row component reduced twice (once for
    the search and the file, once more when its blocks are written under the final ids) *)
let initial_work graph (reading : row_reading) ~named ~values =
  1 + List.length graph.facts + VMap.cardinal named + List.length values +| reading.reading
  +| List.fold reading.components ~init:0 ~f:(fun acc (vars, rows, hadamard) ->
      let once = elimination_cost ~hadamard ~rows ~rank:(min rows vars) ~columns:(vars + 1) in
      acc +| once +| once )


(** the size gate (section 12.3): more values to number than the bound, or a component of the
    systems' rows above the bound in values, rows or Hadamard bits *)
let over_gate (reading : row_reading) ~named ~values =
  let b = !bounds in
  VMap.cardinal named + List.length values > b.max_values
  || reading.max_vars > b.max_block_vars
  || reading.max_rows > b.max_block_rows
  || reading.max_hadamard > b.max_hadamard


(** the analysis's order: every value to number, by raw id (section 12.3, a disjunct over a bound)
*)
let analysis_order_ranks ~named ~values =
  let named = VMap.fold (fun v _ acc -> v :: acc) named [] in
  List.dedup_and_sort ~compare:raw_compare (named @ values)
  |> List.foldi ~init:VMap.empty ~f:(fun i acc v -> VMap.add v (i + 1) acc)


(** [decoration v]: what the file writes for [v] besides its path, edges and facts (attributes,
    whether the issue names it): two values it tells apart are never treated as interchangeable. A
    signature is followed by the decoration, so that the decoration only splits values whose
    signatures are equal. *)
let make_ranker ?reading ?systems ?(initial_work = 0) graph ~values ~decoration =
  let (reading : row_reading) =
    match reading with Some r -> r | None -> read_rows ~consts:graph.consts graph.facts
  in
  let named_set =
    let _, visited = bfs ~name:(fun _ -> {C.empty_term with v= Some 0}) graph in
    VMap.fold (fun v _ acc -> VSet.add v acc) visited VSet.empty
  in
  let all = List.dedup_and_sort ~compare:raw_compare (VSet.elements named_set @ values) in
  let n_all = List.length all in
  let work = ref initial_work in
  let systems, others =
    match systems with Some systems -> systems | None -> linear_systems_of reading
  in
  let hadamard_of = reading.hadamard_of in
  let facts_tbl = VTbl.create 16 in
  (* a value's facts' work: each fact sized once *)
  let fact_cost = VTbl.create 16 in
  List.iter others ~f:(fun fact ->
      let size = fact_size fact in
      VSet.iter
        (fun v ->
          VTbl.add facts_tbl v fact ;
          VTbl.replace fact_cost v (size + Option.value (VTbl.find_opt fact_cost v) ~default:0) )
        (fact_vars VSet.empty fact) ) ;
  (* a value's system enters its signature by what does not depend on the basis Pulse keeps it in:
     the ranks of the block's values and the number of independent rows *)
  let system_of = VTbl.create 16 in
  (* the reduced projections, by block, ranking and kept value; pure, so bounded by clearing *)
  let reduced_memo = Hashtbl.create (module String) in
  (* a value's block part of its signature, by block, the block's full positional ranking and the
     value (even untied: the part filters the rows by it and writes it -1); pure, bounded alike *)
  let system_memo = Hashtbl.create (module String) in
  (* one allowance for both memos: an entry larger than it is not kept, and one that does not fit
     clears both first. A cap of 0 keeps nothing. *)
  let memo_size = ref 0 in
  let memo_set tbl ~cost ~key ~data =
    let cap = !bounds.max_memo in
    let cost = cost + String.length key in
    if cost <= cap then (
      if !memo_size + cost > cap then (
        Hashtbl.clear reduced_memo ;
        Hashtbl.clear system_memo ;
        memo_size := 0 ) ;
      memo_size := !memo_size + cost ;
      Hashtbl.set tbl ~key ~data )
  in
  List.iter systems ~f:(fun ((vars, rows) as system) ->
      ignore rows ;
      VSet.iter (fun v -> VTbl.replace system_of v system) vars ) ;
  let edges_tbl = VTbl.create 16 in
  List.iter
    [("pre", graph.pre_heap); ("post", graph.post_heap)]
    ~f:(fun (state, heap) ->
      VMap.iter
        (fun src edges ->
          List.iter edges ~f:(fun (access, dst) ->
              let e = {state; src; access; dst} in
              VTbl.add edges_tbl src e ;
              if not (AbstractValue.equal src dst) then VTbl.add edges_tbl dst e ;
              Option.iter (index_label access) ~f:(fun i ->
                  if not (AbstractValue.equal i src || AbstractValue.equal i dst) then
                    VTbl.add edges_tbl i e ) ) )
        heap ) ;
  let facts_of v = find_all facts_tbl v in
  let edges_of v = find_all edges_tbl v in
  (* a signature reduces its block twice: the relations among the values, then the projection *)
  let block_cost v =
    match VTbl.find_opt system_of v with
    | Some block ->
        2 * reduction_cost ~hadamard_of block
    | None ->
        0
  in
  (* a signature's work: the value, its facts and edges, its block; and an iteration's: every value
     ranked, every step of the named values' paths *)
  let fact_cost v = VTbl.find_opt fact_cost v |> Option.value ~default:0 in
  let sig_cost = VTbl.create 16 in
  List.iter all ~f:(fun v ->
      VTbl.replace sig_cost v (1 + fact_cost v + List.length (edges_of v) + block_cost v) ) ;
  (* the minimal paths are walked once per iteration, each copied step by step: their squared
     lengths *)
  let path_steps =
    VMap.fold
      (fun _ ((_, steps), _) acc ->
        let n = 1 + List.length steps in
        acc + (n * n) )
      (min_paths ~name:(fun _ -> {C.empty_term with v= Some 0}) graph)
      0
  in
  let budget = !bounds.max_work in
  let charge n =
    work := !work +| n ;
    if !work > budget then raise_notrace Out_of_work
  in
  let refine ~only ranks =
    let rec loop ranks n_classes =
      charge (n_all + path_steps) ;
      let get v = VMap.find_opt v ranks |> Option.value ~default:0 in
      (* what a block says about [v] whatever basis Pulse keeps it in: the rows of a block are
         projected on the block's values with ranks of their own (and on [v]), and reduced in rank
         order ([v] last). The projection of the row space on coordinates whose order the ranks
         decide has the same reduced form for every basis; the tied values it leaves out are told
         apart by their own projections. Once per ranking of the block and value. *)
      let block_info = VTbl.create 16 in
      (* per block, once per ranking: the ranks of its values in the order of its set (the memo's
         key), how many values have each rank, and the sorted ranks (the signature's part) *)
      let info_of vars =
        let id = VSet.min_elt vars in
        match VTbl.find_opt block_info id with
        | Some info ->
            info
        | None ->
            let ranks = VSet.elements vars |> List.map ~f:get in
            let counts =
              List.fold ranks ~init:Int.Map.empty ~f:(fun acc r ->
                  Map.update acc r ~f:(fun n -> 1 + Option.value n ~default:0) )
            in
            let info =
              ( (* the block (its first value) and its ranking: two blocks can rank alike *)
                F.asprintf "%a:" AbstractValue.pp id
                ^ String.concat ~sep:"," (List.map ranks ~f:Int.to_string)
              , counts
              , List.sort ranks ~compare:Int.compare
                |> List.map ~f:Int.to_string |> String.concat ~sep:"," )
            in
            VTbl.replace block_info id info ;
            info
      in
      let projected (vars, rows) v =
        let ranks_key, counts, _ = info_of vars in
        let untied w = Int.equal (Map.find_exn counts (get w)) 1 in
        let memo_key =
          ranks_key
          (* the memo only: which tied value is kept *)
          ^ if untied v then "" else F.asprintf ":%a" AbstractValue.pp v
        in
        match Hashtbl.find reduced_memo memo_key with
        | Some r ->
            r
        | None ->
            let kept w = untied w || AbstractValue.equal w v in
            (* the projection of the coefficients' row space on the kept values: the same for every
               basis (with the constants it would not be, once a row is left with no value) *)
            let projection =
              List.filter_map rows ~f:(fun row ->
                  let row = {coeffs= VMap.filter (fun w _ -> kept w) row.coeffs; k= Q.zero} in
                  if row_is_null row then None else Some row )
            in
            let key w =
              if untied w then Printf.sprintf "%012d" (get w) else "~" (* the tied value, last *)
            in
            (* and the relations among the kept values alone, constants included: the rows of the
               system with the other values eliminated first, in any order, then reduced in rank
               order; the subspace and so its reduced form do not depend on the basis *)
            let relations =
              rref ~key:(fun w -> if kept w then "1" ^ key w else "0") rows
              |> List.filter ~f:(fun row -> VMap.for_all (fun w _ -> kept w) row.coeffs)
            in
            let r = rref ~key projection @ relations in
            let coeff_bytes c = 64 + ((Z.numbits (Q.num c) + Z.numbits (Q.den c)) / 8) in
            memo_set reduced_memo
              ~cost:
                (List.fold r ~init:64 ~f:(fun acc row ->
                     VMap.fold
                       (fun _ c acc -> acc + coeff_bytes c)
                       row.coeffs
                       (acc + coeff_bytes row.k) ) )
              ~key:memo_key ~data:r ;
            r
      in
      let name v =
        match VMap.find_opt v graph.consts with
        | Some q ->
            const_term q
        | None ->
            {C.empty_term with v= Some (get v)}
      in
      let visited = lazy (min_paths ~name graph) in
      let signature v =
        ( if VSet.mem v named_set then
            match VMap.find_opt v (Lazy.force visited) with
            | Some ((root, steps), state) ->
                let path = {J.root; steps= List.map steps ~f:(render_access ~name)} in
                "N" ^ (match state with Pre -> "pre" | Post -> "post") ^ S.string_of_path path
            | None ->
                "N"
          else
            let self w =
              if AbstractValue.equal w v then {C.empty_term with v= Some (-1)} else name w
            in
            let rank_of_end w = if AbstractValue.equal w v then -1 else get w in
            let render_fact fact =
              try
                match fact with
                | Atom a ->
                    Some (S.string_of_atom (atom ~name:self a))
                | Kind (t, ik) ->
                    Some (S.string_of_term (term ~name:self t) ^ Typ.ikind_to_string ik)
              with C.Unexportable _ -> None
            in
            let render_edge {state; src; access; dst} =
              F.asprintf "%s:%d:%s:%d" state (rank_of_end src)
                ( try S.string_of_access (render_access ~name:self access)
                  with C.Unexportable _ -> "?" )
                (rank_of_end dst)
            in
            let render_system (vars, rows) =
              (* the rows of the projection that mention [v], [v] written [-1], and the block's
                 values by rank *)
              let ranks_key, _, sorted_ranks = info_of vars in
              let key = F.asprintf "%s|%a" ranks_key AbstractValue.pp v in
              match Hashtbl.find system_memo key with
              | Some part ->
                  part
              | None ->
                  let reduced = projected (vars, rows) v in
                  let part =
                    F.asprintf "L%s:%s" sorted_ranks
                      ( try
                          String.concat ~sep:"|"
                            ( List.filter reduced ~f:(fun row -> VMap.mem v row.coeffs)
                            |> reduced_atoms ~name:self |> List.map ~f:S.string_of_atom
                            |> List.sort ~compare:String.compare )
                        with C.Unexportable _ -> "?" )
                  in
                  memo_set system_memo ~cost:(64 + String.length part) ~key ~data:part ;
                  part
            in
            let contexts =
              List.filter_map (facts_of v) ~f:render_fact
              @ List.map (edges_of v) ~f:render_edge
              @ Option.to_list (Option.map (VTbl.find_opt system_of v) ~f:render_system)
            in
            "I" ^ String.concat ~sep:"|" (List.sort contexts ~compare:String.compare) )
        ^ "\x00" ^ decoration v
      in
      let keyed =
        List.map all ~f:(fun v ->
            ( v
            , ( get v
              , if VSet.mem v only then (
                  charge (VTbl.find sig_cost v) ;
                  signature v )
                else "" ) ) )
      in
      let ranks', n = renumber keyed in
      if n > n_classes then loop ranks' n else ranks'
    in
    let _, n =
      renumber
        (List.map all ~f:(fun v -> (v, (VMap.find_opt v ranks |> Option.value ~default:0, ""))))
    in
    loop ranks n
  in
  let block_of v = VTbl.find_opt system_of v in
  {all; refine; facts_of; systems; edges_of; work; block_cost; fact_cost; block_of; hadamard_of}


(** the values of [vs] grouped by rank: classes of two or more, smallest first, then by rank *)
let tie_classes ranks vs =
  let rank v = VMap.find_opt v ranks |> Option.value ~default:0 in
  List.fold vs ~init:Int.Map.empty ~f:(fun acc v -> Map.add_multi acc ~key:(rank v) ~data:v)
  |> Map.to_alist
  |> List.filter_map ~f:(fun (r, cls) -> if List.length cls > 1 then Some (r, cls) else None)
  |> List.sort ~compare:(fun (r1, c1) (r2, c2) ->
      match Int.compare (List.length c1) (List.length c2) with 0 -> Int.compare r1 r2 | c -> c )
  |> List.map ~f:snd


(** give [v] a rank of its own, just before the rest of its class *)
let individualize ranks v =
  fst
    (renumber
       (VMap.fold
          (fun w r acc -> (w, (r, if AbstractValue.equal w v then "0" else "1")) :: acc)
          ranks [] ) )


(** connected groups of tied values: two tied values are connected when a fact or an edge mentions
    both *)
let tie_components ranker tied =
  let parent = VTbl.create 16 in
  let rec find v =
    match VTbl.find_opt parent v with
    | Some p when not (AbstractValue.equal p v) ->
        let r = find p in
        VTbl.replace parent v r ;
        r
    | _ ->
        v
  in
  let union a b =
    let ra = find a and rb = find b in
    if not (AbstractValue.equal ra rb) then
      if raw_compare ra rb < 0 then VTbl.replace parent rb ra else VTbl.replace parent ra rb
  in
  let link vs =
    match List.filter vs ~f:(fun v -> VSet.mem v tied) with
    | [] ->
        ()
    | v :: rest ->
        List.iter rest ~f:(union v)
  in
  let linked_blocks = VTbl.create 16 in
  VSet.iter
    (fun v ->
      List.iter (ranker.facts_of v) ~f:(fun f -> link (VSet.elements (fact_vars VSet.empty f))) ;
      Option.iter (ranker.block_of v) ~f:(fun (vars, _) ->
          let key = VSet.min_elt vars in
          if not (VTbl.mem linked_blocks key) then (
            VTbl.replace linked_blocks key () ;
            link (VSet.elements vars) ) ) ;
      List.iter (ranker.edges_of v) ~f:(fun {src; access; dst} ->
          link (src :: dst :: Option.to_list (index_label access)) ) )
    tied ;
  let groups = VTbl.create 16 in
  VSet.iter (fun v -> VTbl.add groups (find v) v) tied ;
  VTbl.fold (fun root _ acc -> VSet.add root acc) groups VSet.empty
  |> VSet.elements
  |> List.map ~f:(fun root -> find_all groups root |> List.sort ~compare:raw_compare)
  |> List.sort ~compare:(fun c1 c2 -> raw_compare (List.hd_exn c1) (List.hd_exn c2))


(** {2 Disjuncts} *)

let invalidation (inv : Invalidation.t) : J.invalidation =
  match inv with
  | CFree ->
      `Freed
  | ComparedToNullInThisProcedure _ ->
      `Null
  | ConstantDereference i ->
      if IntLit.iszero i then `Null else `ConstantAddress
  | CppDelete ->
      `Deleted
  | CppDeleteArray ->
      `DeletedArray
  | EndIterator ->
      `EndIterator
  | FClose _ ->
      `Closed
  | GoneOutOfScope _ ->
      `OutOfScope
  | OptionalEmpty ->
      `OptionalEmpty
  | StdVector _ | CppMap _ | StdString _ | StdContainer _ ->
      `ContainerModified
  (* invalidations of this base that format 1.0 does not name: an open enum value, so a reader
     ignores the attribute and treats the disjunct as incomplete (section 4.3) *)
  | HandedOverToStream _ ->
      (* the descriptor now belongs to a stream: using it is fine, closing it again is not *)
      `Other "handed_over_to_stream"
  | OutOfBounds _ ->
      `Other "out_of_bounds"
  | CppDestructedInPlace ->
      (* [p->~T()]: the storage stays, so this is not [deleted] *)
      `Other "destructed_in_place"


(** [None] for the resources of other languages, which are not exported (section 6.7) *)
let allocator (a : Attribute.allocator) =
  match a with
  | CMalloc ->
      Some "malloc"
  | CustomMalloc _ ->
      Some "custom_malloc"
  | CRealloc ->
      Some "realloc"
  | CustomRealloc _ ->
      Some "custom_realloc"
  | CppNew ->
      Some "new"
  | CppNewArray ->
      Some "new_array"
  | FileDescriptor _ ->
      Some "file_descriptor"
  | JavaResource _ | CSharpResource _ | ObjCAlloc | SwiftAlloc | HackBuilderResource _ | Awaitable
    ->
      None


(** whether a [MustBeValid] requirement of this base is the address validity that [must_be_valid]
    means: the file-descriptor reasons ask for an open descriptor, not a valid address (0 is
    standard input), so they are not exported *)
let is_address_requirement (reason : Invalidation.must_be_valid_reason option) =
  match reason with
  | Some (FileDescriptorUse | FileDescriptorRelease) ->
      false
  | None
  | Some
      ( BlockCall
      | CppStorageOnly
      | InsertionIntoCollectionKey
      | InsertionIntoCollectionValue
      | SelfOfNonPODReturnMethod _
      | NullArgumentWhereNonNullExpected _ ) ->
      true


(** the attributes of this base whose effect on a caller that applies the summary reaches past the
    cells the export lists (PulseInterproc): format 1.0 cannot say it, so a disjunct with one counts
    it in [omitted]. Exhaustive, so that a new attribute is classified when the series is ported. *)
let caller_effect_omitted (a : Attribute.t) =
  match a with
  | ContentsOverwritten _ ->
      (* the caller gives fresh values to every cell it has below this address *)
      Some "contents_overwritten"
  | StdVectorErased _ ->
      (* the caller invalidates every element of this array it knows of *)
      Some "std_vector_erased"
  | AddressOfCppTemporary _
  | AddressOfStackVariable _
  | Allocated _
  | AlwaysReachable
  | Closure _
  | ConfigUsage _
  | CopiedInto _
  | CopiedReturn _
  | DerivedFrom _
  | DictContainConstKeys
  | DictReadConstKeys _
  | EndOfCollection
  | GlobalInitializerCalled
  | HackBuilder _
  | HackConstinitCalled
  | InReportedRetainCycle
  | Initialized
  | Invalid _
  | LastLookup _
  | MustBeAwaited
  | MustBeInitialized _
  | MustBeNonNull _
  | MustBeValid _
  | MustNotBeTainted _
  | JavaResourceReleased
  | CSharpResourceReleased
  | AwaitedAwaitable
  | PropagateTaintFrom _
  | ReturnedFromUnknown _
  | SourceOriginOfCopy _
  | StaticType _
  | StdMoved
  | StdVectorReserve
  | Tainted _
  | TaintSanitized _
  | Uninitialized _
  | UnknownEffect _
  | UnreachableAt _
  | UsedAsBranchCond _
  | WrittenTo _
  | LastLookupValue _
  | StdVectorCapacity _
  | AbsentFromContainer
  | OwnershipTransferred _
  | CppLifetimeBegun
  | FileDescriptorOwnershipTransferred _
  | FailureOutcome _
  | AddressOfAllocatedBlock
  | CopiedSomewhereUnseen ->
      (* section 6.7 or not exported: bookkeeping (ownership, leaks, models, taint), requirements
         on states a harness never builds (initialization), unknown effects (signalled
         by the skipped calls, section 8.5), or [CppLifetimeBegun], which only lifts an
         invalidation in the caller and makes nothing exported untrue *)
      None


let rec innermost_location (trace : Trace.t) =
  match trace with
  | Immediate {location} ->
      location
  | ViaCall {in_call} ->
      innermost_location in_call


let is_pointer_or_unknown (t : Typ.t option) =
  match t with None -> true | Some {desc= Tptr _} -> true | Some _ -> false


let call_of_event ((ev, loc) : CallEvent.t * Location.t) : J.call =
  {J.callee= CallEvent.to_name_only ev; location= C.location loc; signature= None}


let skipped_call (ctx : C.ctx) (pname, trace) : J.call =
  let signature = IR.Attributes.load pname |> Option.bind ~f:(C.signature ctx) in
  { J.callee= Procname.to_string pname
  ; location= C.location (Trace.get_outer_location trace)
  ; signature }


let issue ~address_value ~latent (diag : Diagnostic.t) : J.issue =
  let issue_type = (Diagnostic.get_issue_type ~latent diag).unique_id in
  let base_type = (Diagnostic.get_issue_type ~latent:false diag).unique_id in
  let message = fst (Diagnostic.get_message_and_suggestion diag) in
  let trace =
    Diagnostic.get_trace diag
    |> List.map ~f:(fun (e : Errlog.loc_trace_elem) ->
        {J.level= e.lt_level; location= C.location e.lt_loc; description= e.lt_description} )
  in
  let calling_context, invalid_access =
    match diag with
    | Diagnostic.AccessToInvalidAddress
        { Diagnostic.calling_context
        ; invalid_address
        ; invalidation= inv
        ; invalidation_trace
        ; access_trace } ->
        ( List.map calling_context ~f:call_of_event
        , Some
            { J.access_location= C.location (innermost_location access_trace)
            ; address_value= address_value invalid_address
            ; calling_context= []
            ; invalidation= Some (invalidation inv)
            ; invalidation_location= Some (C.location (innermost_location invalidation_trace)) } )
    | Diagnostic.ReadUninitialized {Diagnostic.ReadUninitialized.calling_context} ->
        (List.map calling_context ~f:call_of_event, None)
    | _ ->
        ([], None)
  in
  { J.base_type
  ; calling_context
  ; invalid_access
  ; issue_type
  ; location= C.location (Diagnostic.get_location diag)
  ; message= Some message
  ; trace }


(** what one disjunct's export reads, computed once for every numbering tried *)
type disjunct_data =
  { ctx: C.ctx
  ; graph: graph
  ; formula: PulseFormula.t
  ; pre: BaseDomain.t
  ; post: BaseDomain.t
  ; pinned: Q.t VMap.t  (** every value the formula pins to an integer constant *)
  ; integral: VSet.t
  ; in_facts: VSet.t
        (** values the path condition mentions: the only ones [rational] matters for *)
  ; internal: VSet.t
  ; static_omitted: (string * int) list
  ; kind_of: (DecompilerExpr.t -> int option) -> J.disjunct_kind
  ; named_by_issue: VSet.t  (** the values the disjunct's issue names *)
  ; skipped_calls: J.call list
  ; unknown_values: bool
  ; excluded_memo: bool VTbl.t  (** [formula_excludes_zero], by value *) }

(** an atom of the path condition states [v <> 0] *)
let excludes_zero graph v =
  let zero (t : Term.t) = match t with Const q -> Q.equal q Q.zero | _ -> false in
  let is_v (t : Term.t) = match t with Var w -> AbstractValue.equal v w | _ -> false in
  List.exists graph.facts ~f:(function
    | Atom (NotEqual (x, y)) ->
        (is_v x && zero y) || (zero x && is_v y)
    | _ ->
        false )


(** [f ()] in a throwaway context: Pulse's fresh-value counters are as they were afterwards, also
    when [f] raises ([AbstractValue.throwaway_context] restores them on return only, so the
    exception is caught inside and raised again outside) *)
let without_fresh_values f =
  match
    AbstractValue.throwaway_context (fun () ->
        match f () with
        | x ->
            Result.Ok x
        | exception exn ->
            Result.Error (exn, Stdlib.Printexc.get_raw_backtrace ()) )
  with
  | Result.Ok x ->
      x
  | Result.Error (exn, backtrace) ->
      Stdlib.Printexc.raise_with_backtrace exn backtrace


(** the path condition implies [v <> 0]. The probe may create values (slacks of the simplex): it
    runs without fresh values, and the values it creates come after every value of the formula,
    whatever the counters were, since the solver orders values by id. *)
let probe formula v =
  without_fresh_values (fun () ->
      match
        PulseFormula.prune_binop ~negated:false Eq (AbstractValueOperand v)
          (ConstOperand (Cint IntLit.zero)) formula
      with
      | Unsat _ ->
          true
      | Sat _ ->
          false )


(** move the fresh-value counters past every value of [formula] and of [values], so that the values
    the solver creates while probing come after all of them. [PulseFormula.fold_variables] does not
    visit the termination conditions ([term_conditions], which the export counts in [omitted]): the
    values only they mention are not passed. *)
let advance_past formula ~values =
  let id (w : AbstractValue.t) = (w :> int) in
  let lowest, highest =
    PulseFormula.fold_variables formula
      ~init:(List.fold values ~init:(0, 0) ~f:(fun (lo, hi) w -> (min lo (id w), max hi (id w))))
      ~f:(fun (lo, hi) w -> (min lo (id w), max hi (id w)))
  in
  let rec beyond mk past =
    let w = id (mk ()) in
    if past w then beyond mk past
  in
  beyond AbstractValue.mk_fresh (fun w -> w <= highest) ;
  beyond AbstractValue.mk_fresh_restricted (fun w -> w >= lowest)


(** the probe on its own: the counters moved past the formula's values, then put back *)
let formula_excludes_zero formula v =
  without_fresh_values (fun () ->
      advance_past formula ~values:[v] ;
      probe formula v )


(** the value ids of section 12.3 step 4 from a total order of ranks: the named values in the order
    the walk from the roots reaches them, then the internal values by rank. Returns the ids, the
    values in id order, and the path of each named value. *)
let ids_of_ranks graph ~internal ranks =
  let rank_of v = VMap.find_opt v ranks |> Option.value ~default:0 in
  let rank_name v =
    match VMap.find_opt v graph.consts with
    | Some q ->
        const_term q
    | None ->
        {C.empty_term with v= Some (rank_of v)}
  in
  let named, visited = bfs ~rank:rank_of ~name:rank_name graph in
  let internal_sorted =
    raw_elements internal
    |> List.filter ~f:(fun v -> not (VMap.mem v visited))
    |> List.stable_sort ~compare:(fun v1 v2 -> Int.compare (rank_of v1) (rank_of v2))
  in
  let in_order = named @ internal_sorted in
  ( List.foldi in_order ~init:VMap.empty ~f:(fun i acc v -> VMap.add v (i + 1) acc)
  , in_order
  , visited )


let attrs_of table v ~f =
  UnsafeAttributes.find_opt v table
  |> Option.value_map ~default:[] ~f:(fun attrs ->
      Attributes.fold attrs ~init:[] ~f:(fun acc a ->
          match f a with Some j -> j :: acc | None -> acc ) )
  |> C.sort_by S.string_of_attribute


let pre_attribute (a : Attribute.t) =
  match a with
  | MustBeValid (_, _, reason) when is_address_requirement reason ->
      Some {C.empty_attribute with must_be_valid= true}
  | _ ->
      None


(** the post attributes the file can write; [invalid_constant] says whether a [null] or
    [constant_address] invalidation is written (only on values of pointer or unknown type) *)
let post_attribute ~invalid_constant (a : Attribute.t) =
  match a with
  | Allocated (a, _) ->
      Option.map (allocator a) ~f:(fun a -> {C.empty_attribute with allocated= Some a})
  | Invalid ((ConstantDereference _ as inv), _) ->
      if invalid_constant then Some {C.empty_attribute with invalid= Some (invalidation inv)}
      else None
  | Invalid (inv, _) ->
      Some {C.empty_attribute with invalid= Some (invalidation inv)}
  | WrittenTo _ ->
      Some {C.empty_attribute with written= true}
  | _ ->
      None


(** [formula_excludes_zero] on the disjunct's path condition, once per value *)
let excluded data v =
  match VTbl.find_opt data.excluded_memo v with
  | Some b ->
      b
  | None ->
      (* the export runs in a context whose counters are past every value of the disjunct *)
      let b = probe data.formula v in
      VTbl.replace data.excluded_memo v b ;
      b


let pre_edges_of data v = VMap.find_opt v data.graph.pre_heap |> Option.value ~default:[]

(** this base's [MustBeNonNull] on a pre value: a non-null parameter of a callee without a body;
    only null breaks it, so it is a nullness fact, not [must_be_valid] *)
let must_be_non_null data v =
  UnsafeAttributes.find_opt v data.pre.attrs
  |> Option.exists ~f:(fun attrs -> Option.is_some (Attributes.get_must_be_non_null attrs))


(** the nullness of a pre value that holds a pointer (section 6.6), without the probe of the whole
    path condition: [None] when only that probe can decide between [excluded] and [unconstrained] *)
let nullness_without_probe data v =
  if Option.exists (VMap.find_opt v data.pinned) ~f:(fun q -> Q.equal q Q.zero) then Some `Pinned
  else if
    (not (List.is_empty (pre_edges_of data v)))
    || (not (List.is_empty (attrs_of data.pre.attrs v ~f:pre_attribute)))
    || must_be_non_null data v || excludes_zero data.graph v
  then Some `Excluded
  else None


(** the value is the target of a dereference in the pre: the only values the file gives a nullness
*)
let pre_pointee data v =
  VMap.exists
    (fun _ edges ->
      List.exists edges ~f:(fun ((access : Access.t), dst) ->
          match access with Dereference -> AbstractValue.equal dst v | _ -> false ) )
    data.graph.pre_heap


(** what the file writes for a value besides its path, edges and facts (section 12.3): its
    attributes, whether the issue names it, and the result of the nullness probe where only the
    probe decides the value's nullness (the probe reads the whole path condition, including facts
    the file leaves out). Two values it tells apart are never treated as interchangeable. *)
let decoration data v =
  let attrs table f =
    attrs_of table v ~f |> List.map ~f:S.string_of_attribute |> String.concat ~sep:","
  in
  let probed =
    if pre_pointee data v && Option.is_none (nullness_without_probe data v) && excluded data v then
      "nonzero"
    else ""
  in
  String.concat ~sep:";"
    [ attrs data.pre.attrs pre_attribute
    ; attrs data.post.attrs (post_attribute ~invalid_constant:true)
    ; (if VSet.mem v data.named_by_issue then "issue" else "")
    ; probed ]


(** the disjunct, with value ids from a total order of ranks *)
let render ?(gated = false) ?systems data ranks ~analysis_order : J.disjunct =
  let {ctx; graph} = data in
  let omitted = C.Counts.create () in
  List.iter data.static_omitted ~f:(fun (what, n) -> C.Counts.add ~n omitted what) ;
  let ids, in_order, visited = ids_of_ranks graph ~internal:data.internal ranks in
  let name v : J.term =
    match VMap.find_opt v ids with
    | Some id ->
        {C.empty_term with v= Some id}
    | None -> (
      match VMap.find_opt v graph.consts with
      | Some q ->
          const_term q
      | None ->
          unexportable "value" )
  in
  let edges_json ~static edges =
    List.filter_map edges ~f:(fun (access, dst) ->
        try
          let target =
            match VMap.find_opt dst ids with Some id -> id | None -> unexportable "edge"
          in
          Some (render_access ~field:(C.field_step ctx ~static) ~name access, target)
        with C.Unexportable what ->
          C.Counts.add omitted (if String.equal what "value" then "edge" else what) ;
          None )
    |> C.sort_by S.string_of_edge
  in
  let values =
    List.map in_order ~f:(fun v ->
        let id = VMap.find v ids in
        let path_and_type =
          Option.map (VMap.find_opt v visited) ~f:(fun ((root, steps), state) ->
              let path_steps, typ = render_path ctx ~name root steps in
              ({J.root; steps= path_steps}, typ, steps, state) )
        in
        let static = Option.bind path_and_type ~f:(fun (_, typ, _, _) -> typ) in
        let pre_edges = VMap.find_opt v graph.pre_heap |> Option.value ~default:[] in
        let post_edges = VMap.find_opt v graph.post_heap |> Option.value ~default:[] in
        let changed =
          List.filter post_edges ~f:(fun (a, dst) ->
              not
                (List.exists pre_edges ~f:(fun (a', dst') ->
                     Access.equal a a' && AbstractValue.equal dst dst' ) ) )
        in
        (* pre accesses with no post binding: the edges of an address are a recency map
           (PulseBaseMemory, limit --pulse-recency-limit), so the post may forget a binding the pre
           keeps (section 6.2) *)
        let post_unknown =
          List.filter_map pre_edges ~f:(fun (a, _) ->
              if List.exists post_edges ~f:(fun (a', _) -> Access.equal a a') then None
              else
                try Some (render_access ~field:(C.field_step ctx ~static) ~name a)
                with C.Unexportable what ->
                  C.Counts.add omitted (if String.equal what "value" then "edge" else what) ;
                  None )
          |> C.sort_by S.string_of_access
        in
        match path_and_type with
        | None ->
            (* a non-null requirement that no nullness carries *)
            if must_be_non_null data v then C.Counts.add omitted "must_be_non_null" ;
            { J.id
            ; nullness= None
            ; path= None
            ; post_attrs= []
            ; post_edges= edges_json ~static changed
            ; post_only= false
            ; post_unknown
            ; pre_attrs= []
            ; pre_edges= edges_json ~static pre_edges
            ; rational= VSet.mem v data.in_facts && not (VSet.mem v data.integral)
            ; type_= None }
        | Some (path, typ, steps, state) ->
            let is_root_addr = List.is_empty steps in
            let is_formal_addr = is_root_addr && Option.is_some path.J.root.formal in
            let pre_attrs =
              if is_root_addr then [] else attrs_of data.pre.attrs v ~f:pre_attribute
            in
            let post_attrs =
              if is_formal_addr then []
              else
                attrs_of data.post.attrs v
                  ~f:(post_attribute ~invalid_constant:(is_pointer_or_unknown typ))
            in
            let post_only = match state with Pre -> false | Post -> true in
            let nullness =
              match (typ, List.last steps, state) with
              | Some {desc= Tptr _}, Some Dereference, Pre -> (
                match nullness_without_probe data v with
                | Some n ->
                    Some n
                | None ->
                    Some (if excluded data v then `Excluded else `Unconstrained) )
              | _ ->
                  None
            in
            ( match nullness with
            | Some `Excluded ->
                ()
            | Some (`Pinned | `Unconstrained | `Other _) | None ->
                if must_be_non_null data v then C.Counts.add omitted "must_be_non_null" ) ;
            { J.id
            ; nullness
            ; path= Some path
            ; post_attrs
            ; post_edges= edges_json ~static changed
            ; post_only
            ; post_unknown
            ; pre_attrs
            ; pre_edges= edges_json ~static pre_edges
            ; rational= false
            ; type_= Option.bind typ ~f:(C.type_expr ctx) } )
  in
  let systems, others =
    (* over the size gate, the systems are written as Pulse keeps them: no reduction *)
    if gated then ([], graph.facts)
    else
      match systems with
      | Some systems ->
          systems
      | None ->
          linear_systems ~consts:graph.consts graph.facts
  in
  let system_atoms =
    List.concat_map systems ~f:(fun (_, rows) ->
        try system_atoms ~name rows
        with C.Unexportable what ->
          C.Counts.add omitted what ;
          [] )
  in
  let atoms, kinds =
    List.fold others ~init:(system_atoms, []) ~f:(fun (atoms, kinds) fact ->
        try
          match fact with
          | Atom a ->
              let vars = fact_vars VSet.empty fact in
              if VSet.for_all (fun v -> VMap.mem v graph.consts) vars then
                (* a constant's own definition, after substitution *) (atoms, kinds)
              else (atom ~name a :: atoms, kinds)
          | Kind (t, ik) ->
              (atoms, (term ~name t, C.int_kind ik) :: kinds)
        with C.Unexportable what ->
          C.Counts.add omitted what ;
          (atoms, kinds) )
  in
  let path_condition =
    {J.atoms= C.sort_by S.string_of_atom atoms; int_kinds= C.sort_by S.string_of_int_kind_fact kinds}
  in
  let address_value e =
    Option.bind (DecompilerExpr.abstract_value_of_expr e) ~f:(fun v -> VMap.find_opt v ids)
  in
  { J.analysis_order
  ; kind= data.kind_of address_value
  ; omitted= C.Counts.to_list omitted
  ; path_condition
  ; skipped_calls= data.skipped_calls
  ; unknown_values= data.unknown_values
  ; values }


let tie_budget = 720

let disjunct_key dj = C.jcs (S.string_of_disjunct dj)

(** the canonical numbering (section 12.3). Ranks are refined from the structure; the values they
    leave tied fall into connected components, each canonized on its own by
    individualization-refinement: individualize each value of the smallest tied class in turn,
    refine, repeat until no tie is left, and keep the leaf with the smallest local key (the facts
    and edges that mention the component, written with structural names). Components are ordered by
    their key; components with equal keys are interchangeable. A component with more than
    [tie_budget] leaves keeps the analysis's order and marks the disjunct [analysis_order]. Returns
    the ranks to number values with and that mark. [consts] are the internal values written as their
    constant, [rational v] whether the path condition leaves [v] non-integral. Over the work budget
    or the tied-component gate, the whole disjunct keeps the analysis's order. *)
let rec canonical ~consts ~rational ~decoration ranker =
  try canonical_bounded ~consts ~rational ~decoration ranker
  with Out_of_work ->
    (List.foldi ranker.all ~init:VMap.empty ~f:(fun i acc v -> VMap.add v (i + 1) acc), true)


and canonical_bounded ~consts ~rational ~decoration ranker =
  let budget = !bounds.max_work in
  let charge n =
    ranker.work := !(ranker.work) +| n ;
    if !(ranker.work) > budget then raise_notrace Out_of_work
  in
  let zero = List.fold ranker.all ~init:VMap.empty ~f:(fun acc v -> VMap.add v 0 acc) in
  let base = ranker.refine ~only:(VSet.of_list ranker.all) zero in
  let base_rank v = VMap.find_opt v base |> Option.value ~default:0 in
  let tied = List.concat (tie_classes base ranker.all) |> VSet.of_list in
  if VSet.is_empty tied then (base, false)
  else
    let class_size =
      List.fold ranker.all ~init:Int.Map.empty ~f:(fun acc v ->
          Map.update acc (base_rank v) ~f:(fun n -> 1 + Option.value n ~default:0) )
    in
    let width = 1 + Map.fold class_size ~init:0 ~f:(fun ~key:_ ~data acc -> max acc data) in
    (* the local key of a component under a leaf: its facts and edges, values named by base rank and
       position inside their class *)
    let local_key comp leaf =
      let comp_set = VSet.of_list comp in
      let pos = VTbl.create 16 in
      List.fold comp ~init:Int.Map.empty ~f:(fun acc v ->
          Map.add_multi acc ~key:(base_rank v) ~data:v )
      |> Map.iter ~f:(fun cls ->
          List.sort cls ~compare:(fun a b -> Int.compare (VMap.find a leaf) (VMap.find b leaf))
          |> List.iteri ~f:(fun i v -> VTbl.replace pos v i) ) ;
      let enc v =
        (base_rank v * width)
        + if VSet.mem v comp_set then VTbl.find_opt pos v |> Option.value ~default:0 else 0
      in
      let name v =
        match VMap.find_opt v consts with
        | Some q ->
            const_term q
        | None ->
            {C.empty_term with v= Some (enc v)}
      in
      let facts =
        List.concat_map comp ~f:ranker.facts_of |> List.dedup_and_sort ~compare:compare_fact
      in
      let edges =
        List.concat_map comp ~f:ranker.edges_of |> List.dedup_and_sort ~compare:compare_edge_entry
      in
      List.filter_map facts ~f:(fun fact ->
          try
            match fact with
            | Atom a ->
                Some ("a" ^ S.string_of_atom (atom ~name a))
            | Kind (t, ik) ->
                Some ("k" ^ S.string_of_term (term ~name t) ^ Typ.ikind_to_string ik)
          with C.Unexportable _ -> None )
      @ List.map edges ~f:(fun {state; src; access; dst} ->
          F.asprintf "e%s:%d:%s:%d" state (enc src)
            (try S.string_of_access (render_access ~name access) with C.Unexportable _ -> "?")
            (enc dst) )
      @ List.concat_map (touched_blocks ranker comp) ~f:(fun (_, rows) ->
          try List.map (system_atoms ~name rows) ~f:(fun a -> "s" ^ S.string_of_atom a)
          with C.Unexportable _ -> [] )
      @ List.map comp ~f:(fun v -> F.asprintf "r%d:%b" (enc v) (rational v))
      |> List.sort ~compare:String.compare |> String.concat ~sep:"\n"
      (* the decorations only decide between leaves and components the rest leaves equal *)
      |> fun key ->
      key ^ "\x00"
      ^ ( List.map comp ~f:(fun v -> F.asprintf "d%d:%s" (enc v) (decoration v))
        |> List.sort ~compare:String.compare |> String.concat ~sep:"\n" )
    in
    let exception Over_budget in
    let canon comp =
      let comp_set = VSet.of_list comp in
      (* a leaf key's work: the component's facts and edges and the blocks it touches *)
      let leaf_cost =
        List.fold comp ~init:0 ~f:(fun acc v ->
            acc + ranker.fact_cost v + List.length (ranker.edges_of v) )
        +| List.fold (touched_blocks ranker comp) ~init:0 ~f:(fun acc block ->
            acc +| reduction_cost ~hadamard_of:ranker.hadamard_of block )
      in
      let leaves = ref 0 in
      let best = ref None in
      let rec go ranks =
        match tie_classes ranks comp with
        | [] -> (
            incr leaves ;
            if !leaves > tie_budget then raise_notrace Over_budget ;
            charge leaf_cost ;
            let key = local_key comp ranks in
            match !best with
            | Some (k, _) when String.compare k key <= 0 ->
                ()
            | _ ->
                best := Some (key, ranks) )
        | cls :: _ ->
            List.iter cls ~f:(fun v -> go (ranker.refine ~only:comp_set (individualize ranks v)))
      in
      match go base with
      | () ->
          let key, leaf = Option.value_exn !best in
          (key, (fun v -> VMap.find v leaf), false)
      | exception Over_budget ->
          let order = List.foldi comp ~init:VMap.empty ~f:(fun i acc v -> VMap.add v i acc) in
          ("", (fun v -> VMap.find v order), true)
    in
    let fallback = ref false in
    let placement = VTbl.create 16 in
    let components = tie_components ranker tied in
    if List.exists components ~f:(fun comp -> List.length comp > !bounds.max_component) then
      raise_notrace Out_of_work ;
    List.iteri components ~f:(fun ci comp ->
        let key, position, fell_back = canon comp in
        if fell_back then fallback := true ;
        List.iter comp ~f:(fun v -> VTbl.replace placement v (key, ci, position v)) ) ;
    let order_key v =
      let key, ci, p = VTbl.find_opt placement v |> Option.value ~default:("", -1, 0) in
      (base_rank v, key, ci, p)
    in
    let sorted =
      List.sort ranker.all ~compare:(fun v1 v2 ->
          let r1, k1, c1, p1 = order_key v1 and r2, k2, c2, p2 = order_key v2 in
          match Int.compare r1 r2 with
          | 0 -> (
            match String.compare k1 k2 with
            | 0 -> (
              match Int.compare c1 c2 with 0 -> Int.compare p1 p2 | c -> c )
            | c ->
                c )
          | c ->
              c )
    in
    (List.foldi sorted ~init:VMap.empty ~f:(fun i acc v -> VMap.add v (i + 1) acc), !fallback)


(** the static type a field step reaches: the field's address, for a field the static record itself
    declares exactly once, as [SummaryExportCommon.field_step] requires (section 6.1) *)
let field_step_type ctx (static : Typ.t) fn =
  let f = Fieldname.get_field_name fn in
  match static.desc with
  | Tptr ({desc= Tstruct name}, _)
    when Typ.Name.equal (Fieldname.get_class_name fn) name && not (C.is_anonymous_member f) -> (
    match
      List.filter (C.own_fields ctx name) ~f:(fun (fld : Struct.field) ->
          String.equal (Fieldname.get_field_name fld.name) f )
    with
    | [fld] ->
        Some (Typ.mk_ptr fld.typ)
    | _ ->
        None )
  | _ ->
      None


(** the static types of each value over every path from the roots, as a fixpoint: no choice of path
    enters, so two paths that type a value differently both count. The second table holds the values
    some path reaches with no static type. *)
let static_types ctx graph =
  let types = VTbl.create 16 in
  let untyped = VTbl.create 16 in
  let mark_untyped v =
    if VTbl.mem untyped v then false
    else (
      VTbl.replace untyped v () ;
      true )
  in
  let add v (t : Typ.t) =
    match VTbl.find_opt types v with
    | Some ts when List.mem ts t ~equal:Typ.equal ->
        false
    | ts ->
        VTbl.replace types v (t :: Option.value ts ~default:[]) ;
        true
  in
  List.iter graph.roots ~f:(fun (root, v, _) ->
      match C.root_type ctx root with
      | Some t ->
          ignore (add v t : bool)
      | None ->
          ignore (mark_untyped v : bool) ) ;
  let edges =
    List.concat_map [graph.pre_heap; graph.post_heap] ~f:(fun heap ->
        VMap.fold
          (fun src edges acc ->
            List.fold edges ~init:acc ~f:(fun acc (access, dst) -> (src, access, dst) :: acc) )
          heap [] )
  in
  let rec fixpoint () =
    let changed =
      List.fold edges ~init:false ~f:(fun changed (src, (access : Access.t), dst) ->
          List.fold
            (VTbl.find_opt types src |> Option.value ~default:[])
            ~init:changed
            ~f:(fun changed t ->
              let reached =
                match access with
                | FieldAccess fn ->
                    field_step_type ctx t fn
                | Dereference | ArrayAccess _ ->
                    C.step_type ctx (Some t)
                      (render_access ~name:(fun _ -> {C.empty_term with v= Some 0}) access)
              in
              match reached with
              | Some t' ->
                  add dst t' || changed
              | None ->
                  mark_untyped dst || changed )
          |> fun changed -> if VTbl.mem untyped src then mark_untyped dst || changed else changed )
    in
    if changed then fixpoint ()
  in
  fixpoint () ;
  (types, untyped)


(** everything the export computes once the abstract state is read: integrality, constants, the
    canonical numbering and the rendering (section 12). The tests call it on graphs they build. *)
let rec export_graph (ctx : C.ctx) ~omitted ~graph0 ~rules ~formula ~pre ~post ~kind_of
    ~named_by_issue ~skipped_calls ~unknown_values : J.disjunct =
  (* the nullness probes run with the counters moved once past every value of the disjunct, and
     put back afterwards *)
  let values =
    List.map graph0.roots ~f:(fun (_, v, _) -> v)
    @ List.concat_map [graph0.pre_heap; graph0.post_heap] ~f:(fun heap ->
        VMap.fold
          (fun src edges acc ->
            List.fold edges ~init:(src :: acc) ~f:(fun acc (access, dst) ->
                (dst :: Option.to_list (index_label access)) @ acc ) )
          heap [] )
  in
  without_fresh_values (fun () ->
      advance_past formula ~values ;
      export_graph_past ctx ~omitted ~graph0 ~rules ~formula ~pre ~post ~kind_of ~named_by_issue
        ~skipped_calls ~unknown_values )


and export_graph_past (ctx : C.ctx) ~omitted ~graph0 ~rules ~formula ~(pre : BaseDomain.t)
    ~(post : BaseDomain.t) ~kind_of ~named_by_issue ~skipped_calls ~unknown_values : J.disjunct =
  let facts = graph0.facts in
  let _, reachable = bfs ~name:(fun _ -> {C.empty_term with v= Some 0}) graph0 in
  let heap_nodes =
    List.fold [graph0.pre_heap; graph0.post_heap] ~init:VSet.empty ~f:(fun acc heap ->
        VMap.fold
          (fun src edges acc ->
            List.fold edges ~init:(VSet.add src acc) ~f:(fun acc (access, dst) ->
                let acc = VSet.add dst acc in
                Option.value_map (index_label access) ~default:acc ~f:(fun i -> VSet.add i acc) ) )
          heap acc )
  in
  let mentioned = List.fold facts ~init:heap_nodes ~f:fact_vars in
  let pinned = integer_constants formula mentioned in
  (* an internal value pinned to a constant is written as the constant, unless the heap or a
     path names it: edges name their ends by id *)
  let consts =
    VMap.filter (fun v _ -> not (VSet.mem v heap_nodes || VMap.mem v reachable)) pinned
  in
  let graph = {graph0 with consts} in
  let internal = VSet.filter (fun v -> not (VMap.mem v reachable || VMap.mem v consts)) mentioned in
  let integral =
    (* values some path from the roots types as an integer or a pointer: over every path, so
       that no choice of path enters (section 12.4) *)
    let types, untyped = static_types ctx graph0 in
    (* an integer by type when every path types it as an integer or a pointer and no path reaches
       it with no static type *)
    let typed_integral =
      VTbl.fold
        (fun v types acc ->
          if
            (not (List.is_empty types))
            && (not (VTbl.mem untyped v))
            && List.for_all types ~f:(fun (t : Typ.t) ->
                match t.desc with Tint _ | Tptr _ -> true | _ -> false )
          then VSet.add v acc
          else acc )
        types VSet.empty
    in
    (* addresses (the sources of heap edges) and array indices are integers *)
    let structural =
      List.fold [graph0.pre_heap; graph0.post_heap] ~init:VSet.empty ~f:(fun acc heap ->
          VMap.fold
            (fun src edges acc ->
              List.fold edges
                ~init:(if List.is_empty edges then acc else VSet.add src acc)
                ~f:(fun acc (access, _) ->
                  Option.value_map (index_label access) ~default:acc ~f:(fun i -> VSet.add i acc) ) )
            heap acc )
    in
    let seeds =
      VMap.fold (fun v _ acc -> VSet.add v acc) pinned (VSet.union typed_integral structural)
    in
    integral_values ~seeds rules
  in
  let data =
    { ctx
    ; graph
    ; formula
    ; pre
    ; post
    ; pinned
    ; integral
    ; in_facts= List.fold facts ~init:VSet.empty ~f:fact_vars
    ; internal
    ; static_omitted= C.Counts.to_list omitted
    ; kind_of
    ; named_by_issue
    ; skipped_calls
    ; unknown_values
    ; excluded_memo= VTbl.create 16 }
  in
  let decoration =
    let memo = VTbl.create 16 in
    fun v ->
      match VTbl.find_opt memo v with
      | Some d ->
          d
      | None ->
          let d = decoration data v in
          VTbl.replace memo v d ;
          d
  in
  let values = raw_elements internal in
  (* the values a path names: the BFS above, which the constants do not change *)
  (* a number too wide is not computed with at all; the rows are read once, for the gates, the work
     before the search, the search and the file *)
  let reading =
    if input_too_wide ~max_bits:!bounds.max_input_bits ~consts:graph.consts graph.facts then None
    else Some (read_rows ~consts:graph.consts graph.facts)
  in
  let gated = match reading with None -> true | Some r -> over_gate r ~named:reachable ~values in
  (* the work before the search counts against the budget too; over it, nothing is reduced *)
  let initial_work =
    match reading with
    | Some r when not gated ->
        initial_work graph r ~named:reachable ~values
    | _ ->
        0
  in
  let gated = gated || initial_work > !bounds.max_work in
  (* the systems are reduced once, for the numbering and for the file *)
  let systems = if gated then None else Option.map reading ~f:linear_systems_of in
  let ranks, analysis_order =
    if gated then (analysis_order_ranks ~named:reachable ~values, true)
    else
      let ranker = make_ranker ?reading ?systems ~initial_work graph ~values ~decoration in
      canonical ~consts:graph.consts
        ~rational:(fun v -> VSet.mem v data.in_facts && not (VSet.mem v data.integral))
        ~decoration ranker
  in
  render data ranks ~analysis_order ~gated ?systems


let export_disjunct (ctx : C.ctx) ~section_omitted (exec : ExecutionDomain.summary) :
    (string * J.disjunct) option =
  let address_of (diag : Diagnostic.t) =
    match diag with
    | AccessToInvalidAddress {invalid_address} ->
        DecompilerExpr.abstract_value_of_expr invalid_address
    | _ ->
        None
  in
  (* the abstract state, the kind given the value ids, and the value the issue names *)
  let exported =
    match exec with
    | ContinueProgram astate ->
        Some (astate, (fun _ -> {C.empty_disjunct_kind with ok= true}), None)
    | ExceptionRaised astate ->
        Some (astate, (fun _ -> {C.empty_disjunct_kind with exception_= true}), None)
    | Stopped (ExitProgram {astate}) ->
        Some (astate, (fun _ -> {C.empty_disjunct_kind with exit= true}), None)
    | Stopped (AbortProgram {astate; diagnostic})
    (* this base's manifest error of a callable specialization whose report waits for the caller's
       constraints (PulseSummary turns it into [AbortProgram] outside specializations): the same
       error path *)
    | Stopped (ConditionalManifestIssue {astate; report= {diagnostic}}) ->
        Some
          ( astate
          , (fun address_value ->
              { C.empty_disjunct_kind with
                error= Some (issue ~address_value ~latent:false diagnostic) } )
          , address_of diagnostic )
    | Stopped (LatentAbortProgram {astate; latent_issue}) ->
        let diagnostic = LatentIssue.to_diagnostic latent_issue in
        Some
          ( astate
          , (fun address_value ->
              {C.empty_disjunct_kind with error= Some (issue ~address_value ~latent:true diagnostic)} )
          , address_of diagnostic )
    | Stopped (LatentInvalidAccess {astate; address; must_be_valid= trace, _; calling_context}) ->
        Some
          ( astate
          , (fun address_value ->
              { C.empty_disjunct_kind with
                latent_invalid_access=
                  Some
                    { J.access_location= C.location (innermost_location trace)
                    ; address_value= address_value address
                    ; calling_context= List.map calling_context ~f:call_of_event
                    ; invalidation= None
                    ; invalidation_location= None } } )
          , DecompilerExpr.abstract_value_of_expr address )
    | Stopped (LatentSpecializedTypeIssue _) ->
        None
  in
  match exported with
  | None ->
      C.Counts.add section_omitted "disjunct" ;
      None
  | Some (astate, kind_of, issue_value) ->
      let omitted = C.Counts.create () in
      UnsafeAttributes.fold
        (fun _ attrs () ->
          Attributes.fold attrs ~init:() ~f:(fun () a ->
              Option.iter (caller_effect_omitted a) ~f:(C.Counts.add omitted) ) )
        (AbductiveDomain.Summary.get_post astate).attrs () ;
      let pre = AbductiveDomain.Summary.get_pre astate in
      let post = AbductiveDomain.Summary.get_post astate in
      let formula = AbductiveDomain.Summary.get_path_condition astate in
      let roots =
        let pre_roots = stack_roots ctx Pre pre.stack in
        let post_roots =
          stack_roots ctx Post post.stack
          |> List.filter ~f:(fun (r, _, _) ->
              not
                (List.exists pre_roots ~f:(fun (r', _, _) ->
                     String.equal (S.string_of_root r) (S.string_of_root r') ) ) )
        in
        pre_roots @ post_roots
      in
      let facts, rules = facts_of_formula ~omitted formula in
      let heap_of =
        let ghosts = ghost_cells [pre.stack; post.stack] in
        fun heap ->
          List.fold ghosts ~init:(heap_of heap) ~f:(fun heap cell -> VMap.remove cell heap)
      in
      let graph0 =
        {pre_heap= heap_of pre.heap; post_heap= heap_of post.heap; roots; facts; consts= VMap.empty}
      in
      let skipped_calls =
        SkippedCalls.fold
          (fun pname trace acc -> skipped_call ctx (pname, trace) :: acc)
          (AbductiveDomain.Summary.get_skipped_calls astate)
          []
        |> C.sort_by S.string_of_call
      in
      let dj =
        export_graph ctx ~omitted ~graph0 ~rules ~formula ~pre ~post ~kind_of
          ~named_by_issue:(Option.value_map issue_value ~default:VSet.empty ~f:VSet.singleton)
          ~skipped_calls
          ~unknown_values:(AbductiveDomain.Summary.contains_unknown_values astate)
      in
      Some (disjunct_key dj, dj)


(** {2 Specializations} *)

let rec heap_path ctx (hp : Specialization.HeapPath.t) =
  match hp with
  | Pvar pvar -> (
    match C.root_of_pvar ctx pvar with
    | Some root ->
        (root, [])
    | None ->
        unexportable "specialization" )
  | Dereference hp ->
      let root, steps = heap_path ctx hp in
      (root, steps @ [{C.empty_access with deref= true}])
  | FieldAccess (fn, hp) ->
      let root, steps = heap_path ctx hp in
      (root, steps @ [C.field_step ctx ~static:(C.path_type ctx root steps) fn])


let to_path (root, steps) = {J.root; steps}

let export_lists (ctx : C.ctx) ~omitted (summary : PulseSummary.t) =
  let disjuncts (s : PulseSummary.summary) =
    List.filter_map s.pre_post_list ~f:(export_disjunct ctx ~section_omitted:omitted)
    |> List.dedup_and_sort ~compare:(fun (k1, _) (k2, _) -> String.compare k1 k2)
    |> List.map ~f:snd
  in
  let specializations =
    Specialization.Pulse.Map.bindings summary.specialized
    |> List.filter_map ~f:(fun ((spec : Specialization.Pulse.t), (s : PulseSummary.summary)) ->
        try
          let aliases =
            Option.value spec.aliases ~default:[]
            |> List.map ~f:(fun set ->
                List.map set ~f:(fun hp -> to_path (heap_path ctx hp)) |> C.sort_by S.string_of_path )
            |> C.sort_by (fun group ->
                "["
                ^ String.concat ~sep:"," (List.map group ~f:(fun p -> C.jcs (S.string_of_path p)))
                ^ "]" )
          in
          let dynamic_types =
            Specialization.HeapPath.Map.bindings spec.dynamic_types
            |> List.map ~f:(fun (hp, name) ->
                (to_path (heap_path ctx hp), ctx.register_record name) )
            |> C.sort_by S.string_of_dynamic_type
          in
          Some
            { J.aliases
            ; disjuncts= disjuncts s
            ; dynamic_types
            ; may_have_dropped_disjuncts= NonDisjDomain.Summary.has_dropped_disjuncts s.non_disj }
        with C.Unexportable _ ->
          C.Counts.add omitted "specialization" ;
          None )
    |> C.sort_by S.string_of_specialization
  in
  (disjuncts summary.main, specializations)


(** [f omitted] computes everything that counts into [omitted] before the counts are read *)
let counting f =
  let omitted = C.Counts.create () in
  let result = f omitted in
  (result, C.Counts.to_list omitted)


let export (ctx : C.ctx) (summary : PulseSummary.t) : J.pulse_section =
  let (main_disjuncts, specializations), omitted =
    counting (fun omitted -> export_lists ctx ~omitted summary)
  in
  { J.disjuncts= main_disjuncts
  ; may_have_dropped_disjuncts= NonDisjDomain.Summary.has_dropped_disjuncts summary.main.non_disj
  ; omitted
  ; specializations }


module Testing = struct
  type nonrec bounds = bounds =
    { max_work: int
    ; max_values: int
    ; max_block_vars: int
    ; max_block_rows: int
    ; max_hadamard: int
    ; max_component: int
    ; max_memo: int
    ; max_input_bits: int }

  let default_bounds = default_bounds

  let with_bounds b f =
    let previous = !bounds in
    bounds := b ;
    Exn.protect ~f ~finally:(fun () -> bounds := previous)


  let signature_block_work atoms =
    let facts = List.map atoms ~f:(fun a -> Atom a) in
    let (reading : row_reading) = read_rows ~consts:VMap.empty facts in
    let systems, _ = linear_systems_of reading in
    List.fold systems ~init:0 ~f:(fun acc block ->
        max acc (2 * reduction_cost ~hadamard_of:reading.hadamard_of block) )


  let input_too_wide atoms =
    input_too_wide ~max_bits:!bounds.max_input_bits ~consts:VMap.empty
      (List.map atoms ~f:(fun a -> Atom a))


  let count_work f =
    let n = ref 0 in
    let previous = !counted_work in
    counted_work := Some n ;
    let r = Exn.protect ~f ~finally:(fun () -> counted_work := previous) in
    (r, !n)


  let widest_reading atoms =
    widest_operand := 0 ;
    let _ =
      count_work (fun () -> read_rows ~consts:VMap.empty (List.map atoms ~f:(fun a -> Atom a)))
    in
    !widest_operand


  (* the charge and the counted work of what a signature does on each block, the worst way: every
     value kept, so both reductions (the relations, then the projection) run on the whole block *)
  let signature_check atoms =
    let facts = List.map atoms ~f:(fun a -> Atom a) in
    let (reading : row_reading) = read_rows ~consts:VMap.empty facts in
    let hadamard_of = reading.hadamard_of in
    let systems, _ = linear_systems_of reading in
    List.map systems ~f:(fun ((_, rows) as block) ->
        let (), counted =
          count_work (fun () ->
              let key w = Printf.sprintf "%012d" (AbstractValue.hash w land 0xffff) in
              let relations = rref ~key:(fun w -> "1" ^ key w) rows in
              let projection =
                List.filter_map rows ~f:(fun row ->
                    let row = {row with k= Q.zero} in
                    if row_is_null row then None else Some row )
              in
              ignore (rref ~key projection @ relations) )
        in
        (2 * reduction_cost ~hadamard_of block, counted) )


  (* the charge and the counted work of the reductions before the search: the shared reduction, and
     each block reduced again as when it is written *)
  let initial_check atoms =
    let facts = List.map atoms ~f:(fun a -> Atom a) in
    let graph =
      {pre_heap= VMap.empty; post_heap= VMap.empty; roots= []; facts; consts= VMap.empty}
    in
    (* everything before the search: reading the rows (the gates read them too), the shared
       reduction, and each block reduced again as when it is written *)
    let charged, counted =
      count_work (fun () ->
          let reading = read_rows ~consts:VMap.empty facts in
          let systems, _ = linear_systems_of reading in
          List.iter systems ~f:(fun (_, rows) -> ignore (rref ~key:(fun _ -> "") rows)) ;
          initial_work graph reading ~named:VMap.empty ~values:[] )
    in
    (charged, counted)


  let with_raw_order_reversed f =
    let previous = !raw_order_reversed_in_test in
    raw_order_reversed_in_test := true ;
    Exn.protect ~f ~finally:(fun () -> raw_order_reversed_in_test := previous)


  let raw_elements values = raw_elements (VSet.of_list values)

  let raw_list = raw_list

  let heap edges =
    List.fold (List.rev edges) ~init:VMap.empty ~f:(fun acc (src, access, dst) ->
        let out = VMap.find_opt src acc |> Option.value ~default:[] in
        VMap.add src ((access, dst) :: out) acc )


  let roots_of roots =
    List.map roots ~f:(fun (root, v, state) ->
        (root, v, match state with `Pre -> Pre | `Post -> Post) )


  let disjunct ctx ~roots ~pre_edges ~post_edges ~formula ~post_attrs ~named_by_issue =
    let omitted = C.Counts.create () in
    let facts, rules = facts_of_formula ~omitted formula in
    let graph0 =
      { pre_heap= heap pre_edges
      ; post_heap= heap post_edges
      ; roots= roots_of roots
      ; facts
      ; consts= VMap.empty }
    in
    let post =
      { BaseDomain.empty with
        attrs=
          List.fold post_attrs ~init:BaseDomain.empty.attrs ~f:(fun acc (v, a) ->
              UnsafeAttributes.add_one v a acc ) }
    in
    export_graph ctx ~omitted ~graph0 ~rules ~formula ~pre:BaseDomain.empty ~post
      ~kind_of:(fun _ -> {C.empty_disjunct_kind with ok= true})
      ~named_by_issue:(VSet.of_list named_by_issue) ~skipped_calls:[] ~unknown_values:false


  let numbering ctx ~roots ~pre_edges ~post_edges ~atoms ~kinds ~consts ~decorations ~values =
    let graph =
      { pre_heap= heap pre_edges
      ; post_heap= heap post_edges
      ; roots= roots_of roots
      ; facts= List.map atoms ~f:(fun a -> Atom a) @ List.map kinds ~f:(fun (t, ik) -> Kind (t, ik))
      ; consts= List.fold consts ~init:VMap.empty ~f:(fun acc (v, q) -> VMap.add v q acc) }
    in
    let decoration v =
      List.Assoc.find decorations ~equal:AbstractValue.equal v |> Option.value ~default:""
    in
    let ranker = make_ranker graph ~values ~decoration in
    let ranks, analysis_order =
      canonical ~consts:graph.consts ~rational:(fun _ -> false) ~decoration ranker
    in
    let ids, in_order, visited = ids_of_ranks graph ~internal:(VSet.of_list values) ranks in
    let name v =
      match VMap.find_opt v ids with
      | Some id ->
          {C.empty_term with v= Some id}
      | None -> (
        match VMap.find_opt v graph.consts with
        | Some q ->
            const_term q
        | None ->
            unexportable "value" )
    in
    let value_line v =
      let where =
        match VMap.find_opt v visited with
        | Some ((root, steps), state) ->
            F.asprintf "%s %s"
              (match state with Pre -> "pre" | Post -> "post")
              (S.string_of_path {J.root; steps= fst (render_path ctx ~name root steps)})
        | None ->
            "internal"
      in
      F.asprintf "value %d %s%s" (VMap.find v ids) where
        (match decoration v with "" -> "" | d -> " [" ^ d ^ "]")
    in
    let edge state (src, access, dst) =
      F.asprintf "%s %d %s %d" state (VMap.find src ids)
        (S.string_of_access (render_access ~name access))
        (VMap.find dst ids)
    in
    let others =
      List.map pre_edges ~f:(edge "pre")
      @ List.map post_edges ~f:(edge "post")
      @ List.map atoms ~f:(fun a -> "atom " ^ S.string_of_atom (atom ~name a))
      @ List.map kinds ~f:(fun (t, ik) ->
          F.asprintf "kind %s %s"
            (S.string_of_term (term ~name t))
            (S.string_of_int_kind (C.int_kind ik)) )
    in
    (List.map in_order ~f:value_line @ List.sort others ~compare:String.compare, analysis_order)


  let invalidation = invalidation

  let allocator = allocator

  let term_omission t =
    match term ~name:(fun _ -> {C.empty_term with v= Some 0}) t with
    | _ ->
        None
    | exception C.Unexportable what ->
        Some what


  let term_values t = VSet.elements (term_vars VSet.empty t) |> List.sort ~compare:raw_compare

  let integer_operands t =
    let targets = ref VSet.empty in
    integer_operand_rules ~rule:(fun {target} -> targets := VSet.add target !targets) t ;
    VSet.elements !targets |> List.sort ~compare:raw_compare


  let is_address_requirement = is_address_requirement

  let caller_effect_omitted = caller_effect_omitted

  let formula_excludes_zero = formula_excludes_zero

  let without_fresh_values = without_fresh_values

  let counting = counting
end

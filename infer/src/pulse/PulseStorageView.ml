(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

open! IStd
module F = Format
module AbstractValue = PulseAbstractValue
module ValueHistory = PulseValueHistory

module Offset = struct
  (* Exact affine byte coordinates: pointer arithmetic does not wrap an element index into a
     different byte view. Integer coefficients avoid capped rational multiplication here. *)
  type t = {constant: Z.t; terms: Z.t AbstractValue.Map.t}

  let compare x y =
    let result = Z.compare x.constant y.constant in
    if Int.equal result 0 then AbstractValue.Map.compare Z.compare x.terms y.terms else result


  let equal x y = Int.equal (compare x y) 0

  let yojson_of_t {constant; terms} =
    `List
      [ `String (Z.to_string constant)
      ; AbstractValue.Map.yojson_of_t (fun z -> `String (Z.to_string z)) terms ]


  let zero = {constant= Z.zero; terms= AbstractValue.Map.empty}

  let of_int constant = {zero with constant}

  let of_var v = {zero with terms= AbstractValue.Map.singleton v Z.one}

  let add_coefficient v coefficient terms =
    let coefficient =
      Option.value (AbstractValue.Map.find_opt v terms) ~default:Z.zero |> Z.add coefficient
    in
    if Z.equal coefficient Z.zero then AbstractValue.Map.remove v terms
    else AbstractValue.Map.add v coefficient terms


  let add x y =
    { constant= Z.add x.constant y.constant
    ; terms= AbstractValue.Map.fold add_coefficient y.terms x.terms }


  let scale coefficient {constant; terms} =
    if Z.equal coefficient Z.zero then zero
    else
      {constant= Z.mul coefficient constant; terms= AbstractValue.Map.map (Z.mul coefficient) terms}


  let sub x y = add x (scale Z.minus_one y)

  let as_int {constant; terms} = Option.some_if (AbstractValue.Map.is_empty terms) constant

  let normalize ~get_repr ~as_int {constant; terms} =
    AbstractValue.Map.fold
      (fun v coefficient result ->
        let v = get_repr v in
        match as_int v with
        | Some value ->
            {result with constant= Z.add result.constant (Z.mul coefficient value)}
        | None ->
            {result with terms= add_coefficient v coefficient result.terms} )
      terms
      {constant; terms= AbstractValue.Map.empty}


  let fold_variables {terms} ~init ~f = AbstractValue.Map.fold (fun v _ acc -> f acc v) terms init

  let pp fmt {constant; terms} =
    F.fprintf fmt "%s" (Z.to_string constant) ;
    AbstractValue.Map.iter
      (fun v coefficient -> F.fprintf fmt "+(%s)*%a" (Z.to_string coefficient) AbstractValue.pp v)
      terms
end

module Width = struct
  type t = Known of Z.t | Symbolic of AbstractValue.t

  let compare x y =
    match (x, y) with
    | Known x, Known y ->
        Z.compare x y
    | Symbolic x, Symbolic y ->
        AbstractValue.compare x y
    | Known _, Symbolic _ ->
        -1
    | Symbolic _, Known _ ->
        1


  let equal x y = Int.equal (compare x y) 0

  let known z =
    if Z.gt z Z.zero then Known z
    else Logging.die InternalError "storage access width must be positive"


  let symbolic v = Symbolic v

  let of_integer_type widths (typ : Typ.t) =
    match typ.desc with
    | Tint kind ->
        let bits = IntegerWidths.width_of_ikind widths kind in
        let byte_bits = widths.IntegerWidths.char_width in
        if byte_bits > 0 && bits > 0 && Int.equal (bits mod byte_bits) 0 then
          Some (known (Z.of_int (bits / byte_bits)))
        else None
    | _ ->
        None


  let yojson_of_t = function
    | Known z ->
        `List [`String "bytes"; `String (Z.to_string z)]
    | Symbolic v ->
        `List [`String "symbolic"; AbstractValue.yojson_of_t v]


  let pp fmt = function
    | Known z ->
        F.fprintf fmt "%sB" (Z.to_string z)
    | Symbolic v ->
        F.fprintf fmt "bytes(%a)" AbstractValue.pp v
end

type location = {base: AbstractValue.t; byte_offset: Offset.t}

let compare_location x y =
  let result = AbstractValue.compare x.base y.base in
  if Int.equal result 0 then Offset.compare x.byte_offset y.byte_offset else result


let yojson_of_location {base; byte_offset} =
  `List [AbstractValue.yojson_of_t base; Offset.yojson_of_t byte_offset]


module Locations = Stdlib.Set.Make (struct
  type t = location

  let compare = compare_location
end)

type cell = {location: location; width: Width.t; typ: Typ.t}

module Cells = Stdlib.Map.Make (struct
  type t = cell

  let compare x y =
    let result = compare_location x.location y.location in
    if not (Int.equal result 0) then result
    else
      let result = Width.compare x.width y.width in
      if Int.equal result 0 then Typ.compare x.typ y.typ else result
end)

type contents = AbstractValue.t * ValueHistory.t

let normalize_cell ~get_repr ~as_int {location= {base; byte_offset}; width; typ} =
  let location =
    {base= get_repr base; byte_offset= Offset.normalize ~get_repr ~as_int byte_offset}
  in
  let width =
    match width with
    | Width.Known _ as width ->
        width
    | Width.Symbolic v -> (
        let v = get_repr v in
        match as_int v with Some z when Z.gt z Z.zero -> Width.Known z | _ -> Width.Symbolic v )
  in
  {location; width; typ}


(* [None] records an invalidated/conflicting cache. It prevents a later alias normalization from
   resurrecting an older value from another representation of the same logical cell. *)
type entry = {value: contents option; written: bool}

type t =
  { bindings: Locations.t AbstractValue.Map.t
  ; cells: entry Cells.t
  ; havocked: AbstractValue.Set.t
  ; all_havocked: bool
  ; unrecorded_writes: bool
        (** a write happened while the relation was empty, so the relation holds no trace of it;
            only the proof that bytes still hold their entry contents ({!untouched}) reads it *) }

let empty =
  { bindings= AbstractValue.Map.empty
  ; cells= Cells.empty
  ; havocked= AbstractValue.Set.empty
  ; all_havocked= false
  ; unrecorded_writes= false }


let is_empty {bindings; cells; havocked; all_havocked; unrecorded_writes= _} =
  AbstractValue.Map.is_empty bindings
  && Cells.is_empty cells
  && AbstractValue.Set.is_empty havocked
  && not all_havocked


let is_all_havocked state = state.all_havocked

let note_unrecorded_write state =
  if state.unrecorded_writes then state else {state with unrecorded_writes= true}


let keep_unrecorded_writes ~from state =
  if from.unrecorded_writes then note_unrecorded_write state else state


let has_effects state =
  state.all_havocked
  || (not (AbstractValue.Set.is_empty state.havocked))
  || Cells.exists (fun _ entry -> entry.written) state.cells


let compare_contents (v, history) (v', history') =
  let result = AbstractValue.compare v v' in
  if Int.equal result 0 then ValueHistory.compare history history' else result


(* [unrecorded_writes] is deliberately not compared: states that differ only in it agree on everything
   the analysis observes, and states without views must compare exactly as they did before views
   existed. *)
let compare x y =
  if phys_equal x y then 0
  else
    let result = AbstractValue.Map.compare Locations.compare x.bindings y.bindings in
    if not (Int.equal result 0) then result
    else
      let compare_entry x y =
        let result = Option.compare compare_contents x.value y.value in
        if Int.equal result 0 then Bool.compare x.written y.written else result
      in
      let result = Cells.compare compare_entry x.cells y.cells in
      if not (Int.equal result 0) then result
      else
        let result = AbstractValue.Set.compare x.havocked y.havocked in
        if Int.equal result 0 then Bool.compare x.all_havocked y.all_havocked else result


let equal x y = Int.equal (compare x y) 0

let yojson_of_t {bindings; cells; havocked; all_havocked; unrecorded_writes= _} =
  let contents =
    Option.map ~f:(fun (v, history) ->
        `List [AbstractValue.yojson_of_t v; ValueHistory.yojson_of_t history] )
  in
  `List
    [ AbstractValue.Map.yojson_of_t
        (fun locations -> `List (List.map (Locations.elements locations) ~f:yojson_of_location))
        bindings
    ; `List
        (List.map (Cells.bindings cells) ~f:(fun ({location; width; typ}, {value; written}) ->
             `List
               [ yojson_of_location location
               ; Width.yojson_of_t width
               ; Typ.yojson_of_t typ
               ; Option.value (contents value) ~default:`Null
               ; `Bool written ] ) )
    ; `List (List.map (AbstractValue.Set.elements havocked) ~f:AbstractValue.yojson_of_t)
    ; `Bool all_havocked ]


let pp fmt {bindings; cells; havocked; all_havocked; unrecorded_writes} =
  F.fprintf fmt "bindings=%d,cells=%d,havocked=%d,all_havocked=%b,unrecorded_writes=%b"
    (AbstractValue.Map.cardinal bindings)
    (Cells.cardinal cells)
    (AbstractValue.Set.cardinal havocked)
    all_havocked unrecorded_writes


let bind ~pointer location ({bindings} as state) =
  let locations =
    Option.value (AbstractValue.Map.find_opt pointer bindings) ~default:Locations.empty
  in
  {state with bindings= AbstractValue.Map.add pointer (Locations.add location locations) bindings}


let resolve ~pointer {bindings} =
  match AbstractValue.Map.find_opt pointer bindings with
  | Some locations when Int.equal (Locations.cardinal locations) 1 ->
      Some (Locations.choose locations)
  | _ ->
      None


let resolve_root ~pointer ({bindings} as state) =
  let rec follow visited byte_offset pointer =
    if AbstractValue.Set.mem pointer visited then None
    else
      match AbstractValue.Map.find_opt pointer bindings with
      | None ->
          Some {base= pointer; byte_offset}
      | Some _ -> (
        match resolve ~pointer state with
        | None ->
            None
        | Some location when AbstractValue.equal location.base pointer ->
            if Offset.equal location.byte_offset Offset.zero then Some {base= pointer; byte_offset}
            else None
        | Some location ->
            follow
              (AbstractValue.Set.add pointer visited)
              (Offset.add byte_offset location.byte_offset)
              location.base )
  in
  follow AbstractValue.Set.empty Offset.zero pointer


let overlay_bindings ~from ({bindings} as state) =
  let bindings =
    AbstractValue.Map.fold
      (fun pointer locations result ->
        let previous =
          Option.value (AbstractValue.Map.find_opt pointer result) ~default:Locations.empty
        in
        AbstractValue.Map.add pointer (Locations.union previous locations) result )
      from.bindings bindings
  in
  {state with bindings}


let find cell {cells} = Cells.find_opt cell cells |> Option.bind ~f:(fun entry -> entry.value)

let has_cell cell {cells} = Cells.mem cell cells

let cache_read cell value ({cells} as state) =
  let written = Option.exists (Cells.find_opt cell cells) ~f:(fun entry -> entry.written) in
  {state with cells= Cells.add cell {value= Some value; written} cells}


let possibly_overlapping ~may_alias x y =
  if not (AbstractValue.equal x.location.base y.location.base) then
    may_alias x.location.base y.location.base
  else
    match
      (Offset.as_int x.location.byte_offset, x.width, Offset.as_int y.location.byte_offset, y.width)
    with
    | Some x_start, Width.Known x_width, Some y_start, Width.Known y_width ->
        Z.lt x_start (Z.add y_start y_width) && Z.lt y_start (Z.add x_start x_width)
    | _ ->
        true


let untouched cell {cells; havocked; all_havocked; unrecorded_writes} =
  (not unrecorded_writes) && (not all_havocked)
  && AbstractValue.Set.is_empty havocked
  && not
       (Cells.exists
          (fun other entry ->
            entry.written && possibly_overlapping ~may_alias:(fun _ _ -> true) cell other )
          cells )


let set_written ?(may_alias = fun _ _ -> true) cell value ({cells} as state) =
  let cells =
    Cells.mapi
      (fun other old ->
        if possibly_overlapping ~may_alias cell other then {old with value= None} else old )
      cells
  in
  {state with cells= Cells.add cell {value; written= true} cells}


let write ?may_alias cell value state = set_written ?may_alias cell (Some value) state

let forget_write ?may_alias cell state = set_written ?may_alias cell None state

let havoc ?(may_alias = fun _ _ -> true) base ({cells} as state) =
  let cells =
    Cells.mapi
      (fun cell entry ->
        if AbstractValue.equal base cell.location.base || may_alias base cell.location.base then
          {entry with value= None}
        else entry )
      cells
  in
  {state with cells; havocked= AbstractValue.Set.add base state.havocked}


let havoc_all state =
  { state with
    cells= Cells.map (fun entry -> {entry with value= None}) state.cells
  ; all_havocked= true }


let absorb_unrecorded_writes ~from state =
  if not from.unrecorded_writes then state
  else if is_empty state then note_unrecorded_write state
  else note_unrecorded_write (havoc_all state)


let normalize ~get_repr ~as_int ({bindings; cells; havocked} as state) =
  if is_empty state then state
  else
    let location {base; byte_offset} =
      {base= get_repr base; byte_offset= Offset.normalize ~get_repr ~as_int byte_offset}
    in
    let width = function
      | Width.Known _ as width ->
          width
      | Width.Symbolic v -> (
          let v = get_repr v in
          match as_int v with Some z when Z.gt z Z.zero -> Width.Known z | _ -> Width.Symbolic v )
    in
    let bindings =
      AbstractValue.Map.fold
        (fun pointer locations result ->
          let pointer = get_repr pointer in
          let old =
            Option.value (AbstractValue.Map.find_opt pointer result) ~default:Locations.empty
          in
          let locations =
            Locations.fold (fun loc acc -> Locations.add (location loc) acc) locations old
          in
          AbstractValue.Map.add pointer locations result )
        bindings AbstractValue.Map.empty
    in
    let cells =
      Cells.fold
        (fun cell entry result ->
          let cell = {cell with location= location cell.location; width= width cell.width} in
          let value = Option.map entry.value ~f:(fun (v, history) -> (get_repr v, history)) in
          let entry = {entry with value} in
          let entry =
            match Cells.find_opt cell result with
            | None ->
                entry
            | Some old ->
                let value =
                  if
                    Option.equal
                      (fun x y -> Int.equal (compare_contents x y) 0)
                      old.value entry.value
                  then old.value
                  else None
                in
                {value; written= old.written || entry.written}
          in
          Cells.add cell entry result )
        cells Cells.empty
    in
    let havocked =
      AbstractValue.Set.fold
        (fun v set -> AbstractValue.Set.add (get_repr v) set)
        havocked AbstractValue.Set.empty
    in
    { bindings
    ; cells
    ; havocked
    ; all_havocked= state.all_havocked
    ; unrecorded_writes= state.unrecorded_writes }


let map ?(f_history = Fn.id) ~f state =
  let state = normalize ~get_repr:f ~as_int:(fun _ -> None) state in
  if is_empty state then state
  else
    { state with
      cells=
        Cells.map
          (fun entry ->
            {entry with value= Option.map entry.value ~f:(fun (v, hist) -> (v, f_history hist))} )
          state.cells }


let join x y =
  let bindings =
    AbstractValue.Map.merge
      (fun _ x y ->
        match (x, y) with
        | Some x, Some y ->
            (* A binding is an alternative origin, not a conjunctive constraint. Intersection
               would turn {a,b} joined with {a} into a proved origin [a]. *)
            Some (Locations.union x y)
        | _ ->
            None )
      x.bindings y.bindings
  in
  let cells =
    Cells.merge
      (fun _ x y ->
        match (x, y) with
        | Some x, Some y ->
            let value =
              if Option.equal (fun x y -> Int.equal (compare_contents x y) 0) x.value y.value then
                x.value
              else None
            in
            Some {value; written= x.written || y.written}
        | (Some entry, None | None, Some entry) when entry.written ->
            Some {entry with value= None}
        | _ ->
            None )
      x.cells y.cells
  in
  { bindings
  ; cells
  ; havocked= AbstractValue.Set.union x.havocked y.havocked
  ; all_havocked= x.all_havocked || y.all_havocked
  ; unrecorded_writes= x.unrecorded_writes || y.unrecorded_writes }


let fold_cells {cells} ~init ~f =
  Cells.fold (fun cell entry acc -> f acc cell entry.value) cells init


let fold_writes {cells} ~init ~f =
  Cells.fold
    (fun cell entry acc -> if entry.written then f acc cell entry.value else acc)
    cells init


let fold_havocked {havocked} ~init ~f =
  AbstractValue.Set.fold (fun base acc -> f acc base) havocked init


let references_of_location {base; byte_offset} refs =
  Offset.fold_variables byte_offset ~init:(AbstractValue.Set.add base refs) ~f:(fun refs v ->
      AbstractValue.Set.add v refs )


let references_of_cell {location; width} value refs =
  let refs = references_of_location location refs in
  let refs =
    match width with Width.Known _ -> refs | Width.Symbolic v -> AbstractValue.Set.add v refs
  in
  Option.fold value ~init:refs ~f:(fun refs (v, _) -> AbstractValue.Set.add v refs)


let references_from address {bindings; cells} =
  let refs =
    Option.fold (AbstractValue.Map.find_opt address bindings) ~init:AbstractValue.Set.empty
      ~f:(fun refs locations -> Locations.fold references_of_location locations refs )
  in
  Cells.fold
    (fun cell entry refs ->
      if AbstractValue.equal cell.location.base address then
        references_of_cell cell entry.value refs
      else refs )
    cells refs
  |> AbstractValue.Set.remove address


let filter ~is_live ({bindings; cells} as state) =
  if is_empty state then state
  else
    let location_live location =
      AbstractValue.Set.for_all is_live (references_of_location location AbstractValue.Set.empty)
    in
    let bindings =
      AbstractValue.Map.filter_map
        (fun pointer locations ->
          if is_live pointer && Locations.for_all location_live locations then Some locations
          else None )
        bindings
    in
    let cells =
      Cells.filter
        (fun cell entry ->
          AbstractValue.Set.for_all is_live
            (references_of_cell cell entry.value AbstractValue.Set.empty) )
        cells
    in
    let havocked = AbstractValue.Set.filter is_live state.havocked in
    (* a dropped havocked base or written view is a write the relation no longer describes: keep
       that fact, or a caller of this summary would take the bytes for unwritten *)
    let drops_a_write =
      AbstractValue.Set.cardinal havocked < AbstractValue.Set.cardinal state.havocked
      || Cells.exists (fun cell entry -> entry.written && not (Cells.mem cell cells)) state.cells
    in
    if
      phys_equal bindings state.bindings
      && phys_equal cells state.cells
      && phys_equal havocked state.havocked
    then state
    else
      { bindings
      ; cells
      ; havocked
      ; all_havocked= state.all_havocked
      ; unrecorded_writes= state.unrecorded_writes || drops_a_write }

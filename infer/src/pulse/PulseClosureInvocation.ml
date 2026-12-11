(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

open! IStd
module F = Format
open PulseBasicInterface

type closure = {typ: Typ.t; captures: (Fieldname.t * capture) list}

and capture = Value of AbstractValue.t | Function of closure | Opaque [@@deriving compare, equal]

type record_kind = Invoked | Held | Given [@@deriving compare, equal]

type record =
  { kind: record_kind
  ; closure: closure
  ; call: CallEvent.t
  ; location: Location.t
  ; hist: ValueHistory.t }
[@@deriving compare, equal]

type usual_effect =
  { mode: [`Havoc | `TransferOwnership | `NoEffect]
  ; region: AbstractValue.t list
  ; edges: (AbstractValue.t * Access.t * AbstractValue.t) list
  ; tags: AbstractValue.t list
  ; written_to: Timestamp.t option }
[@@deriving compare, equal]

let no_usual_effect = {mode= `NoEffect; region= []; edges= []; tags= []; written_to= None}

type pending_kind =
  | Invoke of {target: AbstractValue.t; usual: usual_effect; aliases: AbstractValue.t list option}
  | Translated of {closure: closure}
  | Later of {closure: closure; aliases: AbstractValue.t list}
[@@deriving compare, equal]

type pending =
  { kind: pending_kind
  ; call: CallEvent.t
  ; location: Location.t
  ; hist: ValueHistory.t
  ; depth: int
  ; modified: (AbstractValue.t * Access.t) list }
[@@deriving compare, equal]

type t =
  { records: record list
  ; pending: pending list
  ; shallow_copies: AbstractValue.t list
  ; speculative: bool }
[@@deriving compare, equal]

let empty = {records= []; pending= []; shallow_copies= []; speculative= false}

let is_empty {records; pending; shallow_copies; speculative} =
  List.is_empty records && List.is_empty pending && List.is_empty shallow_copies && not speculative


let rec pp_closure f {typ; captures} =
  F.fprintf f "%a{%a}" (Typ.pp_full Pp.text) typ
    (Pp.seq ~sep:"," (fun f (field, capture) ->
         F.fprintf f "%a=%a" Fieldname.pp field pp_capture capture ) )
    captures


and pp_capture f = function
  | Value v ->
      AbstractValue.pp f v
  | Function closure ->
      F.fprintf f "fn:%a" pp_closure closure
  | Opaque ->
      F.pp_print_string f "?"


let pp_record f {kind; closure; call} =
  F.fprintf f "%s %a by %a"
    (match kind with Invoked -> "invoked" | Held -> "held" | Given -> "given")
    pp_closure closure CallEvent.pp call


let pp_pending f {kind; call; depth} =
  match kind with
  | Invoke {target} ->
      F.fprintf f "invoke %a by %a (depth %d)" AbstractValue.pp target CallEvent.pp call depth
  | Translated {closure} ->
      F.fprintf f "invoke %a by %a (depth %d)" pp_closure closure CallEvent.pp call depth
  | Later {closure} ->
      F.fprintf f "maybe invoke %a by %a" pp_closure closure CallEvent.pp call


let pp f {records; pending; shallow_copies; speculative} =
  F.fprintf f "@[%srecords=[%a];@ pending=[%a];@ shallow copies=[%a]@]"
    (if speculative then "speculative; " else "")
    (Pp.seq ~sep:"; " pp_record) records (Pp.seq ~sep:"; " pp_pending) pending
    (Pp.seq ~sep:"," AbstractValue.pp)
    shallow_copies


let set_speculative t = if t.speculative then t else {t with speculative= true}

let max_records = 8

let add_record (record : record) ({records} as t) =
  if List.mem records record ~equal:equal_record then t
  else if
    List.count records ~f:(fun (record' : record) -> equal_record_kind record.kind record'.kind)
    >= max_records
  then (
    Stats.incr_pulse_closure_records_dropped () ;
    t )
  else {t with records= record :: records}


let take_held t =
  let held, records =
    List.partition_tf t.records ~f:(fun (record : record) -> equal_record_kind record.kind Held)
  in
  (List.rev held, {t with records})


let add_pending pending t = {t with pending= pending :: t.pending}

let take_pending t = (List.rev t.pending, {t with pending= []})

let add_shallow_copy v t =
  if List.mem t.shallow_copies v ~equal:AbstractValue.equal then t
  else {t with shallow_copies= v :: t.shallow_copies}


let leq ~lhs ~rhs =
  (* a speculative state never stands for a non-speculative one *)
  (lhs.speculative || not rhs.speculative)
  && List.for_all lhs.records ~f:(fun record -> List.mem rhs.records record ~equal:equal_record)
  && List.for_all lhs.shallow_copies ~f:(fun v ->
      List.mem rhs.shallow_copies v ~equal:AbstractValue.equal )


let rec values_of_closure {captures} =
  List.concat_map captures ~f:(fun (_, capture) ->
      match capture with
      | Value v ->
          [v]
      | Function closure ->
          values_of_closure closure
      | Opaque ->
          [] )


let rec map_closure_values closure ~f =
  let captures =
    List.map closure.captures ~f:(fun (field, capture) ->
        match capture with
        | Value v ->
            (field, f v)
        | Function inner ->
            (field, Function (map_closure_values inner ~f))
        | Opaque ->
            (field, Opaque) )
  in
  {closure with captures}


let rec has_opaque {captures} =
  List.exists captures ~f:(fun (_, capture) ->
      match capture with
      | Opaque ->
          true
      | Function closure ->
          has_opaque closure
      | Value _ ->
          false )


let records_for_summary ~keep ~canon {records; speculative} =
  let records =
    List.filter_map records ~f:(fun record ->
        if List.exists (values_of_closure record.closure) ~f:keep then
          Some {record with closure= map_closure_values record.closure ~f:(fun v -> Value (canon v))}
        else None )
  in
  {records; pending= []; shallow_copies= []; speculative}

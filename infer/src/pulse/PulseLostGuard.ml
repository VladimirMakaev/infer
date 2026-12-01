(*
 * Copyright (c) Meta Platforms, Inc. and affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

open! IStd
module F = Format
module AbstractValue = PulseAbstractValue
module Timestamp = PulseTimestamp
module ValueHistory = PulseValueHistory

module OutputPath = struct
  type step = Field of Fieldname.t | Deref [@@deriving compare, equal]

  type t = {root: Var.t; steps: step list} [@@deriving compare, equal]

  let pp_step f = function
    | Field fld ->
        F.fprintf f ".%a" Fieldname.pp fld
    | Deref ->
        F.fprintf f "*"


  let pp f {root; steps} = F.fprintf f "%a%a" Var.pp root (Pp.seq ~sep:"" pp_step) steps
end

type qualifier = Self | IfFresh of AbstractValue.t list [@@deriving compare, equal]

let pp_qualifier f = function
  | Self ->
      F.pp_print_string f "self"
  | IfFresh values ->
      F.fprintf f "if fresh %a" (Pp.seq ~sep:"," AbstractValue.pp) values


type export = {path: OutputPath.t; qualifier: qualifier} [@@deriving compare, equal]

type witness = {location: Location.t; timestamp: Timestamp.t; in_call: ValueHistory.t}
[@@deriving compare, equal]

type t = {exports: export list; null_paths: OutputPath.t list; witnesses: witness list}
[@@deriving compare, equal]

let empty = {exports= []; null_paths= []; witnesses= []}

let is_empty {exports; null_paths; witnesses} =
  List.is_empty exports && List.is_empty null_paths && List.is_empty witnesses


let pp f {exports; null_paths; witnesses} =
  let pp_export f {path; qualifier} =
    F.fprintf f "%a (%a)" OutputPath.pp path pp_qualifier qualifier
  in
  let pp_witness f {location; timestamp} =
    F.fprintf f "call at %a (t=%a)" Location.pp location Timestamp.pp timestamp
  in
  F.fprintf f "{exports=[%a]; null outputs=[%a]; witnesses=[%a]}" (Pp.seq ~sep:"; " pp_export)
    exports (Pp.seq ~sep:"; " OutputPath.pp) null_paths (Pp.seq ~sep:"; " pp_witness) witnesses


let add_witness ~location ~timestamp ~in_call lost_guards =
  let witness = {location; timestamp; in_call} in
  if List.mem lost_guards.witnesses witness ~equal:equal_witness then lost_guards
  else {lost_guards with witnesses= witness :: lost_guards.witnesses}


let matches {location; timestamp; in_call} ~location:location' ~timestamp:timestamp' in_call' =
  Location.equal location location'
  && Timestamp.equal timestamp timestamp'
  && (phys_equal in_call in_call' || ValueHistory.equal in_call in_call')


(** Whether [hist], the history of a value in the current procedure, says that the value is one of
    the outputs recorded in [witnesses]. Only the events of the current procedure are looked at, and
    only along a single line of events: a value computed from several histories is not one call's
    output. *)
let is_witnessed {witnesses} hist =
  (not (List.is_empty witnesses))
  &&
  let rec walk (hist : ValueHistory.t) =
    match hist with
    | Sequence (Call {location; timestamp; in_call}, rest) ->
        List.exists witnesses ~f:(fun witness -> matches witness ~location ~timestamp in_call)
        || walk rest
    | Sequence (_, rest) | FromCellIds (_, rest) ->
        walk rest
    | Epoch | BinaryOp _ | Multiplex _ | UnknownCall _ ->
        false
  in
  walk hist


let set_exports ~exports ~null_paths lost_guards = {lost_guards with exports; null_paths}

(** An output that is null in every disjunct of a summary that continues normally is null whatever
    was tested, so the test of one of them does not explain it. [others] are the null outputs of
    each of the other such disjuncts. *)
let keep_exports_null_on_some_paths_only ~others lost_guards =
  let exports =
    List.filter lost_guards.exports ~f:(fun {path} ->
        List.exists others ~f:(fun null_paths ->
            not (List.mem null_paths path ~equal:OutputPath.equal) ) )
  in
  {exports; null_paths= []; witnesses= []}


let get_exports {exports} = exports

let get_null_paths {null_paths} = null_paths

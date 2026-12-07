(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)
open! IStd
module F = Format
open PulseBasicInterface
module Memory = PulseBaseMemory
module Stack = PulseBaseStack
module AddressAttributes = PulseBaseAddressAttributes

(* {2 Abstract domain description } *)

type t =
  { heap: Memory.t
  ; stack: Stack.t
  ; attrs: AddressAttributes.t
  ; storage_views: PulseStorageView.t [@yojson_drop_if PulseStorageView.is_empty] }
[@@deriving compare, equal, yojson_of]

let upgrade_legacy_layout astate =
  (* A payload stored before [storage_views] existed holds three-field blocks: read only the fields
     it has, never the missing one. *)
  if Obj.size (Obj.repr astate) > 3 then astate
  else
    { heap= astate.heap
    ; stack= astate.stack
    ; attrs= astate.attrs
    ; storage_views= PulseStorageView.empty }


let empty =
  { heap=
      Memory.empty
      (* TODO: we could record that 0 is an invalid address at this point but this makes the
         analysis go a bit overboard with the Nullptr reports. *)
  ; stack= Stack.empty
  ; attrs= AddressAttributes.empty
  ; storage_views= PulseStorageView.empty }


type cell = Memory.Edges.t * Attributes.t

let pp_storage_views fmt storage_views =
  if not (PulseStorageView.is_empty storage_views) then
    F.fprintf fmt ";@;storage_views=@[<hv>%a@]" PulseStorageView.pp storage_views


let pp_no_attrs fmt {heap; stack; storage_views} =
  F.fprintf fmt "{@[<v1> roots=@[<hv>%a@];@;mem  =@[<hv>%a@]%a@]}" Stack.pp stack Memory.pp heap
    pp_storage_views storage_views


let pp fmt {heap; stack; attrs; storage_views} =
  let attrs =
    if Language.curr_language_is Python then
      let filter_attribute (attr : Attribute.t) =
        match attr with
        | Attribute.Allocated _
        | AwaitedAwaitable
        | MustBeAwaited
        | MustNotBeTainted _
        | StaticType _
        | Tainted _ ->
            true
        | _ ->
            false
      in
      let attrs = AddressAttributes.map (Attributes.filter ~f:filter_attribute) attrs in
      AddressAttributes.filter
        (fun _ attr ->
          let set = Attributes.filter attr ~f:filter_attribute in
          not (Attributes.is_empty set) )
        attrs
    else attrs
  in
  F.fprintf fmt "{@[<v1> roots=@[<hv>%a@];@;mem  =@[<hv>%a@];@;attrs=@[<hv>%a@]%a;@]}" Stack.pp
    stack Memory.pp heap AddressAttributes.pp attrs pp_storage_views storage_views


let subst_var ~for_summary ((old, replacement) as subst)
    ({heap; stack; attrs; storage_views} as astate) =
  let open SatUnsat.Import in
  let* stack' = if for_summary then Stack.subst_var subst stack else Sat stack in
  let+ heap' = Memory.subst_var ~for_summary subst heap in
  let attrs' = AddressAttributes.subst_var subst attrs in
  let storage_views' =
    if PulseStorageView.is_empty storage_views then storage_views
    else
      PulseStorageView.map storage_views ~f:(fun v ->
          if AbstractValue.equal v old then replacement else v )
  in
  if
    phys_equal heap heap' && phys_equal stack stack' && phys_equal attrs attrs'
    && phys_equal storage_views storage_views'
  then astate
  else {heap= heap'; stack= stack'; attrs= attrs'; storage_views= storage_views'}

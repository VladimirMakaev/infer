(*
 * Copyright (c) 2009-2013, Monoidics ltd.
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

(** The Smallfoot Intermediate Language: Call Flags *)

open! IStd
module F = Format

(** Flags for a procedure call *)
type t =
  { cf_assign_last_arg: bool
  ; cf_injected_destructor: bool
        (** true if this is an implicit C++ destructor call that the programmer did not write:
            either injected by the clang frontend at a scope exit, or synthesised by an analysis for
            a [delete] expression, which the frontend translates to the builtin alone *)
  ; cf_interface: bool
  ; cf_is_objc_block: bool
  ; cf_is_objc_getter_setter: bool
  ; cf_virtual: bool
  ; cf_return_null_checked: bool
        (** true if the value returned by this call is null-checked by the caller before use. Read
            by nullability checkers to suppress missing-annotation reports at the call site when the
            caller already handles a possible nil. Also set by the clang frontend on the allocation
            of a C++ new-expression whose initialization is null-checked. *)
  ; cf_optional_value_caught: bool
        (** a single matching C++ handler catches bad_optional_access from this optional::value call
        *)
  ; cf_caller_ret_annots: Annot.Item.t
        (** annotations the caller has decided about the return value of this specific call,
            independent of any annotations on the callee's procdesc. Populated by frontends that
            recover information about how the caller treats the result (e.g. the Swift frontend
            recognising that the caller sees an ObjC-method result as [Optional<T>]). Combined with
            the callee's [ret_annots] when checkers consult nullability. Also carries the facts
            below that the clang frontend knows about the expression a call comes from. *) }
[@@deriving compare, equal, hash, normalize]

let destroying_delete = {Annot.class_name= "__infer_destroying_delete"; parameters= []}

let virtual_delete = {Annot.class_name= "__infer_virtual_delete"; parameters= []}

let standard_deallocation = {Annot.class_name= "__infer_standard_deallocation"; parameters= []}

let trivial_destructor = {Annot.class_name= "__infer_trivial_destructor"; parameters= []}

let call_facts =
  [ ("destroying_delete", destroying_delete)
  ; ("virtual_delete", virtual_delete)
  ; ("standard_deallocation", standard_deallocation)
  ; ("trivial_destructor", trivial_destructor) ]


let has_annot annot {cf_caller_ret_annots} = List.exists cf_caller_ret_annots ~f:(Annot.equal annot)

let is_destroying_delete = has_annot destroying_delete

let is_virtual_delete = has_annot virtual_delete

let is_standard_deallocation = has_annot standard_deallocation

let deallocation_layout_name = "__infer_deallocation_layout"

let deallocation_layout ~size ~alignment =
  let int name =
    Option.map ~f:(fun n -> {Annot.name= Some name; value= Annot.Str (Int.to_string n)})
  in
  if Option.is_none size && Option.is_none alignment then None
  else
    Some
      { Annot.class_name= deallocation_layout_name
      ; parameters= Option.to_list (int "size" size) @ Option.to_list (int "alignment" alignment) }


let deallocation_layout_of_annots annots =
  match
    List.find annots ~f:(fun (annot : Annot.t) ->
        String.equal annot.class_name deallocation_layout_name )
  with
  | None ->
      (None, None)
  | Some annot ->
      let int name =
        match Annot.find_parameter annot ~name with
        | Some (Annot.Str n) ->
            Int.of_string_opt n
        | _ ->
            None
      in
      (int "size", int "alignment")


let get_deallocation_layout {cf_caller_ret_annots} =
  deallocation_layout_of_annots cf_caller_ret_annots


let is_trivial_destructor_call = has_annot trivial_destructor

let pp f
    ({ cf_assign_last_arg
     ; cf_injected_destructor
     ; cf_interface
     ; cf_is_objc_block
     ; cf_is_objc_getter_setter
     ; cf_virtual
     ; cf_return_null_checked
     ; cf_optional_value_caught
     ; cf_caller_ret_annots }
     [@warning "+missing-record-field-pattern"] ) =
  if cf_assign_last_arg then F.pp_print_string f " assign_last" ;
  if cf_injected_destructor then F.pp_print_string f " injected" ;
  if cf_interface then F.pp_print_string f " interface" ;
  if cf_is_objc_block then F.pp_print_string f " objc_block" ;
  if cf_is_objc_getter_setter then F.pp_print_string f " objc_getter_setter" ;
  if cf_virtual then F.pp_print_string f " virtual" ;
  if cf_return_null_checked then F.pp_print_string f " return_null_checked" ;
  if cf_optional_value_caught then F.pp_print_string f " optional_value_caught" ;
  let caller_ret_annots =
    List.fold call_facts ~init:cf_caller_ret_annots ~f:(fun annots (name, fact) ->
        if List.mem annots fact ~equal:Annot.equal then (
          F.fprintf f " %s" name ;
          List.filter annots ~f:(fun annot -> not (Annot.equal annot fact)) )
        else annots )
  in
  let caller_ret_annots =
    match deallocation_layout_of_annots caller_ret_annots with
    | None, None ->
        caller_ret_annots
    | size, alignment ->
        let pp_opt name f = Option.iter ~f:(F.fprintf f " %s=%d" name) in
        F.fprintf f " deallocation_layout%a%a" (pp_opt "size") size (pp_opt "alignment") alignment ;
        List.filter caller_ret_annots ~f:(fun (annot : Annot.t) ->
            not (String.equal annot.class_name deallocation_layout_name) )
  in
  if not (List.is_empty caller_ret_annots) then
    F.fprintf f " caller_ret_annots=%a" Annot.Item.pp caller_ret_annots ;
  ()


let default =
  { cf_assign_last_arg= false
  ; cf_injected_destructor= false
  ; cf_interface= false
  ; cf_is_objc_block= false
  ; cf_is_objc_getter_setter= false
  ; cf_virtual= false
  ; cf_return_null_checked= false
  ; cf_optional_value_caught= false
  ; cf_caller_ret_annots= Annot.Item.empty }

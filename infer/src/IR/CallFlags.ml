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
  ; cf_constant_evaluated: bool
        (** true if the compiler evaluates this call, as in the operand of a C++ [ConstantExpr] such
            as an immediate invocation of a [consteval] function: the program compiled, so the call
            returned normally *)
  ; cf_caller_ret_annots: Annot.Item.t
        (** annotations the caller has decided about the return value of this specific call,
            independent of any annotations on the callee's procdesc. Populated by frontends that
            recover information about how the caller treats the result (e.g. the Swift frontend
            recognising that the caller sees an ObjC-method result as [Optional<T>]). Combined with
            the callee's [ret_annots] when checkers consult nullability. Also holds the integer that
            the call is known to return, as the [__infer_returned_value] annotation that Pulse
            assumes (see [with_returned_value]); that one is not a nullability annotation. *) }
[@@deriving compare, equal, hash, normalize]

let pp f
    ({ cf_assign_last_arg
     ; cf_injected_destructor
     ; cf_interface
     ; cf_is_objc_block
     ; cf_is_objc_getter_setter
     ; cf_virtual
     ; cf_return_null_checked
     ; cf_optional_value_caught
     ; cf_constant_evaluated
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
  if cf_constant_evaluated then F.pp_print_string f " constant_evaluated" ;
  if not (List.is_empty cf_caller_ret_annots) then
    F.fprintf f " caller_ret_annots=%a" Annot.Item.pp cf_caller_ret_annots ;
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
  ; cf_constant_evaluated= false
  ; cf_caller_ret_annots= Annot.Item.empty }


let returned_value_annotation = "__infer_returned_value"

let with_returned_value value flags =
  let annot =
    { Annot.class_name= returned_value_annotation
    ; parameters= [{Annot.name= None; value= Annot.Str (Z.to_string (IntLit.to_big_int value))}] }
  in
  {flags with cf_caller_ret_annots= annot :: flags.cf_caller_ret_annots}


let returned_value {cf_caller_ret_annots} =
  List.find_map cf_caller_ret_annots ~f:(fun {Annot.class_name; parameters} ->
      match parameters with
      | [{Annot.name= None; value= Annot.Str value}]
        when String.equal class_name returned_value_annotation ->
          Option.try_with (fun () -> IntLit.of_big_int (Z.of_string value))
      | _ ->
          None )

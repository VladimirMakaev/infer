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

val pp : F.formatter -> t -> unit

val default : t
(** Default value where all fields are set to false / empty *)

(** The following facts are kept in [cf_caller_ret_annots] so that the layout of call flags does not
    change: captures without them read as calls without the fact. *)

val destroying_delete : Annot.t
(** on the [__delete] builtin call of a [delete] expression: the deallocation function selected for
    the [delete] expression is a destroying [operator delete]: it runs instead of the destructor and
    owns the destruction of the object *)

val virtual_delete : Annot.t
(** on the [__delete] builtin call of a [delete] expression: the object is deleted through a virtual
    destructor, so the deallocation function of its dynamic type runs rather than the one selected
    in its static type *)

val standard_deallocation : Annot.t
(** set on a call to a replaceable global [operator delete] or [operator delete[]] (forms after the
    pointer: none, size, alignment, nothrow), as clang classifies the callee; never on a placement
    form, which is an ordinary function, nor on a function merely named that way *)

val deallocation_layout : size:int option -> alignment:int option -> Annot.t option
(** on the [__delete] builtin call: the values clang passes to the size and the alignment parameters
    of the deallocation function the expression selects, when it has them and they are known *)

val is_destroying_delete : t -> bool

val is_virtual_delete : t -> bool

val is_standard_deallocation : t -> bool

val get_deallocation_layout : t -> int option * int option
(** the [deallocation_layout] of the call: size, alignment *)

val trivial_destructor : Annot.t
(** on a call to a C++ destructor whose declaration clang considers trivial: the call does nothing
*)

val is_trivial_destructor_call : t -> bool

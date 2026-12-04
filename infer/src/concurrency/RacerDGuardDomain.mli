(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

open! IStd

include AbstractDomain.S

val bottom : t

val initial : t

val compare : t -> t -> int

val is_empty : t -> bool

val normalize : HilExp.access_expression -> HilExp.access_expression

val set : HilExp.access_expression -> counted:bool -> t -> t

val move : guard:HilExp.access_expression -> from:HilExp.access_expression -> t -> t

val held_count : t -> int

val export : FormalMap.t -> t -> t

val is_visible : FormalMap.t -> HilExp.access_expression -> bool
(** a global, a formal or a by-reference capture of this lambda, possibly through fields *)

val is_by_ref_capture : Pvar.t -> bool
(** the pvar a lambda body uses for a variable it captures by reference *)

val is_trusted : object_local:(Pvar.t -> bool) -> FormalMap.t -> HilExp.access_expression -> bool
(** the guard, as written where it is used, is reached through no name that can alias another one
    used here: not through a local pointer or reference, a pointer field, a copied capture, an array
    element or the closure object of a lambda; [object_local] tells the locals declared as objects
*)

val local_held_count : FormalMap.t -> t -> int

val subst_guard :
     callee_formals:FormalMap.t
  -> actuals:HilExp.t list
  -> captured:(HilExp.access_expression -> HilExp.access_expression option)
  -> HilExp.access_expression
  -> HilExp.access_expression option
(** the caller's guard for a guard of the callee, through formals, globals and [captured], which
    gives how the caller would write the object a by-reference capture of a lambda it built names *)

val compose :
     callee_formals:FormalMap.t
  -> actuals:HilExp.t list
  -> captured:(HilExp.access_expression -> HilExp.access_expression option)
  -> effects:t
  -> t
  -> t
(** Substitute the formal effects onto actual guards simultaneously. An ensure replaces a bit; it
    never contributes a scalar acquisition, including when the bit was already counted. *)

val keys : t -> HilExp.access_expression list
(** every guard the effects mention *)

val exact_binding :
     object_local:(Pvar.t -> bool)
  -> caller_formals:FormalMap.t
  -> callee_formals:FormalMap.t
  -> actuals:HilExp.t list
  -> captured:(HilExp.access_expression -> HilExp.access_expression option)
  -> HilExp.access_expression list
  -> bool
(** each callee guard is bound to a trusted caller guard, distinct ones to disjoint objects *)

(** effects on guards callers can name, with the callee's lock effect as if its guards were counted
    like any other lock when there are some, for callers that cannot bind them; stored as [t]
    otherwise *)
type 'shadow summary

val make_summary : shadow:'shadow -> t -> 'shadow summary

val lost_summary : shadow:'shadow -> 'shadow summary
(** the summary of a callee that lost track of its guards, whose effect on the locks held may be on
    its callers' guards *)

val summary_lost : 'shadow summary -> bool

val summary_effects : 'shadow summary -> t

val summary_shadow : 'shadow summary -> 'shadow option

val pp_summary :
  (Format.formatter -> 'shadow -> unit) -> Format.formatter -> 'shadow summary -> unit

val effect_counts : t -> int * int

val modified_guards : t -> HilExp.access_expression list

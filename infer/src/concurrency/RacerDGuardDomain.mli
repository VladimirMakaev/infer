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

val local_held_count : FormalMap.t -> t -> int

val subst_guard :
     callee_formals:FormalMap.t
  -> actuals:HilExp.t list
  -> HilExp.access_expression
  -> HilExp.access_expression option

val compose : callee_formals:FormalMap.t -> actuals:HilExp.t list -> effects:t -> t -> t
(** Substitute the formal effects onto actual guards simultaneously. An ensure replaces a bit; it
    never contributes a scalar acquisition, including when the bit was already counted. *)

val effect_counts : t -> int * int

val modified_guards : t -> HilExp.access_expression list

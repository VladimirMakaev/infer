(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

open! IStd

val is_known_cheap_copy : Tenv.t -> Typ.name -> bool
(** Check if a struct name is known to be a cheap copy for unnecessary copy checker. *)

val is_shallow_copy_view : Tenv.t -> Typ.name -> bool
(** A mutable [Eigen::Ref], whose copy constructor copies the view and none of the viewed elements.
    Eigen's view classes copy their members and nothing else, and every other member and base of the
    captured type is a pointer, an integer, or trivially copyable and made of integers, so that its
    copy runs no constructor code. The copy assignment may still copy elements, so only constructing
    a copy is cheap. *)

(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

open! IStd

(* PROTOTYPE ONLY: arms of the defaulted-members design measurement,
   DM_PROTO_ARM=none|flag|trans|full|narrow (default narrow) *)

val translate : unit -> bool
(** translate odr-used defaulted copy/move members of classes in headers *)

val gates : unit -> bool
(** let the vector element models accept defaulted members as well as implicit ones *)

val narrow : unit -> bool
(** the narrow translation: constructors only, no trivially copyable class, no on-demand translation
    of callees from inside them, and no unnecessary-copy report inside a defaulted member *)

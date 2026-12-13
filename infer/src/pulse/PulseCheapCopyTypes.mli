(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

open! IStd

val is_known_cheap_copy : Tenv.t -> Typ.name -> bool
(** Check if a struct name is known to be a cheap copy for unnecessary copy checker. *)

val is_cheap_tuple : Tenv.t -> Typ.name -> bool
(** Whether this is a [std::tuple] whose members are all trivially copyable. Like [std::pair], such
    a tuple is not trivially copyable itself, as it declares its copy assignment, but
    copy-constructing it only copies the members. Constructing another type from it may convert each
    member, and assigning it runs each member's assignment, at any cost, so this is not known for
    those copies. *)

val get_optional_payload : Typ.name -> Typ.t option
(** The value type of a [std::optional], [folly::Optional] or [boost::optional] *)

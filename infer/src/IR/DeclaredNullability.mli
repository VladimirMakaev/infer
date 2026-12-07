(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

open! IStd

(** What one declaration of a C function or C++ method says about the nullability of each of its
    parameters and of its result. The capture database keeps one row of attributes per procedure,
    taken from one of its declarations, so the declarations of the other translation units are
    recorded separately, one of these per procedure and translation unit. *)

type nullability = {nonnull: bool; nullable: bool} [@@deriving equal]

type t = {formals: nullability list; ret: nullability} [@@deriving equal]

val of_attributes : ProcAttributes.t -> t option
(** the nullability annotations of a declaration, [None] when it has none *)

val resolve : local:t option -> t list -> t
(** What holds at a call from a translation unit whose declaration is [local], given the
    declarations of the other translation units (those of [local] may be among them). A position
    that [local] makes nonnull or nullable keeps that contract. Any other position is nullable when
    some declaration says so, otherwise nonnull when some declaration says so: declarations
    elsewhere that contradict each other leave the null case of a result possible and do not require
    an argument. The result does not depend on the order of the declarations. *)

val records : Procname.t -> bool
(** the procedures whose declarations are recorded: C functions and C++ methods *)

module SQLite : SqliteUtils.Data with type t = t

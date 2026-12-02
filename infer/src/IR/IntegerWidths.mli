(*
 * Copyright (c) 2009-2013, Monoidics ltd.
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

(** The Smallfoot Intermediate Language: Types *)

open! IStd

type t = {char_width: int; short_width: int; int_width: int; long_width: int; longlong_width: int}
[@@deriving compare, equal]

val java : t

val load : SourceFile.t -> t option

(** the stored form, protobuf *)
module SQLite : sig
  val to_protobuf : t -> string
  (** the stored protobuf form *)

  val of_protobuf : string -> t
  (** dies on a malformed value *)

  val serialize : source_file:string -> t option -> Sqlite3.Data.t
  (** [source_file]: the source file the widths belong to, for [--capture-check-codec] *)

  val deserialize : Sqlite3.Data.t -> t option
end

val width_of_ikind : t -> Typ.ikind -> int

val range_of_ikind : t -> Typ.ikind -> Z.t * Z.t

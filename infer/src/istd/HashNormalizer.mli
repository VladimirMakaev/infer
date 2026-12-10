(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

open! Core

(** a hashed type with a normalization function which respects equality *)
module type NormalizedT = sig
  include Stdlib.Hashtbl.HashedType

  val normalize : t -> t
  [@@warning "-unused-value-declaration"]
  (** required for the [Make] functor *)
end

(** normalizer module which uses a hashtable to store normalized representatives *)
module type S = sig
  (** type the normalizer works on *)
  type t

  val normalizer_hash : t -> int
  (** the hash of the normalizer's hashtable; it respects equality *)

  val hash_normalize : t -> t
  (** return equal normalized representative *)

  val hash_normalize_opt : t option -> t option
  (** helper for normalizing options; does not store option value in hashtable *)

  val hash_normalize_list : t list -> t list
  (** helper for normalizing lists; does not store list (or sublists) in hashtable *)
end

module Make (T : NormalizedT) : S with type t = T.t

(** normalizer for strings, lists are recursively normalized *)
module String : S with type t = string

module Int64 : S with type t = int64

val mix : int -> int -> int
(** combine a hash with the hash of the next component, for the normalizers' hashes built from the
    hashes of a value's parts *)

(** a key of the tables of the normalizers made by the [normalize] deriver: a value with its
    normalizer hash, computed once per lookup and kept for when the table grows *)
type 'a keyed = {hash: int; value: 'a}

val hash_option : ('a -> int) -> 'a option -> int

val hash_list : ('a -> int) -> 'a list -> int

val legacy_when : ('a -> bool) -> legacy:('a -> int) -> default:('a -> int) -> 'a -> int
(** [legacy_when test ~legacy] is a [[@@normalize.hash]] override that hashes the values [x] for
    which [test x] holds with [legacy x], and other values with the hash built from their parts.
    [test] must reject the parts of the same type of a value it rejects: they are hashed while that
    value is, without being tested again, so that a deep value is tested once and not at every
    level. *)

val reset_all_normalizers : unit -> unit
(** reset hashtables in all normalizers made with [Make] *)

val register_reset : (unit -> unit) -> unit
(** register a function to run when [reset_all_normalizers] is run *)

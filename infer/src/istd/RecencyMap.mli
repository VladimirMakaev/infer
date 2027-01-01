(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

open! Core
module F = Format

module type Config = sig
  val limit : int
  [@@warning "-unused-value-declaration"]
  (** the maximum number [N] of bindings to keep around *)
end

(** A functional map interface where only the [N] most recently-accessed elements are guaranteed to
    be persisted, similarly to an LRU cache. The map stores at most [2*N] elements. *)
module type S = sig
  (** Note that the derived [compare] and [equal] functions are sensitive to the underlying
      implementation and in particular won't equate some objects that denote the same map. *)
  type t [@@deriving compare, equal]

  type key

  type value

  val pp : F.formatter -> t -> unit

  val empty : t

  val add : ?keep_all:bool -> key -> value -> t -> t
  (** [add ~keep_all:true] keeps the bindings that [add] would throw away, so the map may then hold
      more than [2*N] elements; the [2*N] most recent ones are the same as with [add] *)

  val bindings : t -> (key * value) list

  val exists : t -> f:(key * value -> bool) -> bool

  val for_all : t -> f:(key * value -> bool) -> bool

  val filter : t -> f:(key * value -> bool) -> t

  val find_opt : key -> t -> value option

  val iter : t -> f:(key * value -> unit) -> unit

  val fold : t -> init:'acc -> f:('acc -> key * value -> 'acc) -> 'acc

  val fold_map : t -> init:'acc -> f:('acc -> key -> value -> 'acc * value) -> 'acc * t

  val is_empty : t -> bool

  val map : t -> f:(value -> value) -> t

  val mapi : t -> f:(key -> value -> value) -> t

  val mem : t -> key -> bool

  val union_left_biased : t -> t -> t
  (** the bindings that [add ~keep_all:true] kept beyond the limit are not in the union *)

  val to_seq : t -> (key * value) Seq.t

  val merge : f:(key -> value option -> value option -> value option) -> t -> t -> t
  (** the bindings that [add ~keep_all:true] kept beyond the limit are not merged *)

  val add_loss_from : from:t -> t -> t
  (** [add_loss_from ~from map] is [map], also remembered as possibly missing bindings if [from] is,
      for when [map] is rebuilt from the bindings of [from] *)

  val is_lossy : t -> bool
  (** whether a binding may have been thrown away because of the limit *)

  val forget_kept : t -> t
  (** the map without the bindings that [add ~keep_all:true] kept and [add] would have thrown away,
      remembered as possibly missing bindings if there were some *)

  val find_kept_opt : key -> t -> value option
  (** the binding of [key] if it is one that [add ~keep_all:true] kept and [add] would have thrown
      away *)

  val rebuild : t -> f:(key * value -> key * value) -> t
  (** the map with each binding replaced by [f binding], added again in the order of [fold], except
      that the bindings [add ~keep_all:true] kept stay kept *)
end

module Make
    (Key : PrettyPrintable.PrintableEquatableOrderedType)
    (Value : PrettyPrintable.PrintableOrderedType)
    (Config : Config) : S with type key = Key.t and type value = Value.t

(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

open! IStd
open PulseBasicInterface

module type S = sig
  type key

  type in_map_t

  type out_of_map_t

  module Access : Access.S with type key := key

  module Edges : sig
    include RecencyMap.S with type key = Access.t and type value = out_of_map_t

    val mapi : t -> f:(key -> out_of_map_t -> in_map_t) -> t

    val canonicalize : get_var_repr:(AbstractValue.t -> AbstractValue.t) -> t -> t

    val merge :
      f:(key -> out_of_map_t option -> out_of_map_t option -> in_map_t option) -> t -> t -> t
  end

  include PrettyPrintable.PPMonoMap with type key := key and type value = Edges.t

  val compare : t -> t -> int

  val equal : t -> t -> bool

  val register_address : key -> t -> t

  val add_edge : key -> Access.t -> in_map_t -> t -> t

  val find_edge_opt :
       ?get_var_repr:(AbstractValue.t -> AbstractValue.t)
    -> key
    -> Access.t
    -> t
    -> out_of_map_t option

  val has_edge : key -> Access.t -> t -> bool

  val is_allocated : t -> key -> bool
  (** whether the address has a non-empty set of edges *)
end

include
  S
    with type key := AbstractValue.t
     and type out_of_map_t := AbstractValue.t * ValueHistory.t
     and type in_map_t := AbstractValue.t * ValueHistory.t

val yojson_of_t : t -> Yojson.Safe.t

val set_constructor_this : AbstractValue.t option -> unit
(** record the address of the variable [this] when analysing a constructor; with [add_edge], the
    object it points to keeps all its edges in the memory, whatever the recency limit *)

val is_object_under_construction : t -> AbstractValue.t -> bool
(** whether, in the constructor being analysed, [this] points to the address in the memory *)

val add_edge_within_limit :
  AbstractValue.t -> Access.t -> AbstractValue.t * ValueHistory.t -> t -> t
(** [add_edge] with the recency limit on every address, for the pre *)

val is_edge_kept_beyond_limit : AbstractValue.t -> Access.t -> t -> bool
(** whether the memory has the edge only because the object under construction kept it beyond the
    limit *)

val refresh_edge_kept_beyond_limit : AbstractValue.t -> Access.t -> t -> t
(** the edge moved back among the most recent ones of the address if it was kept beyond the limit,
    when the constructor accesses it *)

val forget_edges_kept_beyond_limit : t -> t
(** the memory with the recency limit on every address, for the post of a summary *)

val forget_edges_of_object_kept_beyond_limit : t -> t
(** the memory with the recency limit on the object under construction, as the checks for leaks and
    unreachable values see it *)

val canonicalize : get_var_repr:(AbstractValue.t -> AbstractValue.t) -> t -> t SatUnsat.t
(** replace each address in the heap by its canonical representative according to the current
    equality relation, represented by [get_var_repr]; also remove addresses that point to empty
    edges *)

val subst_var : for_summary:bool -> AbstractValue.t * AbstractValue.t -> t -> t SatUnsat.t

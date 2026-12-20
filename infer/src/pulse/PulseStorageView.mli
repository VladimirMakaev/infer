(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

open! IStd
module AbstractValue = PulseAbstractValue
module ValueHistory = PulseValueHistory
module F = Format

module Offset : sig
  type t

  val compare : t -> t -> int

  val equal : t -> t -> bool

  val yojson_of_t : t -> Yojson.Safe.t

  val pp : F.formatter -> t -> unit

  val zero : t

  val of_int : Z.t -> t

  val of_var : AbstractValue.t -> t
  (** The variable denotes a signed byte offset, not an element index. For unknown element sizes the
      caller must supply the symbolic byte-offset computation. *)

  val add : t -> t -> t

  val sub : t -> t -> t

  val scale : Z.t -> t -> t

  val as_int : t -> Z.t option

  val normalize :
       get_repr:(AbstractValue.t -> AbstractValue.t)
    -> as_int:(AbstractValue.t -> Z.t option)
    -> t
    -> t

  val fold_variables : t -> init:'a -> f:('a -> AbstractValue.t -> 'a) -> 'a
end

module Width : sig
  type t = private Known of Z.t | Symbolic of AbstractValue.t

  val compare : t -> t -> int

  val equal : t -> t -> bool

  val yojson_of_t : t -> Yojson.Safe.t

  val pp : F.formatter -> t -> unit

  val known : Z.t -> t
  (** Byte widths must be strictly positive. Symbolic widths are kept distinct until proved equal;
      they never justify a disjointness proof. *)

  val symbolic : AbstractValue.t -> t

  val of_integer_type : IntegerWidths.t -> Typ.t -> t option
  (** Known integer storage size in target addressable bytes. Pointer, record and floating ABI
      layout is not guessed from [long] or from the host; clients retain symbolic sizes. *)
end

type location = {base: AbstractValue.t; byte_offset: Offset.t}

(** The physical coordinate is [location,width]. A scalar cache also records its interpretation: the
    same bytes loaded as signed/unsigned integers or as floats need not have equal values. *)
type cell = {location: location; width: Width.t; typ: Typ.t}

type contents = AbstractValue.t * ValueHistory.t

val normalize_cell :
     get_repr:(AbstractValue.t -> AbstractValue.t)
  -> as_int:(AbstractValue.t -> Z.t option)
  -> cell
  -> cell

type t

val compare : t -> t -> int

val equal : t -> t -> bool

val yojson_of_t : t -> Yojson.Safe.t

val pp : F.formatter -> t -> unit

val empty : t

val is_empty : t -> bool

val bind : pointer:AbstractValue.t -> location -> t -> t
(** Associate a program pointer value with byte storage without allocating it. Conflicting
    associations are retained as ambiguity; [resolve] then declines to pick a location. *)

val resolve : pointer:AbstractValue.t -> t -> location option

val resolve_root : pointer:AbstractValue.t -> t -> location option
(** Compose unique pointer bindings into physical coordinates. An unbound pointer is its own storage
    root; cycles and ambiguous origins do not establish a coordinate. *)

val overlay_bindings : from:t -> t -> t
(** Add translated pointer bindings without treating cached reads as writes. *)

val find : cell -> t -> contents option
(** Reuse requires an identical location, width and access type. This does not check pointer
    validity; the client must check the original program pointer before accessing its logical
    storage. *)

val has_cell : cell -> t -> bool
(** Includes an invalidated cache. Clients must not recover its stale pre-state contents. *)

val untouched : cell -> t -> bool
(** No actual or possible write may overlap [cell]: none happened while the relation was empty
    ({!note_unrecorded_write}), nothing is havocked, since a havocked base may alias any other, and
    no written view possibly overlaps it. Only then do contents read at entry still describe these
    bytes. *)

val note_unrecorded_write : t -> t
(** Record that a write happened that this relation does not otherwise describe, e.g. one made while
    it was empty. The relation stays empty for {!is_empty}, comparison and printing, so states
    without views are unchanged; only {!untouched} becomes false. *)

val keep_unrecorded_writes : from:t -> t -> t
(** [note_unrecorded_write] if [from] has an unrecorded write *)

val absorb_unrecorded_writes : from:t -> t -> t
(** a callee's unrecorded write in the caller: only the mark while the caller's relation is empty,
    otherwise every cached value is forgotten too *)

val cache_read : cell -> contents -> t -> t
(** Remember a read without inventing a write or invalidating other widths. *)

val write : ?may_alias:(AbstractValue.t -> AbstractValue.t -> bool) -> cell -> contents -> t -> t
(** Replace this view and forget every possibly overlapping cached view. Distinct bases may alias
    unless the client supplies a proof otherwise. No byte decomposition is assumed. *)

val forget_write : ?may_alias:(AbstractValue.t -> AbstractValue.t -> bool) -> cell -> t -> t
(** A possible write with unknown contents has the same overlap effect as a known write. *)

val havoc : ?may_alias:(AbstractValue.t -> AbstractValue.t -> bool) -> AbstractValue.t -> t -> t

val havoc_all : t -> t

val forget_views : of_base:(AbstractValue.t -> bool) -> t -> t
(** Forget the views whose base satisfies [of_base], and record no write: for a write to the stack
    slot of a variable of the procedure, which callers never see. *)

val has_unrecorded_writes : t -> bool

val mark_unstable : AbstractValue.t -> t -> t
(** The value's identity is an assumption about results rather than about storage, e.g. two results
    of an unknown call that are only assumed equal: forget its views and root no view there again.
    Marks of values that stay visible go into summaries, see {!absorb_marks}. *)

val add_alias : later:AbstractValue.t -> earlier:AbstractValue.t -> t -> t
(** [later] was read from bytes that [earlier] had been read from, with nothing written there in
    between, so the two are equal: key views as if they were *)

val fold_aliases :
  t -> init:'a -> f:('a -> later:AbstractValue.t -> earlier:AbstractValue.t -> 'a) -> 'a

val key_repr :
  t -> get_repr:(AbstractValue.t -> AbstractValue.t) -> AbstractValue.t -> AbstractValue.t
(** the representative for keys of a normalized relation: [get_repr], then its aliases *)

val absorb_marks : from:t -> t -> t
(** add the unstable values and the aliases of [from], translated to the same values *)

val is_unstable : AbstractValue.t -> t -> bool

val exists_unstable : t -> f:(AbstractValue.t -> bool) -> bool

val cardinal_cells : t -> int

val is_all_havocked : t -> bool

val has_effects : t -> bool

val normalize :
  get_repr:(AbstractValue.t -> AbstractValue.t) -> as_int:(AbstractValue.t -> Z.t option) -> t -> t
(** Canonicalize pointer/base, offset, width and contents references. Conflicting caches are
    forgotten rather than unifying numerical pointers with storage or dropping a program path. *)

val map :
  ?f_history:(ValueHistory.t -> ValueHistory.t) -> f:(AbstractValue.t -> AbstractValue.t) -> t -> t

val join : t -> t -> t
(** Retain all possible origins when both sides have a binding, and only agreed contents. *)

val fold_cells : t -> init:'a -> f:('a -> cell -> contents option -> 'a) -> 'a

val fold_writes : t -> init:'a -> f:('a -> cell -> contents option -> 'a) -> 'a
(** Actual or possible write effects; cached reads are not writes. *)

val fold_havocked : t -> init:'a -> f:('a -> AbstractValue.t -> 'a) -> 'a

val references_from : AbstractValue.t -> t -> AbstractValue.Set.t
(** Reference edges for summary/GC: a bound pointer references its base/offset; a base references
    its cells' offset/width variables and stored values. These are not separating heap edges. *)

val filter : is_live:(AbstractValue.t -> bool) -> t -> t
(** Keep only what live values reach. Dropping a havocked base or a written view is still a write:
    the result then has an unrecorded write ({!note_unrecorded_write}). Dropped read caches are not
    writes. *)

(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

open! IStd
module F = Format

(** Type meant to represent abstract addresses based on access paths. It currently distinguishes
    between paths

    - rooted at formal parameters (these are identified by the parameter index and the path without
      the root variable, though that variable is kept for pretty printing);
    - rooted at global variables;
    - non access-path expressions representing class objects (java only);
    - rooted at values passed to a callee that the caller cannot name, eg returned by a call
      (opaque);
    - rooted at an object reached from a formal parameter by one step that accesses cannot spell,
      [container_of] or a [void *] read as a pointer to a struct (hops). Within a thread a hop is
      identified by the parameter index, the accesses before the step and the path after it.

    Notably, there are no addresses rooted at the address of a local (because proving aliasing
    between those is difficult).

    There are two notions of equality:

    - Equality for comparing two addresses within the same thread/process/trace. Under this,
      identical globals and identical class objects compare equal. Parameter-rooted paths compare
      equal if their parameter indices, types and lists of accesses are equal. Opaque paths compare
      equal if their types and lists of accesses are equal.
    - Equality for comparing two addresses in two distinct threads/traces. Globals and class objects
      are compared in the same way, but parameter-rooted, opaque and hop paths need only have equal
      types (modulo type qualifiers) and lists of accesses (ie [x.f.g == y.f.g]). This allows
      demonically aliasing parameters in *distinct* threads. *)

include PrettyPrintable.PrintableOrderedType

val describe : F.formatter -> t -> unit
(** human readable description *)

val equal : t -> t -> bool

val equal_across_threads : Tenv.t -> t -> t -> bool

val may_alias_across_threads : Tenv.t -> t -> t -> bool
(** [equal_across_threads], or an object reached through the fields of one parameter-rooted path may
    be the root of the other: [x.f.g.h] may alias [y.h] in distinct threads if [x.f.g] and [y] are
    objects of the same class and [x.f.g] is the first object of that class on the path *)

type alias_direction =
  | SameObject  (** the two paths are equal, so their root objects are the same *)
  | SecondUnderFirst  (** the root of the second address is reached from the root of the first *)
  | FirstUnderSecond  (** the root of the first address is reached from the root of the second *)

val may_alias_across_threads_direction : Tenv.t -> t -> t -> alias_direction option
(** [may_alias_across_threads] together with the direction in which the two root objects were
    identified; [None] exactly when [may_alias_across_threads] is false *)

val normalise_across_threads : Tenv.t -> t -> t
(** a coarse key for the address such that [equal_across_threads tenv t1 t2] implies
    [equal (normalise_across_threads tenv t1) (normalise_across_threads tenv t2)]; the converse does
    not hold, so users of the key must still check [equal_across_threads] *)

val root_class : t -> Typ.name option
(** Class of the root variable of the expression representing the address *)

val get_path_classes : Tenv.t -> t -> Typ.name list
(** [root_class] and the classes of the objects whose fields a parameter-rooted or opaque path
    accesses, ie the classes whose methods may access the same object through [this]; may contain
    duplicates *)

val get_pointee_typ : Typ.t -> Typ.t option
(** the type pointed to by a pointer or by a [std::unique_ptr] or [std::shared_ptr] *)

val get_typ : Tenv.t -> t -> Typ.t option

val address_of_field : Tenv.t -> t -> Fieldname.t -> t option
(** address of the given field of a struct address or its pointee *)

(** how far a hop moves the pointer it starts from, by a constant: bytes for arithmetic on a [char]
    or [void] pointer, else elements of the type pointed to *)
type displacement = Bytes of IntLit.t | Elements of Typ.t * IntLit.t [@@deriving compare, equal]

val pp_displacement : F.formatter -> displacement -> unit

(** a local pointer set by a hop: from the value of [source], moved back by [displacement] *)
type local_hop = {source: HilExp.AccessExpression.t; displacement: displacement}

(** what [make] and [make_subst] need to name hops: the hop each local pointer was set by, if any *)
type hops = {tenv: Tenv.t; local_hops: Pvar.t -> local_hop option}

type local_value =
  | Value of HilExp.AccessExpression.t  (** the local holds the value of the expression *)
  | HopFrom of HilExp.AccessExpression.t * displacement
      (** the local holds a pointer reached from the value of the expression by a hop *)

val local_value : Tenv.t -> FormalMap.t -> HilExp.t -> used_at:Typ.t -> local_value option
(** what a local pointer variable of type [used_at] holds after [exp] is stored into it; a hop
    starts from a parameter only *)

val make : ?hops:hops -> FormalMap.t -> HilExp.t -> t option
(** convert an expression to a canonical form for an address; a hop whose source is the address of a
    member of an object of the struct it reaches, by the member's offset, is that object's path *)

val resolve_reference : t -> t
(** Replace a lock taken through a reference-typed global by the address its referent's own locks
    use, so that the two are the same lock. A reference cannot be rebound, so its initialiser
    settles what it names; a POINTER can be, so pointers are returned unchanged, as is any address
    whose binding is not a single unambiguous store. *)

val is_class_object : t -> bool
(** is the address a Java class object such as in [synchronized(MyClass.class){}] or
    [static synchronized void foo()] *)

val may_denote_distinct_objects : t -> bool
(** may two objects have this address? Array indices are not part of addresses, and opaque addresses
    of distinct objects are equal if their types and accesses are. *)

val global_key : Pvar.t -> Mangled.t * Typ.template_spec_info * SourceFile.t option
(** identifies a global across translation units: static globals are distinct in each one *)

val get_last_field_or_global : t -> (Fieldname.t, Pvar.t) Either.t option
(** the last field accessed by the address, or else its root if that is a global *)

(** A substitution from formal position indices to address options. [None] is used to for actuals
    that cannot be resolved to an address (eg addresses of locals or arithmetic expressions). *)
type subst

val pp_subst : F.formatter -> subst -> unit [@@warning "-unused-value-declaration"]

val make_subst :
  ?guard_lock:(HilExp.t -> t option) -> ?hops:hops -> FormalMap.t -> HilExp.t list -> subst
(** [make_subst formals actuals] maps the position of each actual to its address in terms of the
    caller's [formals]. If [guard_lock actual] is the lock of a scoped guard, the parameter itself,
    eg a reference to the guard locked or unlocked by the callee, is mapped to that lock instead.
    With [hops], an actual may also be a hop: one through a local set by a hop, or a [container_of]
    or [void *] actual that the callee uses as a pointer to a struct. *)

val without_opaque : subst -> subst
(** maps the actuals that only have an opaque address to [None] *)

val apply_subst : subst -> t -> t option

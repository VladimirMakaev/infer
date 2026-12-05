(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

open! IStd

(** Shared by the checker-side exporters of the summary export, whose format is specified in
    [website/docs/summary-export.md] ("section N" below) and whose schema is
    [infer/src/atd/jsonsummary.atd]: canonical serialization, locations, types and roots. *)

module J = Jsonsummary_t

(** what the format cannot express; the section or disjunct that needs it counts it in [omitted] *)
exception Unexportable of string

(** the procedure is left out of the file, counted in [unexported] under the reason; no section
    catches it *)
exception Unexportable_procedure of string

val unexportable : string -> 'a

(** {2 Unions}

    A union of the schema is a record whose members are all optional, written with exactly one
    member: a union value is one of these with one member set, e.g. [{empty_term with v= Some 1}]. A
    record literal naming every member is a type error when the schema gains one. *)

val empty_type_desc : J.type_desc

val empty_root : J.root

val empty_access : J.access

val empty_term : J.term

val empty_atom : J.atom

val empty_disjunct_kind : J.disjunct_kind

val empty_attribute : J.attribute

val empty_bo_condition : J.bo_condition

val empty_bound : J.bound

val jcs : string -> string
(** the RFC 8785 serialization of a value serialized by atdgen (compact, fields in name order) *)

val subset_violation : string -> string option
(** section 3, on the producer side: the first way a serialized value leaves I-JSON and the format's
    own restrictions, if any: [null], a number with a fraction or an exponent, an integer outside
    +-(2^53-1), invalid UTF-8, a lone surrogate escape, a noncharacter (U+FDD0 to U+FDEF, U+xFFFE
    and U+xFFFF in every plane), nesting deeper than 512. The text must be the exporter's own
    compact output ([jcs] of atdgen's), not arbitrary JSON. Member names are unique by construction:
    atdgen writes each record field once, and every object-shaped list goes through
    [object_members]. *)

val sort_by : ('a -> string) -> 'a list -> 'a list
(** sort by the bytewise order of the RFC 8785 serialization of each element, without duplicates *)

val object_members : (string * 'a) list -> (string * 'a) list
(** the members of an object-shaped list (counts, [sections], [int_widths]), sorted by name, which
    for ASCII names is the order of RFC 8785; dies with an internal error ([Die.InferInternalError])
    for a name that is not ASCII or appears twice *)

(** counts by reason; the reasons are ASCII *)
module Counts : sig
  type t

  val create : unit -> t

  val add : ?n:int -> t -> string -> unit

  val is_empty : t -> bool

  val to_list : t -> (string * int) list
end

val location : Location.t -> J.location

val int_kind : Typ.ikind -> J.int_kind
(** raises [Unexportable "int128"] for [I128] and [IU128], which the format has no kind for *)

(** what a checker-side exporter needs to know about the procedure *)
type ctx =
  { tenv: Tenv.t option
  ; formals: (Mangled.t * Typ.t) list
  ; ret_type: Typ.t
  ; global_type: string -> Typ.t option
        (** the type of a global, from a [Load] or [Store] of it (section 6.5) *)
  ; register_record: Typ.Name.t -> string  (** the record id, and the record joins [types] *) }

val type_context_depth : int
(** the containers around the deepest place a type sits in the file (section 3) *)

val max_type_json_depth : int
(** the most levels a type's text may nest: section 3's 512 less [type_context_depth] *)

val type_expr : ctx -> Typ.t -> J.type_expr option
(** [None] for a type the format cannot write (section 5.3): a type variable, a 128-bit integer, an
    array whose length lies outside [0, 2^53-1] (section 3), a type whose text would nest more than
    [max_type_json_depth] levels, and a pointer, array or reference to one; a function type with an
    unwritable parameter or return type has no [params] or no [return], and a too deep one makes the
    function type absent. Never raises. *)

val signature : ctx -> ProcAttributes.t -> J.signature option
(** [None] when a formal's or the return type cannot be written *)

val root_of_pvar : ctx -> Pvar.t -> J.root option

val root_type : ctx -> J.root -> Typ.t option
(** the type of the address a root denotes *)

val step_type : ctx -> Typ.t option -> J.access -> Typ.t option
(** the static type of the node one more step reaches; a field step has a type only for a field the
    record itself declares *)

val path_type : ctx -> J.root -> J.access list -> Typ.t option
(** the static type of the node a path reaches *)

val field_label : Fieldname.t -> J.access
(** the step that reads field [fn], unchecked: for orderings and internal keys only *)

val field_step : ctx -> static:Typ.t option -> Fieldname.t -> J.access
(** the step that reads field [fn] from the node of static type [static] (the record, or its
    address). The format names a field by its unqualified name, so the step is written only for a
    named field the static record itself declares, and only when it declares exactly one field of
    that name (section 6.1). Otherwise raises [Unexportable_procedure "unresolved_field"]: an
    anonymous member (see [is_anonymous_member]); an inherited field (capture records no [using]
    declarations and no static data members, so it lacks what C++ lookup of an unqualified name in
    the derived record needs); a field of a derived record (a cast); a record the type environment
    does not define; no record where the path stands (an unknown type, [void *]). The Pulse section
    lets it leave the procedure out; the buffer-overrun section catches it and omits only the
    obligation ([symbol], section 9.3). *)

val is_anonymous_member : string -> bool
(** the name clang capture gives an anonymous member ([__anon_field_N]); a real member spelled that
    way is taken for one *)

val own_fields : ctx -> Typ.Name.t -> Struct.field list
(** the non-static fields record [name] itself declares, sorted by name; capture also lists the
    fields a C++ record inherits *)

val is_model_field : string -> bool
(** a field Pulse or Infer models ([__infer_...]), written as [model_field] *)

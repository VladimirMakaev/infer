(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

open! IStd
module F = Format
open PulseBasicInterface

(** Invocations of C++ lambda closures by code without a summary.

    Code that receives a lambda closure can only call it, copy it or destroy it: the captures are
    unnamed private members. It may call the closure during the call, keep it and call it later, or
    never call it. So an unknown call that receives a closure leads to two executions: one where the
    closure was called during the call, with the effect of calling its [operator()] any number of
    times with any arguments, and one where it was not called yet, with the usual effect of the
    unknown call on what the closure reaches. In the second one the closure may still be called by a
    later unknown call. *)

(** A closure, as the values of its captures. *)
type closure = {typ: Typ.t  (** the lambda class *); captures: (Fieldname.t * capture) list}

and capture =
  | Value of AbstractValue.t  (** the value held by the capture: an address or a scalar *)
  | Function of closure  (** a [std::function] captured by value, holding this closure *)
  | Opaque  (** a capture whose value cannot be expressed for a caller *)
[@@deriving compare, equal]

type record_kind =
  | Invoked
      (** the closure may have been called during the unknown call: callers compute that call again
          on what they see *)
  | Held  (** the unknown code may keep the closure: a later unknown call may call it *)
  | Given
      (** the unknown code got the closure and has not called it yet: it may hold a copy, so
          destroying the closure here has the usual effect of an unknown destructor *)
[@@deriving compare, equal]

(** A closure given to code without a summary that callers or later instructions still have to
    account for. In a summary, the values are the callee's, to be translated by the caller. Only
    closures created by the procedure, or copied by it, are recorded: a closure of the caller is
    reached again by the caller itself. *)
type record =
  { kind: record_kind
  ; closure: closure
  ; call: CallEvent.t
  ; location: Location.t
  ; hist: ValueHistory.t }
[@@deriving compare, equal]

(** What an unknown call does to the memory it reaches only through a closure, when the closure is
    not called: the effect it has on what any other argument reaches, worked out when the call is
    made. [region] is that memory, [edges] its edges at the time of the call: an edge that changed
    since then keeps its new value. *)
type usual_effect =
  { mode: [`Havoc | `TransferOwnership | `NoEffect]
  ; region: AbstractValue.t list
  ; edges: (AbstractValue.t * Access.t * AbstractValue.t) list
  ; tags: AbstractValue.t list  (** values of the precondition that get the [UnknownEffect] *)
  ; written_to: Timestamp.t option  (** when the memory gets the [WrittenTo] attribute *) }
[@@deriving compare, equal]

val no_usual_effect : usual_effect

(** What to do with a closure once the current instruction is executed. *)
type pending_kind =
  | Invoke of {target: AbstractValue.t; usual: usual_effect; aliases: AbstractValue.t list option}
      (** the closure at [target] was given to unknown code. [aliases] are the other arguments of
          that call, which a parameter of the closure may designate; [None] when they are not known
      *)
  | Translated of {closure: closure}  (** a callee's [Invoked] record, in the caller's values *)
  | Later of {closure: closure; aliases: AbstractValue.t list}
      (** a [Held] closure, that the current unknown call may call; [aliases] are the arguments of
          that call *)
[@@deriving compare, equal]

type pending =
  { kind: pending_kind
  ; call: CallEvent.t  (** the unknown callee *)
  ; location: Location.t
  ; hist: ValueHistory.t
  ; depth: int  (** how many closure invocations this one is computed within *)
  ; modified: (AbstractValue.t * Access.t) list
        (** the edges a callee wrote, which keep the callee's values *) }
[@@deriving compare, equal]

type t =
  { records: record list
  ; pending: pending list
  ; shallow_copies: AbstractValue.t list
        (** copies of closures made before their captures were read: the usual effect of an unknown
            call does not reach the captures through them, as a shallow copy holds only what is
            known of its source *)
  ; speculative: bool
        (** the execution where unknown code called a closure: the one where it did not call it yet
            covers the same path, so a disjunct limit drops this one first *) }
[@@deriving compare, equal]

val empty : t

val is_empty : t -> bool

val pp : F.formatter -> t -> unit

val pp_closure : F.formatter -> closure -> unit

val max_records : int

val add_record : record -> t -> t
(** drops the record when [max_records] of its kind are already there *)

val take_held : t -> record list * t

val add_pending : pending -> t -> t

val take_pending : t -> pending list * t

val add_shallow_copy : AbstractValue.t -> t -> t

val set_speculative : t -> t

val leq : lhs:t -> rhs:t -> bool

val values_of_closure : closure -> AbstractValue.t list

val map_closure_values : closure -> f:(AbstractValue.t -> capture) -> closure
(** substitute every [Value]; a [Function] whose closure has an [Opaque] capture stays as it is *)

val has_opaque : closure -> bool

val records_for_summary :
  keep:(AbstractValue.t -> bool) -> canon:(AbstractValue.t -> AbstractValue.t) -> t -> t
(** the records whose closure holds at least one value satisfying [keep], canonicalized; nothing is
    pending in a summary *)

(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

open! IStd
open PulseBasicInterface
open PulseDomainInterface

(** The nullability annotations of C functions and C++ methods, used with
    [--pulse-nullability-annotations]. *)

type t = Nullable | Nonnull | Unspecified

val applies_to : Procname.t -> bool
(** whether the annotations of the C function or C++ method are used *)

val of_return : ProcAttributes.t -> t
(** the nullability of the returned pointer, [_Nullable] before [_Nonnull] *)

(** {2 Pointers read from [_Nullable] parameters and fields}

    The analysis of a C function or C++ method reports an access that requires a pointer to be valid
    (dereference, argument of a callee that dereferences it or that requires it to be non-null) when
    the pointer is the value of one of its [_Nullable] parameters on entry, or was read from a
    [_Nullable] field that the path did not store it into itself, and the path condition at the
    access does not exclude that it is null. Nothing is added to the abstract state: the summaries
    are those computed without the annotations. *)

val record_load : PathContext.t -> Location.t -> Exp.t -> ValueOrigin.t -> AbductiveDomain.t -> unit
(** [record_load path location exp value_origin astate]: a value was loaded from [exp] *)

val record_store :
     PathContext.t
  -> lhs:Exp.t * AbstractValue.t
  -> rhs:Exp.t * AbstractValue.t
  -> AbductiveDomain.t
  -> unit
(** [record_store path ~lhs:(lhs_exp, cell) ~rhs:(rhs_exp, value) astate]: [value], the value of
    [rhs_exp], was stored into [cell], the address of the lvalue [lhs_exp] *)

val check_access :
     PathContext.t
  -> must_be_valid_reason:Invalidation.must_be_valid_reason option
  -> Trace.t
  -> AbstractValue.t
  -> AbductiveDomain.t
  -> unit
(** the access in [astate] along the trace requires the address to be valid, and it was found valid
    otherwise *)

val take_pending : unit -> Diagnostic.t list
(** the reports found since the last call, to make at the current instruction *)

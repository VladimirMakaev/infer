(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

open! IStd
open PulseBasicInterface
open PulseDomainInterface

val copy_at_store :
     Tenv.t
  -> Procdesc.t
  -> PathContext.t
  -> Location.t
  -> Typ.t
  -> is_volatile:bool
  -> lhs_exp:Exp.t
  -> rhs_exp:Exp.t
  -> rhs_value_origin:ValueOrigin.t
  -> dst:AbstractValue.t * ValueHistory.t
  -> AbductiveDomain.t
  -> AbductiveDomain.t
(** The frontend stores a C struct or union assigned as a whole from a variable -- the temporary
    that received a call's result, or the object a function returns -- as one value: the address of
    that variable. Then copy the variable's fields into [dst], as C assignment does: what it holds
    is copied, and fields it does not hold become unknown where [dst] already has them. A flexible
    array member is not part of it. A value loaded from an aggregate (a conditional's or another
    assignment's) does not qualify, nor does a volatile destination or one whose declared type
    cannot be recovered. Bounded in depth and in the number of fields and elements visited; past the
    bound [dst] is left as the store wrote it. *)

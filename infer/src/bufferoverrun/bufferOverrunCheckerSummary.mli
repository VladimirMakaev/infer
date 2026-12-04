(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

open! IStd

type t =
  { conditions: BufferOverrunProofObligations.ConditionSet.summary_t
  ; exact_values: bool
        (** the intervals of the procedure enclose the values they stand for, and so do the values
            it passes to its callers: see [BufferOverrunChecker] *) }

val pp : Format.formatter -> t -> unit

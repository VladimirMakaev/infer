(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

open! IStd
module F = Format
module POCondSet = BufferOverrunProofObligations.ConditionSet

type t = {conditions: POCondSet.summary_t; exact_values: bool}

let pp fmt {conditions; exact_values} =
  F.fprintf fmt "%a@\nexact values: %b" POCondSet.pp_summary conditions exact_values

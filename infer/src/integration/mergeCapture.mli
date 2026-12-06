(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

open! IStd

val assert_explicit_inputs_format : root:string -> unit
(** Stop unless every capture given with --merge-capture, resolved against [root] the way the merge
    resolves it, exists and holds data in the format of this infer. Run it before the results
    directory is set up, so that a refused merge leaves it as it was. *)

val merge_captured_targets : root:string -> unit

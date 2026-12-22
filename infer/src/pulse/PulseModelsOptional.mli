(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

open! IStd
open PulseBasicInterface
open PulseModelsImport

val matchers : matcher list

val trivial_destructor : Typ.Name.t -> ValueOrigin.t FuncArg.t -> model option
(** the model of the trivial destructor of [std::optional<T>] for a value type [T], which ends the
    lifetime of the contained object *)

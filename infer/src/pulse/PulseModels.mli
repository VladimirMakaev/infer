(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

open! IStd
open PulseBasicInterface
open PulseModelsImport

val dispatch : Tenv.t -> Procname.t -> ValueOrigin.t FuncArg.t list -> model option

val builtin_model : Tenv.t -> Procname.t -> ValueOrigin.t FuncArg.t list -> model option
(** the model [dispatch] selects when the models that configuration options add, such as
    [--pulse-model-skip-pattern], are left out *)

val dispatch_builtins :
  Procname.t -> ValueOrigin.t FuncArg.t list -> (unit -> unit PulseModelsDSL.model_monad) option

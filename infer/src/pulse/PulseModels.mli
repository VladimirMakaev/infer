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

(** what applying a model may do besides what the model itself does *)
type effects =
  | Opaque
      (** the call is opaque around the model: what is known about strings is forgotten and the
          values reachable from the arguments are initialized *)
  | StatePreserving  (** the model leaves the state as it is, and so does applying it *)

val dispatch_with_effects :
  Tenv.t -> Procname.t -> ValueOrigin.t FuncArg.t list -> (model * effects) option

val dispatch_builtins :
  Procname.t -> ValueOrigin.t FuncArg.t list -> (unit -> unit PulseModelsDSL.model_monad) option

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
(** the model of [proc_name] if it is a copy or move constructor or assignment that the compiler
    defines for a union whose copy can be modelled ([PulseUnionLayout.is_copy_modelled]); the other
    ones keep their translation, which copies nothing *)

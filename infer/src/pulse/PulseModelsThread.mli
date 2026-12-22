(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

open! IStd
open PulseBasicInterface
open PulseDomainInterface

type call_result =
  ExecutionDomain.t AccessResult.t list * NonDisjDomain.t * [`KnownCall | `UnknownCall]

val call :
     Tenv.t
  -> PathContext.t
  -> Location.t
  -> Procname.t option
  -> ValueOrigin.t FuncArg.t list
  -> ret:Ident.t * Typ.t
  -> call:(AbductiveDomain.t -> NonDisjDomain.t -> call_result)
  -> AbductiveDomain.t
  -> NonDisjDomain.t
  -> call_result

val after_model :
     PathContext.t
  -> Location.t
  -> ValueOrigin.t FuncArg.t list
  -> ExecutionDomain.t AccessResult.t list
  -> ExecutionDomain.t AccessResult.t list
(** the outcomes of a model given these arguments: whether the threads passed to it are joinable is
    forgotten, as the model does not keep it *)

(** [call ~call] is [call], the usual call to the callee; for a member of [std::thread] it also
    keeps whether the thread is joinable on the normal return of the call, and it records which
    objects code the analysis does not see is given or returns, as that code may change the threads
    they reach *)

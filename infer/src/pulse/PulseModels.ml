(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

open! IStd
open PulseBasicInterface
open PulseModelsImport

module ProcNameDispatcher = struct
  let dispatch : (Tenv.t * Procname.t, model, ValueOrigin.t) ProcnameDispatcher.Call.dispatcher =
    ProcnameDispatcher.Call.make_dispatcher ~swift_matchers:PulseModelsSwift.matchers
      ( FbPulseModels.matchers @ PulseModelsCSharp.matchers
      @ PulseModelsObjC.transfer_ownership_matchers @ PulseModelsCpp.abort_matchers
      @ PulseModelsAndroid.matchers @ PulseModelsBinder.matchers @ PulseModelsC.matchers
      @ PulseModelsCpp.matchers @ PulseModelsStdContainers.matchers @ PulseModelsErlang.matchers
      @ PulseModelsGenericArrayBackedCollection.matchers @ PulseModelsHack.matchers
      @ PulseModelsJava.matchers @ PulseModelsObjC.matchers @ PulseModelsOptional.matchers
      @ PulseModelsSmartPointers.matchers @ PulseModelsLocks.matchers @ PulseModelsRust.matchers
      @ Basic.matchers )
end

(** models that apply only to calls whose reference result is read by value at once (see
    [CallFlags.cf_result_read_by_value]); other calls to the same functions are not modelled *)
module ResultReadByValueDispatcher = struct
  let dispatch : (Tenv.t * Procname.t, model, ValueOrigin.t) ProcnameDispatcher.Call.dispatcher =
    ProcnameDispatcher.Call.make_dispatcher PulseModelsCpp.result_read_by_value_matchers
end

let dispatch tenv ~call_flags proc_name args =
  let result_read_by_value_model =
    if call_flags.CallFlags.cf_result_read_by_value then
      ResultReadByValueDispatcher.dispatch (tenv, proc_name) proc_name args
    else None
  in
  match result_read_by_value_model with
  | Some _ as model ->
      model
  | None -> (
    match ProcNameDispatcher.dispatch (tenv, proc_name) proc_name args with
    | None ->
        PulseModelsErlang.get_model_from_db proc_name args |> Option.map ~f:lift_model
    | m ->
        m )


let dispatch_builtins proc_name args =
  match proc_name with
  | Procname.Python (PythonProcname.Builtin builtin) ->
      let args =
        List.map ~f:(fun func_arg -> FuncArg.arg_payload func_arg |> ValueOrigin.addr_hist) args
      in
      Some (PulseModelsPython.builtins_matcher builtin args)
  | Procname.Swift (SwiftProcname.Builtin builtin) ->
      Some (PulseModelsSwift.builtins_matcher builtin args)
  | _ ->
      None

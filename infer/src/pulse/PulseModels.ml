(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

open! IStd
module L = Logging
open PulseBasicInterface
open PulseModelsImport

module ProcNameDispatcher = struct
  (* the models of these languages dispatch on dynamic types and closures (the DSL's calls): they may
     run anything *)
  let dynamic lang matchers = opaque_matchers (lang ^ " models dispatch dynamically") matchers

  let dispatch : (Tenv.t * Procname.t, model, ValueOrigin.t) ProcnameDispatcher.Call.dispatcher =
    ProcnameDispatcher.Call.make_dispatcher
      ~swift_matchers:(dynamic "Swift" PulseModelsSwift.matchers)
      ( FbPulseModels.matchers
      @ dynamic "C#" PulseModelsCSharp.matchers
      @ PulseModelsObjC.transfer_ownership_matchers @ PulseModelsCpp.abort_matchers
      @ PulseModelsAndroid.matchers @ PulseModelsBinder.matchers @ PulseModelsC.matchers
      @ PulseModelsCpp.matchers @ PulseModelsStdContainers.matchers
      @ dynamic "Erlang" PulseModelsErlang.matchers
      @ PulseModelsGenericArrayBackedCollection.matchers
      @ dynamic "Hack" PulseModelsHack.matchers
      @ PulseModelsJava.matchers @ PulseModelsObjC.matchers @ PulseModelsOptional.matchers
      @ PulseModelsSmartPointers.matchers @ PulseModelsLocks.matchers @ PulseModelsRust.matchers
      @ Basic.matchers )
end

let dispatch tenv proc_name args =
  match ProcNameDispatcher.dispatch (tenv, proc_name) proc_name args with
  | None ->
      PulseModelsErlang.get_model_from_db proc_name args
      |> Option.map ~f:(fun model ->
          (declared_model [@alert "-model_dispatch"])
            (Declare.opaque "Erlang models from the database") (fun _ -> lift_model model ) )
  | m ->
      m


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


let select tenv proc_name args =
  let selected, declarations =
    Declared.collect ~f:(fun () ->
        match dispatch_builtins proc_name args with
        | Some monadic_dsl ->
            Some
              ((declared_model [@alert "-model_dispatch"])
                 (Declare.opaque "Python and Swift builtins")
                 (PulseModelsDSL.Syntax.start_model_with_cap monadic_dsl) )
        | None ->
            dispatch tenv proc_name args )
  in
  Option.map selected ~f:(fun model -> (model, declarations))


let declared_effects tenv proc_name args declarations =
  PulseModelEffects.union
    (List.map declarations ~f:(fun declaration -> declaration tenv proc_name args))


(* the engine selects the model of these calls only after it has rewritten their target or their
   arguments ([Pulse.dispatch_call_eval_args], [Pulse.eval_function_call_args]) *)
let rewritten_before_selection proc_name (call_flags : CallFlags.t) =
  if call_flags.cf_virtual then
    Some "virtual call: the engine resolves its target from the dynamic type of the receiver"
  else if Procname.is_hack proc_name then
    Some
      "Hack call: the engine resolves inherited static methods and rewrites trait, variadic and \
       function-reference arguments"
  else if ObjCDispatchModels.is_model proc_name then
    Some "dispatch call: the engine runs the block among its arguments instead"
  else None


let static_effect tenv proc_name args call_flags =
  match rewritten_before_selection proc_name call_flags with
  | Some why ->
      `Unresolved why
  | None -> (
      (* matching reads only the procedure name and the argument expressions and types
         ([ProcnameDispatcher] is parametric in the payload), so one placeholder payload stands for
         every value; it leaves the fresh-value counters as they were *)
      let placeholder =
        ValueOrigin.unknown
          (AbstractValue.throwaway_context AbstractValue.mk_fresh, ValueHistory.epoch)
      in
      let func_args =
        List.map args ~f:(fun (exp, typ) -> {FuncArg.exp; typ; arg_payload= placeholder})
      in
      match select tenv proc_name func_args with
      | None ->
          `NoModel
      | Some (_, declarations) ->
          `Model (declared_effects tenv proc_name args declarations) )


let static_allows tenv proc_name args call_flags =
  match static_effect tenv proc_name args call_flags with
  | `Unresolved _ ->
      None
  | `NoModel ->
      Some (Procname.Set.singleton proc_name)
  | `Model effects ->
      PulseModelEffects.expansion tenv ~callee:proc_name effects


let check_static_effect tenv ~sil_callee ~sil_args call_flags ~callee ~args declarations =
  match static_allows tenv sil_callee sil_args call_flags with
  | None ->
      ()
  | Some static -> (
      let selected =
        PulseModelEffects.expansion tenv ~callee (declared_effects tenv callee args declarations)
      in
      match selected with
      | Some selected when Procname.Set.subset selected static ->
          ()
      | _ ->
          L.die InternalError
            "the static query of the call to %a (%a) does not cover what the model Pulse selected \
             for %a may run"
            Procname.pp sil_callee Procname.Set.pp static Procname.pp callee )

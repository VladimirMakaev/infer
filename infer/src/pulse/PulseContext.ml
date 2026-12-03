(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

open! IStd

let proc_desc_key = DLS.new_key (fun () -> None)

let tenv_key = DLS.new_key (fun () : Tenv.t Option.t -> None)

let integer_width_key = DLS.new_key (fun () -> None)

let () =
  if Config.is_checker_enabled Pulse then
    AnalysisGlobalState.register_dls_with_proc_desc_and_tenv proc_desc_key
      ~init:(fun proc_desc _tenv -> Some proc_desc )


let () =
  if Config.is_checker_enabled Pulse then
    AnalysisGlobalState.register_dls_with_proc_desc_and_tenv tenv_key ~init:(fun _proc_desc tenv ->
        Some tenv )


let () =
  if Config.is_checker_enabled Pulse then
    AnalysisGlobalState.register_dls_with_proc_desc_and_tenv integer_width_key
      ~init:(fun proc_desc _tenv ->
        let integer_widths = Exe_env.get_integer_type_widths (Procdesc.get_proc_name proc_desc) in
        Some integer_widths )


let proc_desc () = DLS.get proc_desc_key

let tenv () = DLS.get tenv_key

let tenv_exn () =
  match tenv () with
  | None ->
      Logging.die InternalError "No tenv available in global state"
  | Some tenv ->
      tenv


let set_tenv_global_for_testing tenv =
  DLS.set tenv_key (Some tenv) ;
  DLS.set integer_width_key (Some IntegerWidths.java)


let with_context_for_testing ~proc_desc ~tenv ~f =
  let saved_proc_desc = DLS.get proc_desc_key in
  let saved_tenv = DLS.get tenv_key in
  let saved_widths = DLS.get integer_width_key in
  Exn.protect
    ~finally:(fun () ->
      DLS.set proc_desc_key saved_proc_desc ;
      DLS.set tenv_key saved_tenv ;
      DLS.set integer_width_key saved_widths )
    ~f:(fun () ->
      DLS.set proc_desc_key (Some proc_desc) ;
      set_tenv_global_for_testing tenv ;
      f () )


let integer_widths () = DLS.get integer_width_key

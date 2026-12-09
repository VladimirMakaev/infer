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


(* The variables whose address the procedure lets go anywhere: stored, passed to a call or captured,
   whatever the type it goes as. Flow-insensitive, like [AddressTaken] in checkers/, which Pulse
   cannot depend on. *)
let address_taken_pvars proc_desc =
  let rec add (exp : Exp.t) acc =
    match exp with
    | Lvar pvar ->
        Pvar.Set.add pvar acc
    | Var _ | Const _ | Sizeof _ ->
        acc
    | UnOp (_, e, _) | Cast (_, e) | Exn e | Lfield ({exp= e}, _, _) ->
        add e acc
    | BinOp (_, e1, e2) | Lindex (e1, e2) ->
        add e1 acc |> add e2
    | Closure {captured_vars} ->
        List.fold captured_vars ~init:acc ~f:(fun acc (e, _) -> add e acc)
  in
  Procdesc.fold_instrs proc_desc ~init:Pvar.Set.empty ~f:(fun acc _node (instr : Sil.instr) ->
      match instr with
      | Store {e2} ->
          add e2 acc
      | Call (_, callee, actuals, _, _) ->
          List.fold actuals ~init:(add callee acc) ~f:(fun acc (actual, _) -> add actual acc)
      | Load _ | Prune _ | Metadata _ ->
          acc )


let address_taken_key = DLS.new_key (fun () : Pvar.Set.t Lazy.t option -> None)

let () =
  if Config.is_checker_enabled Pulse then
    AnalysisGlobalState.register_dls_with_proc_desc_and_tenv address_taken_key
      ~init:(fun proc_desc _tenv -> Some (lazy (address_taken_pvars proc_desc)) )


let is_address_taken pvar =
  match DLS.get address_taken_key with Some (lazy pvars) -> Pvar.Set.mem pvar pvars | None -> true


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


let integer_widths () = DLS.get integer_width_key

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


(* the static type of each identifier of the procedure, from the instruction that binds it; one
   bound twice with different types has none *)
let ident_types_of proc_desc =
  Procdesc.fold_instrs proc_desc ~init:Ident.Map.empty ~f:(fun types _node (instr : Sil.instr) ->
      let add id typ =
        Ident.Map.update id
          (function
            | None ->
                Some (Some typ)
            | Some (Some typ') when Typ.equal typ typ' ->
                Some (Some typ')
            | Some _ ->
                Some None )
          types
      in
      match instr with
      | Load {id; typ} ->
          add id typ
      | Call ((id, typ), _, _, _, _) ->
          add id typ
      | _ ->
          types )


let ident_types_key = DLS.new_key (fun () -> lazy Ident.Map.empty)

let () =
  if Config.is_checker_enabled Pulse then
    AnalysisGlobalState.register_dls_with_proc_desc_and_tenv ident_types_key
      ~init:(fun proc_desc _tenv -> lazy (ident_types_of proc_desc) )


let ident_type id = Ident.Map.find_opt id (Lazy.force (DLS.get ident_types_key)) |> Option.join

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

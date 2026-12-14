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


let creates_initializer_lists_key = DLS.new_key (fun () -> lazy false)

let () =
  if Config.is_checker_enabled Pulse then
    AnalysisGlobalState.register_dls_with_proc_desc_and_tenv creates_initializer_lists_key
      ~init:(fun proc_desc _tenv ->
        lazy
          ( Procdesc.find_map_instrs proc_desc ~f:(function
              | Sil.Call (_, Const (Cfun callee), _, _, _)
                when Procname.equal callee BuiltinDecl.__infer_initializer_list ->
                  Some ()
              | _ ->
                  None )
          |> Option.is_some ) )


(* the type of each identifier, from the load or call that binds it; [None] if two disagree *)
let ident_types_key = DLS.new_key (fun () -> lazy Ident.Map.empty)

let () =
  if Config.is_checker_enabled Pulse then
    AnalysisGlobalState.register_dls_with_proc_desc_and_tenv ident_types_key
      ~init:(fun proc_desc _tenv ->
        lazy
          (Procdesc.fold_instrs proc_desc ~init:Ident.Map.empty ~f:(fun types _node instr ->
               let bind id typ =
                 Ident.Map.update id
                   (function
                     | None ->
                         Some (Some typ)
                     | Some known ->
                         Some (Option.filter known ~f:(Typ.equal typ)) )
                   types
               in
               match (instr : Sil.instr) with
               | Load {id; typ} | Call ((id, typ), _, _, _, _) ->
                   bind id typ
               | _ ->
                   types ) ) )


let proc_desc () = DLS.get proc_desc_key

let creates_initializer_lists () = Lazy.force (DLS.get creates_initializer_lists_key)

let rec type_of_pointer_exp (exp : Exp.t) =
  match exp with
  | Cast (typ, _) ->
      Some typ
  | Var id ->
      Ident.Map.find_opt id (Lazy.force (DLS.get ident_types_key)) |> Option.join
  | BinOp ((PlusPI | MinusPI), ptr, _) ->
      type_of_pointer_exp ptr
  | _ ->
      None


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

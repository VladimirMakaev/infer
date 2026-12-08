(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

open! IStd
module L = Logging

(* ocamlc gets confused by [module rec]: https://caml.inria.fr/mantis/view.php?id=6714 *)
(* it also ignores the warning suppression at toplevel, hence the [include struct ... end] trick *)
include struct
  [@@@warning "-unused-module"]

  module rec CTransImpl : CModule_type.CTranslation = CTrans.CTrans_funct (CFrontend_declImpl)

  and CFrontend_declImpl : CModule_type.CFrontend = CFrontend_decl.CFrontend_decl_funct (CTransImpl)
end

(* Translates a file by translating the ast into a cfg. *)
let compute_icfg trans_unit_ctx tenv ast =
  match ast with
  | Clang_ast_t.TranslationUnitDecl (_, decl_list, _, _) ->
      CFrontend_config.global_translation_unit_decls := decl_list ;
      L.(debug Capture Verbose) "@\n Start creating icfg@\n" ;
      let cfg = Cfg.create () in
      List.iter
        ~f:(CFrontend_declImpl.translate_one_declaration trans_unit_ctx tenv cfg `DeclTraversal)
        decl_list ;
      L.(debug Capture Verbose) "@\n Finished creating icfg@\n" ;
      cfg
  | _ ->
      assert false


(* NOTE: Assumes that an AST always starts with a TranslationUnitDecl *)

let init_global_state_capture () =
  Ident.NameGenerator.reset () ;
  CFrontend_config.global_translation_unit_decls := []


let do_objc_preanalyses cfg tenv =
  if Config.objc_synthesize_dealloc then CAddImplicitDeallocImpl.process cfg tenv ;
  CAddImplicitGettersSetters.process cfg tenv ;
  CReplaceDynamicDispatch.process cfg ;
  CViewControllerLifecycle.process cfg tenv ;
  if Config.compute_captured_context then
    NodePrinter.with_html_printing_disabled_if (not Config.preanalysis_html) ~f:(fun () ->
        Timer.time Preanalysis
          ~f:(fun () -> ComputeCapturedInfo.process cfg)
          ~on_timeout:(fun span ->
            L.debug Capture Quiet "TIMEOUT in ComputeCapturedInfo.process after %fs of CPU time@\n"
              span ) )


let do_cpp_preanalyses cfg = CppLambdaCalls.process cfg

(* The constructors and destructors a C++ class's tenv entry lists, for the Textual export: those
   the file neither defines, calls nor stores the attributes of (a constructor its header declares
   and another file defines) leave no trace but the tenv entry, which lists their procnames only.
   The export declares them with the class (TextualOfSil.record_bodiless_method), so that the class
   read back lists them too: a class's constructors are looked up from it. Their signatures are made
   in a copy of the tenv, as they may name types the file does not otherwise use: the tenv the
   capture stores stays the same. *)
let record_listed_constructors_and_destructors trans_unit_ctx tenv =
  let listed = CType_decl.take_listed_constructors_and_destructors () in
  if not (List.is_empty listed) then (
    let scratch_tenv = Tenv.create () in
    Tenv.merge ~src:tenv ~dst:scratch_tenv ;
    List.dedup_and_sort listed ~compare:(fun (_, pname1) (_, pname2) ->
        Procname.compare pname1 pname2 )
    |> List.iter ~f:(fun (decl, procname) ->
        match CType_decl.method_signature_of_decl scratch_tenv decl procname with
        | ms ->
            CMethod_trans.create_attributes trans_unit_ctx scratch_tenv ms []
            |> TextualOfSil.record_bodiless_method
        | exception (CFrontend_errors.IncorrectAssumption _ | CFrontend_errors.Unimplemented _) ->
            () ) ;
    (* the classes the signatures added to the copy listed theirs *)
    CType_decl.take_listed_constructors_and_destructors () |> ignore )


let do_source_file (translation_unit_context : CFrontend_config.translation_unit_context) ast =
  let tenv = Tenv.create () in
  CType_decl.add_predefined_types tenv ;
  init_global_state_capture () ;
  CType_decl.take_listed_constructors_and_destructors () |> ignore ;
  let source_file = translation_unit_context.CFrontend_config.source_file in
  let integer_type_widths = translation_unit_context.CFrontend_config.integer_type_widths in
  L.(debug Capture Verbose)
    "@\n Start building call/cfg graph for '%a'....@\n" SourceFile.pp source_file ;
  let cfg = compute_icfg translation_unit_context tenv ast in
  Config.inline_func_pointer_for_testing
  |> Option.iter ~f:(fun prefix -> CMockPointerSubst.process cfg prefix) ;
  ( match translation_unit_context.CFrontend_config.lang with
  | CFrontend_config.ObjC | CFrontend_config.ObjCPP ->
      do_objc_preanalyses cfg tenv
  | _ ->
      () ) ;
  ( match translation_unit_context.CFrontend_config.lang with
  | CFrontend_config.CPP | CFrontend_config.ObjCPP ->
      do_cpp_preanalyses cfg
  | _ ->
      () ) ;
  L.(debug Capture Verbose) "@\n End building call/cfg graph for '%a'.@\n" SourceFile.pp source_file ;
  (* Generate textual SIL if requested:
     --dump-textual: write .sil file to disk AND store in capture.db
     --store-textual: store in capture.db only (no file on disk) *)
  let textual =
    if Config.dump_textual || Config.store_textual then (
      record_listed_constructors_and_destructors translation_unit_context tenv ;
      let filename = Filename.chop_extension (SourceFile.to_abs_path source_file) ^ ".sil" in
      (* printed once, for both the file and the database: printing a module consumes what the
         frontend recorded for it (TextualOfSil.record_bodiless_method), so a second printing would
         lack those declarations *)
      let textual =
        TextualOfSil.to_string ~lang:C ~sil_source_file:source_file ~filename tenv cfg
      in
      ( if Config.dump_textual then
          let ext = if Config.frontend_tests then ".test.sil" else ".sil" in
          let dump_filename = Filename.chop_extension (SourceFile.to_abs_path source_file) ^ ext in
          Option.iter textual ~f:(fun textual ->
              Utils.with_file_out dump_filename ~f:(fun oc -> Out_channel.output_string oc textual) )
      ) ;
      textual )
    else None
  in
  SourceFiles.add ?textual ?target:translation_unit_context.CFrontend_config.target source_file cfg
    (Tenv.FileLocal tenv) (Some integer_type_widths) ;
  if Config.debug_mode then Tenv.store_debug_file_for_source source_file tenv ;
  if
    Config.debug_mode || Config.testing_mode || Config.frontend_tests
    || Option.is_some Config.icfg_dotty_outfile
  then DotCfg.emit_frontend_cfg source_file cfg ;
  L.debug Capture Verbose "Stored on disk:@[<v>%a@]@." Cfg.pp_proc_signatures cfg ;
  ()

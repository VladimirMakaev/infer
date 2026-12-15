(*
 * Copyright (c) 2009-2013, Monoidics ltd.
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

open! IStd
open Javalib_pack
module L = Logging

let init_global_state source_file =
  Language.set_language Java ;
  DB.Results_dir.init source_file ;
  Ident.NameGenerator.reset () ;
  JContext.reset_exn_node_table ()


let store_icfg ?textual source_file cfg =
  SourceFiles.add ?textual source_file cfg Tenv.Global None ;
  if Config.debug_mode || Config.frontend_tests then DotCfg.emit_frontend_cfg source_file cfg ;
  ()


(* Given a source file, its code is translated, and the call-graph, control-flow-graph and type *)
(* environment are obtained and saved. *)
let do_source_file program tenv source_basename package_opt source_file =
  L.(debug Capture Medium) "@\nfilename: %a (%s)@." SourceFile.pp source_file source_basename ;
  init_global_state source_file ;
  let cfg = JFrontend.compute_source_icfg program tenv source_basename package_opt source_file in
  let textual =
    if Config.dump_textual || Config.store_textual then (
      let filename = Filename.chop_extension (SourceFile.to_abs_path source_file) ^ ".sil" in
      if Config.dump_textual then TextualOfSil.from_java ~filename tenv cfg ;
      Some (TextualOfSil.to_string ~lang:Java ~filename tenv cfg) )
    else None
  in
  store_icfg ?textual source_file cfg


let do_class ?methods tenv program cn node =
  let class_source_file = SourceFile.from_abs_path (JFrontend.classname_path cn) in
  L.(debug Capture Medium)
    "@\nfilename (class): %a (%s)@." SourceFile.pp class_source_file (JBasics.cn_name cn) ;
  init_global_state class_source_file ;
  let cfg = JFrontend.compute_class_icfg ?methods class_source_file program tenv node in
  store_icfg class_source_file cfg ;
  if Option.is_none methods then JFrontend.cache_classname cn


let capture_libs program tenv =
  let by_name cn1 cn2 = String.compare (JBasics.cn_name cn1) (JBasics.cn_name cn2) in
  let capture_class cn ?methods node =
    match node with
    | Javalib.JInterface _ ->
        ()
    | Javalib.JClass _ when JFrontend.is_classname_cached cn ->
        ()
    | Javalib.JClass _ ->
        do_class ?methods tenv program cn node
  in
  (* Translate the [methods] of the platform class [cn] that are not [captured] yet, then the
     methods of [cn] that those call, and so on until no method is new: the class is only
     translated in part, so a helper of its own that a method calls, a private one for instance,
     would otherwise be missing. Calls to other platform classes are not followed, as from the
     classes translated whole. *)
  let rec capture_platform_methods cn node captured methods =
    let methods =
      JBasics.MethodMap.fold
        (fun ms () todo ->
          if JBasics.MethodMap.mem ms captured then todo else JBasics.MethodMap.add ms () todo )
        methods JBasics.MethodMap.empty
    in
    if JBasics.MethodMap.is_empty methods then captured
    else
      let calls = ref JBasics.ClassMap.empty in
      JProgramDesc.record_calls program calls ~f:(fun () -> capture_class cn ~methods node) ;
      let callees =
        try JBasics.ClassMap.find cn !calls with Stdlib.Not_found -> JBasics.MethodMap.empty
      in
      capture_platform_methods cn node
        (JBasics.MethodMap.fold JBasics.MethodMap.add methods captured)
        callees
  in
  (* Translate the methods of platform classes in [calls], with their callees in the same class. *)
  let capture_platform_callees translated calls =
    JBasics.ClassMap.fold (fun cn methods callees -> (cn, methods) :: callees) calls []
    |> List.sort ~compare:(fun (cn1, _) (cn2, _) -> by_name cn1 cn2)
    |> List.fold ~init:translated ~f:(fun translated (cn, methods) ->
        match JProgramDesc.lookup_node cn program with
        | Some node ->
            let captured =
              try JBasics.ClassMap.find cn translated
              with Stdlib.Not_found -> JBasics.MethodMap.empty
            in
            JBasics.ClassMap.add cn (capture_platform_methods cn node captured methods) translated
        | None ->
            translated )
  in
  (* Translating a class loads the classes its code uses. Iterating the class map while it grows
     visits only some of those, depending on where they land in the table, so the classes are taken
     in rounds instead, each in name order, until a round loads no new class. Classes from platform
     entries of the classpath are translated whole only in the first round, i.e. those the program
     itself loads: following platform code further would capture most of the JDK. Of the platform
     classes loaded later, only the methods that library code calls are translated, with the ones
     of the same class those reach. *)
  let rec capture_rounds ~first visited translated round =
    let round =
      List.filter round ~f:(fun cn -> not (JBasics.ClassSet.mem cn visited))
      |> List.dedup_and_sort ~compare:by_name
    in
    if not (List.is_empty round) then (
      let visited = List.fold round ~init:visited ~f:(Fn.flip JBasics.ClassSet.add) in
      let calls = ref JBasics.ClassMap.empty in
      List.iter round ~f:(fun cn ->
          Option.iter (JProgramDesc.lookup_node cn program) ~f:(fun node ->
              if JProgramDesc.is_platform_class program cn then (
                if first then capture_class cn node )
              else JProgramDesc.record_calls program calls ~f:(fun () -> capture_class cn node) ) ) ;
      let translated = capture_platform_callees translated !calls in
      capture_rounds ~first:false visited translated (JProgramDesc.take_added_classes program) )
  in
  let loaded =
    JProgramDesc.Classmap.fold
      (fun cn _ loaded -> cn :: loaded)
      (JProgramDesc.get_classmap program)
      []
  in
  ignore (JProgramDesc.take_added_classes program : JBasics.class_name list) ;
  capture_rounds ~first:true JBasics.ClassSet.empty JBasics.ClassMap.empty loaded


(* load a stored global tenv if the file is found, and create a new one otherwise *)
let load_tenv () = match Tenv.Global.load () with None -> Tenv.create () | Some tenv -> tenv

(** Store to a file the type environment containing all the types required to perform the analysis
*)
let save_tenv tenv =
  L.(debug Capture Medium) "writing new global tenv@." ;
  Tenv.Global.store ~normalize:true tenv


let store_callee_attributes tenv program =
  let f proc_name cn ms =
    Option.iter
      ~f:(Attributes.store ~proc_desc:None ~analysis:false)
      (JTrans.create_callee_attributes tenv program cn ms proc_name)
  in
  JProgramDesc.iter_missing_callees program ~f


(* The program is loaded and translated *)
let do_all_files classpath program =
  let {JClasspath.sources; JClasspath.classes; _} = classpath in
  let tenv = load_tenv () in
  let skip source_file =
    Inferconfig.skip_analysis_in_path_matcher source_file
    || Inferconfig.capture_block_list_file_matcher source_file
  in
  let translate_source_file basename package_opt source_file =
    if not (skip source_file) then do_source_file program tenv basename package_opt source_file
  in
  if IString.Map.is_empty sources then (
    L.(debug Capture Medium) "no source files found, capturing class files directly@." ;
    JBasics.ClassSet.iter
      (fun cn ->
        if JFrontend.is_classname_cached cn then ()
        else
          let class_source_file = SourceFile.from_abs_path (JFrontend.classname_path cn) in
          if not (skip class_source_file) then
            let node = JProgramDesc.lookup_node cn program in
            Option.iter ~f:(do_class tenv program cn) node )
      classes )
  else
    IString.Map.iter
      (fun basename file_entry ->
        match file_entry with
        | JClasspath.Singleton source_file ->
            translate_source_file basename None source_file
        | JClasspath.Duplicate source_files ->
            List.iter
              ~f:(fun (package, source_file) ->
                translate_source_file basename (Some package) source_file )
              source_files )
      sources ;
  if Config.dependency_mode then capture_libs program tenv ;
  store_callee_attributes tenv program ;
  save_tenv tenv ;
  L.(debug Capture Quiet) "done capturing all files@."


(* loads the source files and translates them *)
let main load_sources_and_classes =
  JBasics.set_permissive true ;
  JClasspath.with_classpath load_sources_and_classes ~f:(fun classpath ->
      let program = JProgramDesc.load classpath in
      do_all_files classpath program )


let from_arguments ?classpath ~sources path =
  main (JClasspath.FromArguments {path; sources; classpath})


let from_verbose_out ~boot_classpath verbose_out_file =
  main (JClasspath.FromVerboseOut {verbose_out_file; boot_classpath})

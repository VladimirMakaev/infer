(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

open! IStd
module F = Format
module L = Logging

type error =
  | SyntaxError of {loc: Textual.Location.t; msg: string}
  | VerificationError of TextualVerification.error list
  | TransformError of Textual.transform_error list

let pp_error sourcefile fmt err =
  let open Textual in
  match err with
  | SyntaxError {loc; msg} ->
      F.fprintf fmt "%a, %a: SIL syntax error: %s@\n" SourceFile.pp sourcefile Location.pp loc msg
  | VerificationError errs ->
      List.iter errs
        ~f:(F.fprintf fmt "%a@\n" (TextualVerification.pp_error_with_sourcefile sourcefile))
  | TransformError errs ->
      List.iter errs ~f:(F.fprintf fmt "%a@\n" (pp_transform_error sourcefile))


let error_to_string sourcefile error = Format.asprintf "%a" (pp_error sourcefile) error

(* one error per location *)
let split_error err =
  match err with
  | SyntaxError _ ->
      [err]
  | VerificationError errs ->
      List.map errs ~f:(fun err -> VerificationError [err])
  | TransformError errs ->
      List.map errs ~f:(fun err -> TransformError [err])


let error_loc err : Textual.Location.t =
  match err with
  | SyntaxError {loc} | TransformError [{loc}] ->
      loc
  | VerificationError [err] ->
      TextualVerification.error_loc err
  | VerificationError _ | TransformError _ ->
      Unknown


(* A file printed by the Textual conversion ends each construct with its source location and
   names its source file in a [.source_file] attribute. When such annotations are present, they
   become the locations of the constructs and [.source_file] the file of the capture. A file
   without annotations is read as before, with positions in the Textual file. Files translated
   in memory carry their own line map and are left alone. *)
let source_file_attr attrs =
  List.find_map attrs ~f:(fun (attr : Textual.Attr.t) ->
      match attr with {name= "source_file"; values= [path]} -> Some path | _ -> None )


(* the files a macro location names by index, [@[line:col@index:macro_line]] *)
let macro_files_attr attrs =
  List.find_map attrs ~f:(fun (attr : Textual.Attr.t) ->
      match attr with {name= "macro_files"; values} -> Some values | _ -> None )
  |> Option.value ~default:[]


let use_annotations sourcefile (module_ : Textual.Module.t) =
  if Option.is_none (Textual.SourceFile.line_map sourcefile) then (
    IInt.Hash.iter
      (fun line location -> Textual.SourceFile.add_annotation sourcefile ~line location)
      TextualLexer.annotations ;
    if Textual.SourceFile.has_annotations sourcefile then (
      source_file_attr module_.attrs
      |> Option.iter ~f:(fun path ->
          Textual.SourceFile.set_origin sourcefile (SourceFile.create ~check_abs_path:false path) ) ;
      let macro_files = macro_files_attr module_.attrs in
      Textual.SourceFile.set_macro_files sourcefile
        (List.map macro_files ~f:(SourceFile.create ~check_abs_path:false)) ;
      IInt.Hash.iter
        (fun line (location : Textual.Location.t) ->
          match location with
          | Macro {macro_file= Some index} when index >= List.length macro_files ->
              let loc = Textual.Location.known ~line ~col:(-1) in
              raise
                (Textual.SpecialSyntaxError
                   ( loc
                   , F.asprintf "the macro location names entry %d of .macro_files, which has %d"
                       index (List.length macro_files) ) )
          | _ ->
              () )
        TextualLexer.annotations ) ;
    (* a procedure printed from another file than the module's (inline or template code from a
       header) has its own [.source_file]: it applies to the lines of that procedure *)
    if Textual.SourceFile.has_annotations sourcefile then
      List.iter module_.decls ~f:(function
        | Textual.Module.Proc {procdecl; exit_loc= Known {line= last}} -> (
          match (procdecl.qualified_name.name.loc, source_file_attr procdecl.attributes) with
          | Known {line= first}, Some path ->
              let file = SourceFile.create ~check_abs_path:false path in
              for line = first to last do
                Textual.SourceFile.set_line_file sourcefile ~line file
              done
          | _ ->
              () )
        | Textual.Module.Procdecl procdecl -> (
          (* a declaration printed from another file than the module's (a function a header
             declares) has its own [.source_file]: it applies to the line of the declaration *)
          match (procdecl.qualified_name.name.loc, source_file_attr procdecl.attributes) with
          | Known {line}, Some path ->
              Textual.SourceFile.set_line_file sourcefile ~line
                (SourceFile.create ~check_abs_path:false path)
          | _ ->
              () )
        | _ ->
            () ) )


(* A struct has a location only when one is written after it ([type C = {...} @[line:col]]): the
   parser gives it the position of its end, which is kept only if an annotation with a location ends
   that line. Printed back, a struct without one gets none. *)
let with_struct_locations (module_ : Textual.Module.t) =
  let decls =
    List.map module_.decls ~f:(fun (decl : Textual.Module.decl) ->
        match decl with
        | Struct ({loc= Known {line}} as struct_) -> (
          match IInt.Hash.find_opt TextualLexer.annotations line with
          | Some (Known _ | Macro _) ->
              decl
          | Some Unknown | None ->
              Textual.Module.Struct {struct_ with loc= Textual.Location.Unknown} )
        | Struct ({loc= Macro _ | Unknown} as struct_) ->
            Textual.Module.Struct {struct_ with loc= Textual.Location.Unknown}
        | Global _ | Procdecl _ | Proc _ ->
            decl )
  in
  {module_ with decls}


let parse_buf sourcefile filebuf =
  try
    IInt.Hash.reset TextualLexer.annotations ;
    let lexer = TextualLexer.Lexbuf.with_tokenizer TextualLexer.textual_mainlex filebuf in
    let parsed =
      MenhirLib.Convert.Simplified.traditional2revised TextualMenhir.main lexer sourcefile
      |> with_struct_locations
    in
    use_annotations sourcefile parsed ;
    (* the parser needs context to understand ident(args) expression because ident may be
       a variable or a procname *)
    let parsed = TextualTransform.fix_closure_app parsed in
    Ok (Textual.Module.read_proc_metadata parsed)
  with
  | Textual.Module.ProcMetadataConflict (loc, msg) ->
      Error [SyntaxError {loc; msg}]
  | TextualMenhir.Error ->
      let token = TextualLexer.Lexbuf.lexeme filebuf in
      let Lexing.{pos_lnum; pos_cnum; pos_bol}, _ = TextualLexer.Lexbuf.lexing_positions filebuf in
      let loc = Textual.Location.known ~line:pos_lnum ~col:(pos_cnum - pos_bol) in
      Error [SyntaxError {loc; msg= "unexpected token " ^ token}]
  | TextualLexer.LexingError (loc, lexeme) ->
      Error [SyntaxError {loc; msg= "unexpected token " ^ lexeme}]
  | Textual.SpecialSyntaxError (loc, msg) ->
      Error [SyntaxError {loc; msg}]


let parse_string sourcefile text =
  let filebuf = TextualLexer.Lexbuf.from_gen (Gen.of_string text) in
  parse_buf sourcefile filebuf


let parse_chan sourcefile ic =
  let filebuf = TextualLexer.Lexbuf.from_channel ic in
  parse_buf sourcefile filebuf


module TextualFile = struct
  type t =
    | StandaloneFile of string
    | TranslatedFile of {source_path: string; content: string; line_map: LineMap.t}

  let source_path = function
    | StandaloneFile path ->
        path
    | TranslatedFile {source_path; _} ->
        source_path


  let line_map textual_file =
    match textual_file with StandaloneFile _ -> None | TranslatedFile {line_map} -> Some line_map


  type sil = {sourcefile: Textual.SourceFile.t; cfg: Cfg.t; tenv: Tenv.t}

  (* An exception raised on one file's input (an internal error the reader runs into, see
     [Textual.is_error_on_input]) rejects that file only: it becomes the file's transformation
     error, and the caller goes on with the other files. *)
  let reject_on_internal_error f =
    match f () with
    | result ->
        result
    | exception exn when Textual.is_error_on_input exn ->
        let errors : Textual.transform_error list =
          match exn with
          | Textual.TextualTransformError errors ->
              errors
          | Die.InferInternalError msg | Die.InferExternalError msg | Die.InferUserError msg ->
              [{loc= Textual.Location.Unknown; msg= lazy (String.strip msg)}]
          | exn ->
              [{loc= Textual.Location.Unknown; msg= lazy (Exn.to_string exn)}]
        in
        Error [TransformError errors]


  let parse file =
    let sourcefile, parsed =
      match file with
      | StandaloneFile path ->
          Utils.with_file_in path ~f:(fun cin ->
              let sourcefile = Textual.SourceFile.create (source_path file) in
              let result = reject_on_internal_error (fun () -> parse_chan sourcefile cin) in
              (sourcefile, result) )
      | TranslatedFile {content; line_map} ->
          let sourcefile = Textual.SourceFile.create ~line_map (source_path file) in
          (sourcefile, reject_on_internal_error (fun () -> parse_string sourcefile content))
    in
    match parsed with
    | Ok module_ ->
        Ok (sourcefile, module_)
    | Error errs ->
        Error (sourcefile, errs)


  let verify sourcefile textual =
    reject_on_internal_error (fun () ->
        TextualVerification.verify_strict textual
        |> Result.map_error ~f:(fun err -> [VerificationError err]) )
    |> Result.map_error ~f:(fun errs -> (sourcefile, errs))


  let lang sourcefile module_ =
    match Textual.Module.lang_opt module_ with
    | None ->
        Error
          ( sourcefile
          , [ TransformError
                [ { loc= Textual.Location.Unknown
                  ; msg= lazy "Missing or unsupported source_language attribute" } ] ] )
    | Some lang ->
        Ok lang


  let textual_to_sil ?locate_proc_errors ?attributes_only ?external_procs sourcefile module_ =
    let translate () =
      let open IResult.Let_syntax in
      let* lang = lang sourcefile module_ |> Result.map_error ~f:snd in
      let module_, decls_env = TextualTransform.run_exn lang module_ in
      let* cfg, tenv =
        TextualSil.module_to_sil ?locate_proc_errors ?attributes_only ?external_procs lang module_
          decls_env
        |> Result.map_error ~f:(fun errors -> [TransformError errors])
      in
      Ok ({sourcefile; cfg; tenv}, module_)
    in
    reject_on_internal_error translate |> Result.map_error ~f:(fun errs -> (sourcefile, errs))


  (* the procedure whose text contains [loc] *)
  let enclosing_proc (module_ : Textual.Module.t) (loc : Textual.Location.t) =
    match loc with
    | Unknown ->
        None
    | Known {line} | Macro {line} ->
        List.find_map module_.decls ~f:(function
          | Textual.Module.Proc
              ({procdecl= {qualified_name= {name= {loc= Known {line= first}}}}; exit_loc} as pdesc)
            -> (
            match exit_loc with
            | Known {line= last} when first <= line && line <= last ->
                Some pdesc
            | _ ->
                None )
          | _ ->
              None )


  let demote (module_ : Textual.Module.t) (procs : Textual.ProcDesc.t list) =
    let is_demoted (pdesc : Textual.ProcDesc.t) = List.mem procs pdesc ~equal:phys_equal in
    let decls =
      List.map module_.decls ~f:(function
        | Textual.Module.Proc pdesc when is_demoted pdesc ->
            Textual.Module.Procdecl pdesc.procdecl
        | decl ->
            decl )
    in
    {module_ with decls}


  type translated =
    { sil: sil
    ; attributes_only: Cfg.t
    ; textual_module: Textual.Module.t
    ; declared: (Textual.ProcDesc.t * error list) list
          (** the procedures captured as declarations, each with the errors found in it *) }

  (* Like a frontend that cannot translate a method: an error found inside a procedure makes that
     procedure a declaration, and the rest of the file is captured. A file with an error outside
     any procedure is rejected. *)
  let translate_keeping_procs sourcefile module_ =
    let open IResult.Let_syntax in
    let rec loop module_ declared =
      let external_procs = List.map declared ~f:fst in
      let attributes_only = Cfg.create () in
      let result =
        let* verified = verify sourcefile module_ in
        let+ sil, _transformed =
          textual_to_sil ~locate_proc_errors:true ~attributes_only ~external_procs sourcefile
            verified
        in
        (sil, verified)
      in
      match result with
      | Ok (sil, verified) ->
          (* the module as verified, before the transformations that only prepare its conversion
             to SIL: [out_of_ssa], for one, uses variables it does not declare, so the transformed
             module is not Textual that can be read back *)
          Ok {sil; attributes_only; textual_module= verified; declared= List.rev declared}
      | Error (_, errs) -> (
          let located =
            List.concat_map errs ~f:split_error
            |> List.map ~f:(fun err -> (err, enclosing_proc module_ (error_loc err)))
          in
          match Option.all (List.map located ~f:snd) with
          | None ->
              (* the errors of the procedures declared so far are errors of the file too *)
              let earlier = List.concat_map (List.rev declared) ~f:snd in
              Error (sourcefile, earlier @ errs)
          | Some procs ->
              let located = List.zip_exn (List.map located ~f:fst) procs in
              let procs =
                List.fold procs ~init:[] ~f:(fun acc proc ->
                    if List.mem acc proc ~equal:phys_equal then acc else proc :: acc )
                |> List.rev
              in
              let newly_declared =
                List.map procs ~f:(fun proc ->
                    ( proc
                    , List.filter_map located ~f:(fun (err, p) ->
                          Option.some_if (phys_equal p proc) err ) ) )
              in
              loop (demote module_ procs) (List.rev_append newly_declared declared) )
    in
    loop module_ []


  let uses_global_tenv module_ =
    not (Option.exists (Textual.Module.lang_opt module_) ~f:Textual.Lang.is_c)


  let capture ?textual_module ?attributes_only ?integer_widths ~use_global_tenv
      {sourcefile; cfg; tenv} =
    let sourcefile = Textual.SourceFile.file sourcefile in
    DB.Results_dir.init sourcefile ;
    let per_file_tenv = if use_global_tenv then Tenv.Global else Tenv.FileLocal tenv in
    let textual =
      if Config.store_textual then
        Option.map textual_module ~f:(fun m ->
            Format.asprintf "%a" (Textual.Module.pp ~show_location:true) m )
      else None
    in
    SourceFiles.add ?textual sourcefile cfg per_file_tenv integer_widths ;
    (* the attributes of the declarations the module does not call, out of the file's procedures *)
    Option.iter attributes_only ~f:(Cfg.store sourcefile) ;
    if Config.debug_mode then Tenv.store_debug_file_for_source sourcefile tenv ;
    if
      Config.debug_mode || Config.testing_mode || Config.frontend_tests
      || Option.is_some Config.icfg_dotty_outfile
    then DotCfg.emit_frontend_cfg sourcefile cfg ;
    ()
end

module TextualFrontend = struct
  (* This code is used only by the --capture-textual integration, which turn textual files into
   a SIL-Java program. The Hack driver doesn't use this function. *)

  let translate file =
    let open IResult.Let_syntax in
    let open TextualFile in
    let* sourcefile, textual = parse file in
    translate_keeping_procs sourcefile textual


  let capture files =
    let global_tenv = Tenv.create () in
    let uses_global_tenv = ref false in
    let rejected = ref 0 in
    let declared = ref 0 in
    let capture_one file =
      match translate file with
      | Error (sourcefile, errs) ->
          incr rejected ;
          List.iter errs ~f:(fun error -> L.external_error "%a" (pp_error sourcefile) error)
      | Ok {sil; attributes_only; textual_module; declared= declared_procs} ->
          List.iter declared_procs ~f:(fun ((pdesc : Textual.ProcDesc.t), errs) ->
              incr declared ;
              List.iter errs ~f:(fun error -> L.external_error "%a" (pp_error sil.sourcefile) error) ;
              L.external_error "Textual: procedure %a is captured as a declaration in %a at %a@\n"
                Textual.QualifiedProcName.pp pdesc.procdecl.qualified_name Textual.SourceFile.pp
                sil.sourcefile Textual.Location.pp pdesc.procdecl.qualified_name.name.loc ) ;
          (* Textual has no syntax for the integer widths the C frontend records, and without them
             the analyses take Java's (a 16-bit char): a C file re-captured from its Textual export
             gets the widths of LP64 C *)
          let integer_widths =
            match Textual.Module.lang textual_module with
            | C ->
                Some IntegerWidths.c_lp64
            | _ ->
                None
          in
          let use_global_tenv = TextualFile.uses_global_tenv textual_module in
          TextualFile.capture ~textual_module ~attributes_only ?integer_widths ~use_global_tenv sil ;
          if use_global_tenv then (
            uses_global_tenv := true ;
            Tenv.merge ~src:sil.tenv ~dst:global_tenv )
    in
    List.iter files ~f:capture_one ;
    if !uses_global_tenv then Tenv.Global.store ~normalize:true global_tenv ;
    (* like the other frontends: a capture with errors fails, unless --keep-going *)
    if (!rejected > 0 || !declared > 0) && not Config.keep_going then
      L.die ExternalError
        "There were errors during capture: %d of %d Textual files were rejected and %d procedures \
         were captured as declarations. Re-run with --keep-going to ignore the errors."
        !rejected (List.length files) !declared
end

let textual_frontend_capture = TextualFrontend.capture

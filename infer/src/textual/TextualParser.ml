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
      List.iter errs ~f:(F.printf "%a@\n" (TextualVerification.pp_error_with_sourcefile sourcefile))
  | TransformError errs ->
      List.iter errs ~f:(F.fprintf fmt "%a@\n" (pp_transform_error sourcefile))


let error_to_string sourcefile error = Format.asprintf "%a" (pp_error sourcefile) error

(* A file printed by the Textual conversion ends each construct with its source location and
   names its source file in a [.source_file] attribute. When such annotations are present, they
   become the locations of the constructs and [.source_file] the file of the capture. A file
   without annotations is read as before, with positions in the Textual file. Files translated
   in memory carry their own line map and are left alone. *)
let source_file_attr attrs =
  List.find_map attrs ~f:(fun (attr : Textual.Attr.t) ->
      match attr with {name= "source_file"; values= [path]} -> Some path | _ -> None )


let use_annotations sourcefile (module_ : Textual.Module.t) =
  if Option.is_none (Textual.SourceFile.line_map sourcefile) then (
    IInt.Hash.iter
      (fun line location -> Textual.SourceFile.add_annotation sourcefile ~line location)
      TextualLexer.annotations ;
    if Textual.SourceFile.has_annotations sourcefile then
      source_file_attr module_.attrs
      |> Option.iter ~f:(fun path ->
          Textual.SourceFile.set_origin sourcefile (SourceFile.create ~check_abs_path:false path) ) ;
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
        | _ ->
            () ) )


let parse_buf sourcefile filebuf =
  try
    IInt.Hash.reset TextualLexer.annotations ;
    let lexer = TextualLexer.Lexbuf.with_tokenizer TextualLexer.textual_mainlex filebuf in
    let parsed =
      MenhirLib.Convert.Simplified.traditional2revised TextualMenhir.main lexer sourcefile
    in
    use_annotations sourcefile parsed ;
    (* the parser needs context to understand ident(args) expression because ident may be
       a variable or a procname *)
    Ok (TextualTransform.fix_closure_app parsed)
  with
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


  let textual_to_sil sourcefile module_ =
    let translate () =
      let open IResult.Let_syntax in
      let* lang = lang sourcefile module_ |> Result.map_error ~f:snd in
      let module_, decls_env = TextualTransform.run_exn lang module_ in
      let* cfg, tenv =
        TextualSil.module_to_sil lang module_ decls_env
        |> Result.map_error ~f:(fun errors -> [TransformError errors])
      in
      Ok ({sourcefile; cfg; tenv}, module_)
    in
    reject_on_internal_error translate |> Result.map_error ~f:(fun errs -> (sourcefile, errs))


  let capture ?textual_module ~use_global_tenv {sourcefile; cfg; tenv} =
    let sourcefile = Textual.SourceFile.file sourcefile in
    DB.Results_dir.init sourcefile ;
    let per_file_tenv = if use_global_tenv then Tenv.Global else Tenv.FileLocal tenv in
    let textual =
      if Config.store_textual then
        Option.map textual_module ~f:(fun m ->
            Format.asprintf "%a" (Textual.Module.pp ~show_location:true) m )
      else None
    in
    SourceFiles.add ?textual sourcefile cfg per_file_tenv None ;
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
    let* textual_verified = verify sourcefile textual in
    textual_to_sil sourcefile textual_verified


  let capture files =
    let global_tenv = Tenv.create () in
    let rejected = ref 0 in
    let capture_one file =
      match translate file with
      | Error (sourcefile, errs) ->
          incr rejected ;
          List.iter errs ~f:(fun error -> L.external_error "%a" (pp_error sourcefile) error)
      | Ok (sil, textual_module) ->
          TextualFile.capture ~textual_module ~use_global_tenv:true sil ;
          Tenv.merge ~src:sil.tenv ~dst:global_tenv
    in
    List.iter files ~f:capture_one ;
    Tenv.Global.store ~normalize:true global_tenv ;
    (* like the other frontends: a capture with errors fails, unless --keep-going *)
    if !rejected > 0 && not Config.keep_going then
      L.die ExternalError
        "There were errors during capture: %d of %d Textual files were rejected. Re-run with \
         --keep-going to ignore the errors."
        !rejected (List.length files)
end

let textual_frontend_capture = TextualFrontend.capture

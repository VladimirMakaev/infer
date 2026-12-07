(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

open! IStd
module F = Format

type error =
  | SyntaxError of {loc: Textual.Location.t; msg: string}
  | VerificationError of TextualVerification.error list
  | TransformError of Textual.transform_error list

val pp_error : Textual.SourceFile.t -> F.formatter -> error -> unit

val error_to_string : Textual.SourceFile.t -> error -> string

val parse_string : Textual.SourceFile.t -> string -> (Textual.Module.t, error list) result
[@@warning "-unused-value-declaration"]

module TextualFile : sig
  type t =
    | StandaloneFile of string  (** Path to a file with textual SIL as content. *)
    | TranslatedFile of {source_path: string; content: string; line_map: LineMap.t}
        (** File with textual SIL [content] which is a result of translation of a file at
            [source_path]. *)

  type sil = {sourcefile: Textual.SourceFile.t; cfg: Cfg.t; tenv: Tenv.t}

  val source_path : t -> string

  val parse :
    t -> (Textual.SourceFile.t * Textual.Module.t, Textual.SourceFile.t * error list) result

  val verify :
       Textual.SourceFile.t
    -> Textual.Module.t
    -> (Textual.Module.t, Textual.SourceFile.t * error list) result

  val textual_to_sil :
       ?locate_proc_errors:bool
    -> ?attributes_only:Cfg.t
    -> ?external_procs:Textual.ProcDesc.t list
    -> Textual.SourceFile.t
    -> Textual.Module.t
    -> (sil * Textual.Module.t, Textual.SourceFile.t * error list) result
  (** The [external_procs] are captured as declarations: their signatures, with no body. With
      [locate_proc_errors], an internal error in one procedure is located at that procedure, and
      [attributes_only] receives the declarations the module does not call (see
      {!TextualSil.module_to_sil}). *)

  type translated =
    { sil: sil
    ; attributes_only: Cfg.t
          (** the C declarations no procedure of the module calls, as procdescs without a body:
              their attributes are stored, out of the cfg (see [TextualSil.module_to_sil]) *)
    ; textual_module: Textual.Module.t
          (** the module as verified, before the transformations that prepare its conversion to SIL:
              what [--store-textual] stores *)
    ; declared: (Textual.ProcDesc.t * error list) list
          (** the procedures captured as declarations, each with the errors found in it *) }

  val translate_keeping_procs :
       Textual.SourceFile.t
    -> Textual.Module.t
    -> (translated, Textual.SourceFile.t * error list) result
  (** verify and translate a module to SIL. An error found inside a procedure makes that procedure a
      declaration, and the rest of the module is translated; an error outside any procedure rejects
      the module, with all the errors found. *)

  val uses_global_tenv : Textual.Module.t -> bool
  (** Whether the types of a module are captured in the global type environment. A C module keeps
      its own, as the clang frontend does: the types defined by other files are not visible to its
      procedures. *)

  val capture :
       ?textual_module:Textual.Module.t
    -> ?attributes_only:Cfg.t
    -> ?integer_widths:IntegerWidths.t
    -> use_global_tenv:bool
    -> sil
    -> unit
  (** Store the captured CFG and tenv in capture.db. When [textual_module] is provided and
      [--store-textual] is set, the module is pretty-printed and stored in capture.db for later
      export with [infer debug --export-textual]. [integer_widths] are recorded for the source file
      (default: none, and the analyses then take Java's). The procedures of [attributes_only] are
      stored after the file, as attributes only. *)

  val line_map : t -> LineMap.t option [@@warning "-unused-value-declaration"]
end

val textual_frontend_capture : TextualFile.t list -> unit
(** turn a list of textual files into a SIL-Java program and capture them. *)

(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

open! IStd

(** [--dump-json-summaries]: the summary export for tools outside Infer, in the format of
    [website/docs/summary-export.md] ("section N" below; schema [infer/src/atd/jsonsummary.atd]).
    Report time, read-only: it reads stored summaries, procedure attributes, the type environment
    and the CFG of each procedure, and runs no analysis. *)

val write : path:string -> Procname.t list -> unit
(** writes the export of the procedures to [path], replacing an existing file only once the whole
    document is written. A new file gets the mode and ACL of an ordinary file of its directory; a
    replaced file's mode bits bound the new file's. Raises an external error
    ([Die.InferExternalError]), and leaves [path] as it was, when a string only the envelope holds
    (a record's field name) would leave the JSON subset of section 3. *)

(**/**)

(** for the unit tests ([integration/unit/SummaryExportTest.ml]) *)
module Testing : sig
  type source

  val source :
       ?created:(string -> unit)
    -> ?target:(SourceFile.t -> TargetInfo.probe option)
    -> attributes:(Procname.t -> ProcAttributes.t option)
    -> sections:(Procname.t -> (SummaryExportCommon.ctx -> Jsonsummary_t.summaries) option)
    -> tenv:(SourceFile.t -> Tenv.t option)
    -> procdesc:(Procname.t -> Procdesc.t option)
    -> unit_procedures:(SourceFile.t -> Procname.t list)
    -> int_widths:(SourceFile.t -> IntegerWidths.t option)
    -> unit
    -> source
  (** what [write] reads from the results directory, given here: [sections] is [None] for a
      procedure with neither a Pulse nor a buffer-overrun summary. [created] is called with the file
      being written, in its staging directory, once it is created and before anything is written to
      it. *)

  val write : source -> path:string -> Procname.t list -> unit
  (** [write] on that source *)

  val language_of_unit : SourceFile.t -> ([`C | `Cpp], string) result
  (** [Error reason] counts the unit's procedures in [unexported] *)

  val record : SummaryExportCommon.ctx -> Typ.Name.t -> Jsonsummary_t.record_def
  (** the definition of a record (section 5.3) *)

  val record_id : string -> Typ.Name.t -> string
  (** the id of a record named in the translation unit of that file (section 5.3) *)

  val serialize_procedure : Jsonsummary_t.procedure -> (string, string) result
  (** the procedure's text, or how it would leave the JSON subset at its depth in the file (it is
      then counted as [json_subset]) *)

  val split_envelope : Jsonsummary_t.export -> string * string

  val envelope :
       translation_units:Jsonsummary_t.translation_unit list
    -> types:Jsonsummary_t.record_def list
    -> unexported:(string * int) list
    -> Jsonsummary_t.export
end

(*
 * Copyright (c) 2009-2013, Monoidics ltd.
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

open! IStd

(** What a capture writing a procedure tells about the row already stored under the same name. *)
type stored_inspector =
  { source_file: Sqlite3.Data.t  (** the file being captured *)
  ; check_definition: bool
        (** whether [inspect] has a check to run on a stored definition (see [replace_attributes])
        *)
  ; inspect: Sqlite3.Data.t -> defined:bool -> Sqlite3.Data.t option
        (** decodes the stored attributes, runs the check on them if they come with a CFG, and
            returns the file whose capture stored them if they are located in that file *) }

module type S = sig
  val add_source_file :
       source_file:Sqlite3.Data.t
    -> tenv:Sqlite3.Data.t
    -> integer_type_widths:Sqlite3.Data.t
    -> proc_names:Sqlite3.Data.t
    -> textual:Sqlite3.Data.t
    -> target:Sqlite3.Data.t
    -> unit

  val canonicalize : unit -> unit
  (** put the **capture** database on disk in deterministic form *)

  val delete_all_specs : unit -> unit

  val delete_attributes : proc_uid:string -> unit

  val delete_issue_logs : source_file:Sqlite3.Data.t -> unit

  val delete_specs : proc_uids:string list -> unit

  val mark_all_source_files_stale : unit -> unit

  val merge_captures : root:string -> infer_deps_file:string -> unit

  val merge_summaries : infer_outs:string list -> unit

  val replace_attributes :
       stored:stored_inspector option
    -> proc_uid:string
    -> proc_attributes:Sqlite3.Data.t
    -> cfg:Sqlite3.Data.t
    -> callees:Sqlite3.Data.t
    -> analysis:bool
    -> unit
  (** Of two rows for [proc_uid], one with a CFG is kept over one without, else the one whose
      attributes sort last: a deterministic pick among the files of a capture that define the
      procedure. [stored] receives the row already stored, if any, before it is replaced. In a run
      capturing again into the results of an earlier one, a row that run stored in a file this run
      captures again is retired instead, and a definition losing to one in a file this run has not
      captured yet is kept aside until it does. *)

  val shrink_analysis_db : unit -> unit
  (** Delete all analysis summaries (by overwriting with [NULL]) and [VACUUM]ing. *)

  val start : unit -> unit

  val store_issue_log :
    checker:string -> source_file:Sqlite3.Data.t -> issue_log:Sqlite3.Data.t -> unit

  val store_spec :
       ?transaction:bool
    -> AnalysisRequest.t
    -> proc_uid:string
    -> proc_name:Sqlite3.Data.t
    -> merge_pulse_payload:(old_pulse_payload:Sqlite3.Data.t option -> Sqlite3.Data.t list)
    -> merge_report_summary:(old_report_summary:Sqlite3.Data.t option -> Sqlite3.Data.t)
    -> merge_summary_metadata:(old_summary_metadata:Sqlite3.Data.t option -> Sqlite3.Data.t)
    -> unit

  val terminate : unit -> unit

  val update_report_summary :
       ?transaction:bool
    -> proc_uid:string
    -> merge_report_summary:(old_report_summary:Sqlite3.Data.t option -> Sqlite3.Data.t)
    -> unit
    -> unit
end

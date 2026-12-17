(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

open! IStd

(** The procedures whose analysis raised an exception that [--keep-going] swallowed, written to
    [infer-out/analysis_failures.json] when an analysis phase completes, so that a consumer can tell
    a complete run from one that lost findings, even though infer exits 0. The file is deleted when
    a capture or an analysis starts, so a missing file means that the analysis did not complete. An
    analysis that can neither delete nor replace an earlier file fails, and so does one that cannot
    replace it and cannot tell whether it is still there. This holds while infer is the only writer
    of the results directory: a file put back by another process after the analysis looked at its
    path can still be read. *)

(** the failures recorded by one analysis process *)
type t

val record :
     translation_unit:SourceFile.t
  -> loc:Location.t
  -> Procname.t
  -> Specialization.t option
  -> exn
  -> unit
(** record one failed analysis of a procedure; call it where [Stats.incr_ondemand_procs_failed] is
    called so that the failures add up to that count *)

val reset : unit -> unit

val get : unit -> t

(** what the file says about one analysis phase *)
type summary

val summarize : ondemand_procs_failed:int -> workers_without_stats:int -> t list -> summary
(** [ondemand_procs_failed] is the aggregated statistic of that name, [workers_without_stats] the
    number of analysis workers whose statistics did not come back (so the count may be too low) *)

val nothing_analyzed : summary
(** an analysis phase that found nothing to analyze *)

val to_json : summary -> Yojson.Safe.t
(** version 1 of the file: [failed_procedures] has one entry per procedure and specialization with
    the number of [times] it failed, sorted by file, line, procedure id, specialization and
    translation unit, comparing the original bytes. A specialization is identified by how it prints,
    so two that print the same are one entry. [file] and [translation_unit] are relative to the
    project root, [exception] is the first line of the exception, at most 300 bytes of printable
    ASCII. A string field that is valid UTF-8 is written as it is. One that is not is written with
    each ill-formed sequence replaced by U+FFFD, and the entry then has [raw_hex]: for each such
    field, its exact bytes in lower-case hex. So the file is always UTF-8 JSON, and two different
    names never give the same entry. *)

val remove_file : string -> (unit, string) result
(** delete the file; a file that does not exist is not an error *)

val write_file : string -> summary -> (unit, string) result
(** write the file through a temporary file that replaces it only once it is complete *)

val remove_previous : unit -> bool
(** [remove_file] on the file in the results directory; an error is logged, never raised. [true]
    when no file is left at the path: it was deleted, or there was none *)

(** what a publication leaves for a consumer of the file; the strings are the errors *)
type publish_outcome =
  | Written
  | Not_written of string
      (** the file could not be written, and nothing a consumer could read as a file is at its path:
          no file, or an object that is not a regular file, so the analysis reads as incomplete *)
  | Old_file_left of string
      (** the file could not be written, and a regular file is still at its path: an older one,
          which a consumer would take for the file of this analysis, so the caller must fail *)
  | Old_file_maybe_left of {write_error: string; lookup_error: string}
      (** the file could not be written, and looking up its path failed, so an older file may still
          be there, which the caller must treat as [Old_file_left] *)

val classify_failed_write : previous_removed:bool -> string -> write_error:string -> publish_outcome
(** what a write to the given path that failed with [write_error] leaves there, following a link as
    a consumer would. Only a lookup that finds no such path or an object other than a regular file
    gives [Not_written]; a lookup that fails otherwise (an I/O error, say) gives
    [Old_file_maybe_left], unless [previous_removed]: this analysis deleted the earlier file, or
    found none, so with infer the only writer nothing can be there. *)

val publish_to : previous_removed:bool -> string -> summary -> publish_outcome
(** [write_file] to the given path, then [classify_failed_write] if it fails *)

val publish : previous_removed:bool -> summary -> publish_outcome
(** [publish_to] the file in the results directory; an error is logged, never raised *)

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
    a capture or an analysis starts, so a missing file means that the analysis did not complete. *)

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

val remove_previous : unit -> unit
(** [remove_file] on the file in the results directory; an error is logged, never raised *)

val publish : summary -> unit
(** [write_file] to the results directory; an error is logged, never raised *)

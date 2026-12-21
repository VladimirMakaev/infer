(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

open! IStd

(** Source files whose capture raised an exception. With [--keep-going] the capture goes on without
    the file, or without the code that raised, so the capture process records the file, with the
    exception and its backtrace, in the results directory. There is one record per source file
    however many processes or targets captured it; records survive the scrubbing of a cached capture
    and are merged with the captures they belong to. The toplevel process warns about them at the
    end of the capture. *)

val reset : unit -> unit
(** Forget the records of an earlier capture. Never raises: if they cannot be removed, the warning
    at the end of the capture says so instead of listing anything. *)

val record : SourceFile.t -> string -> unit
(** [record source failure] records that the capture of [source] raised, [failure] being the
    exception and its backtrace. Never raises: an I/O error is logged as an internal error. *)

val merge : from_results_dir:string -> unit
(** Add the records of another results directory, e.g. a captured target, to this one. A record that
    cannot be read or copied is left out, and the warning says that the list is incomplete. *)

val warn_if_any : unit -> unit
(** Warn about the files recorded since the last [reset], and about the records that could not be
    read, if any, and count them in the stats. *)

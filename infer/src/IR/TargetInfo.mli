(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

open! IStd

(** The target a translation unit was analysed for, as Infer's clang saw it: the clang frontend runs
    Infer's bundled clang in place of the build's compiler, with the build's flags, so [__clang__]
    is always defined. *)

type compiler = {id: string; version: string} [@@deriving compare, equal]

type t =
  { triple: string
  ; compiler: compiler
  ; macros: (string * string option) list
        (** sorted by name: the predefined macros of [predefined_allowlist] that are defined, and
            every macro the command line defined ([Some value]) or undefined ([None]) *) }
[@@deriving compare, equal]

val predefined_allowlist : string list
(** the predefined target macros recorded: compiler, architecture, operating system, data model,
    language and standard *)

val parse_defines : string list -> (string * string) list
(** the macros of the lines of [clang -E -dM], [#define NAME VALUE]; a function-like macro keeps its
    parameter list in the name *)

val make :
     triple:string
  -> defined:(string * string) list
  -> baseline:(string * string) list
  -> undefined_by_command_line:string list
  -> t
(** [defined] are the macros of the unit's flags, [baseline] those of the same flags without their
    [-D] and [-U]; a macro whose definition differs between them is the command line's, and so is a
    name of [undefined_by_command_line] (the command's [-U] names) that [defined] does not define
    (the last flag wins) *)

(** what the capture learnt of a unit's target: the facts, or why they could not be read (the probe
    failed, timed out or printed something else than macros). An unknown target changes nothing in
    the analysis; the summary export marks the unit's record as unusable for replay. *)
type probe = Known of t | Unknown of string [@@deriving compare, equal]

val not_probed_at_capture : string
(** the reason of a unit captured without [--summary-export-target]: no probe ran, so the summary
    export marks the unit [target_unknown] *)

val load : SourceFile.t -> probe option

module SQLite : sig
  val serialize : probe option -> Sqlite3.Data.t
end

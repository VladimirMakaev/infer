(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

open! IStd

type id =
  | CaptureDatabase  (** the capture databse **)
  | AnalysisDatabase  (** the analysis/summaries database **)

type location =
  | Primary  (** primary location under [Config.results_dir] *)
  | Secondary of string  (** secondary location in the specified path *)

val schema_hum : string
(** some human-readable string describing the tables *)

val cfg_format_version : int
(** version of the layout of the procedure descriptions stored in the procedures table *)

val create_tables : ?prefix:string -> Sqlite3.db -> id -> unit

val get_database : id -> Sqlite3.db
(** You should always use this function to access the database, as the connection to it may change
    during the execution (see [new_database_connection]). *)

val create_db : location -> id -> unit
(** create the database file and initialize all the necessary tables *)

val new_database_connection : location -> id -> unit

val new_database_connections : location -> unit
(** Closes the previous connections to the databases (if any), and opens new ones. Needed after
    calls to fork(2). *)

val ensure_database_connection : location -> id -> unit
(** open a new connection to the specified database if there isn't one already *)

val db_close : unit -> unit
(** close the current connection to the database *)

type registered_stmt

val register_statement : id -> ('a, unit, string, registered_stmt) Base.format4 -> 'a
(** Return a function unit -> Sqlite3.stmt that can be called (once the DB has been initialized) to
    get the prepared statement corresponding to the current DB connection. Use this to prepare
    statements only once per DB connection.

    In particular, clients of this need not worry about calling [Sqlite3.finalize] on the returned
    statement, or about generating new statements when the connection to the DB changes: this is all
    handled internally. *)

val with_registered_statement : registered_stmt -> f:(Sqlite3.db -> Sqlite3.stmt -> 'a) -> 'a

val with_attached_db : ?immutable:bool -> id -> results_dir:string -> f:(unit -> 'a) -> 'a
(** [with_attached_db id ~results_dir ~f] attaches the database [id] of the results directory
    [results_dir] to this one's as [attached] and runs [f], which copies rows from it. Every copy
    from another results directory goes through it: it dies before running [f] when that database is
    missing or does not record {!cfg_format_version}, as its rows cannot be mixed with this build's.
*)

val check_format : id -> string list -> unit
(** [check_format id results_dirs] checks the database [id] of each of [results_dirs] like
    {!with_attached_db}, copying nothing, from the database file's header when it records
    {!cfg_format_version}: before a merge of several that copies into this database as it goes, or
    reads other files of theirs. *)

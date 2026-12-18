(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

open! IStd

(** The functions in this module tend to raise more often than their counterparts in [Sqlite3]. In
    particular, they may raise if the [Sqlite3.Rc.t] result of certain operations is unexpected. *)
exception Error of string

(** Why a value cannot be stored as a blob *)
type too_big =
  | Size of int
      (** its serialization takes that many bytes, [Config.sqlite_max_blob_size] or more *)
  | MarshallingFailed of exn  (** serializing it failed first, see {!blob_of_marshalled} *)

val pp_too_big : Format.formatter -> too_big -> unit

(** Raised from serializers when a value cannot be stored as a blob. Carries why, so that whoever
    handles it can report what did not fit. *)
exception DataTooBig of too_big

val with_max_blob_size : int -> f:(unit -> 'a) -> 'a
(** Run [f] with this limit on the size of a blob instead of [Config.sqlite_max_blob_size], which
    unit tests cannot set. *)

val blob_of_marshalled : (unit -> string) -> Sqlite3.Data.t
(** [blob_of_marshalled marshal] is the string [marshal ()], a [Marshal.to_string] of the value to
    store, as a blob. Raises {!DataTooBig} when that string is [Config.sqlite_max_blob_size] bytes
    or more, and also when [marshal] raises [Out_of_memory] or [Failure], which is how [Marshal]
    fails on a value too large for it, so that every caller that stores less in place of a value too
    big to store does so for these values too. Any other exception propagates, among them the
    [Invalid_argument] that [Marshal] raises on a closure. *)

val check_result_code : Sqlite3.db -> log:string -> Sqlite3.Rc.t -> unit
(** Assert that the result is either [Sqlite3.Rc.OK] or [Sqlite3.Rc.ROW]. If the result is not
    valid, raise {!Error}. *)

val exec : Sqlite3.db -> log:string -> stmt:string -> unit
(** Execute the given Sqlite [stmt] and check the result with {!check_result_code}. *)

val finalize : Sqlite3.db -> log:string -> Sqlite3.stmt -> unit
(** Finalize the given [stmt]. Raises {!Error} on failure. *)

val result_fold_rows :
     ?finalize:bool
  -> Sqlite3.db
  -> log:string
  -> Sqlite3.stmt
  -> init:'a
  -> f:('a -> Sqlite3.stmt -> 'a)
  -> 'a
(** Fold [f] over each row of the result. [f] must not access the database. *)

val result_fold_single_column_rows :
     ?finalize:bool
  -> Sqlite3.db
  -> log:string
  -> Sqlite3.stmt
  -> init:'b
  -> f:('b -> Sqlite3.Data.t -> 'b)
  -> 'b
(** Like {!result_fold_rows} but pass column 0 of each row in the results to [f]. *)

val result_option :
     ?finalize:bool
  -> Sqlite3.db
  -> log:string
  -> read_row:(Sqlite3.stmt -> 'a)
  -> Sqlite3.stmt
  -> 'a option
(** Same as {!result_fold_rows} but asserts that at most one row is returned. *)

val result_single_column_option :
  ?finalize:bool -> Sqlite3.db -> log:string -> Sqlite3.stmt -> Sqlite3.Data.t option
(** Same as {!result_fold_single_column_rows} but asserts that at most one row is returned. *)

val result_unit : ?finalize:bool -> Sqlite3.db -> log:string -> Sqlite3.stmt -> unit
(** Same as {!result_fold_rows} but asserts that no row is returned. *)

val db_close : Sqlite3.db -> unit
(** Close the given database and asserts that it was effective. Raises {!Error} if not. *)

val with_attached_db :
  db_file:string -> db_name:string -> ?immutable:bool -> f:(unit -> 'a) -> Sqlite3.db -> 'a
(** Attach the given [db_file] as [db_name], execute [f], then detach. If [immutable=true], attach
    the database with the [immutable] Sqlite flag. See [https://www.sqlite.org/uri.html] for more
    info. *)

val transaction : ?immediate:bool -> Sqlite3.db -> f:(unit -> 'a) -> 'a
(** Run [f] as a transaction. If [f] raises, the transaction is rolled back, then the exception
    propagates with its backtrace, whatever happens to the rollback; a rollback that fails is logged
    as an internal error. *)

(** An API commonly needed to store and retrieve objects from the database *)
module type Data = sig
  type t

  val serialize : t -> Sqlite3.Data.t

  val deserialize : Sqlite3.Data.t -> t
end

(** A default implementation of the Data API that encodes every objects as marshalled blobs *)
module MarshalledDataNOTForComparison (D : sig
  type t
end) : Data with type t = D.t

(** A default implementation of the Data API that encodes None as a NULL SQLite value *)
module MarshalledNullableDataNOTForComparison (D : sig
  type t
end) : Data with type t = D.t option

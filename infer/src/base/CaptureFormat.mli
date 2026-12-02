(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

open! IStd

(** The on-disk format of what capture stores for the analysis.

    A value is stored either as an OCaml [Marshal] blob, readable only by the Infer binary that
    wrote it, or as a protobuf message preceded by a header:

    {v "\000IPB" <major: 1 byte> <payload kind: 1 byte> <payload length: 4 bytes, big endian> v}

    A [Marshal] blob always starts with byte [0x84], so the first byte tells the two formats apart
    and a database may mix them row by row.

    When two rows compete for one procedure and both or neither have a CFG, the database keeps the
    one whose attributes compare greater (see [DBWriter]). A Marshal capture compares the stored
    bytes, as it always has. A protobuf capture compares {!attributes_order_key}, the protobuf
    encoding of the attributes, so the row kept depends neither on the format each row was stored in
    nor on the Infer binary; it may differ from the row a Marshal capture keeps. *)

(** What a stored value holds; a value decoded as the wrong kind is refused. *)
type kind = ProcAttributes | Cfg | ProcnameList | Tenv | IntegerWidths | GlobalTenv
[@@deriving equal, show]

val major : int
(** schema major version written by this build, the only one it reads *)

val write_protobuf : unit -> bool
(** whether capture stores protobuf ([--capture-format protobuf]) *)

val is_protobuf : string -> bool
(** whether a stored value is in the protobuf format, judged from its first bytes *)

val wrap : kind -> string -> string
(** the stored form of a protobuf payload *)

val payload_bounds : kind -> string -> int * int
(** [(start, stop)]: where the payload lies in the stored value, without copying it; dies on a
    header that is truncated, of another major version or another kind, or whose length does not
    match the value, never returning a payload that could be misread *)

val die_malformed : kind -> string -> 'a
(** dies with a uniform message for a payload that does not decode *)

val marshal_attributes_to_protobuf : (string -> string) ref
(** the stored protobuf form of procedure attributes stored in Marshal; set by [ProcAttributes],
    which depends on this module *)

val attributes_order_key : string -> string
(** the duplicate-row tie-break key of stored procedure attributes, in either format: their protobuf
    payload *)

val register_sqlite_functions : Sqlite3.db -> unit
(** registers [attr_key(proc_attributes)] = {!attributes_order_key} on a connection *)

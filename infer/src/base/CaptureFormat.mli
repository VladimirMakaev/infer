(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

open! IStd

(** The on-disk format of what capture stores for the analysis.

    The protobuf encoding of the values capture stores for the analysis: a protobuf message preceded
    by a header and compressed into one zstd frame:

    {v
    "\000IPB" <schema major: 1 byte> <schema minor: 2 bytes, big endian> <payload kind: 1 byte> <zstd frame>
    v}

    The frame records its content size and a checksum of its content, which the reader verifies, and
    names the dictionary it was compressed with (infer/src/captureproto/dict; 0 for none). A reader
    refuses another schema major version, a newer minor one and a dictionary it does not have, but
    never another Infer binary. A value without the header is refused. *)

(** What a stored value holds; a value decoded as the wrong kind is refused. *)
type kind = ProcAttributes | Cfg | ProcnameList | Tenv | IntegerWidths | GlobalTenv
[@@deriving equal, show]

val major : int
(** schema major version written by this build, the only one it reads *)

val minor : int
(** schema minor version written by this build, the newest it reads *)

val schema_digest : string
(** the digest of the .proto files that [major].[minor] names; a unit test checks it against
    {!protos_digest}, so that the schema cannot change without a version bump *)

val protos_digest : string
(** the digest of the .proto files this build was compiled from *)

val is_protobuf : string -> bool
(** whether a stored value starts with the protobuf header *)

val wrap : kind -> string -> string
(** the stored form of a protobuf payload *)

val payload : kind -> string -> string
(** the protobuf payload of a stored value; dies on a header that is truncated, of another schema
    version or of another kind, on a dictionary this build does not have, and on anything but one
    zstd frame whose content matches its size and checksum, never returning a payload that could be
    misread *)

val die_malformed : kind -> string -> 'a
(** dies with a uniform message for a payload that does not decode *)

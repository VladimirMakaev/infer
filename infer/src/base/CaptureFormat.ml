(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

open! IStd
module F = Format
module L = Logging

type kind = ProcAttributes | Cfg | ProcnameList | Tenv | IntegerWidths | GlobalTenv
[@@deriving equal, show {with_path= false}]

let magic = "\000IPB"

let major = 1

let header_length = String.length magic + 1 + 1 + 4

let code_of_kind = function
  | ProcAttributes ->
      1
  | Cfg ->
      2
  | ProcnameList ->
      3
  | Tenv ->
      4
  | IntegerWidths ->
      5
  | GlobalTenv ->
      6


let kind_of_code = function
  | 1 ->
      Some ProcAttributes
  | 2 ->
      Some Cfg
  | 3 ->
      Some ProcnameList
  | 4 ->
      Some Tenv
  | 5 ->
      Some IntegerWidths
  | 6 ->
      Some GlobalTenv
  | _ ->
      None


let write_protobuf () = Config.equal_capture_format Config.capture_format CaptureProtobuf

let is_protobuf s = String.is_prefix s ~prefix:magic

let wrap kind payload =
  let len = String.length payload in
  if len > 0x7fff_ffff then
    L.die InternalError "protobuf %a payload of %d bytes does not fit the header" pp_kind kind len ;
  let b = Bytes.create (header_length + len) in
  Bytes.From_string.blit ~src:magic ~src_pos:0 ~dst:b ~dst_pos:0 ~len:(String.length magic) ;
  let pos = String.length magic in
  Bytes.set b pos (Char.of_int_exn major) ;
  Bytes.set b (pos + 1) (Char.of_int_exn (code_of_kind kind)) ;
  for i = 0 to 3 do
    Bytes.set b (pos + 2 + i) (Char.of_int_exn ((len lsr (8 * (3 - i))) land 0xff))
  done ;
  Bytes.From_string.blit ~src:payload ~src_pos:0 ~dst:b ~dst_pos:header_length ~len ;
  Bytes.unsafe_to_string ~no_mutation_while_string_reachable:b


let die_malformed kind what =
  L.die InternalError "malformed protobuf %a in the capture database: %s" pp_kind kind what


let payload_bounds kind s =
  let n = String.length s in
  if not (is_protobuf s) then die_malformed kind "missing protobuf header" ;
  if n < header_length then die_malformed kind (Printf.sprintf "truncated header (%d bytes)" n) ;
  let pos = String.length magic in
  let row_major = Char.to_int s.[pos] in
  if row_major <> major then
    die_malformed kind
      (Printf.sprintf
         "schema major version %d, this Infer reads only version %d; recapture with this Infer"
         row_major major ) ;
  let row_kind = Char.to_int s.[pos + 1] in
  ( match kind_of_code row_kind with
  | Some k when equal_kind k kind ->
      ()
  | Some k ->
      die_malformed kind (F.asprintf "the value holds a %a" pp_kind k)
  | None ->
      die_malformed kind (Printf.sprintf "unknown payload kind %d" row_kind) ) ;
  let len = ref 0 in
  for i = 0 to 3 do
    len := (!len lsl 8) lor Char.to_int s.[pos + 2 + i]
  done ;
  if !len <> n - header_length then
    die_malformed kind
      (Printf.sprintf "the header announces %d payload bytes, the value has %d" !len
         (n - header_length) ) ;
  (header_length, n)


let marshal_attributes_to_protobuf : (string -> string) ref =
  ref (fun _ -> L.die InternalError "no codec registered for Marshal procedure attributes")


let attributes_order_key s =
  let s = if is_protobuf s then s else !marshal_attributes_to_protobuf s in
  let start, stop = payload_bounds ProcAttributes s in
  String.sub s ~pos:start ~len:(stop - start)


let register_sqlite_functions db =
  Sqlite3.create_fun1 db "attr_key" (function
    | Sqlite3.Data.BLOB s ->
        Sqlite3.Data.BLOB (attributes_order_key s)
    | data ->
        data )

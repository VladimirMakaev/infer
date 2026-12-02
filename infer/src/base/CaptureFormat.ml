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

let minor = 0

(** The schema [major].[minor] names, pinned: a digest of infer/src/captureproto/*.proto. *)
let schema_digest = "112e301c0d6d77b2434dabb17f7e379e"

let protos_digest =
  Md5.to_hex
    (Md5.digest_string
       (String.concat
          [ [%blob "../captureproto/capture_typ.proto"]
          ; [%blob "../captureproto/capture_procname.proto"]
          ; [%blob "../captureproto/capture_sil.proto"]
          ; [%blob "../captureproto/capture_row.proto"] ] ) )


let header_length = String.length magic + 1 + 2 + 1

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


(** The zstd dictionaries, by id. Each is the file <id>-<name>.zdict of infer/src/captureproto/dict,
    trained by train.py there. The list is append-only: a frame names the dictionary it was
    compressed with, so a dictionary never changes once it has shipped and a retrained one gets a
    new id. *)
let dictionaries =
  [ (1, [%blob "../captureproto/dict/1-attributes.zdict"])
  ; (2, [%blob "../captureproto/dict/2-cfg.zdict"])
  ; (3, [%blob "../captureproto/dict/3-procnames.zdict"])
  ; (4, [%blob "../captureproto/dict/4-tenv.zdict"]) ]


(** the dictionary this build compresses each kind with; the global type environment has the same
    schema as the per-file ones, and the integer widths are a few bytes *)
let dictionary_of_kind = function
  | ProcAttributes ->
      1
  | Cfg ->
      2
  | ProcnameList ->
      3
  | Tenv | GlobalTenv ->
      4
  | IntegerWidths ->
      0


let dictionary id =
  if Int.equal id 0 then Some "" else List.Assoc.find dictionaries ~equal:Int.equal id


external zstd_compress : int -> string -> string -> string = "capture_zstd_compress"

external zstd_frame_dictionary : string -> int -> int = "capture_zstd_frame_dictionary"

external zstd_decompress : int -> string -> string -> int -> string = "capture_zstd_decompress"

let is_protobuf s = String.is_prefix s ~prefix:magic

let wrap kind payload =
  let id = dictionary_of_kind kind in
  let frame = zstd_compress id (Option.value_exn (dictionary id)) payload in
  let b = Bytes.create (header_length + String.length frame) in
  Bytes.From_string.blit ~src:magic ~src_pos:0 ~dst:b ~dst_pos:0 ~len:(String.length magic) ;
  let pos = String.length magic in
  Bytes.set b pos (Char.of_int_exn major) ;
  Bytes.set b (pos + 1) (Char.of_int_exn (minor lsr 8)) ;
  Bytes.set b (pos + 2) (Char.of_int_exn (minor land 0xff)) ;
  Bytes.set b (pos + 3) (Char.of_int_exn (code_of_kind kind)) ;
  Bytes.From_string.blit ~src:frame ~src_pos:0 ~dst:b ~dst_pos:header_length
    ~len:(String.length frame) ;
  Bytes.unsafe_to_string ~no_mutation_while_string_reachable:b


let die_malformed kind what =
  L.die InternalError "malformed protobuf %a in the capture database: %s" pp_kind kind what


let payload kind s =
  let n = String.length s in
  if not (is_protobuf s) then
    die_malformed kind "no protobuf header: captured by an older Infer, or not by Infer; recapture" ;
  if n < header_length then die_malformed kind (Printf.sprintf "truncated header (%d bytes)" n) ;
  let pos = String.length magic in
  let row_major = Char.to_int s.[pos]
  and row_minor = (Char.to_int s.[pos + 1] lsl 8) lor Char.to_int s.[pos + 2] in
  if row_major <> major || row_minor > minor then
    die_malformed kind
      (Printf.sprintf
         "written with schema %d.%d, this Infer reads %d.0 to %d.%d; recapture with this Infer"
         row_major row_minor major major minor ) ;
  let row_kind = Char.to_int s.[pos + 3] in
  ( match kind_of_code row_kind with
  | Some k when equal_kind k kind ->
      ()
  | Some k ->
      die_malformed kind (F.asprintf "the value holds a %a" pp_kind k)
  | None ->
      die_malformed kind (Printf.sprintf "unknown payload kind %d" row_kind) ) ;
  let id = zstd_frame_dictionary s header_length in
  if id < 0 then die_malformed kind "no zstd frame after the header" ;
  match dictionary id with
  | None ->
      die_malformed kind
        (Printf.sprintf "compressed with zstd dictionary %d, which this Infer does not have" id)
  | Some dict -> (
    try zstd_decompress id dict s header_length with Failure what -> die_malformed kind what )


(** the tie-break keys: the decompressed payloads, compared as bytes *)
let attributes_key : Sqlite3.Data.t -> string = function
  | BLOB s ->
      payload ProcAttributes s
  | data ->
      die_malformed ProcAttributes
        (Printf.sprintf "a %s value where a BLOB was expected" (Sqlite3.Data.to_string_debug data))


let body_key ~(cfg : Sqlite3.Data.t) ~(callees : Sqlite3.Data.t) =
  let cfg =
    match cfg with NULL -> "" | BLOB s -> payload Cfg s | _ -> die_malformed Cfg "not a BLOB"
  and callees =
    match callees with
    | BLOB s ->
        payload ProcnameList s
    | _ ->
        die_malformed ProcnameList "not a BLOB"
  in
  (* the length first, so that no CFG and callees read as another pair *)
  Printf.sprintf "%010d" (String.length cfg) ^ cfg ^ callees


let register_sqlite_functions db =
  Sqlite3.create_fun1 db "attr_key" (fun attributes -> BLOB (attributes_key attributes)) ;
  Sqlite3.create_fun2 db "body_key" (fun cfg callees -> BLOB (body_key ~cfg ~callees))

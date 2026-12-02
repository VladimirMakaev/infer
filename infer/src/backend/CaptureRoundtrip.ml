(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

open! IStd
module F = Format
module L = Logging

type counts =
  { mutable values: int  (** values checked *)
  ; mutable protobuf: int  (** of which stored in protobuf *)
  ; mutable with_caches: int  (** procedures whose stored value carried the caches *)
  ; mutable failures: string list }

let same a b = Int.equal (Stdlib.compare a b) 0

let fail counts fmt = F.kasprintf (fun s -> counts.failures <- s :: counts.failures) fmt

(** a type environment read from a protobuf row decodes its structs when they are looked up: decode
    them all here, so that a malformed one fails the check *)
let forced tenv =
  Tenv.force tenv ;
  tenv


let tenv_of_protobuf kind s = forced (Tenv.of_protobuf kind s)

(** decode [stored], encode the value in protobuf, decode that, and compare; a value stored in
    protobuf must also re-encode to the same bytes *)
let check counts ~what ~key ~(stored : string) ~decode ~to_protobuf ~of_protobuf ~equal =
  counts.values <- counts.values + 1 ;
  let is_protobuf = CaptureFormat.is_protobuf stored in
  if is_protobuf then counts.protobuf <- counts.protobuf + 1 ;
  match decode () with
  | exception e ->
      fail counts "%s of %s: does not decode: %s" what key (Exn.to_string e)
  | value -> (
    match to_protobuf value with
    | exception e ->
        fail counts "%s of %s: does not encode: %s" what key (Exn.to_string e)
    | bytes -> (
        if is_protobuf && not (String.equal bytes stored) then
          fail counts "%s of %s: re-encoding is not byte-identical (%d vs %d bytes)" what key
            (String.length bytes) (String.length stored) ;
        match of_protobuf bytes with
        | exception e ->
            fail counts "%s of %s: its encoding does not decode: %s" what key (Exn.to_string e)
        | value' ->
            if not (equal value value') then
              fail counts "%s of %s: round trip changes the value" what key ) )


let sorted_bindings tenv =
  Tenv.fold tenv ~init:[] ~f:(fun name def acc -> (name, def) :: acc)
  |> List.sort ~compare:(fun (n1, _) (n2, _) -> Typ.Name.compare n1 n2)


let same_tenv t1 t2 = same (sorted_bindings t1) (sorted_bindings t2)

let check_procedures counts db_id =
  let db = Database.get_database db_id in
  let stmt = Sqlite3.prepare db "SELECT proc_uid, proc_attributes, cfg, callees FROM procedures" in
  SqliteUtils.result_fold_rows db ~log:"capture roundtrip: procedures" stmt ~init:()
    ~f:(fun () stmt ->
      let db_name =
        match (db_id : Database.id) with
        | CaptureDatabase ->
            "capture"
        | AnalysisDatabase ->
            "analysis"
      in
      let key = F.asprintf "%s procedure %s" db_name (Sqlite3.column_text stmt 0) in
      ( match Sqlite3.column stmt 1 with
      | BLOB stored as data ->
          check counts ~what:"attributes" ~key ~stored
            ~decode:(fun () -> ProcAttributes.SQLite.deserialize data)
            ~to_protobuf:ProcAttributes.to_protobuf ~of_protobuf:ProcAttributes.of_protobuf
            ~equal:same
      | _ ->
          fail counts "attributes of %s: not a BLOB" key ) ;
      ( match Sqlite3.column stmt 2 with
      | BLOB stored as data ->
          check counts ~what:"cfg" ~key ~stored
            ~decode:(fun () ->
              match Procdesc.SQLite.deserialize data with
              | Some pdesc ->
                  if Procdesc.has_codec_caches pdesc then
                    counts.with_caches <- counts.with_caches + 1 ;
                  pdesc
              | None ->
                  L.die InternalError "a BLOB cfg decoded to no procedure" )
            ~to_protobuf:Procdesc.to_protobuf ~of_protobuf:Procdesc.of_protobuf
            ~equal:Procdesc.equal_for_codec
      | NULL ->
          ()
      | _ ->
          fail counts "cfg of %s: neither a BLOB nor NULL" key ) ;
      match Sqlite3.column stmt 3 with
      | BLOB stored as data ->
          check counts ~what:"callees" ~key ~stored
            ~decode:(fun () -> IRCodec.ProcnameList.deserialize data)
            ~to_protobuf:IRCodec.encode_procname_list ~of_protobuf:IRCodec.decode_procname_list
            ~equal:same
      | _ ->
          fail counts "callees of %s: not a BLOB" key )


let check_source_files counts =
  let db = Database.get_database CaptureDatabase in
  let stmt =
    Sqlite3.prepare db
      "SELECT source_file, type_environment, integer_type_widths, procedure_names FROM source_files"
  in
  SqliteUtils.result_fold_rows db ~log:"capture roundtrip: source files" stmt ~init:()
    ~f:(fun () stmt ->
      let key = "source file " ^ Sqlite3.column_text stmt 0 in
      ( match Sqlite3.column stmt 1 with
      | BLOB stored as data ->
          check counts ~what:"type environment" ~key ~stored
            ~decode:(fun () ->
              match Tenv.SQLite.deserialize data with
              | FileLocal tenv ->
                  forced tenv
              | Global ->
                  L.die InternalError "a BLOB type environment decoded to the global one" )
            ~to_protobuf:(Tenv.to_protobuf Tenv) ~of_protobuf:(tenv_of_protobuf Tenv)
            ~equal:same_tenv
      | TEXT _ ->
          (* the "global" sentinel, the same in both formats *)
          ()
      | _ ->
          fail counts "type environment of %s: neither a BLOB nor TEXT" key ) ;
      ( match Sqlite3.column stmt 2 with
      | BLOB stored as data ->
          check counts ~what:"integer widths" ~key ~stored
            ~decode:(fun () ->
              match IntegerWidths.SQLite.deserialize data with
              | Some widths ->
                  widths
              | None ->
                  L.die InternalError "BLOB integer widths decoded to none" )
            ~to_protobuf:IntegerWidths.SQLite.to_protobuf
            ~of_protobuf:IntegerWidths.SQLite.of_protobuf ~equal:IntegerWidths.equal
      | NULL ->
          ()
      | _ ->
          fail counts "integer widths of %s: neither a BLOB nor NULL" key ) ;
      match Sqlite3.column stmt 3 with
      | BLOB stored as data ->
          check counts ~what:"procedure names" ~key ~stored
            ~decode:(fun () -> IRCodec.ProcnameList.deserialize data)
            ~to_protobuf:IRCodec.encode_procname_list ~of_protobuf:IRCodec.decode_procname_list
            ~equal:same
      | _ ->
          fail counts "procedure names of %s: not a BLOB" key )


let check_global_tenv counts =
  let path = ResultsDir.get_path GlobalTypeEnvironment in
  if ISys.file_exists path then
    let stored = In_channel.read_all path in
    check counts ~what:"global type environment" ~key:path ~stored
      ~decode:(fun () ->
        match Tenv.Global.read () with
        | Some tenv ->
            forced tenv
        | None ->
            L.die InternalError "the global type environment file does not read" )
      ~to_protobuf:(Tenv.to_protobuf GlobalTenv) ~of_protobuf:(tenv_of_protobuf GlobalTenv)
      ~equal:same_tenv


let run () =
  let counts = {values= 0; protobuf= 0; with_caches= 0; failures= []} in
  check_procedures counts CaptureDatabase ;
  check_procedures counts AnalysisDatabase ;
  check_source_files counts ;
  check_global_tenv counts ;
  let failures = List.rev counts.failures in
  L.result
    "CAPTURE ROUNDTRIP: %d values checked, %d stored in protobuf, %d procedures with caches, %d \
     failures@."
    counts.values counts.protobuf counts.with_caches (List.length failures) ;
  List.iteri failures ~f:(fun i failure -> if i < 50 then L.result "  %s@." failure) ;
  if not (List.is_empty failures) then
    L.die InternalError "capture round trip failed for %d values" (List.length failures)
  else if Int.equal counts.values 0 then
    L.die UserError "capture round trip checked no value: is the capture empty?"

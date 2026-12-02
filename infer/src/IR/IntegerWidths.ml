(*
 * Copyright (c) 2009-2013, Monoidics ltd.
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

(** The Smallfoot Intermediate Language: Types *)

open! IStd

type t = {char_width: int; short_width: int; int_width: int; long_width: int; longlong_width: int}
[@@deriving compare, equal]

let java = {char_width= 16; short_width= 16; int_width= 32; long_width= 64; longlong_width= 64}

module SQLite = struct
  module Marshalled = SqliteUtils.MarshalledNullableDataNOTForComparison (struct
    type nonrec t = t
  end)

  type nonrec t = t option

  let to_protobuf {char_width; short_width; int_width; long_width; longlong_width} =
    let open IRCodecTypes in
    to_bytes IntegerWidths CaptureProto.Capture_row.encode_pb_integer_widths_row
      (CaptureProto.Capture_row.make_integer_widths_row
         ~char_width:(i64 char_width) ~short_width:(i64 short_width) ~int_width:(i64 int_width)
         ~long_width:(i64 long_width) ~longlong_width:(i64 longlong_width) () )


  let of_protobuf s =
    let open IRCodecDirect in
    guard IntegerWidths (fun () ->
        let w = Array.create ~len:7 0 in
        ignore
          ( row IntegerWidths s ~f:(fun c key ->
                let f = key lsr 3 in
                if f >= 2 && f <= 6 && Int.equal (key land 7) wt_varint then w.(f) <- sint c
                else other ~what:"integer widths row" key )
            : dec ) ;
        { char_width= w.(2)
        ; short_width= w.(3)
        ; int_width= w.(4)
        ; long_width= w.(5)
        ; longlong_width= w.(6) } )


  let serialize (widths : t) =
    match widths with
    | Some widths when CaptureFormat.write_protobuf () ->
        Sqlite3.Data.BLOB (to_protobuf widths)
    | _ ->
        Marshalled.serialize widths


  let deserialize (data : Sqlite3.Data.t) : t =
    match data with
    | BLOB s when CaptureFormat.is_protobuf s ->
        Some (of_protobuf s)
    | data ->
        Marshalled.deserialize data


  let check_codec ~source_file (widths : t) =
    Option.iter widths ~f:(fun widths ->
        IRCodecTypes.check_codec ~column:"integer widths" ~key:source_file ~equal:equal
          ~marshal:(fun w -> Option.value_exn (deserialize (Marshalled.serialize (Some w))))
          ~protobuf:(fun w -> Option.value_exn (deserialize (BLOB (to_protobuf w))))
          widths )
end

let load =
  let load_statement =
    Database.register_statement CaptureDatabase
      "SELECT integer_type_widths FROM source_files WHERE source_file = :k"
  in
  fun source ->
    let res_opt =
      Database.with_registered_statement load_statement ~f:(fun db load_stmt ->
          SourceFile.SQLite.serialize source
          |> Sqlite3.bind load_stmt 1
          |> SqliteUtils.check_result_code db ~log:"load bind source file" ;
          SqliteUtils.result_single_column_option ~finalize:false ~log:"Typ.IntegerWidths.load" db
            load_stmt
          |> Option.map ~f:SQLite.deserialize )
    in
    match res_opt with
    | None ->
        MissingDependencies.record_sourcefile source ;
        None
    | Some some_opt ->
        some_opt


let width_of_ikind {char_width; short_width; int_width; long_width; longlong_width} ikind =
  match (ikind : Typ.ikind) with
  | IBool ->
      8
  | ISChar | IChar | IUChar ->
      char_width
  | IShort | IUShort ->
      short_width
  | IInt | IUInt ->
      int_width
  | ILong | IULong ->
      long_width
  | ILongLong | IULongLong ->
      longlong_width
  | I128 | IU128 ->
      128


let range_of_ikind =
  let range bits ~unsigned =
    if unsigned then Z.(~$0, shift_left ~$1 bits - ~$1)
    else
      let bound = Z.(shift_left ~$1) (bits - 1) in
      Z.(~-bound, bound - ~$1)
  in
  fun integer_widths (x : Typ.ikind) ->
    let bits_for_range = match x with IBool -> 1 | _ -> width_of_ikind integer_widths x in
    range bits_for_range ~unsigned:(Typ.ikind_is_unsigned x)

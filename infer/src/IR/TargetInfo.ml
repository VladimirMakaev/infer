(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

open! IStd

type compiler = {id: string; version: string} [@@deriving compare, equal]

type t = {triple: string; compiler: compiler; macros: (string * string option) list}
[@@deriving compare, equal]

let predefined_allowlist =
  [ (* compiler *)
    "__clang__"
  ; "__clang_major__"
  ; "__clang_minor__"
  ; "__clang_patchlevel__"
  ; "__GNUC__"
  ; "__GNUC_MINOR__"
  ; "_MSC_VER"
  ; (* architecture *)
    "__x86_64__"
  ; "__i386__"
  ; "__aarch64__"
  ; "__arm__"
  ; "__riscv"
  ; "__wasm__"
  ; (* operating system *)
    "__linux__"
  ; "__ANDROID__"
  ; "__ANDROID_API__"
  ; "__APPLE__"
  ; "__MACH__"
  ; "_WIN32"
  ; "_WIN64"
  ; "__FreeBSD__"
  ; (* data model *)
    "__LP64__"
  ; "__ILP32__"
  ; "__SIZEOF_POINTER__"
  ; "__SIZEOF_LONG__"
  ; "__BYTE_ORDER__"
  ; "__CHAR_UNSIGNED__"
  ; (* language and standard *)
    "__cplusplus"
  ; "__STDC_VERSION__"
  ; "__OBJC__"
  ; "__cpp_exceptions"
  ; "__cpp_rtti"
  ; "__OPTIMIZE__" ]


let parse_defines lines =
  List.filter_map lines ~f:(fun line ->
      match String.chop_prefix line ~prefix:"#define " with
      | None ->
          None
      | Some rest -> (
          (* a function-like macro's name runs to its closing parenthesis *)
          let name_end =
            match (String.index rest ' ', String.index rest '(') with
            | Some sp, Some lp when lp < sp ->
                String.index_from rest lp ')' |> Option.map ~f:(fun rp -> rp + 1)
            | sp, _ ->
                sp
          in
          match name_end with
          | None ->
              Some (rest, "")
          | Some i ->
              let value = String.drop_prefix rest i |> String.chop_prefix_if_exists ~prefix:" " in
              Some (String.prefix rest i, value) ) )


let make ~triple ~defined ~baseline ~undefined_by_command_line =
  let defined = String.Map.of_alist_reduce defined ~f:(fun _ last -> last) in
  let baseline = String.Map.of_alist_reduce baseline ~f:(fun _ last -> last) in
  let command_line =
    Map.fold2 defined baseline ~init:[] ~f:(fun ~key ~data acc ->
        match data with
        | `Left value ->
            (key, Some value) :: acc
        | `Right _ ->
            (key, None) :: acc
        | `Both (value, base) when not (String.equal value base) ->
            (key, Some value) :: acc
        | `Both _ ->
            acc )
  in
  (* a name the command line undefined and did not define again: undefined, even when the baseline
     does not define it either *)
  let command_line =
    List.fold undefined_by_command_line ~init:command_line ~f:(fun acc name ->
        if Map.mem defined name then acc else (name, None) :: acc )
  in
  let predefined =
    List.filter_map predefined_allowlist ~f:(fun name ->
        Map.find defined name |> Option.map ~f:(fun value -> (name, Some value)) )
  in
  let macros =
    List.dedup_and_sort (command_line @ predefined) ~compare:(fun (a, _) (b, _) ->
        String.compare a b )
  in
  let version =
    match
      List.map ["__clang_major__"; "__clang_minor__"; "__clang_patchlevel__"] ~f:(Map.find defined)
    with
    | [Some major; Some minor; Some patch] ->
        Printf.sprintf "%s.%s.%s" major minor patch
    | _ ->
        ""
  in
  {triple; compiler= {id= "clang"; version}; macros}


type probe = Known of t | Unknown of string [@@deriving compare, equal]

let not_probed_at_capture = "not probed at capture"

module SQLite = SqliteUtils.MarshalledNullableDataNOTForComparison (struct
  type t = probe
end)

let load =
  let load_statement =
    Database.register_statement CaptureDatabase
      "SELECT target_v2 FROM source_files WHERE source_file = :k AND target_v2 IS NOT NULL"
  in
  fun source ->
    Database.with_registered_statement load_statement ~f:(fun db load_stmt ->
        SourceFile.SQLite.serialize source
        |> Sqlite3.bind load_stmt 1
        |> SqliteUtils.check_result_code db ~log:"TargetInfo.load bind source file" ;
        SqliteUtils.result_single_column_option ~finalize:false ~log:"TargetInfo.load" db load_stmt
        |> Option.bind ~f:SQLite.deserialize )

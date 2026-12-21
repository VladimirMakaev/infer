(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

open! IStd
module F = Format
module L = Logging

let records_dir () = ResultsDir.get_path CaptureErrors

(* A record is named after a digest of the identity of its source file in the capture database,
   which is relative to the project root and, with --workspace, to the workspace: the name does not
   depend on the machine, the files of two project roots have two records, and a file captured
   several times has one. The first line of a record is that identity, escaped; the rest says what
   was raised. *)
let identity source =
  let[@warning "-partial-match"] (Sqlite3.Data.TEXT identity) =
    SourceFile.SQLite.serialize source
  in
  identity


let record_name identity = Stdlib.Digest.string identity |> Stdlib.Digest.to_hex

let is_record_name name =
  Int.equal (String.length name) 32
  && String.for_all name ~f:(fun c -> Char.is_digit c || Char.between c ~low:'a' ~high:'f')


(** the source file of record [name], or why it is not a valid record *)
let parse_record ~name contents =
  match String.lsplit2 contents ~on:'\n' with
  | Some (escaped, failure) when not (String.is_empty failure) ->
      let identity = try Some (Stdlib.Scanf.unescaped escaped) with _ -> None in
      if Option.exists identity ~f:(fun identity -> String.equal (record_name identity) name) then
        Ok (SourceFile.SQLite.deserialize (Sqlite3.Data.TEXT (Option.value_exn identity)))
      else Error "its first line is not the source file it is named after"
  | _ ->
      Error "it is incomplete"


(* the record is written aside and takes its name only once written and closed, so that an
   interrupted write or a concurrent capture of the same file never leaves part of a record *)
let write_record ~dir name contents =
  IUnix.mkdir_p dir ~perm:0o755 ;
  let temp, out = IFilename.open_temp_file ~perm:0o644 ~in_dir:dir "infer" "" in
  try
    Out_channel.output_string out contents ;
    Out_channel.close out ;
    Unix.rename ~src:temp ~dst:(dir ^/ name)
  with exn ->
    Out_channel.close_no_err out ;
    (try Unix.unlink temp with _ -> ()) ;
    raise exn


let reset_error = ref None

(* the records that could not be read or merged since the last [reset], with why *)
let unreadable = ref []

let reset () =
  reset_error := None ;
  unreadable := [] ;
  try Utils.rmtree (records_dir ())
  with exn ->
    let error = F.asprintf "%a" Exn.pp exn in
    reset_error := Some error ;
    (* the toplevel process says so at the end of the capture, a target only in its log: an error
       would write to the stats before the results directory is set up, and spoil it *)
    L.(debug Capture Quiet)
      "Could not clear %s, so its records may be from an earlier capture: %s@\n" (records_dir ())
      error


let record source failure =
  let identity = identity source in
  try
    write_record ~dir:(records_dir ()) (record_name identity)
      (Stdlib.String.escaped identity ^ "\n" ^ failure)
  with exn ->
    L.internal_error "Could not record that the capture of %a raised in %s: %a@\n" SourceFile.pp
      source (records_dir ()) Exn.pp exn


let set_unreadable path exn = unreadable := (path, F.asprintf "%a" Exn.pp exn) :: !unreadable

(* each record on its own, so that one that cannot be read is set aside and the others are kept *)
let fold_records dir ~init ~f =
  match ISys.is_directory dir with
  | `No | `Unknown ->
      init
  | `Yes -> (
    match Stdlib.Sys.readdir dir with
    | exception exn ->
        set_unreadable dir exn ;
        init
    | names ->
        Array.filter names ~f:is_record_name
        |> Array.fold ~init ~f:(fun acc name ->
            let path = dir ^/ name in
            match
              let contents = In_channel.read_all path in
              (parse_record ~name contents, contents)
            with
            | Ok source, contents ->
                f acc ~name ~source ~contents
            | Error why, _ ->
                unreadable := (path, why) :: !unreadable ;
                acc
            | exception exn ->
                set_unreadable path exn ;
                acc ) )


let merge ~from_results_dir =
  let from_dir = ResultsDirEntryName.get_path ~results_dir:from_results_dir CaptureErrors in
  fold_records from_dir ~init:() ~f:(fun () ~name ~source:_ ~contents ->
      try write_record ~dir:(records_dir ()) name contents
      with exn -> set_unreadable (from_dir ^/ name) exn )


let display source =
  Stdlib.String.escaped (try SourceFile.to_string source with _ -> identity source)


let warn_if_any () =
  let dir = records_dir () in
  match !reset_error with
  | Some error ->
      L.user_warning
        "WARNING: the files whose capture raised an exception cannot be listed: %s could not be \
         cleared (%s).@."
        dir error
  | None -> (
      let sources =
        fold_records dir ~init:[] ~f:(fun acc ~name:_ ~source ~contents:_ -> display source :: acc)
        |> List.sort ~compare:String.compare
      in
      ( match sources with
      | [] ->
          ()
      | first :: _ ->
          let n = List.length sources in
          (* not under [count.capture.], whose events merged captures copy from their targets: the
             records are merged instead and counted here *)
          StatsLogging.log_count ~label:"capture_errors.files" ~value:n ;
          L.user_warning
            "WARNING: capture raised an exception on %d file%s, starting with %s.@\n\
             Their code was captured partially or not at all; %s holds the exception and backtrace \
             of each.@."
            n
            (if n > 1 then "s" else "")
            first dir ) ;
      match !unreadable with
      | [] ->
          ()
      | _ :: _ as unreadable ->
          let n = List.length unreadable in
          let path, why = List.last_exn unreadable in
          StatsLogging.log_count ~label:"capture_errors.unreadable_records" ~value:n ;
          L.user_warning
            "WARNING: %d record%s of a file whose capture raised an exception could not be read or \
             merged, so the list of such files is incomplete; the first is %s: %s.@."
            n
            (if n > 1 then "s" else "")
            path why )

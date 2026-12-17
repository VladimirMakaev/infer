(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

open! IStd
module F = Format
module L = Logging

(* the identity of a procedure first, so that sorting puts the failures of one procedure next to
   each other, smallest first; the strings are the original bytes, encoded only in [to_json], so
   that two procedures or files never become one *)
type failure =
  { procedure_id: string
  ; specialization: string option
  ; file: string
  ; line: int
  ; translation_unit: string
  ; procedure: string
  ; exception_text: string }
[@@deriving compare]

type t = failure list

let max_exception_bytes = 300

(** the first line of the exception, with every byte that is not printable ASCII written as [\xHH],
    so that it is valid JSON text, cut to [max_exception_bytes] *)
let exception_text exn =
  let text = Exn.to_string exn in
  let first_line =
    match String.index text '\n' with Some i -> String.prefix text i | None -> text
  in
  let escaped = Buffer.create (String.length first_line) in
  String.iter first_line ~f:(fun c ->
      if Char.(c >= ' ' && c <= '~') then Buffer.add_char escaped c
      else Buffer.add_string escaped (Printf.sprintf "\\x%02x" (Char.to_int c)) ) ;
  String.prefix (Buffer.contents escaped) max_exception_bytes


(** [s] with each ill-formed UTF-8 sequence replaced by U+FFFD, so that it can be a JSON string; the
    exact bytes go to [raw_hex] *)
let replace_ill_formed s =
  let replaced = Stdlib.Buffer.create (String.length s + 16) in
  let rec replace pos =
    if pos < String.length s then (
      let decode = Stdlib.String.get_utf_8_uchar s pos in
      Stdlib.Buffer.add_utf_8_uchar replaced (Stdlib.Uchar.utf_decode_uchar decode) ;
      replace (pos + Stdlib.Uchar.utf_decode_length decode) )
  in
  replace 0 ;
  Stdlib.Buffer.contents replaced


let hex s = String.concat_map s ~f:(fun c -> Printf.sprintf "%02x" (Char.to_int c))

(** relative to the project root, also for a file outside it *)
let file_name source_file = SourceFile.to_string ~force_relative:true source_file

(** the procedure as report.json prints it (JsonReports.procedure_id_of_procname), so that the two
    files can be joined *)
let procedure_name proc_name =
  match Procname.get_language proc_name with
  | Language.Java ->
      Procname.to_unique_id proc_name
  | _ ->
      Procname.to_string proc_name


let mutex = IMutex.create ()

let failures = ref []

let record ~translation_unit ~(loc : Location.t) proc_name specialization exn =
  let failure =
    { procedure_id= Procname.to_unique_id proc_name
    ; specialization= Option.map specialization ~f:(fun s -> F.asprintf "%a" Specialization.pp s)
    ; file= file_name loc.file
    ; line= loc.line
    ; translation_unit= file_name translation_unit
    ; procedure= procedure_name proc_name
    ; exception_text= exception_text exn }
  in
  IMutex.critical_section mutex ~f:(fun () -> failures := failure :: !failures)


let reset () = IMutex.critical_section mutex ~f:(fun () -> failures := [])

let get () = IMutex.critical_section mutex ~f:(fun () -> !failures)

let same_procedure failure1 failure2 =
  String.equal failure1.procedure_id failure2.procedure_id
  && Option.equal String.equal failure1.specialization failure2.specialization


let compare_entries (failure1, _) (failure2, _) =
  [%compare: string * int * string * string option * string]
    ( failure1.file
    , failure1.line
    , failure1.procedure_id
    , failure1.specialization
    , failure1.translation_unit )
    ( failure2.file
    , failure2.line
    , failure2.procedure_id
    , failure2.specialization
    , failure2.translation_unit )


(** one entry per procedure and specialization with the number of its failures; its fields are those
    of its smallest failure, so the result does not depend on which worker recorded which failure *)
let merge ts =
  let add_failure entries failure =
    match entries with
    | (first, times) :: entries when same_procedure first failure ->
        (first, times + 1) :: entries
    | _ ->
        (failure, 1) :: entries
  in
  List.concat ts
  |> List.sort ~compare:compare_failure
  |> List.fold ~init:[] ~f:add_failure
  |> List.sort ~compare:compare_entries


type summary =
  {ondemand_procs_failed: int; workers_without_stats: int; entries: (failure * int) list}

let summarize ~ondemand_procs_failed ~workers_without_stats ts =
  {ondemand_procs_failed; workers_without_stats; entries= merge ts}


let nothing_analyzed = {ondemand_procs_failed= 0; workers_without_stats= 0; entries= []}

let to_json {ondemand_procs_failed; workers_without_stats; entries} : Yojson.Safe.t =
  let json_string s : Yojson.Safe.t =
    `String (if Stdlib.String.is_valid_utf_8 s then s else replace_ill_formed s)
  in
  let json_of_entry (failure, times) : Yojson.Safe.t =
    (* the exact bytes of every string field that is not UTF-8, so that no two entries look the
       same and none is lost *)
    let raw_hex =
      [ ("procedure", Some failure.procedure)
      ; ("procedure_id", Some failure.procedure_id)
      ; ("specialization", failure.specialization)
      ; ("file", Some failure.file)
      ; ("translation_unit", Some failure.translation_unit) ]
      |> List.filter_map ~f:(fun (field, value) ->
          Option.bind value ~f:(fun s ->
              if Stdlib.String.is_valid_utf_8 s then None else Some (field, `String (hex s)) ) )
    in
    let raw_hex = if List.is_empty raw_hex then [] else [("raw_hex", `Assoc raw_hex)] in
    `Assoc
      ( [ ("procedure", json_string failure.procedure)
        ; ("procedure_id", json_string failure.procedure_id)
        ; ("specialization", Option.value_map failure.specialization ~default:`Null ~f:json_string)
        ; ("file", json_string failure.file)
        ; ("line", `Int failure.line)
        ; ("translation_unit", json_string failure.translation_unit)
        ; ("times", `Int times)
        ; ("exception", `String failure.exception_text) ]
      @ raw_hex )
  in
  `Assoc
    [ ("version", `Int 1)
    ; ("ondemand_procs_failed", `Int ondemand_procs_failed)
    ; ("workers_without_stats", `Int workers_without_stats)
    ; ("failed_procedures", `List (List.map entries ~f:json_of_entry)) ]


let remove_file path =
  match Unix.unlink path with
  | () ->
      Ok ()
  | exception Unix.Unix_error (ENOENT, _, _) ->
      Ok ()
  | exception exn ->
      Error (Exn.to_string exn)


let write_file path summary =
  let json = to_json summary in
  match IFilename.temp_file ~in_dir:(Filename.dirname path) (Filename.basename path) ".tmp" with
  | exception exn ->
      Error (Exn.to_string exn)
  | temp -> (
    (* rename only once the whole file is written and closed *)
    match
      Out_channel.with_file temp ~f:(fun out_channel ->
          Yojson.Safe.pretty_to_channel out_channel json ;
          Out_channel.newline out_channel ) ;
      Unix.rename ~src:temp ~dst:path
    with
    | () ->
        Ok ()
    | exception exn ->
        let error = Exn.to_string exn in
        ignore (remove_file temp) ;
        Error error )


let path () = ResultsDir.get_path AnalysisFailures

(* the signal must never cost the run its report *)
let log_error ~action path error = L.internal_error "Could not %s %s: %s@." action path error

let remove_previous () =
  let path = path () in
  match remove_file path with
  | Ok () ->
      true
  | Error error ->
      log_error ~action:"delete" path error ;
      false


type publish_outcome =
  | Written
  | Not_written of string
  | Old_file_left of string
  | Old_file_maybe_left of {write_error: string; lookup_error: string}

(* the temporary file is renamed only once it is complete, so a file left at [path] is not the one
   of this analysis; a link is followed, as a consumer would *)
let classify_failed_write ~previous_removed path ~write_error =
  match (Unix.stat path).st_kind with
  | S_REG ->
      Old_file_left write_error
  | _ ->
      Not_written write_error
  | exception Unix.Unix_error ((ENOENT | ENOTDIR), _, _) ->
      Not_written write_error
  | exception Unix.Unix_error (error, _, _) ->
      (* tells nothing of what is there, unless this analysis made sure that nothing was *)
      if previous_removed then Not_written write_error
      else Old_file_maybe_left {write_error; lookup_error= Unix.error_message error}


let publish_to ~previous_removed path summary =
  match write_file path summary with
  | Ok () ->
      Written
  | Error write_error ->
      classify_failed_write ~previous_removed path ~write_error


let publish ~previous_removed summary =
  let path = path () in
  let outcome = publish_to ~previous_removed path summary in
  ( match outcome with
  | Written ->
      ()
  | Not_written write_error | Old_file_left write_error | Old_file_maybe_left {write_error; _} ->
      log_error ~action:"write" path write_error ) ;
  outcome

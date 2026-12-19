(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)
open! IStd
open PolyVariantEqual
module L = Logging

let get_path entry = ResultsDirEntryName.get_path ~results_dir:Config.results_dir entry

module RunState = struct
  let run_time_string = Time_float.now () |> Time_float.to_string_utc

  let state0 =
    let open Runstate_t in
    { run_sequence= []
    ; results_dir_format=
        Printf.sprintf "db_filename: %s\ndb_schema: %s\ncfg_format: %d"
          (ResultsDirEntryName.get_path ~results_dir:"infer-out" AnalysisDB)
          Database.schema_hum Database.cfg_format_version }


  let state : Runstate_t.t ref = ref state0

  let state_file_path = get_path RunState

  let store () =
    Utils.with_file_out state_file_path ~f:(fun oc ->
        Runstate_j.string_of_t !state |> Out_channel.output_string oc )


  (* a results directory written with another format (another database schema) is refused: it is
     never read *)
  let check_format ~found =
    let expected = state0.Runstate_t.results_dir_format in
    if String.equal found expected then Ok ()
    else
      Error
        (Printf.sprintf "Incompatible formats: found\n  %s\n\nbut expected this format:\n  %s\n\n"
           found expected )


  let load_and_validate () =
    let error msg =
      Printf.ksprintf
        (fun err_msg ->
          Error
            (Printf.sprintf
               "'%s' already exists but it is not an empty directory and it does not look like an \
                infer results directory:\n\
               \  %s\n\
                Was it created using an older version of infer?"
               Config.results_dir err_msg ) )
        msg
    in
    if not (ISys.file_exists state_file_path) then
      error "save state not found: '%s' does not exist" state_file_path
    else
      match Atdgen_runtime.Util.Json.from_file Runstate_j.read_t state_file_path with
      | {Runstate_t.results_dir_format} as loaded_state -> (
        match check_format ~found:results_dir_format with
        | Ok () ->
            state := loaded_state ;
            Ok ()
        | Error msg ->
            error "%s" msg )
      | exception e ->
          error "could not read the save state '%s': %s" state_file_path (Exn.to_string e)


  let reset () = state := state0

  let add_run_to_sequence () =
    let run =
      { Runstate_t.infer_version= Version.{Runstate_t.major; minor; patch; commit}
      ; date= run_time_string
      ; command= Config.command }
    in
    state := {!state with Runstate_t.run_sequence= run :: !state.run_sequence} ;
    (* store change to the runstate *)
    store ()


  let current_run () =
    match !state.Runstate_t.run_sequence with {date} :: _ -> date | [] -> run_time_string
end

let is_results_dir () =
  let results_db_path = get_path CaptureDB in
  let has_all_markers = ISys.is_file results_db_path = `Yes in
  Result.ok_if_true has_all_markers ~error:(Printf.sprintf "'%s' not found" results_db_path)


let non_empty_directory_exists results_dir =
  (* Look if [results_dir] exists and is a non-empty directory. If it's an empty directory, leave it
     alone. This allows users to create a temporary directory for the infer results without infer
     removing it to recreate it, which could be racy. *)
  let safe_entries = ResultsDirEntryName.to_keep_before_new_capture ~results_dir in
  ISys.is_directory results_dir = `Yes
  && Iter.exists
       (fun entry -> not (List.mem ~equal:String.equal safe_entries entry))
       (Utils.iter_dir results_dir |> Iter.from_labelled_iter)


let remove_results_dir () =
  if non_empty_directory_exists Config.results_dir then (
    if (not Config.buck) && not Config.force_delete_results_dir then
      Result.iter_error (is_results_dir ()) ~f:(fun err ->
          L.(die UserError)
            "ERROR: '%s' exists but does not seem to be an infer results directory: %s@\n\
             ERROR: Please delete '%s' and try again@."
            Config.results_dir err Config.results_dir ) ;
    Utils.rm_all_in_dir Config.results_dir
      ~except:(ResultsDirEntryName.to_keep_before_new_capture ~results_dir:Config.results_dir) ) ;
  RunState.reset ()


let prepare_logging_and_db () =
  L.setup_log_file () ;
  PerfEvent.init () ;
  if ISys.is_file (get_path AnalysisDB) <> `Yes then Database.create_db Primary AnalysisDatabase ;
  if ISys.is_file (get_path CaptureDB) <> `Yes then Database.create_db Primary CaptureDatabase ;
  Database.new_database_connections Primary


let create_results_dir () =
  if non_empty_directory_exists Config.results_dir then
    RunState.load_and_validate ()
    |> Result.iter_error ~f:(fun error ->
        if Config.force_delete_results_dir then (
          L.user_warning "WARNING: %s@\n" error ;
          L.progress "Deleting results dir because --force-delete-results-dir was passed@." ;
          remove_results_dir () )
        else L.die UserError "ERROR: %s@\nPlease remove '%s' and try again" error Config.results_dir ) ;
  IUnix.mkdir_p Config.results_dir ;
  IUnix.mkdir_p (get_path Temporary) ;
  prepare_logging_and_db () ;
  ()


let assert_results_dir advice =
  Result.iter_error (is_results_dir ()) ~f:(fun err ->
      L.(die UserError)
        "ERROR: No results directory at '%s': %s@\nERROR: %s@." Config.results_dir err advice ) ;
  RunState.load_and_validate ()
  |> Result.iter_error ~f:(fun error ->
      L.die UserError "%s@\nPlease remove '%s' and try again" error Config.results_dir ) ;
  prepare_logging_and_db () ;
  ()


let assert_mergeable db_entry results_dirs =
  (* the version is in the database itself, which build systems cache without the run state *)
  let check results_dir =
    let db_file = ResultsDirEntryName.get_path ~results_dir db_entry in
    if not (ISys.file_exists db_file) then Error (Printf.sprintf "'%s' does not exist" db_file)
    else
      match
        let db = Sqlite3.db_open ~mode:`READONLY db_file in
        Exn.protect
          ~finally:(fun () -> SqliteUtils.db_close db)
          ~f:(fun () ->
            SqliteUtils.result_single_column_option db ~log:"reading the format version"
              (Sqlite3.prepare db "PRAGMA user_version") )
      with
      | Some (Sqlite3.Data.INT version)
        when Int64.equal version (Int64.of_int Database.cfg_format_version) ->
          Ok ()
      | Some (Sqlite3.Data.INT version) ->
          Error
            (Printf.sprintf
               "'%s' records cfg_format version %Ld (0: none), this infer reads version %d" db_file
               version Database.cfg_format_version )
      | _ ->
          Error (Printf.sprintf "could not read the cfg_format version of '%s'" db_file)
      | exception e ->
          Error (Printf.sprintf "could not read '%s': %s" db_file (Exn.to_string e))
  in
  List.iter results_dirs ~f:(fun results_dir ->
      Result.iter_error (check results_dir) ~f:(fun error ->
          L.die UserError "ERROR: cannot merge '%s': %s@\nPlease capture it again with this infer."
            results_dir error ) )


let scrub_for_incremental () =
  Utils.rm_all_in_dir Config.results_dir
    ~except:
      (ResultsDirEntryName.to_keep_before_incremental_capture_and_analysis
         ~results_dir:Config.results_dir )


let scrub_for_caching () =
  let cache_capture = Config.genrule_mode || Option.exists Config.buck_mode ~f:BuckMode.is_clang in
  if cache_capture then DBWriter.canonicalize () ;
  (* make sure we are done with the database; this also releases the database lock file, which
     Windows refuses to delete below while it is still open *)
  DBWriter.terminate () ;
  Database.db_close () ;
  (* close the log file too, unless it belongs to the results dir of a parent infer process *)
  if String.equal Config.toplevel_results_dir Config.results_dir then L.stop_logging_to_file () ;
  Utils.rm_all_in_dir Config.results_dir
    ~except:(ResultsDirEntryName.to_keep_before_caching_capture ~results_dir:Config.results_dir)
